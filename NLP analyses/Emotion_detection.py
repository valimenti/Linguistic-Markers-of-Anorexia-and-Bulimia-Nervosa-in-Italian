#0. import libararies

import pandas as pd
from transformers import pipeline
import torch
import hashlib 
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns

from sklearn.metrics import (
    accuracy_score,
    classification_report,
    confusion_matrix,
)



# 1. UPLOAD RAW DATA
AN = pd.read_excel("/Users/.../anorexia.xlsx")
BN = pd.read_excel("/Users/.../bulimia.xlsx")
Control = pd.read_excel("/Users/.../controllo.xlsx")

#2. PRE-PROCESSING

# Merge the three datasets and add a column indicating the original corpus.
posts = pd.concat(
    [AN.assign(corpus="AN"), BN.assign(corpus="BN"), Control.assign(corpus="Control")],
    ignore_index=True,
)

posts["excel_row"] = posts.groupby("corpus").cumcount() + 2

#Remove "Re:" from the title of the posts, if present.
titoli_puliti = posts["Titolo"].fillna("").str.replace(r"(?i)^\s*re:\s*", "", regex=True)

# merge Title and Text into a single column
posts["post"] = (titoli_puliti + "\n\n" + posts["Testo"].fillna("")).str.strip()


# 3. UPLOAD MODEL AND CHECK MAXIMUM TOKEN INPUT

emotion_classifier = pipeline(
    "sentiment-analysis",
    model="MilaNLProc/feel-it-italian-emotion",
)
tokenizer = emotion_classifier.tokenizer


# check the maximum number of tokens that the model can take as input, considering the special tokens added to the text.
config = emotion_classifier.model.config

# CamemBERT reserves some position IDs for padding and the position offset.
limite_input = config.max_position_embeddings - config.pad_token_id - 1
n_speciali = tokenizer.num_special_tokens_to_add(pair=False)
# Reserve space for the special tokens added to each chunk.
X = limite_input - n_speciali


# detect which posts exceed the maximum number of tokens

# tokenize the posts and store the token IDs in a new column.
posts["token_ids"] = posts["post"].apply(
    lambda testo: tokenizer(
        testo, add_special_tokens=False, truncation=False, verbose=False
    )["input_ids"]
)

posts["Titolo_pulito"] = titoli_puliti

# Count the number of tokens in each post and store it in a new column.
posts["n_token"] = posts["token_ids"].apply(len)
lunghi = posts[posts["n_token"] > X]



#4. DIVIDE POSTS LONGER THAN 510 TOKENS INTO CHUNKS

def crea_chunk(token_ids):
    return [token_ids[i:i + X] for i in range(0, len(token_ids), X)]

posts["chunks"] = posts["token_ids"].apply(crea_chunk)


# 5. RUN MODEL

model = emotion_classifier.model
model.eval()
device = emotion_classifier.device

emozioni = [model.config.id2label[i] for i in range(model.config.num_labels)]

def calcola_probabilita(chunk):
    ids = tokenizer.build_inputs_with_special_tokens(chunk)
    assert len(ids) <= limite_input, "Il chunk supera il limite del modello."
    input_ids = torch.tensor([ids], device=device)

    # Run model and convert scores to probabilities
    with torch.inference_mode():
        logits = model(input_ids=input_ids).logits[0]
        probabilita = torch.softmax(logits.float(), dim=0).tolist()

    # match each probability to its emotion
    return dict(zip(emozioni, probabilita))


# run model on all posts (or chinks of posts)
righe = []

for post_id, chunks in posts["chunks"].items():
    for numero, chunk in enumerate(chunks, start=1):
        righe.append({
            "post_id": post_id,
            "chunk": numero,
            "n_token_chunk": len(chunk),
            **calcola_probabilita(chunk),
        })

chunk_scores = pd.DataFrame(righe)


# 8. AVARAGE PROBABILITIES

post_scores = chunk_scores.groupby("post_id")[emozioni].mean()

# add means to the original posts DataFrame, aligning by post_id.
posts[emozioni] = post_scores.reindex(posts.index)


#9. TEST DIFFERENT PROBABILITY CUTOFFS

#check coverage
# Keep posts for which the model produced emotion scores.
valutati = posts.dropna(subset=emozioni).copy()

# Highest emotion probability for each post.
valutati["p_max"] = valutati[emozioni].max(axis=1)

# Calculate coverage for each cutoff, by corpus.
risultati = {}

for soglia in [0.60, 0.70, 0.80]:
    supera_soglia = valutati["p_max"] >= soglia

    conteggi = supera_soglia.groupby(valutati["corpus"]).sum()
    percentuali = supera_soglia.groupby(valutati["corpus"]).mean() * 100

    risultati[f"{soglia:.2f}"] = (
        conteggi.astype(str)
        + " ("
        + percentuali.round(1).astype(str)
        + "%)"
    )

tabella = pd.DataFrame(risultati)

print("Coverage dei cutoff per corpus:")
print(tabella)

#10. SELECT POSTS FOR MANUAL ANNOTATION
assert valutati.index.is_unique, "Gli indici dei post devono essere univoci."

# Randomly select up to 70 posts per corpus.
selezionati = (
    valutati.sample(frac=1, random_state=42)
    .groupby("corpus")
    .head(70)
    .copy()
)

conteggi = selezionati["corpus"].value_counts()

assert all(
    conteggi.get(corpus, 0) == 70
    for corpus in ["AN", "BN", "Control"]
), "Servono almeno 70 post validi per ogni corpus."

# First 10 randomly selected posts per corpus: choose the cutoff.
# Remaining 60 per corpus: final evaluation.
posizione = selezionati.groupby("corpus").cumcount()

post_cutoff = selezionati.loc[posizione < 10].copy()
post_finali = selezionati.loc[posizione >= 10].copy()

assert set(post_cutoff.index).isdisjoint(post_finali.index)

#11. MANUAL ANNOTATION
opzioni = {
    "1": "anger",
    "2": "fear",
    "3": "joy",
    "4": "sadness",
    "5": "no clear emotion",
}

etichette = [
    "anger",
    "fear",
    "joy",
    "sadness",
    "no clear emotion",
]


def impronta_testo(testo):
    """Create a fingerprint to check that a saved annotation matches the post."""
    return hashlib.sha256(testo.encode("utf-8")).hexdigest()


def annota_post(dati, nome_file):
    """
    Annotate posts and save progress after each answer.
    Existing annotations in the CSV file are loaded when resuming.
    """
    percorso = Path(nome_file)
    annotazioni = {}

    if percorso.exists():
        salvate = pd.read_csv(percorso)

        colonne_richieste = {"post_id", "text_sha256", "label"}
        assert colonne_richieste.issubset(salvate.columns), (
            f"Formato non valido nel file {nome_file}."
        )
        assert not salvate["post_id"].duplicated().any(), (
            f"Post duplicati nel file {nome_file}."
        )

        for _, riga in salvate.iterrows():
            post_id = int(riga["post_id"])

            assert post_id in dati.index, (
                f"Il post {post_id} salvato non è nella selezione corrente."
            )
            assert riga["text_sha256"] == impronta_testo(
                dati.loc[post_id, "post"]
            ), f"Il testo del post {post_id} è cambiato."
            assert riga["label"] in etichette, (
                f"Etichetta non valida per il post {post_id}."
            )

            annotazioni[post_id] = riga["label"]

    for post_id, riga in dati.iterrows():
        if post_id in annotazioni:
            continue

        print(f"\nPost {len(annotazioni) + 1}/{len(dati)}")
        print(riga["post"])

        while True:
            risposta = input(
                "1 anger | 2 fear | 3 joy | 4 sadness | "
                "5 no clear emotion | q pausa: "
            ).strip().lower()

            if risposta in opzioni or risposta == "q":
                break

            print("Inserisci un numero da 1 a 5 oppure q.")

        if risposta == "q":
            break

        annotazioni[post_id] = opzioni[risposta]

        # Save progress after every annotation.
        righe_salvate = [
            {
                "post_id": id_salvato,
                "text_sha256": impronta_testo(
                    dati.loc[id_salvato, "post"]
                ),
                "label": etichetta,
            }
            for id_salvato, etichetta in annotazioni.items()
        ]

        pd.DataFrame(righe_salvate).to_csv(percorso, index=False)


    return annotazioni

# 12. EVALUATION
def prepara_valutazione(dati, annotazioni):
    """Match human labels and model predictions to the selected posts."""
    valutazione = dati.copy()

    valutazione["umano"] = valutazione.index.map(annotazioni)

    assert valutazione["umano"].notna().all(), (
        "Mancano alcune annotazioni. Completa prima l'annotazione."
    )

    valutazione["modello"] = (
        valutazione[emozioni].idxmax(axis=1).str.lower()
    )

    assert set(valutazione["modello"]).issubset(set(etichette)), (
        "Le etichette del modello non corrispondono a quelle previste."
    )

    return valutazione


def mostra_risultati(valutazione, soglia=None):
    """
    Evaluate retained posts. A value of None means no cutoff.
    Posts below a cutoff are excluded, not labelled 'no clear emotion'.
    """
    if soglia is None:
        nome = "Senza soglia"
        dati = valutazione
    else:
        nome = f"Soglia {soglia:.2f}"
        dati = valutazione.loc[valutazione["p_max"] >= soglia]

    print(f"\n--- {nome} ---")
    print(f"Post mantenuti: {len(dati)}/{len(valutazione)}")

    # Show how many posts are retained in each corpus.
    totali = valutazione.groupby("corpus").size()
    mantenuti = dati.groupby("corpus").size().reindex(
        totali.index, fill_value=0
    )

    copertura = pd.DataFrame({
        "mantenuti": mantenuti,
        "totali": totali,
        "percentuale": (mantenuti / totali * 100).round(1),
    })

    print("\nCopertura per corpus:")
    print(copertura.to_string())

    if dati.empty:
        print("\nNessun post supera questa soglia.")
        return

    umano = dati["umano"]
    modello = dati["modello"]

    print(f"\nAccuracy: {accuracy_score(umano, modello):.3f}")

    print("\nReport di classificazione:")
    print(classification_report(
        umano,
        modello,
        labels=etichette,
        digits=3,
        zero_division=0,
    ))

    matrice = pd.DataFrame(
        confusion_matrix(umano, modello, labels=etichette),
        index=etichette,
        columns=etichette,
    )

    print("Matrice di confusione (righe = umano, colonne = modello):")
    print(matrice.to_string())
    
    
# 12. ANNOTATE 30 POSTS FOR CUTOFF SELECTION

annotazioni_cutoff = annota_post(
    post_cutoff,
    "annotazioni_cutoff.csv",
)

valutazione_cutoff = prepara_valutazione(
    post_cutoff,
    annotazioni_cutoff,
)

for soglia in [None, 0.60, 0.70, 0.80]:
    mostra_risultati(valutazione_cutoff, soglia)


# 13. EVALUATE PERFORMANCE OF THE PIPELINE WITH THE CHOSEN CUTOFF

soglia_scelta = 0.70

assert soglia_scelta in [0.60, 0.70, 0.80], (
    "Inserisci la soglia scelta: 0.60, 0.70 oppure 0.80."
)

annotazioni_finali = annota_post(
    post_finali,
    "annotazioni_finali.csv",
)

valutazione_finale = prepara_valutazione(
    post_finali,
    annotazioni_finali,
)

# Evaluate only the cutoff selected using the separate 30-post set.
mostra_risultati(valutazione_finale, soglia_scelta)
