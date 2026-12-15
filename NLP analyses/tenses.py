import json
import re
from collections import Counter
from pathlib import Path

import pandas as pd
import stanza

nlp = stanza.Pipeline(
    "it",
    processors="tokenize,mwt,pos,lemma,depparse",
    use_gpu=False,
)

corpora = ["AN", "BN", "Control"]
file_pairs = [
    ("corpus_anoressia_ex.xlsx", "output_anoressia_tempi.xlsx"),
    ("corpus_bulimia_ex.xlsx", "output_bulimia_tempi.xlsx"),
    ("corpus_controllo_ex.xlsx", "output_controllo_tempi.xlsx"),
]


#############
#VERB TENSES
#############
def compound_end(words, i, j):
    """Return the last index of the compound, or None if there is no match."""
    if (
        words[i].upos != "AUX"
        or j >= len(words)
        or "VerbForm=Part" not in (words[j].feats or "")
    ):
        return None

    # Include both participles in constructions such as "sono stata costretta".
    if (
        words[j].upos == "AUX"
        and j + 1 < len(words)
        and words[j + 1].upos == "VERB"
        and "VerbForm=Part" in (words[j + 1].feats or "")
    ):
        return j + 1

    return j


def is_simple_passive(word, words, j, end):
    return (
        end is not None
        and end == j
        and word.deprel == "aux:pass"
        and word.head == words[j].id
    )


def finite_aux_before_infinitive(words, i, j):
    """Recognize cases such as 'voleva fare'."""
    word = words[i]
    return (
        word.upos == "AUX"
        and "VerbForm=Fin" in (word.feats or "")
        and j < len(words)
        and "VerbForm=Inf" in (words[j].feats or "")
    )


def conta_tempi_verbi_per_riga(df):
    risultati = []

    for index, row in df.iterrows():
        titolo = row["Titolo"]
        testo = row["Testo"]
        testo_completo = f"{titolo} {testo}"

        doc = nlp(testo_completo)
        counts = {"present": 0, "past": 0, "future": 0}

        for sent in doc.sentences:
            words = sent.words
            skip_indices = set()

            for i, word in enumerate(words):
                if i in skip_indices:
                    continue

                # Look for the next word after any intervening adverbs.
                j = i + 1
                if word.upos == "AUX":
                    while j < len(words) and words[j].upos == "ADV":
                        j += 1

                end = compound_end(words, i, j)

                if end is not None:
                    aux_tense = ""
                    if isinstance(word.feats, str):
                        if "Tense=" in word.feats:
                            aux_tense = word.feats.split("Tense=")[1].split("|")[0]
                    else:
                        aux_tense = (word.feats or {}).get("Tense", "")

                    if aux_tense == "Pres":
                        if is_simple_passive(word, words, j, end):
                            counts["present"] += 1
                        else:
                            counts["past"] += 1
                    elif aux_tense in {"Past", "Imp"}:
                        counts["past"] += 1
                    elif aux_tense == "Fut":
                        counts["future"] += 1

                    # Do not count the participles again.
                    skip_indices.update(range(j, end + 1))

                elif word.upos == "VERB" or finite_aux_before_infinitive(words, i, j):
                    verb_tense = ""
                    if isinstance(word.feats, str):
                        if "Tense=" in word.feats:
                            verb_tense = word.feats.split("Tense=")[1].split("|")[0]
                    else:
                        verb_tense = (word.feats or {}).get("Tense", "")

                    if verb_tense == "Pres":
                        counts["present"] += 1
                    elif verb_tense in {"Past", "Imp"}:
                        counts["past"] += 1
                    elif verb_tense == "Fut":
                        counts["future"] += 1

        risultati.append({
            "Titolo": titolo,
            "present": counts["present"],
            "past": counts["past"],
            "future": counts["future"],
        })

    return pd.DataFrame(risultati)


# process the files and save the results
def processa_e_salva_file_tempi(file1, file2, file3, output1, output2, output3):
    # Leggi i file
    df1 = pd.read_excel(file1)
    df2 = pd.read_excel(file2)
    df3 = pd.read_excel(file3)

    # check required columns (Title and Text)
    for df in [df1, df2, df3]:
        if 'Titolo' not in df.columns or 'Testo' not in df.columns:
            raise ValueError("Ogni file deve contenere le colonne 'Titolo' e 'Testo'.")

    # count verb tenses
    risultati1 = conta_tempi_verbi_per_riga(df1)
    risultati2 = conta_tempi_verbi_per_riga(df2)
    risultati3 = conta_tempi_verbi_per_riga(df3)

    risultati1.to_excel(output1, index=False)
    risultati2.to_excel(output2, index=False)
    risultati3.to_excel(output3, index=False)

    print(f"File di output salvati in: {output1}, {output2}, {output3}")

#run function
processa_e_salva_file_tempi(
    "corpus_anoressia_ex.xlsx",
    "corpus_bulimia_ex.xlsx",
    "corpus_controllo_ex.xlsx",
    "output_anoressia_tempi.xlsx",
    "output_bulimia_tempi.xlsx",
    "output_controllo_tempi.xlsx"
)


#######################################################################
#Annotate verbal tenses on a subsample (10 texts per corpus) and 
# #then evaluate the rule-based pipeline against the manual annotation
######################################################################
# 1. Randomly sample 15 sentences from each corpus


corpora = ["AN", "BN", "Control"]
n_per_corpus = 30
seed = 42
sample_parts = []

for corpus, (input_file, _) in zip(corpora, file_pairs):
    df = pd.read_excel(input_file)

    missing = {"Titolo", "Testo"} - set(df.columns)
    if missing:
        raise ValueError(f"{input_file}: missing columns {sorted(missing)}")

    sentence_rows = []

    for row_index, row in df.iterrows():
        # Same input as conta_tempi_verbi_per_riga().
        post_text = f"{row['Titolo']} {row['Testo']}"
        source_row = row_index + 2

        for sentence_index, sent in enumerate(nlp(post_text).sentences):
            if not sent.tokens:
                continue

            start = sent.tokens[0].start_char
            end = sent.tokens[-1].end_char

            sentence_rows.append({
                "text_id": f"{corpus}-{source_row}-S{sentence_index + 1}",
                "corpus": corpus,
                "source_row": source_row,
                "sentence_index": sentence_index,
                "sentence_start": start,
                "full_text": post_text[start:end],  # Text to annotate
                "post_text": post_text,             # Context for Stanza
            })

    sentence_pool = pd.DataFrame(sentence_rows)
    if len(sentence_pool) < n_per_corpus:
        raise ValueError(f"{corpus}: fewer than {n_per_corpus} sentences.")

    sample_parts.append(
        sentence_pool.sample(n=n_per_corpus, random_state=seed)
    )

validation_sample = pd.concat(sample_parts, ignore_index=True)

assert len(validation_sample) == 90
assert validation_sample["text_id"].is_unique

display(validation_sample.groupby("corpus").size().rename("sampled_sentences"))
display(validation_sample[["text_id", "full_text"]])

###########################################################
annotation_path = Path("annotazioni_tempi.json")
gold_by_text = (
    json.loads(annotation_path.read_text(encoding="utf-8"))
    if annotation_path.exists()
    else {}
)

valid_labels = {"past", "present", "future"}

for row in validation_sample.itertuples(index=False):
    if row.text_id in gold_by_text:
        continue

    print(f"\n{row.text_id} ({len(gold_by_text) + 1}/{len(validation_sample)})")
    print(row.full_text)
    annotations = []

    while True:
        entry = input(
            "Enter phrase|tense|occurrence, Enter to save, or /quit: "
        ).strip()

        if entry == "/quit":
            print("Previous sentences saved. The current sentence was not saved.")
            raise SystemExit(0)

        if not entry:
            if not annotations:
                answer = input("No eligible constructions? [y/N] ").strip().lower()
                if answer != "y":
                    continue
            break

        parts = [part.strip() for part in entry.split("|")]
        if len(parts) != 3:
            print("Use the format: ho letto|past|1")
            continue

        phrase, tense, occurrence_text = parts
        if not phrase or tense not in valid_labels:
            print("Enter a phrase and one of: past, present, future.")
            continue

        try:
            occurrence = int(occurrence_text)
        except ValueError:
            print("Occurrence must be an integer.")
            continue

        pattern = rf"(?<!\w){re.escape(phrase)}(?!\w)"
        matches = list(re.finditer(pattern, row.full_text))
        if not 1 <= occurrence <= len(matches):
            print(f"Found {len(matches)} exact match(es) for {phrase!r}.")
            continue

        match = matches[occurrence - 1]
        if any((a["start"], a["end"]) == match.span() for a in annotations):
            print("That span is already annotated.")
            continue

        annotations.append({
            "text_id": row.text_id,
            "corpus": row.corpus,
            "start": match.start(),
            "end": match.end(),
            "form": match.group(),
            "tense": tense,
        })

    gold_by_text[row.text_id] = annotations
    temporary_path = annotation_path.with_suffix(".tmp")
    temporary_path.write_text(
        json.dumps(gold_by_text, ensure_ascii=False, indent=2),
        encoding="utf-8",
    )
    temporary_path.replace(annotation_path)

###################################################################################################
#Generate construction-level predictions 
sample_ids = set(validation_sample["text_id"])
annotated_ids = set(gold_by_text)

missing_ids = sample_ids - annotated_ids
if missing_ids:
    raise ValueError(
        f"{len(missing_ids)} sampled sentence(s) still need manual annotation. "
        f"First missing IDs: {', '.join(sorted(missing_ids)[:5])}"
    )

extra_ids = annotated_ids - sample_ids
if extra_ids:
    raise ValueError(
        f"gold_by_text contains {len(extra_ids)} ID(s) outside the current "
        "sentence sample. Check that you are using the correct annotation dictionary."
    )

simple_map = {"Pres": "present", "Past": "past", "Imp": "past", "Fut": "future"}
compound_map = {"Pres": "past", "Past": "past", "Imp": "past", "Fut": "future"}

columns = ["text_id", "corpus", "start", "end", "form", "tense"]

gold = pd.DataFrame(
    [
        annotation
        for text_id in validation_sample["text_id"]
        for annotation in gold_by_text[text_id]
    ],
    columns=columns,
)

prediction_rows = []
parsed_posts = {}

for row in validation_sample.itertuples(index=False):
    # Reuse the parse if more than one sampled sentence comes from the same post.
    post_key = (row.corpus, row.source_row)
    if post_key not in parsed_posts:
        parsed_posts[post_key] = nlp(row.post_text)

    doc = parsed_posts[post_key]

    if not 0 <= row.sentence_index < len(doc.sentences):
        raise ValueError(f"{row.text_id}: sampled sentence index not found.")

    sent = doc.sentences[row.sentence_index]
    sent_start = sent.tokens[0].start_char
    sent_end = sent.tokens[-1].end_char

    # Verify that the parse still identifies the sentence you annotated.
    if (
        sent_start != row.sentence_start
        or row.post_text[sent_start:sent_end] != row.full_text
    ):
        raise ValueError(f"{row.text_id}: parsed sentence differs from the sample.")

    words = sent.words
    skip_indices = set()

    # Surface-token offsets also work when Stanza expands a multiword token.
    token_for_word = {
        word.id: token
        for token in sent.tokens
        for word in token.words
    }

    for i, word in enumerate(words):
        if i in skip_indices:
            continue

        j = i + 1
        if word.upos == "AUX":
            while j < len(words) and words[j].upos == "ADV":
                j += 1

        if isinstance(word.feats, str):
            tense = (
                word.feats.split("Tense=")[1].split("|")[0]
                if "Tense=" in word.feats
                else ""
            )
        else:
            tense = (word.feats or {}).get("Tense", "")

        end = compound_end(words, i, j)

        if end is not None:
            mapping = (
                simple_map
                if is_simple_passive(word, words, j, end)
                else compound_map
            )
            category = mapping.get(tense)
            skip_indices.update(range(j, end + 1))
            last = end

        elif word.upos == "VERB" or finite_aux_before_infinitive(words, i, j):
            category = simple_map.get(tense)
            last = i

        else:
            continue

        if category is None:
            continue

        start_char = token_for_word[word.id].start_char
        end_char = token_for_word[words[last].id].end_char

        if (
            start_char is None
            or end_char is None
            or not sent_start <= start_char < end_char <= sent_end
        ):
            raise ValueError(f"{row.text_id}: invalid prediction offsets.")

        # Convert post-relative offsets to sentence-relative offsets.
        start = start_char - sent_start
        stop = end_char - sent_start

        prediction_rows.append({
            "text_id": row.text_id,
            "corpus": row.corpus,
            "start": start,
            "end": stop,
            "form": row.full_text[start:stop],
            "tense": category,
        })

predictions = pd.DataFrame(prediction_rows, columns=columns)

print(f"Sampled sentences checked: {len(validation_sample)}")
print(f"Manual constructions (support): {len(gold)}")
print(f"Automated predictions: {len(predictions)}")


#### EVALUATION
# Calculate precision, recall, F1, and accuracy on matched spans

def score_constructions(manual, automated):
    span_key = ["text_id", "start", "end"]
    labeled_key = span_key + ["tense"]

    manual_labeled = Counter(
        manual[labeled_key].itertuples(index=False, name=None)
    )
    automated_labeled = Counter(
        automated[labeled_key].itertuples(index=False, name=None)
    )
    correct = sum((manual_labeled & automated_labeled).values())

    manual_spans = Counter(
        manual[span_key].itertuples(index=False, name=None)
    )
    automated_spans = Counter(
        automated[span_key].itertuples(index=False, name=None)
    )
    matched_spans = sum((manual_spans & automated_spans).values())

    support = len(manual)
    predicted = len(automated)

    return {
        "support": support,
        "predicted": predicted,
        "matched_spans": matched_spans,
        "correct_span_and_tense": correct,
        "precision": correct / predicted if predicted else float("nan"),
        "recall": correct / support if support else float("nan"),
        "F1": 2 * correct / (support + predicted)
              if support + predicted else float("nan"),
        "accuracy_on_matched_spans": correct / matched_spans
                                     if matched_spans else float("nan"),
    }

overall = pd.DataFrame([score_constructions(gold, predictions)], index=["Overall"])

by_corpus = pd.DataFrame({
    corpus: score_constructions(
        gold[gold["corpus"] == corpus],
        predictions[predictions["corpus"] == corpus],
    )
    for corpus in corpora
}).T

by_tense = pd.DataFrame({
    tense: score_constructions(
        gold[gold["tense"] == tense],
        predictions[predictions["tense"] == tense],
    )
    for tense in ("past", "present", "future")
}).T[["support", "predicted", "correct_span_and_tense", "precision", "recall", "F1"]]

display(overall.round(3))
display(by_corpus.round(3))
display(by_tense.round(3))
