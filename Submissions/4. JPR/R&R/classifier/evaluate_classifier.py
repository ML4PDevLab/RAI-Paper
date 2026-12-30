"""Reproduce internal ModernBERT evaluation and language linkage tables.

Run with Python 3, pandas, openpyxl and scikit-learn. No network access is needed.
Use --recover-metadata with pymongo and RAI_READONLY_MONGO_URI to refresh the
exact identifier lookups. A refresh writes to the specified path so the archived
snapshot remains available. Use --metadata to analyze a different snapshot.
"""
import argparse
from collections import defaultdict
import hashlib
import json
import os
from pathlib import Path
import re
import unicodedata
from urllib.parse import urlsplit

import pandas as pd
from sklearn.metrics import f1_score
from sklearn.model_selection import train_test_split

HERE = Path(__file__).resolve().parent
TRAINING = HERE.parents[3] / "new_rai_training"
TEXT = "final_model_input_text"
LABEL = "Event_coding"
PRED = "prediction"


def clean(value):
    if not isinstance(value, str):
        return ""
    value = unicodedata.normalize("NFC", value)
    value = re.sub(r"[\x00-\x09\x0B\x0C\x0E-\x1F]+", " ", value)
    value = re.sub(r"[\n\r\t]+", " ", value)
    value = re.sub(r"""[^a-zA-Z\u00C0-\u024F0-9\s\.,;:\-'"?!()&%$@#=_/\\]+""", " ", value)
    return "".join(value.split())


def recover_evaluation():
    frame = pd.read_csv(TRAINING / "preprocessed_rai_event_data.csv")
    raw = pd.read_excel(TRAINING / "RAI_event_coding_05272025.xlsx")
    # The notebook drops blank/short rows before resetting the index. Check the
    # actual label and complete model-input prefix for every row before joining.
    raw_inputs = [clean(t) + "." + clean(b) for t, b in
                  zip(raw.title_translated, raw.maintext_translated)]
    raw_labels = raw[LABEL].astype(str).str.strip()
    raw_indices = []
    i = 0
    for label, model_text in zip(frame[LABEL], frame[TEXT]):
        prefix = "".join(model_text.split())
        while i < len(raw) and (raw_labels[i] != label or not raw_inputs[i].startswith(prefix)):
            i += 1
        if i == len(raw):
            raise ValueError("Processed and raw rows failed the content check.")
        raw_indices.append(i)
        i += 1
    assert len(frame) == 10329 and len(raw) - len(raw_indices) == 11
    frame["identifier"] = raw.url.iloc[raw_indices].to_numpy()
    frame["raw_index"] = raw_indices
    dev, test = train_test_split(frame, test_size=0.15, random_state=42, stratify=frame[LABEL])
    _, tune = train_test_split(frame, test_size=0.15, random_state=42, stratify=frame.labels)
    assert set(tune.index) == set(test.index) and len(test) == 1550
    assert len(dev) == 8779 and test[TEXT].is_unique and test.identifier.is_unique
    # The original workbook saves all wrong model inputs and predictions, but
    # its raw-file index assignment is shifted. Ignore its URL and truth fields.
    errors = pd.read_excel(TRAINING / "RAI_event_classifier_ModernBERT_Direct_Final_TEST_SET_disagreements.xlsx")
    errors = errors.set_index("MODEL_INPUT_TEXT_SEEN_BY_MODEL")["MODEL_PREDICTED_Event_Coding"]
    assert len(errors) == 119 and errors.index.is_unique and errors.index.isin(test[TEXT]).all()
    test = test.copy()
    test[PRED] = test[TEXT].map(errors).fillna(test[LABEL])
    assert (test[PRED] != test[LABEL]).sum() == 119
    assert round(f1_score(test[LABEL], test[PRED], average="macro"), 4) == 0.8834
    test["fit_identifier_overlap"] = test.identifier.isin(dev.identifier)
    test["fit_input_overlap"] = test[TEXT].isin(dev[TEXT])
    test["input_sha256"] = test[TEXT].map(lambda s: hashlib.sha256(s.encode()).hexdigest())
    return test, raw


def collect_hits(cursor, field, key_to_index, test, raw, hits):
    for doc in cursor:
        row = key_to_index[str(doc[field])]
        source = raw.loc[test.at[row, "raw_index"]]
        fields = [clean(source[k]).lower() for k in ("title_translated", "maintext_translated")]
        titles = [clean(doc.get(k)).lower() for k in ("title", "title_translated")]
        confirmed = any(len(t) >= 12 and any(v.startswith(t) for v in fields) for t in titles)
        hits[row].append((doc.get("language"), doc.get("language_translated"), confirmed))


def lookup_metadata(test, raw, output, source_registry):
    from bson import ObjectId
    from pymongo import MongoClient
    if output.exists():
        raise ValueError("Choose a new output file for the refreshed metadata.")
    key_to_index = dict(zip(test.identifier, test.index))
    urls = [k for k in key_to_index if k.startswith(("http://", "https://"))]
    ids = [ObjectId(k) for k in key_to_index if ObjectId.is_valid(k)]
    assert len(urls) + len(ids) == len(test)
    hits = defaultdict(list)
    missing_url_index = []
    projection = {"url": 1, "title": 1, "title_translated": 1,
                  "language": 1, "language_translated": 1}
    # Limit reads to exact training identifiers. Use a source index as the
    # candidate filter on months without a URL index, then require exact URL.
    with MongoClient(os.environ["RAI_READONLY_MONGO_URI"], maxPoolSize=1,
                     unicode_decode_error_handler="replace", serverSelectionTimeoutMS=10000,
                     socketTimeoutMS=40000, appname="rai-jpr-language-metadata-readonly") as client:
        db = client.ml4p
        for year in range(2012, 2026):
            for month in range(1, 6 if year == 2025 else 13):
                col = db[f"articles-{year}-{month}"]
                indices = {i["name"] for i in col.list_indexes()}
                for field, keys, index in [("_id", ids, "_id_"), ("url", urls, "url_1")]:
                    if index not in indices:
                        if field == "url":
                            missing_url_index.append(col)
                            continue
                        raise ValueError(f"Missing identifier index in {col.name}")
                    cursor = col.find({field: {"$in": keys}}, projection).hint(index).max_time_ms(22000)
                    collect_hits(cursor, field, key_to_index, test, raw, hits)

        domains = defaultdict(list)
        for url in urls:
            if key_to_index[url] not in hits:
                host = urlsplit(url).hostname
                if host:
                    domains[host.lower().removeprefix("www.")].append(url)
        for col in missing_url_index:
            for start in range(0, len(domains), 6):
                hosts = sorted(domains)[start:start + 6]
                names = sorted({v for h in hosts for v in (h, "www." + h)})
                keys = [u for h in hosts for u in domains[h]]
                query = {"url": {"$in": keys}, "source_domain": {"$in": names}}
                cursor = col.find(query, projection).hint("source_domain_1").max_time_ms(13000)
                collect_hits(cursor, "url", key_to_index, test, raw, hits)
        # These two alternate source_domain values are documented by exact-URL
        # records in the local news archive. Still require an exact article URL.
        aliases = {"nashaniva.com": "nashaniva.by", "n1info.rs": "rs.n1info.com"}
        alias_urls = [url for host in aliases for url in domains.get(host, [])
                      if key_to_index[url] not in hits]
        if alias_urls:
            query = {"url": {"$in": alias_urls}, "source_domain": {"$in": list(aliases.values())}}
            for col in missing_url_index:
                cursor = col.find(query, projection).hint("source_domain_1").max_time_ms(13000)
                collect_hits(cursor, "url", key_to_index, test, raw, hits)
    metadata = snapshot(test, hits)
    metadata["outlet_country"] = country_from_registry(test, source_registry)
    metadata.to_csv(output, index=False)


def country_from_registry(test, path):
    registry = json.loads(path.read_text())
    countries = defaultdict(set)
    for source in registry:
        if (source.get("include") and re.fullmatch(r"[A-Z]{3}", source["primary_location"])
                and not (source.get("major_international") or source.get("major_regional"))):
            host = str(source["source_domain"]).lower().removeprefix("www.")
            countries[host].add(source["primary_location"])
    result = []
    for url in test.sort_index().identifier:
        host = urlsplit(url).hostname
        matches = countries.get(host.lower().removeprefix("www."), set()) if host else set()
        result.append(next(iter(matches)) if len(matches) == 1 else "")
    return result


def snapshot(test, hits):
    out = []
    for row in test.sort_index().itertuples():
        records = hits.get(row.Index, [])
        observed = {(lang, dest) for lang, dest, _ in records}
        lang, dest = next(iter(observed)) if len(observed) == 1 else ("", "")
        status = "matched" if len(observed) == 1 else "conflicting_metadata" if records else "unmatched"
        out.append({"processed_row": row.Index, "input_sha256": row.input_sha256,
                    "exact_key_hits": len(records), "status": status,
                    "language": lang, "language_translated": dest,
                    "title_corroborated": any(t for _, _, t in records)})
    return pd.DataFrame(out)


# Language families used only to describe the matched source-language rows.
FAMILIES = {
    "Indo-European": "af be bg bn de en es fa fr hi hr hy lt mk mr ne pl pt ro ru si sk sq sr sv uk ur".split(),
    "Afro-Asiatic": ["am", "ar", "ha", "he"],
    "Austroasiatic": ["km", "vi"], "Austronesian": ["id", "ms", "tl"],
    "Kartvelian": ["ka"], "Niger-Congo": ["sw", "rw"], "Sino-Tibetan": ["zh"],
    "Turkic": ["az", "kk", "ky", "tr", "uz"], "Uralic": ["hu"],
    "Unresolved language family (ambiguous source code)": ["kg"],
}
FAMILY = {lang: fam for fam, langs in FAMILIES.items() for lang in langs}


def measure(part):
    n = len(part)
    correct = int((part[LABEL] == part[PRED]).sum())
    truth = part[LABEL] != "-999"
    predicted = part[PRED] != "-999"
    return {"n": n, "correct_22_class": correct, "accuracy": round(correct / n, 6),
            "reference_labels_observed": part[LABEL].nunique(),
            "macro_f1_all_22": round(f1_score(part[LABEL], part[PRED], average="macro"), 6) if part[LABEL].nunique() == 22 else None,
            "truth_substantive": int(truth.sum()), "correct_substantive_label": int(((part[LABEL] == part[PRED]) & truth).sum()),
            "truth_residual": int((~truth).sum()), "correct_residual": int((~truth & ~predicted).sum()),
            "missed_substantive": int((truth & ~predicted).sum()), "false_substantive": int((~truth & predicted).sum())}


def summarize(test, meta):
    data = test.merge(meta.set_index("processed_row"), left_index=True,
                      right_index=True, how="left", validate="one_to_one", suffixes=("", "_snapshot"))
    assert len(meta) == len(test) and (data.input_sha256 == data.input_sha256_snapshot).all()
    data["group"] = "unresolved"
    matched = data.status.eq("matched") & data.language_translated.eq("en") & data.language.notna()
    data.loc[matched & data.language.eq("en"), "group"] = "original English"
    data.loc[matched & data.language.ne("en"), "group"] = "translated to English"
    data["family"] = data.language.map(FAMILY)
    if data.loc[matched, "family"].isna().any():
        raise ValueError(f"Unmapped languages: {data.loc[matched & data.family.isna(), 'language'].unique()}")
    rows = []
    def add(scope, key, sub):
        if len(sub):
            rows.append({"scope": scope, "group": key, **measure(sub)})
    add("all", "all", data)
    for key, sub in data.groupby("group"):
        add("language status", key, sub)
        if key != "unresolved":
            add("title-corroborated", key, sub[sub.title_corroborated])
            add("distinct from weight-fitting identifiers and inputs", key,
                sub[~(sub.fit_identifier_overlap | sub.fit_input_overlap)])
    for key, sub in data[matched].groupby("language"):
        add("original language", key, sub)
    for key, sub in data[data.group.eq("translated to English")].groupby("family"):
        add("original language family among translations", key, sub)
    for key, sub in data.groupby("outlet_country", dropna=False):
        add("local outlet country from registered host", "unresolved" if pd.isna(key) or key == "" else key, sub)
    return pd.DataFrame(rows)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--metadata", type=Path, default=HERE / "evaluation_language_metadata.csv")
    parser.add_argument("--recover-metadata", type=Path, metavar="NEW_CSV")
    parser.add_argument("--source-registry", type=Path, help="November audit sources_snapshot.json for outlet-country recovery")
    parser.add_argument("--output", type=Path, default=HERE / "language_performance.csv")
    args = parser.parse_args()
    test, raw = recover_evaluation()
    if args.recover_metadata:
        if args.source_registry is None:
            parser.error("--recover-metadata requires --source-registry")
        lookup_metadata(test, raw, args.recover_metadata, args.source_registry)
        args.metadata = args.recover_metadata
    summarize(test, pd.read_csv(args.metadata)).to_csv(args.output, index=False)


if __name__ == "__main__":
    main()
