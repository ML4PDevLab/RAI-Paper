"""Reproduce the article-level keyword checks from the source files named in README.md."""

import argparse
import ast
import csv
import re
from collections import defaultdict
from pathlib import Path


HERE = Path(__file__).resolve().parent
CHINA_FILE = HERE.parents[3] / "code/validation/keywords/sierra_articles_coded.csv"
VARIANTS = {
    "Original list": "RAI_keywords",
    "Expanded entity list": "Test_RAI_keywords_China_all_kw",
    "Province-name variant": "Test_RAI_keywords_China_province_only",
    "Early-body variant": "Test_RAI_keywords_China_china_chinese_first_two",
}


def write_rows(path, rows):
    with path.open("w", encoding="utf-8", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


def summarize_china(path):
    with path.open(encoding="utf-8-sig", newline="") as f:
        records = list(csv.DictReader(f))
    keys = {(r["sheet_name"], r["X"]) for r in records}
    if len(keys) != len(records) or any(r["kw_true_positive"] not in {"0", "1"} for r in records):
        raise ValueError("Duplicate China audit record or invalid human label")
    for r in records:
        matches = [name for name, field in VARIANTS.items() if ast.literal_eval(r[field])]
        if not matches:
            raise ValueError("China source contains a record outside the union of the four lists")
        r["screens"] = ["Any tested list", *matches]
    groups = sorted({r["sheet_name"] for r in records})
    rows = []
    for group in [*groups, "All three countries"]:
        for variant in ["Any tested list", *VARIANTS]:
            selected = [r for r in records if variant in r["screens"]
                        and (group == "All three countries" or r["sheet_name"] == group)]
            n = len(selected)
            yes = sum(int(r["kw_true_positive"]) for r in selected)
            rows.append(dict(country=group, screen=variant, reviewed=n,
                             positive=yes, negative=n-yes, positive_pct=f"{100 * yes / n:.1f}"))
    return rows


def summarize_earlier_workbook(path):
    from openpyxl import load_workbook

    book = load_workbook(path, read_only=True, data_only=True)
    try:
        records = iter(book["Sheet1"].values)
        fields = next(records)
        by_title = defaultdict(set)
        for values in records:
            row = dict(zip(fields, values))
            code = row["China_Russia_Event"]
            if code not in (None, 0, 1) or not row["title_translated"]:
                raise ValueError("Unexpected earlier audit title or joint event code")
            by_title[row["title_translated"]].add(code)
    finally:
        book.close()
    rows = []
    for actor, terms in [("China", ("china", "chinese")), ("Russia", ("russia", "russian"))]:
        # Substrings intentionally match the generic title branch of the Nov 2026 code.
        groups = [codes for title, codes in by_title.items() if any(t in title.lower() for t in terms)]
        yes = sum(codes == {1} for codes in groups)
        no = sum(codes == {0} for codes in groups)
        missing = sum(codes == {None} for codes in groups)
        rows.append(dict(title_screen=actor, distinct_titles=len(groups),
                         joint_yes_only=yes, joint_no_only=no, no_label=missing,
                         mixed_or_incomplete=len(groups)-yes-no-missing))
    return rows


def entity_matchers(actor):
    from openpyxl import load_workbook

    dictionary_path = HERE.parents[3] / "writing/keywords" / f"{actor}_RAI_keywords_0730.xlsx"
    dictionary = load_workbook(dictionary_path, read_only=True, data_only=True)
    try:
        records = iter(dictionary.active.values)
        idx = next(records).index("CompanyName")
        entries = [r[idx].strip() for r in records if r[idx]]
    finally:
        dictionary.close()
    # In the counterfactual keep names literal and apply only well-formed outer boundaries.
    names = [s[2:-2] for s in entries if s.startswith(r"\b") and s.endswith(r"\b")]
    escaped = re.compile("|".join(map(re.escape, entries)), re.IGNORECASE)
    boundaries = re.compile(r"\b(?:" + "|".join(map(re.escape, names)) + r")\b", re.IGNORECASE)
    return escaped, boundaries, len(names), len(entries) - len(names)


def check_china_implementation(path):
    escaped, boundaries, _, _ = entity_matchers("China")
    counts = defaultdict(lambda: [0, 0])
    with path.open(encoding="utf-8-sig", newline="") as f:
        for r in csv.DictReader(f):
            title, body = r["title_translated"], r["maintext_translated"][:2000]
            title_match = bool(re.search("china|chinese", title, re.IGNORECASE))
            as_written = bool(title_match or escaped.search(title) or escaped.search(body))
            alternative = bool(title_match or boundaries.search(title) or boundaries.search(body))
            counts[(as_written, alternative)][int(r["kw_true_positive"])] += 1
    return [dict(
        matched_as_written=a, matched_with_boundary_entities=b, human_negative=counts[a, b][0],
        human_positive=counts[a, b][1], total=sum(counts[a, b])
    ) for a, b in [(True, True), (False, True), (True, False), (False, False)]]


def check_surge_flags(path):
    from openpyxl import load_workbook

    book = load_workbook(path, read_only=True, data_only=True)
    items = {}
    try:
        for sheet in book:
            records = iter(sheet.values)
            fields = next(records)
            for values in records:
                r = dict(zip(fields, values))
                key = str(r.get("_id"))
                if not re.fullmatch(r"[0-9a-f]{24}", key) or not r.get("title_translated"):
                    continue
                flags = tuple(r.get(f"RAI_is_{actor}_related") for actor in ("china", "russia"))
                if any(type(flag) is not bool for flag in flags):
                    raise ValueError(f"Missing or non-Boolean cached flag for {key}")
                text = (r["title_translated"], str(r.get("maintext_translated") or "")[:2000])
                value = (text, flags)
                if key in items and items[key] != value:
                    raise ValueError(f"Inconsistent March text or flags across rows for {key}")
                items[key] = value
    finally:
        book.close()
    rows = []
    for i, (actor, terms) in enumerate([("China", ("china", "chinese")), ("Russia", ("russia", "russian"))]):
        _, entity, valid, malformed = entity_matchers(actor)
        title_check = []
        for (title, body), flags in items.values():
            title_hit = any(term in title.lower() for term in terms)
            dictionary_hit = bool(entity.search(title) or entity.search(body))
            title_check.append((flags[i], title_hit, dictionary_hit))
        rows.append(dict(actor=actor, articles=len(items),
                         flag_and_title=sum(f and t for f, t, _ in title_check),
                         flag_only=sum(f and not t for f, t, _ in title_check),
                         title_only=sum(t and not f for f, t, _ in title_check),
                         neither=sum(not f and not t for f, t, _ in title_check),
                         unflagged_with_boundary_entity=sum(not f and e for f, _, e in title_check),
                         valid_dictionary_entries=valid, excluded_malformed_wrappers=malformed))
    return rows


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--china-csv", type=Path, default=CHINA_FILE)
    parser.add_argument("--earlier-workbook", type=Path,
                        help="2021 RAI_events_check_processed.xlsx, to reproduce the second table")
    parser.add_argument("--surge-workbook", type=Path,
                        help="Export of the March 2026 coauthor surge-audit workbook")
    parser.add_argument("--out", type=Path, default=HERE)
    args = parser.parse_args()
    args.out.mkdir(parents=True, exist_ok=True)
    write_rows(args.out / "china_keyword_checks.csv", summarize_china(args.china_csv))
    write_rows(args.out / "china_implementation_check.csv", check_china_implementation(args.china_csv))
    if args.earlier_workbook:
        write_rows(args.out / "earlier_title_checks.csv", summarize_earlier_workbook(args.earlier_workbook))
    if args.surge_workbook:
        write_rows(args.out / "surge_flag_checks.csv", check_surge_flags(args.surge_workbook))
