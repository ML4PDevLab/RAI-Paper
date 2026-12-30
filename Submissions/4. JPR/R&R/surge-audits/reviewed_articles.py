"""Tabulate the March coauthor review from the exported review workbook.

Usage: python reviewed_articles.py path/to/reviewed-surges.xlsx > march_review.csv
Install openpyxl to read the workbook. No article text is written.
"""
import argparse
import csv
import re
import sys
from collections import defaultdict
from openpyxl import load_workbook


def score(value):
    if value not in (0, 1, "0", "1"):
        raise ValueError(f"Expected a binary score, got {value!r}")
    return int(value)


def tabulate(path):
    groups = defaultdict(list)
    ids = set()
    book = load_workbook(path, read_only=True, data_only=True)
    for sheet in book:
        rows = iter(sheet.values)
        header = [str(cell).strip().lower() for cell in next(rows)]
        class_fields = set(header) & {"classify", "classified", "classification"}
        if len(class_fields) > 1:
            raise ValueError(f"Ambiguous coding fields in {sheet.title}")
        for cells in rows:
            row = dict(zip(header, cells))
            article_id = row["_id"]
            if article_id is None:
                continue
            if not re.fullmatch(r"[0-9a-f]{24}", str(article_id)) or article_id in ids:
                raise ValueError(f"Invalid or duplicate article ID in {sheet.title}")
            ids.add(article_id)
            labels = None
            if row.get("confirm") is not None:
                labels = (
                    score(row["location"]),
                    score(row[next(iter(class_fields))]),
                    score(row["confirm"]),
                )
            groups["tab", sheet.title].append(labels)
            groups["workbook", "all unique article IDs"].append(labels)
            if labels is None:
                continue
            language = row["language"]
            if not isinstance(language, str) or row["language_translated"] != "en":
                raise ValueError("Unexpected or missing language metadata")
            language_group = "English" if language == "en" else "translated"
            groups["language", language_group].append(labels)
            # The extract has cliff_locations, but omits en_cliff_locations.
            # Only non-English records carry the location field used by this rule.
            if language != "en" and row["source_scope"] == "domestic":
                locations = row["cliff_locations"]
                if not isinstance(locations, str) or not locations.strip().startswith("{"):
                    raise ValueError("Missing or unexpected translated-article location field")
                rule = "empty CLIFF map" if locations.strip() == "{}" else "populated CLIFF map"
                groups["translated domestic", rule].append(labels)
    book.close()
    return groups


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("workbook")
    args = parser.parse_args()
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow(["grouping", "group", "records", "coded", "location_accepted",
                     "category_accepted", "combined_judgment_accepted"])
    for (grouping, group), rows in sorted(tabulate(args.workbook).items()):
        valid = [row for row in rows if row is not None]
        totals = [sum(col) for col in zip(*valid)] if valid else ["", "", ""]
        writer.writerow([grouping, group, len(rows), len(valid), *totals])
