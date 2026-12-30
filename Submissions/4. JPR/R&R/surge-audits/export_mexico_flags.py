"""Export Mexico's pre-merge positive event flags from two frozen local CSVs."""
import argparse
import csv
import hashlib
from collections import Counter
from pathlib import Path


FINGERPRINTS = {
    "full-rai-data.csv": "db65a9e6ef52664794ebfbd0ac10d08745a36cf8e365e543791335ce350994ed",
    "shock-rai-data.csv": "11aa28aacc84ee8e21605d4ec145f40bbd1150f81b5e5d1d2077deb075aeb808",
}
FIELDS = ["actor", "date", "event_category", "positive_articles", "meets_three_article_minimum"]
EXPECTED = {"China": (355, 118), "Russia": (355, 110), "Combined": (403, 193)}


def mexico_rows(source, filename):
    path = source / filename
    if hashlib.sha256(path.read_bytes()).hexdigest() != FINGERPRINTS[filename]:
        raise ValueError(f"Unexpected input file: {path}")
    with path.open(newline="") as stream:
        for row in csv.DictReader(stream):
            if row["country"] == "Mexico" and "2012-01-01" <= row["date"] <= "2025-08-01":
                yield (row["influencer"].capitalize(), row["date"]), row


def export(source, event_list, output):
    with event_list.open(newline="") as stream:
        events = [row["id"] for row in csv.DictReader(stream)]
    if len(set(events)) != 21 or len(events) != 21:
        raise ValueError("Expected the release's 21 distinct event categories")
    counts = dict(mexico_rows(source, "full-rai-data.csv"))
    seen = set()
    rows = []
    for key, flags in mexico_rows(source, "shock-rai-data.csv"):
        actor, date = key
        if key in seen:
            raise ValueError(f"Duplicate intermediate row: {key}")
        seen.add(key)
        for event in events:
            flag = float(flags[event + "Norm"])
            if flag not in (0, 1) or float(counts[key][event + "NormShock"]) != 0:
                raise ValueError(f"Unexpected archived flag for {key} {event}")
            if flag:
                raw = float(counts[key][event])
                if not raw.is_integer() or raw < 0:
                    raise ValueError(f"Invalid article count for {key} {event}")
                rows.append((actor, date, event, int(raw), int(raw >= 3)))
    if seen != set(counts) or len(counts) != 164 * 3:
        raise ValueError("Expected identical monthly keys at both archive stages.")
    totals = Counter(row[0] for row in rows)
    screened = Counter(row[0] for row in rows if row[4])
    if {actor: (totals[actor], screened[actor]) for actor in totals} != EXPECTED:
        raise ValueError("Output disagrees with independently replayed totals.")
    with output.open("w", newline="") as stream:
        writer = csv.writer(stream, lineterminator="\n")
        writer.writerow(FIELDS)
        writer.writerows(sorted(rows))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--source", required=True, type=Path)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--event-list", type=Path, default=Path(__file__).resolve().parents[4] / "data/rai_vars.csv")
    args = parser.parse_args()
    export(args.source, args.event_list, args.output)
