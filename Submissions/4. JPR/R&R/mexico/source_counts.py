"""Compare dated national RAI exports and unweighted outlet counts with a paper country series."""

import argparse
import csv
import hashlib
import json
from collections import Counter
from pathlib import Path


HERE = Path(__file__).resolve().parent


def records(path):
    with path.open(encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f))


def write(path, rows):
    with path.open("w", encoding="utf-8", newline="") as f:
        out = csv.DictWriter(f, fieldnames=list(rows[0]), lineterminator="\n")
        out.writeheader()
        out.writerows(rows)


def dated(rows):
    by_month = {r["date"][:7]: r for r in rows}
    if len(by_month) != len(rows):
        raise ValueError("Duplicate month in source")
    return by_month


def main(args):
    cut = "2025-08"
    paper = [r for r in records(args.panel) if r["country"] == args.country and r["date"][:7] <= cut]
    excluded = {"country", "influencer", "date", "article_total"}
    events = [k for k in paper[0] if k not in excluded and not k.startswith("rai_idx")]
    files = sorted(args.raw.glob("*.csv"))
    registry = json.loads(args.registry.read_text())
    local = {k for k, v in registry.items() if v["target_country"] == args.iso3}
    domains = {f.stem: dated(records(f)) for f in files}
    if len(events) != 21 or not local.intersection(domains):
        raise ValueError("Check the event schema, registry and raw outlet path")
    summaries = []
    for actor in ("China", "Russia", "Combined"):
        p = dated([r for r in paper if r["influencer"] == actor])
        n = dated(records(args.national / f"{args.country}_{actor}.csv"))
        count_ok = rate_ok = denom_ok = denom_available = 0
        for month, row in p.items():
            archive = n[month]
            denom = float(row["article_total"])
            if float(archive["-999_norm"]) > 0:
                denom_available += 1
                denom_ok += round(float(archive["-999"]) / float(archive["-999_norm"])) == denom
            for e in events:
                count_ok += round(float(row[e]) * denom / 10000) == float(archive[e])
                rate_ok += abs(float(row[e]) - 10000 * float(archive[e + "_norm"])) < 1e-8
        summaries.append(dict(actor=actor, months=len(p), cells=len(events)*len(p),
                              matching_counts=count_ok, matching_rates=rate_ok,
                              testable_denominators=denom_available, matching_denominators=denom_ok))
    # The loop ends on the combined series. Match each outlet independently to that release.
    outlet = {d: Counter() for d in local.intersection(domains)}
    first = {}
    positive_months = {d: [] for d in outlet}
    monthly = []
    for m in sorted(p):
        cell = Counter(months=1)
        for d in outlet:
            if any(float(domains[d][m][e]) for e in events):
                positive_months[d].append(m)
        for event in events:
            values = {d: int(float(r[m][event])) for d, r in domains.items() if float(r[m][event]) > 0}
            released = round(float(p[m][event]) * float(p[m]["article_total"]) / 10000)
            cell["released"] += released
            cell["all_raw"] += sum(values.values())
            exact = released == sum(values.values())
            cell["exact_cells"] += exact
            for d, value in values.items():
                if d in outlet:
                    outlet[d]["raw_events"] += value
                    cell["local_raw"] += value
                    if len(values) == 1 and exact:
                        outlet[d]["sole_source_cells"] += 1
                        first.setdefault(d, (m, event, value))
            if values and values.keys() <= outlet.keys() and exact:
                cell["local_only_exact_cells"] += 1
                cell["local_only_exact_counts"] += released
        monthly.append(dict(month=m, released=cell["released"], all_outlets_raw=cell["all_raw"],
                            local_outlets_raw=cell["local_raw"], exact_cells=cell["exact_cells"],
                            local_only_exact_cells=cell["local_only_exact_cells"],
                            local_only_exact_counts=cell["local_only_exact_counts"]))
    by_outlet = []
    for d in sorted(outlet):
        dates = positive_months[d]
        m, e, v = first.get(d, ("", "", ""))
        by_outlet.append(dict(domain=d, raw_positive_count=outlet[d]["raw_events"],
                              months_with_positive_count=len(dates), first_positive_month=min(dates, default=""),
                              last_positive_month=max(dates, default=""), sole_source_exact_cells=outlet[d]["sole_source_cells"],
                              example_month=m, example_category=e, example_count=v))
    args.out.mkdir(parents=True, exist_ok=True)
    write(args.out / "national_release_checks.csv", summaries)
    write(args.out / "domestic_outlets.csv", by_outlet)
    write(args.out / "monthly_source_checks.csv", monthly)
    inputs = files + [args.national / f"{args.country}_{a}.csv" for a in ("China", "Russia", "Combined")]
    write(args.out / "source_file_hashes.csv", [
        dict(group="raw_combined" if f in files else "national", file=f.name,
             sha256=hashlib.sha256(f.read_bytes()).hexdigest()) for f in inputs])


if __name__ == "__main__":
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--panel", type=Path, default=HERE.parents[3] / "data/rai_latest.csv")
    ap.add_argument("--national", type=Path, required=True, help="Directory containing Country_Actor.csv")
    ap.add_argument("--raw", type=Path, required=True, help="Dated Raw_By_Source/Country/run/Combined folder")
    ap.add_argument("--registry", type=Path, required=True, help="Investigator local_source_frame.json")
    ap.add_argument("--country", default="Mexico")
    ap.add_argument("--iso3", default="MEX")
    ap.add_argument("--out", type=Path, required=True)
    main(ap.parse_args())
