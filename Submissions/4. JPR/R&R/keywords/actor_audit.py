"""Summarize adjudicated actor judgments in the existing local-outlet audit."""

import argparse
import csv
import math
from collections import Counter, defaultdict
from pathlib import Path
from statistics import variance

from openpyxl import load_workbook

from historical_keyword_checks import write_rows


ACTIVITY = {"Reported activity", "Incidental mention", "No mention", "Uncertain"}
ROLE = {"Initiator or acting party", "Recipient or target only", "Both",
        "Incidental mention", "No mention", "Uncertain"}
LINK = {"Yes", "No", "Not applicable", "Uncertain"}
READABLE = {"Yes", "No", "Uncertain"}
OUTCOMES = ("reported_activity", "acting_party", "acting_party_with_outlet_counterpart")


def load_data(coding, metadata):
    wb = load_workbook(coding, read_only=True, data_only=True)
    try:
        it = iter(wb["Coding"].values)
        fields = next(it)
        judgments = {}
        for row in it:
            code = dict(zip(fields, row))
            key = code["audit_id"]
            if not key or key in judgments:
                raise ValueError(f"Missing or duplicate audit ID in Coding: {key}")
            judgments[key] = code
    finally:
        wb.close()
    with metadata.open(encoding="utf-8-sig", newline="") as f:
        sample = list(csv.DictReader(f))
    if len(sample) != len(judgments) or {r["audit_id"] for r in sample} != set(judgments):
        raise ValueError("Metadata must cover the same unique audit IDs as Coding")
    design = Counter(r["sampling_stratum"] for r in sample)
    if len(design) != 4 or set(design.values()) != {400}:
        raise ValueError("Expected the November design with four complete strata of 400")
    for r in sample:
        r["coding"] = judgments[r["audit_id"]]
        if abs(float(r["sampling_weight"]) - int(r["sampling_population_n"]) / 400) > 1e-6:
            raise ValueError("Expansion weight does not match November sample design")
    return sample


def choice(code, field, valid):
    value = str(code.get(field) or "").strip()
    if value and value not in valid:
        raise ValueError(f"{code['audit_id']}: unrecognized {field} {value!r}")
    return value


def classify(code, actor):
    readable = choice(code, "text_readable", READABLE)
    activity = choice(code, actor + "_activity", ACTIVITY)
    role = choice(code, actor + "_role", ROLE)
    link = choice(code, actor + "_outlet_country_link", LINK)
    # One unresolved ultimate outcome can coexist with an assessable earlier one.
    if not readable:
        return ["unreviewed"] * 3
    if readable != "Yes" or activity == "Uncertain":
        return ["uncertain"] * 3
    if not activity:
        return ["unreviewed"] * 3
    if activity != "Reported activity":
        if role in {"Initiator or acting party", "Both", "Recipient or target only"} or link == "Yes":
            raise ValueError(f"{code['audit_id']}: {actor} activity contradicts role or link")
        return ["no"] * 3
    if role in {"No mention", "Incidental mention"}:
        raise ValueError(f"{code['audit_id']}: {actor} reported activity contradicts role")
    if not role:
        return ["yes", "unreviewed", "unreviewed"]
    if role == "Uncertain":
        return ["yes", "uncertain", "uncertain"]
    if role == "Recipient or target only":
        return ["yes", "no", "no"]
    if link == "Not applicable":
        raise ValueError(f"{code['audit_id']}: {actor} acting-party record needs an outlet link judgment")
    link_result = {"Yes": "yes", "No": "no", "Uncertain": "uncertain", "": "unreviewed"}
    return ["yes", "yes", link_result[link]]


def complete_case_interval(sample, statuses, proportion, denominator_weight):
    # Taylor linearization for a ratio in a domain of a stratified SRS without replacement.
    # Out-of-domain observations remain in their sampling stratum with a zero residual.
    residuals = defaultdict(list)
    populations = {}
    for r in sample:
        h = r["sampling_stratum"]
        populations[h] = int(r["sampling_population_n"])
        status = statuses.get(r["audit_id"])
        residuals[h].append(float(status == "yes") - proportion * (status in {"yes", "no"}))
    var_total = sum(populations[h] ** 2 * (1 - len(values) / populations[h])
                    * variance(values) / len(values) for h, values in residuals.items())
    se = math.sqrt(var_total) / denominator_weight
    return max(0, proportion - 1.96 * se), min(1, proportion + 1.96 * se)


def summarize(sample):
    results = []
    for actor in ("china", "russia"):
        flagged = [r for r in sample if r[f"recomputed_{actor}_keyword_match"] == "True"]
        positive = [r for r in flagged if r["rai_classifier_label"] != "-999"]
        domestic = [r for r in positive if r["algorithm_domestic"] == "True"]
        for domain, rows in [("all actor hits", flagged), ("event-positive actor hits", positive),
                             ("event-positive base-domestic actor hits", domestic)]:
            labels = {r["audit_id"]: classify(r["coding"], actor) for r in rows}
            for i, outcome in enumerate(OUTCOMES):
                statuses = {key: values[i] for key, values in labels.items()}
                counts = Counter(statuses.values())
                weighted = Counter()
                for r in rows:
                    weighted[statuses[r["audit_id"]]] += float(r["sampling_weight"])
                result = dict(actor=actor, domain=domain, judgment=outcome, eligible=len(rows),
                              yes=counts["yes"], no=counts["no"], uncertain=counts["uncertain"],
                              unreviewed=counts["unreviewed"], weighted_assessable_pct="",
                              approx_95_low_pct="", approx_95_high_pct="",
                              unknown_all_no_pct="", unknown_all_yes_pct="")
                classified_weight = weighted["yes"] + weighted["no"]
                if rows and not counts["unreviewed"]:
                    total = sum(weighted.values())
                    result["unknown_all_no_pct"] = f"{100 * weighted['yes'] / total:.2f}"
                    result["unknown_all_yes_pct"] = f"{100 * (weighted['yes']+weighted['uncertain']) / total:.2f}"
                    if classified_weight:
                        p = weighted["yes"] / classified_weight
                        result["weighted_assessable_pct"] = f"{100 * p:.2f}"
                        # Boundary cases need a different interval and sparse domains warrant care.
                        if counts["yes"] >= 5 and counts["no"] >= 5:
                            lo, hi = complete_case_interval(sample, statuses, p, classified_weight)
                            result["approx_95_low_pct"] = f"{100 * lo:.2f}"
                            result["approx_95_high_pct"] = f"{100 * hi:.2f}"
                results.append(result)
    return results


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--coding", required=True, type=Path, help="Adjudicated full Coding workbook")
    parser.add_argument("--metadata", required=True, type=Path, help="Analyst sample_metadata.csv")
    parser.add_argument("--out", required=True, type=Path, help="Aggregate output CSV")
    args = parser.parse_args()
    write_rows(args.out, summarize(load_data(args.coding, args.metadata)))
