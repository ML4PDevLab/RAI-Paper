"""Score an adjudicated November RA workbook against the frozen sampling design."""
import argparse
from collections import Counter
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent.parent / "keywords"))
from actor_audit import READABLE, choice, complete_case_interval, load_data
from historical_keyword_checks import write_rows


STRATA = {"no_mention": True, "local_only": True, "foreign_and_local": True, "foreign_only": False}
LANGUAGES = {"original_english", "translated_non_english", "all"}
PROBLEM = {"Yes", "No", "Not assessable", "Not applicable"}


def judgments(r):
    c = r["coding"]
    readable = choice(c, "text_readable", READABLE)
    home = choice(c, "domestic_relevance", READABLE)
    ambiguity = choice(c, "location_ambiguity", READABLE)
    translation = choice(c, "translation_problem", PROBLEM)
    if not readable:
        home_status = "unreviewed"
    elif readable != "Yes":
        home_status = "uncertain"
    else:
        home_status = {"Yes": "yes", "No": "no", "Uncertain": "uncertain", "": "unreviewed"}[home]
    assigned = STRATA[r["sampling_stratum"]]
    error = home_status
    if home_status in {"yes", "no"}:
        error = "yes" if assigned != (home_status == "yes") else "no"
    def diagnostic(answer):
        if not readable or not answer:
            return "unreviewed"
        return {"Yes": "yes", "No": "no"}.get(answer, "uncertain")
    return {"human_home_relevance": home_status, "home_allocation_error": error,
            "reported_location_ambiguity": diagnostic(ambiguity),
            "reported_translation_problem": diagnostic(translation)}


def summarize(sample):
    for r in sample:
        h = r["sampling_stratum"]
        if h not in STRATA or str(STRATA[h]) != r["algorithm_domestic"]:
            raise ValueError(f"Unexpected November assignment in {r['audit_id']}")
        if r["language_group"] not in LANGUAGES - {"all"} or r["language_group"] != r["coding"]["language_group"]:
            raise ValueError(f"Language metadata mismatch in {r['audit_id']}")
        r["judgments"] = judgments(r)
    results = []
    for scope in ["all", "assigned_home", *STRATA]:
        for lang in ["all", "original_english", "translated_non_english"]:
            domain = [r for r in sample if (lang == "all" or r["language_group"] == lang)
                      and (scope == "all" or scope == r["sampling_stratum"]
                           or (scope == "assigned_home" and STRATA[r["sampling_stratum"]]))]
            for outcome in ("human_home_relevance", "home_allocation_error",
                            "reported_location_ambiguity", "reported_translation_problem"):
                rows = [r for r in domain if outcome != "reported_translation_problem"
                        or r["language_group"] == "translated_non_english"]
                if not rows:
                    continue
                statuses = {r["audit_id"]: r["judgments"][outcome] for r in rows}
                counts = Counter(statuses.values())
                weighted = Counter()
                for r in rows:
                    weighted[statuses[r["audit_id"]]] += float(r["sampling_weight"])
                total = sum(weighted.values())
                denom = weighted["yes"] + weighted["no"]
                estimate = dict(domain=scope, language=lang, outcome=outcome, n=len(rows),
                                yes=counts["yes"], no=counts["no"], uncertain_or_unassessable=counts["uncertain"],
                                unreviewed=counts["unreviewed"], weighted_assessable_n=round(denom, 3),
                                weighted_domain_n=round(total, 3), weighted_yes_pct="",
                                approx_95_low_pct="", approx_95_high_pct="",
                                uncertain_all_no_pct="", uncertain_all_yes_pct="")
                # Blanks are pending work. Only report a rate for a domain once
                # all its forms have either a judgment or an explicit uncertainty.
                if not counts["unreviewed"]:
                    estimate["uncertain_all_no_pct"] = round(100 * weighted["yes"] / total, 2)
                    estimate["uncertain_all_yes_pct"] = round(100 * (weighted["yes"] + weighted["uncertain"]) / total, 2)
                    if denom:
                        p = weighted["yes"] / denom
                        estimate["weighted_yes_pct"] = round(100 * p, 2)
                        if min(counts["yes"], counts["no"]) >= 5:
                            lo, hi = complete_case_interval(sample, statuses, p, denom)
                            estimate["approx_95_low_pct"] = round(100 * lo, 2)
                            estimate["approx_95_high_pct"] = round(100 * hi, 2)
                results.append(estimate)
    return results


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--coding", required=True, type=Path)
    parser.add_argument("--metadata", required=True, type=Path)
    parser.add_argument("--out", required=True, type=Path)
    args = parser.parse_args()
    write_rows(args.out, summarize(load_data(args.coding, args.metadata)))
