"""Build the paper's explicit-only input after reconciling frozen route counts.

Input formats and the zero-denominator convention are documented in
Submissions/4. JPR/R&R/allocation/Methods and evidence.md.
"""
import argparse
from pathlib import Path

import numpy as np
import pandas as pd

from measure_allocation import MONTHS, RELEASE_HASH, ROOT, check_file

CELL = ["country", "date", "influencer"]
ROUTES = ["explicit", "empty"]


def same_keys(actual, expected, name):
    if actual.has_duplicates or len(actual.difference(expected)) or len(expected.difference(actual)):
        raise ValueError(f"{name} must have exactly one record per expected key, including zero counts.")


def require_counts(frame, name):
    values = frame.to_numpy(dtype=float)
    if not np.isfinite(values).all() or (values < 0).any() or (values != np.floor(values)).any():
        raise ValueError(f"{name} must contain finite, nonnegative whole counts.")


def build(release, denominators, events, variables):
    event_names = variables.id.tolist()
    baseline = release[release.date.isin(MONTHS)].set_index(CELL).sort_index()
    denominator = denominators.set_index(["country", "date"]).sort_index()
    denominator = denominator[["explicit", "empty", "missing"]]
    same_keys(denominator.index, baseline.index.droplevel("influencer").unique(), "Denominators")
    require_counts(denominator, "Denominators")
    counts = events.set_index(CELL + ["route"])[event_names].sort_index()
    require_counts(counts, "Event columns")
    if set(counts.index.get_level_values("route")) != set(ROUTES):
        raise ValueError("Supply the explicit and empty-map event routes separately.")
    combined = {}
    for route in ROUTES:
        rows = counts.xs(route, level="route")
        same_keys(rows.index, baseline.index, f"{route} event cells")
        actor = {key: rows.xs(key, level="influencer") for key in ["China", "Russia", "Combined"]}
        if ((actor["Combined"] < actor["China"]) | (actor["Combined"] < actor["Russia"]) |
                (actor["Combined"] > actor["China"] + actor["Russia"])).any().any():
            raise ValueError(f"Actor union is inconsistent within the {route} route.")
        if actor["Combined"].sum(axis=1).gt(denominator[route]).any():
            raise ValueError(f"{route} event assignments exceed eligible news volume.")
        combined[route] = rows
    full = combined["explicit"] + combined["empty"]
    news = denominator.sum(axis=1).reindex(baseline.index.droplevel("influencer")).to_numpy()
    if not np.array_equal(news, baseline.article_total):
        raise ValueError("Full all-news denominators do not reproduce the paper panel.")
    expected = baseline[event_names].mul(baseline.article_total / 10000, axis="index")
    if not np.allclose(full, expected, rtol=0, atol=1e-6):
        raise ValueError("Actor-by-event counts do not reproduce the submitted country-month rates.")

    panel = baseline.copy()
    panel["article_total"] = denominator.explicit.reindex(baseline.index.droplevel("influencer")).to_numpy()
    # A month with zero observed eligible articles has no defined rate. Preserve its row.
    rate = combined["explicit"].div(panel.article_total.replace(0, np.nan), axis="index") * 10000
    panel[event_names] = rate
    panel["rai_idx_total"] = rate.sum(axis=1, min_count=1)
    for theme, group in variables.groupby("theme"):
        panel["rai_idx_" + theme] = rate[group.id.tolist()].sum(axis=1, min_count=1)
    panel = panel.reset_index()[release.columns]
    # Geographic assignment units: count dual actor flags only once in the Combined bucket.
    sums = pd.DataFrame({
        "explicit": combined["explicit"].xs("Combined", level="influencer").sum(axis=1),
        "empty": combined["empty"].xs("Combined", level="influencer").sum(axis=1)
    }).join(denominator.add_prefix("all_news_"))
    return panel, sums


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--release", type=Path, default=ROOT / "data" / "rai_latest.csv")
    parser.add_argument("--denominators", type=Path, required=True)
    parser.add_argument("--events", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True, help="New directory for the alternative panel and routes")
    args = parser.parse_args()
    check_file(args.release, RELEASE_HASH)
    release = pd.read_csv(args.release, parse_dates=["date"])
    variables = pd.read_csv(ROOT / "data" / "rai_vars.csv")
    panel, routes = build(release, pd.read_csv(args.denominators, parse_dates=["date"]),
                          pd.read_csv(args.events, parse_dates=["date"]), variables)
    args.output.mkdir(parents=True, exist_ok=False)
    panel.to_csv(args.output / "rai_explicit_only.csv", index=False)
    routes.to_csv(args.output / "route_counts.csv")
    print(f"Reconciled {len(routes):,} country-months; {panel.article_total.eq(0).groupby(panel.influencer).sum().to_dict()} zero-denominator actor cells.")
    print(routes.sum().to_string())
