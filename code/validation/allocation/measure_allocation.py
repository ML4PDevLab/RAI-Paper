"""Reproduce the published actor overlap and the November outlet-home diagnostic."""

import argparse
import hashlib
import json
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
from matplotlib.ticker import PercentFormatter, StrMethodFormatter
import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[3]
EXHIBITS = ROOT / "Submissions" / "4. JPR" / "R&R" / "allocation"
RELEASE_HASH = "13a03d351b496cb161b5a58d9ec9e14247e0cec838a6c976b18bfcbc066fe5e3"
RECEIPT_HASH = "8faf104c459e7224f6e910854a8900ca7ee71a4afe0b39d139f3c4d0cecb8faa"
MONTHS = pd.date_range("2012-01-01", "2025-08-01", freq="MS")


def check_file(path, expected):
    if hashlib.sha256(path.read_bytes()).hexdigest() != expected:
        raise ValueError(f"File does not match the archived vintage: {path}")


def actor_overlap(release):
    check_file(release, RELEASE_HASH)
    frame = pd.read_csv(release, parse_dates=["date"]).loc[lambda x: x.date.isin(MONTHS)]
    keys = ["country", "date"]
    rate = frame.pivot(index=keys, columns="influencer", values="rai_idx_total")
    denom = frame.pivot(index=keys, columns="influencer", values="article_total")
    if rate.isna().any().any() or not denom.nunique(axis=1, dropna=False).eq(1).all():
        raise ValueError("Actor rates have different denominators or missing cells.")
    raw = rate.mul(denom.Combined / 10000, axis=0)
    if not np.allclose(raw, raw.round(), atol=1e-7, rtol=0):
        raise ValueError("Rates do not invert to integer counts.")
    counts = raw.round().astype("int64")
    counts["both"] = counts.China + counts.Russia - counts.Combined
    if ((counts.both < 0) | (counts.both > counts[["China", "Russia"]].min(axis=1))).any():
        raise ValueError("Counts violate the actor-union identity.")
    period = np.where(rate.index.get_level_values("date") < "2022-01-01", "2012–2021", "2022–Aug 2025")
    means = rate.assign(period=period).groupby(["country", "period"])[["Russia", "China", "Combined"]].mean()
    overlap = means.Russia + means.China - means.Combined
    means["russia_share_published"] = means.Russia / (means.Russia + means.China)
    means["russia_share_half_each"] = (means.Russia - overlap / 2) / means.Combined
    means["difference_pp"] = 100 * (means.russia_share_half_each - means.russia_share_published)
    print(f"Country-month assignment counts: {counts.sum().to_dict()}; {counts.both.gt(0).sum()} cells with overlap")
    return means[["russia_share_published", "russia_share_half_each", "difference_pp"]].reset_index()


def extract_receipts(path):
    check_file(path, RECEIPT_HASH)
    rows = []
    for line in path.read_text().splitlines():
        item = json.loads(line)
        _, year, month = item["collection"].split("-")
        date = f"{int(year):04d}-{int(month):02d}-01"
        rows.extend(dict(date=date, **row) for row in item["stratum_language_counts"])
    return pd.DataFrame(rows).sort_values(["date", "stratum", "language_group", "classifier_positive"])


def monthly_comparison(cells):
    # These are complete population counts by physical collection month. The sample of
    # 400 per stratum is not used. Georgia's additional textual veto is unavailable here.
    positive = cells.loc[cells.classifier_positive & cells.stratum.ne("foreign_only")]
    by_month = positive.pivot_table(index="date", columns="stratum", values="n", aggfunc="sum")
    by_month.index = pd.to_datetime(by_month.index)
    if not by_month.index.equals(MONTHS):
        raise ValueError("Unexpected monthly coverage in the audit receipts.")
    out = pd.DataFrame(index=by_month.index)
    out["explicit"] = by_month.local_only + by_month.foreign_and_local
    out["fallback"] = by_month.no_mention
    out["both_rules"] = out.explicit + out.fallback
    out["fallback_fraction"] = out.fallback / out.both_rules
    return out


def plot(months, path):
    fig, (counts, shares) = plt.subplots(2, 1, figsize=(8, 5.1), sharex=True,
                                         gridspec_kw={"height_ratios": [2, 1]}, layout="constrained")
    navy, rust = "#243f61", "#aa4e33"
    counts.plot(months.index, months.both_rules, color=navy, label="Explicit place or outlet fallback", lw=1.5)
    counts.plot(months.index, months.explicit, color=rust, label="Explicit home-country place only", lw=1.3,
                linestyle="--")
    counts.set_ylabel("Article records")
    counts.set_ylim(bottom=0)
    counts.yaxis.set_major_formatter(StrMethodFormatter("{x:,.0f}"))
    counts.legend(frameon=False, loc="upper left")
    shares.fill_between(months.index, months.fallback_fraction, color="#cf907b", alpha=0.40)
    shares.plot(months.index, months.fallback_fraction, color=rust, lw=1.3)
    shares.set_ylabel("Fallback share")
    shares.set_ylim(0, 0.13)
    shares.yaxis.set_major_formatter(PercentFormatter(1, decimals=0))
    shares.xaxis.set_major_locator(mdates.YearLocator(2))
    shares.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
    shares.set_xlabel("Monthly collection")
    for ax in (counts, shares):
        ax.grid(axis="y", color="#e0e3e7", linewidth=0.6)
        ax.spines[["top", "right"]].set_visible(False)
        ax.set_xlim(months.index[0], months.index[-1])
    fig.suptitle("Outlet-home validation frame, January 2012–August 2025", fontsize=13)
    fig.savefig(path, dpi=200)
    plt.close(fig)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--release", type=Path, default=ROOT / "data" / "rai_latest.csv")
    parser.add_argument("--receipts", type=Path, help="Optional private monthly_population_receipts.jsonl")
    parser.add_argument("--output", type=Path, default=EXHIBITS)
    args = parser.parse_args()
    args.output.mkdir(parents=True, exist_ok=True)
    actor_overlap(args.release).to_csv(args.output / "actor_overlap_sensitivity.csv", index=False, float_format="%.8f")
    cell_file = "outlet_home_monthly_counts.csv"
    if args.receipts:
        cells = extract_receipts(args.receipts)
        cells.to_csv(args.output / cell_file, index=False)
    else:
        cells = pd.read_csv(EXHIBITS / cell_file)
    monthly = monthly_comparison(cells)
    print(f"Event-positive home assignments: {monthly[['both_rules','explicit','fallback']].sum().to_dict()}")
    plot(monthly, args.output / "outlet_home_sensitivity.png")
