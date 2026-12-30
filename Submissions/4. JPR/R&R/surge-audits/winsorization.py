"""Reproduce the historical RAI event detector and change only its winsorization.

Supply a local folder with the pinned full-rai-data CSV, peak_detector.py,
shock_detection.py and SavedModel. See Winsorization.md. No upstream entry point
is executed. The historical model has no training or model download step.
"""
import argparse
import ast
import hashlib
import math
from pathlib import Path
import warnings

import numpy as np
import pandas as pd
from scipy.stats import boxcox, zscore
from scipy.stats.mstats import winsorize
import tensorflow as tf


HASHES = {
    "full-rai-data.csv": "db65a9e6ef52664794ebfbd0ac10d08745a36cf8e365e543791335ce350994ed",
    "shock-rai-data.csv": "11aa28aacc84ee8e21605d4ec145f40bbd1150f81b5e5d1d2077deb075aeb808",
    "peak_detector.py": "7b965eb1b49789b6803af06b6316e9c63a384301007d2bc48dfe307bb4b8a397",
    "shock_detection.py": "1762651d59f06f673a3b5dfa2d6aab9aea18c55c456bde5d0c7a937cac3d130c",
    "content/model_version1/saved_model.pb": "8b5e38b7bea27509b049791bb1125a2c4d98bc91943d1dfa234142e9b5727d22",
    "content/model_version1/variables/variables.data-00000-of-00001": "fb35388e4b8deccf93dfbb0d2c09de74ebc4adb2c03be7fbc34dd3f833bb1413",
    "content/model_version1/variables/variables.index": "e9f22fa84964b51337c518b1404900563ab5bf06554565d4bc03c71da8f651ff",
}


def definition(path, name, namespace):
    parsed = ast.parse(path.read_text())
    node, = [item for item in parsed.body if isinstance(item, (ast.ClassDef, ast.FunctionDef)) and item.name == name]
    exec(compile(ast.Module(body=[node], type_ignores=[]), str(path), "exec"), namespace)
    return namespace[name]


class SavedNetwork:
    def __init__(self, path):
        self.infer = tf.saved_model.load(str(path)).signatures["serving_default"]

    def predict(self, values):
        scores = self.infer(tf.constant(values, dtype=tf.float32))["dense_5"]
        return {"dense_5": scores.numpy()}


def run(source, output, paper):
    for filename, expected in HASHES.items():
        if hashlib.sha256((source / filename).read_bytes()).hexdigest() != expected:
            raise ValueError(f"Wrong vintage: {filename}")
    ns = {"np": np, "math": math, "winsorize": winsorize, "zscore": zscore, "boxcox": boxcox}
    detector = definition(source / "peak_detector.py", "PeakDetector", ns)
    predict = definition(source / "shock_detection.py", "convert_to_training_data_2", ns)
    network = SavedNetwork(source / "content" / "model_version1")
    standard = detector(12, 0.88, 1, 0.05, 0.2)
    uncapped = detector(12, 0.88, 0, 0.05, 0.2)
    archive = pd.read_csv(source / "full-rai-data.csv")
    paper_data = pd.read_csv(paper / "rai_latest.csv")
    events = pd.read_csv(paper / "rai_vars.csv").id.tolist()
    published = paper_data.loc[paper_data.date <= "2025-08-01"].copy()
    published["influencer"] = published.influencer.str.lower()
    keys = ["country", "influencer", "date"]
    baseline = published.set_index(keys).sort_index()
    archived = archive.loc[archive.date <= "2025-08-01"].set_index(keys).sort_index()
    if not baseline.index.equals(archived.index):
        raise ValueError("Panel keys differ from the released paper data.")
    np.testing.assert_allclose(baseline[events], archived[[e + "Norm" for e in events]] * 10000,
                               atol=1e-7, rtol=0)
    upstream = pd.read_csv(source / "shock-rai-data.csv")
    if upstream.filter(regex="sumNorm$").notna().any().any():
        raise ValueError("The historical intermediate unexpectedly contains nonmissing theme surge flags.")
    upstream["influencer"] = upstream.influencer.str.lower()
    upstream = upstream.set_index(keys).sort_index()
    if not upstream.index.equals(archive.set_index(keys).sort_index().index):
        raise ValueError("Intermediate flags do not match normalized country-actor-month keys.")
    results = []
    for (country, actor), group in archive.groupby(keys[:2]):
        group = group.sort_values("date").reset_index(drop=True)
        within = group.date.le("2025-08-01").to_numpy()
        intermediate = upstream.loc[(country, actor)].reindex(group.date)
        for event in events:
            values = group[event + "Norm"].to_numpy()
            raw = group[event].to_numpy()[within]
            stored = group[event + "NormShock"].to_numpy(dtype=bool)[within]
            intermediate_flags = intermediate[event + "Norm"].to_numpy()
            if not np.isin(intermediate_flags, [0, 1]).all():
                raise ValueError("Invalid pre-merge event flag")
            pre_merge = intermediate_flags[within].astype(bool)
            with warnings.catch_warnings():
                warnings.simplefilter("ignore", RuntimeWarning)
                cap = 0.1 if np.any(np.abs(zscore(values)) > 2) else 0
                usual = np.asarray(predict(values, country, event, standard, network)[2], dtype=bool)[within]
                if cap:
                    no_cap = np.asarray(predict(values, country, event, uncapped, network)[2], dtype=bool)[within]
                    changed = np.asarray(winsorize(values, limits=cap))[within] != values[within]
                else:
                    no_cap = usual
                    changed = np.zeros(len(stored), dtype=bool)
            eligible = raw >= 3
            results.append({
                "country": country, "actor": actor, "event": event, "paper_months": len(stored),
                "full_history_months": len(values), "contains_missing_rate": bool(np.isnan(values).any()),
                "tail_fraction": cap, "rates_changed_in_paper_window": int(changed.sum()),
                "premerge_mismatch_unscreened": int(np.count_nonzero(pre_merge != usual)),
                "premerge_at_least_3": int(np.sum(pre_merge & eligible)),
                "stored_unscreened": int(stored.sum()),
                "baseline_mismatches_unscreened": int(np.count_nonzero(stored != usual)),
                "baseline_mismatches_screened": int(np.count_nonzero((stored != usual) & eligible)),
                "stored_at_least_3": int(np.sum(stored & eligible)),
                "stored_at_least_4": int(np.sum(stored & (raw >= 4))),
                "replayed_at_least_3": int(np.sum(usual & eligible)),
                "no_winsor_at_least_3": int(np.sum(no_cap & eligible)),
                "lost_without_winsor": int(np.sum(usual & ~no_cap & eligible)),
                "gained_without_winsor": int(np.sum(~usual & no_cap & eligible)),
            })
    pd.DataFrame(results).to_csv(output, index=False)


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--source", type=Path, required=True)
    p.add_argument("--output", type=Path, required=True)
    p.add_argument("--paper-data", type=Path, default=Path(__file__).resolve().parents[4] / "data")
    args = p.parse_args()
    run(args.source, args.output, args.paper_data)
