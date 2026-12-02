"""Result tables for the Zenodo dataset (Yang et al., 2025, RSE), from the published LOOCV evaluation files.
Metrics as in the paper (validation_by_ASO_V4.R: 3x3 closest-value matching for pixel metrics); PBIAS_unmatched_pct
is the basin-wide bias without matching. Usage: python make_tables.py OUT_DIR"""
import glob
import os
import sys

import numpy as np
import pandas as pd
import rasterio

H = os.path.join(os.path.dirname(__file__), "..", "_original")
out = sys.argv[1]
os.makedirs(f"{out}/tables", exist_ok=True)
M = {"LinearScale": "LS", "gaussprLinear": "GPR", "brnn": "BRNN", "svmRadialSigma": "SVM", "rf": "RF", "gbm": "GBM"}
fmt = lambda s: pd.to_datetime(s.astype(str)).dt.strftime("%Y-%m-%d")


def tidy(d, model):
    return pd.DataFrame({"date": fmt(d.TargetDate), "model": model, "R2": d.R2.round(4), "MAE_mm": (d.MAE * 1000).round(1),
                         "RMSE_mm": (d.RMSE * 1000).round(1), "NRMSE_pct": d.NRMSE, "PBIAS_pct": d.PBIAS,
                         "PBIAS_unmatched_pct": d.PBIAS_old, "mean_ASO_mm": (d.Mean_obs * 1000).round(1)})


a = pd.read_csv(f"{H}/pattern_matching/20210529_dissertation_TU_ASO_evaluation_AllMethods.txt")
l = pd.read_csv(f"{H}/pattern_matching/LOO_LRM_20210408.txt")
l = l[l.TargetDate != 20130403]
best = pd.read_csv(f"{H}/run_20210529/besthistday.csv")
an = dict(zip(fmt(best.TargetDate), fmt(best.HisASODate)))
t = pd.concat([tidy(l, "LRM")] + [tidy(a[a.method == m], k) for m, k in M.items()])
t.insert(1, "analogue_date", t.date.map(an))
t.loc[t.model == "LRM", "analogue_date"] = ""
t.sort_values(["date", "model"]).to_csv(f"{out}/tables/accuracy_per_date.csv", index=False)

lc = []
for f, model in [("20210529_dissertation_TU_ASO_evaluation_LRM_three_land.txt", "LRM"),
                 ("20210529_dissertation_TU_ASO_evaluation_final_method_three_land_rf.txt", "RF")]:
    d = pd.read_csv(f"{H}/pattern_matching/{f}")
    d = d[d.TargetDate.isin(best.TargetDate)]
    x = tidy(d, model)
    x.insert(2, "land_cover", d["land"].str.lower().values)
    lc.append(x)
pd.concat(lc).sort_values(["date", "land_cover", "model"]).to_csv(f"{out}/tables/accuracy_by_land_cover.csv", index=False)

rows = []
for f in sorted(glob.glob(f"{H}/run_20210529/HistASO_LL_TU_stat/LL_*_TU.txt")):
    x = pd.read_csv(f)
    x = x[x.hisday < x.Today]
    if len(x):
        x = x.assign(selected=x.r2 == x.r2.max())
        rows.append(x)
s = pd.concat(rows)
pd.DataFrame({"target_date": fmt(s.Today), "candidate_date": fmt(s.hisday), "R2": s.r2.round(4),
              "RMSE_mm": (s.rmse * 1000).round(1), "SPAEF": s.spaef.round(4), "selected": s.selected}) \
    .to_csv(f"{out}/tables/analogue_similarity.csv", index=False)
for f in sorted(os.listdir(f"{out}/tables")):
    print(f, len(pd.read_csv(f"{out}/tables/{f}")), "rows")
