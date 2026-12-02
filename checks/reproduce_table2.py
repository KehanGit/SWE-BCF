"""Reproduce Table 2 of Yang et al. (2025, RSE) from the Zenodo table accuracy_per_date.csv.
Median ± SD (population) over the 33 LOOCV dates; * = Mann-Whitney U test vs LRM, p < 0.05.
Usage: python reproduce_table2.py /path/to/accuracy_per_date.csv"""
import sys
import numpy as np
import pandas as pd
from scipy import stats

t = pd.read_csv(sys.argv[1])
cols = ["R2", "MAE_mm", "RMSE_mm", "NRMSE_pct", "PBIAS_pct"]
lrm = t[t.model == "LRM"]
rows = []
for m in ["LRM", "LS", "GPR", "BRNN", "SVM", "RF", "GBM"]:
    x = t[t.model == m]
    r = {"model": m}
    for c in cols:
        s = f"{np.median(x[c]):.3g} ± {np.std(x[c]):.3g}"
        if m != "LRM" and stats.mannwhitneyu(x[c], lrm[c], alternative="two-sided").pvalue < 0.05:
            s += "*"
        r[c] = s
    rows.append(r)
print(pd.DataFrame(rows).to_string(index=False))
print("\nKruskal-Wallis among the six methods:")
for c in cols:
    print(f"  {c}: p = {stats.kruskal(*[t[t.model == m][c] for m in ['LS', 'GPR', 'BRNN', 'SVM', 'RF', 'GBM']]).pvalue:.2f}")
