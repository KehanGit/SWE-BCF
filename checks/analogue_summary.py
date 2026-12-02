"""Summarise the analogue selection (Figs 3-4) from the Zenodo table analogue_similarity.csv: the selected analogue
is the earlier ASO date whose LRM SWE map has the highest R2 with the LRM map on the target date.
Usage: python analogue_summary.py /path/to/analogue_similarity.csv"""
import sys
import pandas as pd

s = pd.read_csv(sys.argv[1], parse_dates=["target_date", "candidate_date"])
sel = s[s.selected].copy()
flights = sorted(set(s.target_date) | set(s.candidate_date))
prev = {f: flights[i - 1] for i, f in enumerate(flights) if i}
sel["most_recent"] = sel.candidate_date == sel.target_date.map(prev)
sel["same_water_year"] = sel.target_date.dt.year == sel.candidate_date.dt.year
sel["lag_days"] = (sel.target_date - sel.candidate_date).dt.days
print(f"dates: {len(sel)}; max-R2 median {sel.R2.median():.2f}, range {sel.R2.min():.2f}-{sel.R2.max():.2f}, "
      f"> 0.80: {(sel.R2 > 0.8).sum()}")
print(f"most recent flight selected: {sel.most_recent.sum()}; same water year: {sel.same_water_year.sum()} "
      f"(lag {sel[sel.same_water_year].lag_days.min()}-{sel[sel.same_water_year].lag_days.max()} days)")
