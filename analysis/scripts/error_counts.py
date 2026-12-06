#!/usr/bin/env python3
"""
Step 11: are the cells big enough?  python3 error_counts.py --fr FR_clean.csv --es SP_clean.csv
Prints tokens, errors, error rate and #children with an error, by language x age_bin and language x pred_class.
"""
import argparse, csv, glob
from collections import defaultdict
ap = argparse.ArgumentParser(); ap.add_argument("--fr", nargs="+", required=True); ap.add_argument("--es", nargs="+", required=True)
a = ap.parse_args()
rows = []
for p in a.fr + a.es:
    for f in glob.glob(p):
        rows += [r for r in csv.DictReader(open(f, encoding="utf-8")) if str(r["excluded"]) != "1" and r["correct"] != ""]
def table(title, keyf):
    d = defaultdict(lambda: [0, 0, set()])
    for r in rows:
        k = keyf(r); d[k][0] += 1
        if str(r["correct"]) == "0": d[k][1] += 1; d[k][2].add(r["child"])
    print(f"\n| {title} | tokens | errors | error % | children w/ error |\n|---|---|---|---|---|")
    for k in sorted(d): t, e, c = d[k]; print(f"| {' / '.join(k)} | {t} | {e} | {100*e/t:.1f} | {len(c)} |")
table("language / age_bin", lambda r: (r["language"], r["age_bin"]))
table("language / pred_class", lambda r: (r["language"], r["pred_class"] or "none"))
table("language / category", lambda r: (r["language"], r["category"]))
