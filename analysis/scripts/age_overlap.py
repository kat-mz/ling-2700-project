#!/usr/bin/env python3
"""
Find the age range (months) covered by BOTH languages and optionally filter to it.
  python3 age_overlap.py --fr FR_*.csv --es SP_*.csv [--apply]
"""
import argparse, csv, glob, os, sys
from collections import defaultdict

def load(paths):
    rows, fields = [], None
    for p in paths:
        for f in glob.glob(p):
            with open(f, encoding="utf-8") as fh:
                r = csv.DictReader(fh); fields = r.fieldnames
                for row in r: row["_src"] = f; rows.append(row)
    return rows, fields

def span(rows):
    a = [float(r["age_months"]) for r in rows if r["age_months"]]
    return (min(a), max(a)) if a else (None, None)

ap = argparse.ArgumentParser()
ap.add_argument("--fr", nargs="+", required=True)
ap.add_argument("--es", nargs="+", required=True)
ap.add_argument("--apply", action="store_true", help="write *_overlap.csv files")
a = ap.parse_args()

data = {"FR": load(a.fr), "SP": load(a.es)}
spans = {}
for k, (rows, _) in data.items():
    spans[k] = span(rows)
    print(f"{k}: {spans[k][0]:.2f} to {spans[k][1]:.2f} months, {len(rows)} candidate tokens")
    by = defaultdict(list)
    for r in rows: by[r["corpus"]].append(r)
    for c, rr in sorted(by.items()):
        lo, hi = span(rr); print(f"    {c:<20} {lo:.2f} to {hi:.2f}  ({len(rr)} tokens)")
lo = max(spans["FR"][0], spans["SP"][0]); hi = min(spans["FR"][1], spans["SP"][1])
if lo > hi: sys.exit("No overlap.")
print(f"\nOVERLAP: {lo:.2f} to {hi:.2f} months")
for k, (rows, fields) in data.items():
    keep = [r for r in rows if r["age_months"] and lo <= float(r["age_months"]) <= hi]
    print(f"  {k}: {len(keep)} of {len(rows)} tokens inside window, {len({r['child'] for r in keep})} children")
    if a.apply:
        out = f"{k}_overlap_{int(lo)}-{int(hi)}mo.csv"
        with open(out, "w", newline="", encoding="utf-8") as fh:
            w = csv.DictWriter(fh, fieldnames=fields); w.writeheader()
            for r in keep: r.pop("_src", None); w.writerow({c: r[c] for c in fields})
        print("  wrote", out)
