#!/usr/bin/env python3
"""
Summary tables from (cleaned) token CSVs: tokens/children per age bin, and exclusions by code.
  python3 summarize_tokens.py --fr FR_*.csv --es SP_*.csv
Counts only rows with excluded == 0 as analyzed tokens.
"""
import argparse, csv, glob
from collections import defaultdict, Counter

def load(paths):
    rows = []
    for p in paths:
        for f in glob.glob(p):
            with open(f, encoding="utf-8") as fh:
                rows += list(csv.DictReader(fh))
    return rows

def key(b):
    try: y, m = b.split("-")[0].split(";"); return int(y) * 12 + int(m)
    except Exception: return 10**6

ap = argparse.ArgumentParser()
ap.add_argument("--fr", nargs="+", required=True)
ap.add_argument("--es", nargs="+", required=True)
a = ap.parse_args()
D = {"FR": load(a.fr), "SP": load(a.es)}

stat = {k: defaultdict(lambda: [0, set()]) for k in D}
for k, rows in D.items():
    for r in rows:
        if str(r["excluded"]) == "1": continue
        s = stat[k][r["age_bin"]]; s[0] += 1; s[1].add(r["child"])

bins = sorted(set(stat["FR"]) | set(stat["SP"]), key=key)
print("\n| Age bin | FR tokens | FR children | SP tokens | SP children |\n|---|---|---|---|---|")
for b in bins:
    f, s = stat["FR"].get(b, [0, set()]), stat["SP"].get(b, [0, set()])
    print(f"| {b} | {f[0]} | {len(f[1])} | {s[0]} | {len(s[1])} |")
tot = {k: (sum(v[0] for v in stat[k].values()), len(set().union(*[v[1] for v in stat[k].values()]) if stat[k] else [])) for k in D}
print(f"| **Total analyzed** | {tot['FR'][0]} | {tot['FR'][1]} | {tot['SP'][0]} | {tot['SP'][1]} |")

print("\n| | FR | SP |\n|---|---|---|")
print(f"| Candidate tokens | {len(D['FR'])} | {len(D['SP'])} |")
codes = sorted({r['exclusion_code'] for k in D for r in D[k] if str(r['excluded']) == '1'})
cnt = {k: Counter(r["exclusion_code"] or "none" for r in D[k] if str(r["excluded"]) == "1") for k in D}
for c in codes:
    print(f"| Excluded {c} | {cnt['FR'][c]} | {cnt['SP'][c]} |")
print(f"| **Analyzed tokens** | {tot['FR'][0]} | {tot['SP'][0]} |")

print("\n| Category (analyzed) | FR | SP |\n|---|---|---|")
cat = {k: Counter(r["category"] for r in D[k] if str(r["excluded"]) != "1") for k in D}
for c in sorted(set(cat["FR"]) | set(cat["SP"])):
    print(f"| {c} | {cat['FR'][c]} | {cat['SP'][c]} |")
