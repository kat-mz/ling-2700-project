#!/usr/bin/env python3
"""
make:  python3 reliability.py make  --clean FR_clean.csv SP_clean.csv --out reliability_sheet.csv [--seed 1]
score: python3 reliability.py score --clean FR_clean.csv SP_clean.csv --coder2 reliability_sheet_done.csv
Sample = every analyzed error (correct=0) + random 10% of the remaining rows (analyzed or excluded).
Coder 2 fills coder2_noun_gender (M/F/blank), coder2_excluded (0/1), coder2_correct (0/1).
"""
import argparse, csv, random
from collections import Counter

def rd(paths):
    rows = []
    for p in paths:
        with open(p, encoding="utf-8") as f: rows += list(csv.DictReader(f))
    return rows

def kappa(a, b):
    n = len(a)
    if n == 0: return float("nan")
    po = sum(x == y for x, y in zip(a, b)) / n
    ca, cb = Counter(a), Counter(b)
    pe = sum(ca[k] * cb[k] for k in set(ca) | set(cb)) / n ** 2
    return (po - pe) / (1 - pe) if pe < 1 else float("nan")

ap = argparse.ArgumentParser()
ap.add_argument("mode", choices=["make", "score"])
ap.add_argument("--clean", nargs="+", required=True)
ap.add_argument("--out"); ap.add_argument("--coder2"); ap.add_argument("--seed", type=int, default=1)
a = ap.parse_args()
rows = rd(a.clean)
if a.mode == "make":
    random.seed(a.seed)
    errs = [r for r in rows if str(r["excluded"]) != "1" and str(r["correct"]) == "0"]
    ids = {r["token_id"] for r in errs}
    rest = [r for r in rows if r["token_id"] not in ids]
    samp = errs + random.sample(rest, k=max(1, round(0.10 * len(rest))))
    random.shuffle(samp)
    cols = ["token_id", "language", "corpus", "file", "line_number", "utterance", "child_form", "noun",
            "coder2_noun_gender", "coder2_excluded", "coder2_correct"]
    with open(a.out, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=cols); w.writeheader()
        for r in samp: w.writerow({c: r.get(c, "") for c in cols})
    print(f"{len(samp)} rows ({len(errs)} errors + {len(samp) - len(errs)} random) -> {a.out}")
else:
    main_by_id = {r["token_id"]: r for r in rows}
    c2 = rd([a.coder2])
    for field, c1key in [("coder2_excluded", "excluded"), ("coder2_correct", "correct"), ("coder2_noun_gender", "noun_gender")]:
        x, y = [], []
        for r in c2:
            if r[field] == "": continue
            m = main_by_id[r["token_id"]]
            if field == "coder2_correct" and str(m["excluded"]) == "1": continue
            x.append(str(m[c1key]) or "blank"); y.append(r[field])
        agree = sum(p == q for p, q in zip(x, y)) / len(x) if x else float("nan")
        print(f"{field}: n={len(x)}  raw agreement={agree:.3f}  kappa={kappa(x, y):.3f}")
