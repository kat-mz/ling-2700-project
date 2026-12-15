#!/usr/bin/env python3
"""
Apply hand-checked corrections to an already-cleaned token file.

  python3 apply_corrections.py --lang es --in data/clean/SP_clean_Dec06.csv \
      --corrections data/overrides/token_corrections.csv --lex data/lexicons \
      --out data/clean/SP_clean_Dec11.csv

Corrections CSV columns: language (SP/FR), scope (lemma|token), key (noun_lemma or token_id),
action (recode|exclude), value (M/F for recode, exclusion code for exclude), reason.
Lemma rules run first, token rules second. Only rows that are currently included are changed.
A recode re-scores correct / error_direction / expected_form / cue_support / pred_class.

Before the rules, tokens whose "noun" is a prenominal adjective (un p(e)tit poussin coded as
noun = petit) are re-keyed to the noun after the adjective(s) and re-scored, using the same
lexicon and overrides as fill_gold.py. If no noun follows (un grand .) the token is excluded
as E2. The E4 imitation check is not redone for re-keyed tokens.
"""
from extract_tokens import DETS, PRENOM_ADJ, NOT_NOUN, UNINTEL, adj_key, is_end, tokenize
from fill_gold import PAIRS, load_lex, cue_support
import argparse
import csv
import os
import re
import sys
from collections import Counter
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

ap = argparse.ArgumentParser()
ap.add_argument("--lang", choices=["fr", "es"], required=True)
ap.add_argument("--in", dest="inp", required=True)
ap.add_argument("--corrections", required=True)
ap.add_argument("--lex", required=True)
ap.add_argument("--overrides", default=None,
                help="form,gender CSV, as for fill_gold.py")
ap.add_argument("--out", required=True)
ap.add_argument("--hi", type=float, default=0.80)
ap.add_argument("--lo", type=float, default=0.20)
a = ap.parse_args()

L = "SP" if a.lang == "es" else "FR"
forms, c2, c1 = load_lex(os.path.join(a.lex, f"{a.lang}_forms.csv"))
pair = {}
for m, f in PAIRS[a.lang]:
    pair[m] = f
    pair[f] = m
fem = {f for _, f in PAIRS[a.lang]}
def gender_of(form): return "F" if form in fem else "M"


rules = {"lemma": {}, "token": {}}
with open(a.corrections, encoding="utf-8") as fh:
    for r in csv.DictReader(fh):
        if r["language"] == L:
            rules[r["scope"]][r["key"]] = r

with open(a.inp, encoding="utf-8") as fh:
    rd = csv.DictReader(fh)
    cols = rd.fieldnames
    rows = list(rd)


def note(r, text):
    r["notes"] = (r["notes"] + "; " if r["notes"]
                  else "") + "correction: " + text


log = Counter()


def apply(r, rule):
    if rule["action"] == "exclude":
        log[("exclude", rule["value"], str(r["correct"]))] += 1
        r["excluded"], r["exclusion_code"] = 1, rule["value"]
        for c in ("correct", "error_direction", "expected_form"):
            r[c] = ""
    elif rule["action"] == "recode":
        g = rule["value"]
        cf = r["child_form"]
        if r.get("stressed_a") == "1":
            raise SystemExit(
                f"recode of stressed-a token {r['token_id']} not supported")
        old = r["correct"]
        r["noun_gender"] = g
        ok = gender_of(cf) == g
        r["correct"] = 1 if ok else 0
        r["expected_form"] = cf if ok else pair.get(cf, "")
        r["error_direction"] = "" if ok else (
            "M_for_F" if gender_of(cf) == "M" else "F_for_M")
        cue, sup = cue_support(r["noun_lemma"], g, c2, c1)
        r["noun_cue"] = cue
        if sup is not None:
            r["cue_support"] = round(sup, 3)
            r["pred_class"] = "conforming" if sup >= a.hi else (
                "violating" if sup <= a.lo else "opaque")
        log[("recode", f"{old}->{r['correct']}", "")] += 1
    note(r, rule["reason"])


over = {}
if a.overrides:
    with open(a.overrides, encoding="utf-8") as fh:
        for o in csv.DictReader(fh):
            over[o["form"].strip().lower()] = o["gender"].strip().upper()
adjs = PRENOM_ADJ[a.lang]


def lookup(word, plural):
    """(lemma, gender) for a noun form, or (None, code) if it cannot be scored."""
    w = re.sub(r"[‘’'“”.,;:!?()]", "", re.sub(r"@\w+$", "", word.lower()))
    if w in UNINTEL or re.match(r"^[xyw]{3,}$", w):
        return None, "E3"
    if w in over:
        return (None, "E2") if over[w] == "X" else (w, over[w])
    if w in NOT_NOUN[a.lang]:
        return None, "E2"
    for v in (w, w.replace("_", "-"), w.replace("+", "")):
        if v in forms:
            hits = [h for h in forms[v] if h[2] == (
                "p" if plural else "s")] or forms[v]
            gs = {g for _, g, _ in hits}
            if len(gs) > 1 or "BOTH" in gs:
                return None, "E7"
            lemma, g, num = hits[0]
            return (v if num == "s" else lemma), g
    return None, "E6"


seen = Counter()


def rekey(r):
    """Point a token whose noun is a prenominal adjective at the following noun."""
    toks = tokenize(r["utterance"])
    cf = r["child_form"].lower()
    starts = [i for i in range(len(toks) - 1) if toks[i].lower()
              == cf and adj_key(toks[i + 1]) == adj_key(r["noun"])]
    k = (r["file"], r["line_number"], cf, adj_key(r["noun"]))
    if not starts:
        return
    i = starts[min(seen[k], len(starts) - 1)]
    seen[k] += 1
    j, skipped = i + 1, []
    while j < len(toks) and adj_key(toks[j]) in adjs:
        skipped.append(toks[j])
        j += 1
    r["notes"] = (r["notes"] + "; " if r["notes"] else "") + \
        "correction: adjective skipped: " + " ".join(skipped)
    if j == len(toks) or is_end(toks[j]):
        log[("rekey", "E2 no noun after adjective", str(r["correct"]))] += 1
        r["excluded"], r["exclusion_code"] = 1, "E2"
        for c in ("correct", "error_direction", "expected_form"):
            r[c] = ""
        r["notes"] += " (elliptical)"
        return
    if toks[j].lower() in DETS[a.lang]:              # un pe(tit) [///] une mitre: false start
        log[("rekey", "E2 false start", str(r["correct"]))] += 1
        r["excluded"], r["exclusion_code"] = 1, "E2"
        for c in ("correct", "error_direction", "expected_form"):
            r[c] = ""
        r["notes"] += " (false start, determiner follows)"
        return
    old = r["correct"]
    r["noun"] = toks[j]
    lemma, g = lookup(toks[j], str(r["is_plural"]) == "1")
    if lemma is None:
        log[("rekey", g, str(old))] += 1
        r["excluded"], r["exclusion_code"] = 1, g
        for c in ("correct", "error_direction", "expected_form", "noun_lemma", "noun_gender"):
            r[c] = ""
        return
    r["noun_lemma"] = lemma
    if a.lang == "es":
        r["stressed_a"] = 0
    apply(r, {"action": "recode", "value": g,
          "reason": f"re-keyed to noun {toks[j]}"})


for r in rows:
    if str(r["excluded"]) != "1" and adj_key(r["noun"]) in adjs:
        rekey(r)

for r in rows:
    if str(r["excluded"]) == "1":
        continue
    for scope, key in (("lemma", r["noun_lemma"]), ("token", r["token_id"])):
        rule = rules[scope].get(key)
        if rule and str(r["excluded"]) != "1":
            apply(r, rule)

# FernAguado peer sessions pair two target children, coded by initials (JAJ, IZC...).
# A peer recorded in a friend's folder would otherwise get a different child ID in each
# folder. Codes that clearly name a FernAguado child get that child's folder name (so
# corpus + child matches the child's own recordings); other peers become
# corpus "FernAguado", child = code, so each has one ID wherever they appear.
# Ambiguous codes (AST, ASC, JUL, JUN, MIG...) are not guessed.
FERN = {"ALJ": "Alejando", "ALX": "Alex", "ANA": "Ana", "ANR": "Andrea", "AUD": "Audrey",
        "CAR": "Cara", "CRI": "Cristina", "DAN": "Daniel", "DIH": "DiegoH", "DIU": "DiegoU",
        "EID": "Eider", "ENE": "Eneko", "ERI": "Erik", "FER": "Fermin", "IGN": "Ignacio",
        "INA": "Inaki", "IOS": "Ioseba", "ITX": "Itxasne", "IZA": "IzaskunA", "IZC": "IzaskunC",
        "JAA": "JavierA", "JAI": "Jaime", "JAJ": "JavierJ", "NOE": "Noelia", "PEL": "Pello",
        "RUB": "Ruben", "SER": "Sergio", "VIR": "Virginia", "XAB": "Xabier", "YAG": "Yago"}
if a.lang == "es":
    for r in rows:
        if re.fullmatch(r"[A-Z]{3}", r["child"]) and r["child"] != r["corpus"]:
            name = FERN.get(r["child"])
            r["corpus"], r["child"] = (name, name) if name else ("FernAguado", r["child"])

with open(a.out, "w", newline="", encoding="utf-8") as f:
    w = csv.DictWriter(f, fieldnames=cols)
    w.writeheader()
    w.writerows(rows)

inc = [r for r in rows if str(r["excluded"]) != "1"]
err = sum(str(r["correct"]) == "0" for r in inc)
print(f"{a.out}: analyzed {len(inc)}  errors {err}  ({100 * err / len(inc):.2f}%)")
for k, v in sorted(log.items(), key=str):
    print("  ", k, v)
