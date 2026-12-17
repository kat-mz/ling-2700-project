#!/usr/bin/env python3
"""
Fill gender columns from the lexicons, score correctness, compute predictability,
flag imitations (E4), and write review files.

  python3 fill_gold.py --lang fr --in FR_overlap_*.csv --root RAW_TRANSCRIPT_DIR \
      --lex LEXDIR --out FR_clean_Dec08.csv --review-dir REVIEW_DIR
"""
import argparse, csv, glob, os, re, sys
from collections import Counter, defaultdict
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from extract_tokens import COLUMNS, read_cha, tokenize, corpus_and_file, target_children

PAIRS = {
    "fr": [("le", "la"), ("un", "une"), ("ce", "cette"), ("cet", "cette"),
           ("mon", "ma"), ("ton", "ta"), ("son", "sa")],
    "es": [("el", "la"), ("un", "una"), ("este", "esta"), ("ese", "esa"), ("aquel", "aquella"),
           ("nuestro", "nuestra"), ("los", "las"), ("unos", "unas")],
}
STRESSED_A = set("""acta agua águila alba alma ama ancla ansia área arma arpa asa ascua asma aula ave aya
arca hacha hada hambre haba habla hampa ala álgebra ánfora ánima""".split())
THIN_MIN_TYPES = 20
WORD = re.compile(r"^[a-zà-ÿñ]+$")

def load_lex(path):
    forms, sing = defaultdict(list), set()
    with open(path, encoding="utf-8") as f:
        for r in csv.DictReader(f):
            forms[r["form"]].append((r["lemma"], r["gender"], r["number"]))
            if r["number"] == "s" and r["gender"] in ("M", "F") and WORD.match(r["form"]):
                sing.add((r["form"], r["gender"]))
    c2, c1 = defaultdict(Counter), defaultdict(Counter)
    for form, g in sing:
        c2[form[-2:]][g] += 1; c1[form[-1:]][g] += 1
    return forms, c2, c1

def cue_support(noun, gender, c2, c1):
    cue = noun[-2:]
    counts = c2.get(cue)
    if not counts or sum(counts.values()) < THIN_MIN_TYPES:
        cue = noun[-1:]; counts = c1.get(cue, Counter())
    tot = sum(counts.values())
    return cue, (counts[gender] / tot if tot else None)

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--lang", choices=["fr", "es"], required=True)
    ap.add_argument("--in", dest="inp", nargs="+", required=True)
    ap.add_argument("--root", required=True, help="transcript folder (for imitation check)")
    ap.add_argument("--lex", required=True)
    ap.add_argument("--overrides", default=None, help="CSV with columns form,gender (M, F, or X = not a noun)")
    ap.add_argument("--out", required=True)
    ap.add_argument("--review-dir", required=True)
    ap.add_argument("--hi", type=float, default=0.80)
    ap.add_argument("--lo", type=float, default=0.20)
    a = ap.parse_args()
    L = a.lang
    forms, c2, c1 = load_lex(os.path.join(a.lex, f"{'fr' if L == 'fr' else 'es'}_forms.csv"))
    pair = {}
    for m, f in PAIRS[L]: pair[m] = f; pair[f] = m
    fem = {f for _, f in PAIRS[L]}
    gender_of = lambda form: "F" if form in fem else "M"

    over = {}
    if a.overrides and os.path.exists(a.overrides):
        with open(a.overrides, encoding="utf-8") as fh:
            for r in csv.DictReader(fh):
                if r.get("form") and r.get("gender"): over[r["form"].strip().lower()] = r["gender"].strip().upper()

    def diminutive(n):
        """Spanish -ito/-ita: gender of the base noun (camita -> cama). Returns (gender, base) or None."""
        m = re.match(r"^(.{2,}?)(it[oa]s?)$", n)
        if L != "es" or not m: return None
        stem, suf = m.group(1), m.group(2)
        first = "a" if suf.startswith("ita") else "o"
        stems = [stem] + ([stem[:-2] + "c"] if stem.endswith("qu") else []) + ([stem[:-2] + "g"] if stem.endswith("gu") else []) \
                + ([stem[:-1] + "z"] if stem.endswith("c") else [])
        for st in stems:
            for end in (first, "e", "", "a" if first == "o" else "o"):
                for lm, g, nm in forms.get(st + end, []):
                    if nm == "s" and g in ("M", "F"): return g, st + end
        return None

    paths = {}
    for dp, _, fs in os.walk(a.root):
        for fn in fs:
            if fn.endswith(".cha"): paths[corpus_and_file(dp, fn)] = os.path.join(dp, fn)
    cache = {}
    def utts_for(r):
        """(utterances, target-child codes) of the token's transcript."""
        k = (r["corpus"], r["file"])
        if k not in cache:
            if k in paths:
                headers, utts = read_cha(paths[k])
                cache[k] = (utts, set(target_children(headers, r["file"], r["corpus"])) | {"CHI"})
            else:
                cache[k] = ([], {"CHI"})
        return cache[k]
    def imitated(r):
        """E4: the previous utterance is an adult's and contains the same determiner + noun."""
        ln, prev = int(r["line_number"]), None
        utts, kids = utts_for(r)
        for u in utts:
            if u[0] < ln: prev = u
            else: break
        if not prev or prev[1] in kids: return False
        toks = [t.lower() for t in tokenize(prev[2])]
        n = r["noun"].lower()
        return any(t == r["child_form"] and n in toks[i + 1:i + 3] for i, t in enumerate(toks))

    rows = []
    for pat in a.inp:
        for fpath in glob.glob(pat):
            with open(fpath, encoding="utf-8") as fh: rows += list(csv.DictReader(fh))

    for r in rows:
        if str(r["excluded"]) == "1": continue
        if imitated(r):
            r["excluded"], r["exclusion_code"] = 1, "E4"; r["notes"] = "auto: matches previous adult utterance"; continue
        n = re.sub(r"[‘’'“”.,;:!?()]", "", r["noun"].lower())
        if re.match(r"^[xyw]{3,}$", n) or n.startswith("0"):
            r["excluded"], r["exclusion_code"] = 1, "E3"; continue
        hits, note = [], ""
        if n in over:
            if over[n] == "X":
                r["excluded"], r["exclusion_code"] = 1, "E2"; r["notes"] = "override: not a noun"; continue
            hits, note = [(n, over[n], "s")], "override"
        else:
            for v in (n, n.replace("_", "-"), n.replace("+", "")):
                if v in forms: hits = forms[v]; break
            if not hits:
                d = diminutive(n)
                if d: hits, note = [(n, d[0], "s")], f"diminutive of {d[1]}"
        if not hits:
            r["excluded"], r["exclusion_code"] = 1, "E6"; continue
        if note: r["notes"] = (r["notes"] + "; " if r["notes"] else "") + note
        want = "p" if str(r["is_plural"]) == "1" else "s"
        chosen = [h for h in hits if h[2] == want] or hits
        if want == "p":
            # a plural form can also be listed as a rare noun of its own (patas M, botones
            # "bellboy" BOTH); prefer entries that are the plural of a singular lemma
            chosen = [h for h in chosen if h[0] != n] or chosen
        lemma, _, num = chosen[0]
        sing = n if num == "s" else lemma
        genders = {g for _, g, _ in chosen}
        if want == "p" and num == "p" and (len(genders) > 1 or "BOTH" in genders) \
                and len({h[0] for h in chosen}) == 1:
            # plural entry with no clear gender (ruedas BOTH): use the singular lemma's gender
            if over.get(sing) in ("M", "F"):
                genders = {over[sing]}
            else:
                sg = {g for l, g, nb in forms.get(sing, []) if l == sing and nb == "s"}
                if sg: genders = sg
        r["noun_lemma"] = sing
        if len(genders) > 1 or "BOTH" in genders:
            r["excluded"], r["exclusion_code"] = 1, "E7"; continue
        g = genders.pop()
        r["noun_gender"] = g
        if want == "p":
            # The singular decides predictability. A plural can be listed under several
            # lemmas (ninos: nino and nina); take the lemma whose own singular has this
            # gender, and prefer the one the plural is built on (nino + s).
            lemmas = list(dict.fromkeys(h[0] for h in chosen if h[0] != n))
            if len(lemmas) > 1:
                def sg_gender(lm):
                    return {gg for ll, gg, nb in forms.get(lm, []) if ll == lm and nb == "s"}
                lemmas.sort(key=lambda lm: (g not in sg_gender(lm), n not in (lm + "s", lm + "es")))
                sing = lemmas[0]
            if sing == n and n.endswith("s"):
                # plural matched only by override, diminutive or a plural-looking headword
                # (pelotas, sillitas, papas): score the singular it is built on
                for cand in (n[:-1], n[:-2] if n.endswith("es") else ""):
                    if cand and (any(nb == "s" for _, _, nb in forms.get(cand, []))
                                 or diminutive(cand) or cand in over):
                        sing = cand; break
            r["noun_lemma"] = sing
        stressed = (L == "es" and sing in STRESSED_A and g == "F" and str(r["is_plural"]) == "0"
                    and r["category"] in ("article_def", "article_indef"))
        r["stressed_a"] = (1 if stressed else 0) if L == "es" else ""
        cf = r["child_form"]
        if stressed:
            r["expected_form"] = "el" if r["category"] == "article_def" else "un"
            ok = gender_of(cf) == "M"
            expected_g = "M"
        else:
            expected_g = g
            r["expected_form"] = cf if gender_of(cf) == g else pair.get(cf, "")
            ok = gender_of(cf) == g
        r["correct"] = 1 if ok else 0
        if not ok: r["error_direction"] = "M_for_F" if gender_of(cf) == "M" else "F_for_M"
        cue, sup = cue_support(sing, g, c2, c1)
        r["noun_cue"] = cue
        if sup is not None:
            r["cue_support"] = round(sup, 3)
            r["pred_class"] = "conforming" if sup >= a.hi else ("violating" if sup <= a.lo else "opaque")

    with open(a.out, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=COLUMNS); w.writeheader(); w.writerows(rows)

    os.makedirs(a.review_dir, exist_ok=True)
    pre = "FR" if L == "fr" else "SP"
    inc = [r for r in rows if str(r["excluded"]) != "1"]
    def dump(name, rs):
        with open(os.path.join(a.review_dir, f"{pre}_{name}.csv"), "w", newline="", encoding="utf-8") as f:
            w = csv.DictWriter(f, fieldnames=COLUMNS); w.writeheader(); w.writerows(rs)
    dump("review_errors", [r for r in inc if str(r["correct"]) == "0"])
    e6 = [r for r in rows if r["exclusion_code"] == "E6"]
    cnt6 = Counter(r["noun"].lower() for r in e6)
    dump("review_E6", sorted(e6, key=lambda r: -cnt6[r["noun"].lower()]))
    cn = Counter(r["noun_lemma"] for r in inc)
    err = Counter(r["noun_lemma"] for r in inc if str(r["correct"]) == "0")
    gl = {r["noun_lemma"]: (r["noun_gender"], r["pred_class"]) for r in inc}
    with open(os.path.join(a.review_dir, f"{pre}_review_top_nouns.csv"), "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f); w.writerow(["noun_lemma", "noun_gender", "pred_class", "tokens", "errors"])
        for nl, c in cn.most_common(50): w.writerow([nl, gl[nl][0], gl[nl][1], c, err[nl]])

    ex = Counter(r["exclusion_code"] for r in rows if str(r["excluded"]) == "1")
    print(f"{len(rows)} rows -> {a.out}\nanalyzed: {len(inc)}  errors: {sum(err.values())}  excluded: {dict(ex)}")

if __name__ == "__main__":
    main()
