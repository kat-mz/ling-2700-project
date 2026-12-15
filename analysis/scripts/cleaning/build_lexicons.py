#!/usr/bin/env python3
"""
Build compact lexicons from OpenLexicon.xlsx (French) and Kaikki JSONL (Spanish).
  python3 build_lexicons.py --fr OpenLexicon.xlsx --es kaikki.jsonl --outdir DIR
Writes DIR/fr_forms.csv, DIR/es_forms.csv with columns: form, lemma, gender, number
  gender: M, F, or BOTH (ambiguous) ; number: s or p
"""
import argparse, csv, json, os
from collections import defaultdict
from openpyxl import load_workbook

def build_fr(path, out):
    ws = load_workbook(path, read_only=True).active
    it = ws.iter_rows(values_only=True); hdr = next(it); ix = {h: i for i, h in enumerate(hdr)}
    g = defaultdict(set)   # (form, lemma, number) -> genders
    for r in it:
        if r[ix["Lexique3__cgram"]] != "NOM": continue
        form, lemma = str(r[0]).lower(), str(r[ix["Lexique3__lemme"]]).lower()
        num = r[ix["Lexique3__nombre"]] or ("s" if form == lemma else "")
        gen = r[ix["Lexique3__genre"]]
        if gen not in ("m", "f"):                      # Lexique3 blank -> fall back to Lexique4
            g4 = r[ix["Lexique4__7_Genre"]]
            gen = g4 if g4 in ("m", "f") else ("both" if g4 == "e" else None)
        if gen: g[(form, lemma, num)].add(gen)
    with open(out, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f); w.writerow(["form", "lemma", "gender", "number"])
        for (form, lemma, num), s in sorted(g.items()):
            gen = "BOTH" if (len(s) > 1 or "both" in s) else s.pop().upper()
            w.writerow([form, lemma, gen, num])

def restricted(tags):
    bad = {"slang", "vulgar", "derogatory", "obsolete", "archaic", "rare", "dated", "historical",
           "offensive", "pejorative", "dialectal", "nonstandard", "uncommon", "colloquial",
           "informal", "jocular", "humorous", "ironic"}
    return any(t[:1].isupper() or t in bad for t in tags)   # capitalised tag = country/region

def build_es(path, out):
    ent = defaultdict(list)       # lemma -> [(genders, is_general)]
    pend = []                     # (lemma, forms list)
    skip = {"alternative", "obsolete", "archaic", "rare", "dialectal", "nonstandard", "misspelling",
            "pronunciation-spelling", "superseded", "dated", "uncommon"}
    for line in open(path, encoding="utf-8"):
        d = json.loads(line)
        if d.get("pos") != "noun": continue
        w = d["word"].lower()
        senses = d.get("senses", [])
        if senses and all("form-of" in (s.get("tags") or []) or "alt-of" in (s.get("tags") or []) for s in senses):
            continue
        gens = set()
        for h in d.get("head_templates", []):
            if h.get("name") != "es-noun": continue
            a = h.get("args", {}).get("1", "")
            base = a.split("<")[0]
            if base in ("m", "m-p"): gens.add("M")
            elif base in ("f", "f-p"): gens.add("F")
            elif base in ("mf", "mfbysense", "mfequiv", "m,f", "f,m", "gneut"): gens.add("BOTH")
        if not gens:
            for s in senses:
                t = s.get("tags") or []
                if "masculine" in t: gens.add("M")
                if "feminine" in t: gens.add("F")
        if not gens: continue
        general = any(not restricted(s.get("tags") or []) for s in senses) if senses else True
        ent[w].append((gens, general))
        pend.append((w, d.get("forms", []), general))
    lem = {}
    for w, lst in ent.items():
        use = [g for g, gen in lst if gen] or [g for g, _ in lst]
        singles = [g for g in use if g in ({"M"}, {"F"})]   # ignore "person-sense" M/F entries (pirata, pelota = toady)
        if singles: use = singles
        s = set().union(*use)
        lem[w] = "BOTH" if (len(s) > 1 or "BOTH" in s) else next(iter(s))
    rows = {(lm, lm, g, "s") for lm, g in lem.items()}
    for w, forms, general in pend:
        if not general: continue
        for fm in forms:
            tags, form = set(fm.get("tags", [])), (fm.get("form") or "").lower()
            if not form or " " in form or tags & skip: continue
            num = "p" if "plural" in tags else "s"
            if num == "s" and not ({"feminine", "masculine"} & tags): continue
            g = "F" if "feminine" in tags else ("M" if "masculine" in tags else lem[w])
            rows.add((form, w, g, num))
    with open(out, "w", newline="", encoding="utf-8") as f:
        wr = csv.writer(f); wr.writerow(["form", "lemma", "gender", "number"])
        for r in sorted(rows): wr.writerow(r)

ap = argparse.ArgumentParser()
ap.add_argument("--fr", required=True); ap.add_argument("--es", required=True); ap.add_argument("--outdir", required=True)
a = ap.parse_args(); os.makedirs(a.outdir, exist_ok=True)
build_fr(a.fr, os.path.join(a.outdir, "fr_forms.csv")); build_es(a.es, os.path.join(a.outdir, "es_forms.csv"))
print("wrote", a.outdir)
