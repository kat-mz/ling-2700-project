#!/usr/bin/env python3
"""
Extract candidate gender-agreement tokens from CHILDES .cha files (primary tier only).

Usage:
  python3 extract_tokens.py --lang fr --root DIR --out FILE.csv [--min-age-months X] [--max-age-months Y]

Every row is a CANDIDATE; verify against the codebook.
"""
import argparse
import csv
import os
import re
import sys
from collections import defaultdict

DETS = {
    "fr": {
        "le": "article_def", "la": "article_def",
        "un": "article_indef", "une": "article_indef",
        "ce": "demonstrative", "cet": "demonstrative", "cette": "demonstrative",
        "mon": "possessive", "ma": "possessive",
        "ton": "possessive", "ta": "possessive",
        "son": "possessive", "sa": "possessive",
    },
    "es": {
        "el": "article_def", "la": "article_def",
        "un": "article_indef", "una": "article_indef",
        "este": "demonstrative", "esta": "demonstrative",
        "ese": "demonstrative", "esa": "demonstrative",
        "aquel": "demonstrative", "aquella": "demonstrative",
        "nuestro": "possessive", "nuestra": "possessive",
        "los": "article_def", "las": "article_def",
        "unos": "article_indef", "unas": "article_indef",
    },
}
SP_PLURAL = {"los", "las", "unos", "unas"}

# French vowel-initial (h excluded: h muet vs h aspire must be checked by hand)
FR_VOWELS = "aeiouàâäéèêëîïôöùûüœ"
FR_ELISION_DETS = {"mon", "ton", "son", "cet"}

# Prenominal adjectives: skipped so the NEXT word is the noun (le petit chat -> chat)
PRENOM_ADJ = {
    "fr": set("petit petite grand grande gros grosse beau bel belle nouveau nouvelle "
              "vieux vieil vieille bon bonne joli jolie autre même mauvais mauvaise "
              "gentil gentille jeune long longue seul seule premier première dernier dernière "
              "prochain prochaine meilleur meilleure super claire".split()),
    "es": set("otro otra otros otras pequeño pequeña pequeños pequeñas gran grande grandes "
              "buen buena buenos buenas mal mala nuevo nueva nuevos nuevas viejo vieja "
              "viejos viejas bonito bonita lindo linda mismo misma primer primera primero "
              "segundo segunda tercer tercero tercera último última".split()),
}
# Next word is clearly not a noun -> det is a pronoun/numeral/etc. (E9)
NOT_NOUN = {
    "fr": set("est a as ai fait fais veux veut peux peut met mets vois voit prends prend "
              "que qui qu là de du à au dans sur pas y en et ou je tu il elle on nous vous "
              "ils moi toi ça ca c se me te ne n deux trois quatre cinq six sept huit neuf dix".split()),
    "es": set("es está son hay que qué quién de del a al en y o no se me te lo le más mas "
              "uno dos tres cuatro cinco seis siete ocho nueve diez poco ya aquí allí ahí muy "
              "también pero con por para".split()),
}
UNINTEL = {"xxx", "yyy", "www"}

COLUMNS = [
    "token_id", "language", "corpus", "file", "child", "age_months", "age_bin",
    "line_number", "utterance", "category", "child_form", "noun", "noun_lemma",
    "noun_gender", "expected_form", "correct", "error_direction",
    "noun_cue", "cue_support", "pred_class", "stressed_a", "is_plural",
    "excluded", "exclusion_code", "notes",
]


def parse_age(s):
    """'2;06.15' -> 30.49 months (decimal, never floored). None if unparseable."""
    m = re.match(r"^\s*(\d+);(\d+)?(?:\.(\d+))?", s or "")
    if not m:
        return None
    return round(int(m.group(1)) * 12 + int(m.group(2) or 0) + int(m.group(3) or 0) / 30.4375, 2)


def age_bin(months):
    """6-month bins, e.g. 2;06-2;11."""
    if months is None:
        return "unknown"
    s = int(months // 6) * 6
    e = s + 5
    return f"{s // 12};{s % 12:02d}-{e // 12};{e % 12:02d}"


def read_cha(path):
    headers, utts, cur = [], [], None
    with open(path, encoding="utf-8", errors="replace") as f:
        for n, raw in enumerate(f, 1):
            line = raw.rstrip("\n")
            if line.startswith("@"):
                headers.append(line)
            elif line.startswith("*"):
                if cur:
                    utts.append(cur)
                m = re.match(r"^\*([A-Za-z0-9]+):\s*(.*)$", line)
                cur = [n, m.group(1), m.group(2)] if m else None
            elif line.startswith("%"):
                continue
            elif line.startswith("\t") or line.startswith(" "):
                if cur:
                    cur[2] += " " + line.strip()
        if cur:
            utts.append(cur)
    return headers, [tuple(u) for u in utts]


def child_info(headers, fname, corpus):
    """Age and name of the child coded CHI (kept for backward compatibility)."""
    kids = target_children(headers, fname, corpus)
    return kids.get("CHI", (None, kids and next(iter(kids.values()))[1] or corpus))


NOT_CHILD = {"Computer", "Toy"}


def corpus_and_file(dirpath, fn):
    """Corpus = the transcript's folder. Numbered sub-folders (Palasis/1, Palasis/2)
    hold files with the same names, so they become corpus Palasis, file 1/01-1b.cha."""
    corpus = os.path.basename(dirpath)
    if corpus.isdigit():
        return os.path.basename(os.path.dirname(dirpath)), f"{corpus}/{fn}"
    return corpus, fn


def target_children(headers, fname, corpus):
    """{speaker code: (age in months, name)} for every Target_Child in the file.

    Most transcripts code the child as CHI, but group recordings (Palasis, some
    FernAguado files) give each child its own code (MAS, ALJ...). CHI keeps the
    old naming (name from @Participants, else the file name); other children are
    named from @Participants, else by their code."""
    names, kids = {}, {}
    for h in headers:
        if h.startswith("@Participants:"):
            for part in h.split(":", 1)[1].split(","):
                w = part.split()
                if len(w) >= 2 and (w[-1] == "Target_Child" or w[0] == "CHI"):
                    names[w[0]] = w[1] if len(w) == 3 else ""
    for h in headers:
        if h.startswith("@ID:"):
            parts = h[4:].strip().split("|")
            if len(parts) > 7 and (parts[7].strip() == "Target_Child" or parts[2].strip() == "CHI"):
                kids[parts[2].strip()] = parse_age(parts[3])
    out = {}
    for code, age in kids.items():
        # a second "Target_Child" with no age, or with an adult age, is not a child
        # (e.g. the observer OBS in Paris, coded Target_Child with age 35;00)
        if code != "CHI" and (age is None or age > 96):   # no age, or an adult (> 8;0)
            continue
        if names.get(code, "") in NOT_CHILD:              # Paris: "Computer", "Toy"
            continue
        name = names.get(code, "")
        if code == "CHI":
            name = name or re.sub(r"\d+.*$", "", os.path.splitext(fname)[0]) or corpus
        else:
            name = name or code
        out[code] = (age, name)
    return out


def adj_key(tok):
    """Adjective lookup key: lower case, CHAT brackets and @-codes removed (p(e)tit -> petit)."""
    return re.sub(r"@\w+$", "", re.sub(r"[()]", "", tok.lower()))


def is_end(tok):
    """True for media time stamps (123_456), which mark the end of the utterance."""
    return bool(re.match(r"^\d+_\d+$", tok))


def tokenize(text):
    text = re.sub(r"\x15[^\x15]*\x15", " ", text)       # timing bullets
    text = re.sub(r"\[[^\]]*\]", " ", text)             # [: x] [/] [*] etc.
    text = re.sub(r"[<>]", " ", text)
    text = re.sub(r"&=\S+|&[-~+]?\S+", " ", text)       # gestures / fragments
    text = re.sub(r"[.!?,;:\"“”]+", " ", text)
    return [t for t in text.split() if re.search(r"\w", t)]


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--lang", choices=["fr", "es"], required=True)
    ap.add_argument("--root", required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("--min-age-months", type=float, default=None)
    ap.add_argument("--max-age-months", type=float, default=None)
    ap.add_argument("--skip", nargs="*", default=[],
                    help="corpus folders to leave out (e.g. Koine)")
    a = ap.parse_args()

    dets, adjs, nonnoun = DETS[a.lang], PRENOM_ADJ[a.lang], NOT_NOUN[a.lang]
    prefix = "FR" if a.lang == "fr" else "SP"
    n_tok = 0
    rows, counts, kids, ages, nfiles = [], defaultdict(
        int), defaultdict(set), defaultdict(list), 0

    for dirpath, _, files in os.walk(a.root):
        for fn in sorted(files):
            if not fn.endswith(".cha"):
                continue
            nfiles += 1
            parts = os.path.relpath(dirpath, a.root).split(os.sep)
            if any(p in a.skip for p in parts):
                nfiles -= 1
                continue
            corpus, fname = corpus_and_file(dirpath, fn)
            headers, utts = read_cha(os.path.join(dirpath, fn))
            targets = target_children(headers, fn, corpus)
            for code, (months, _) in targets.items():
                if months is not None and code == "CHI" or (months is not None and "CHI" not in targets):
                    ages[corpus].append(months)
            for ln, spk, text in utts:
                if spk not in targets:
                    continue
                months, child = targets[spk]
                # tokens outside the age window are counted but not written, so that
                # token IDs are the same with or without the window
                outside = months is not None and (
                    (a.min_age_months is not None and months < a.min_age_months) or
                    (a.max_age_months is not None and months > a.max_age_months))
                toks = tokenize(text)
                for i, tok in enumerate(toks[:-1]):
                    low = tok.lower()
                    if low not in dets:
                        continue
                    cat = dets[low]
                    j, skipped = i + 1, []
                    # skip prenominal adjectives; brackets are dropped first so that
                    # transcriptions such as p(e)tit or gran(de) match the list
                    while j < len(toks) and adj_key(toks[j]) in adjs:
                        skipped.append(toks[j])
                        j += 1
                    elliptical = bool(skipped) and (
                        j == len(toks) or is_end(toks[j]))
                    if elliptical:
                        j -= 1          # "un grand ." : keep the adjective, exclude below
                    noun = re.sub(r"@\w+$", "", toks[j])
                    nl = noun.lower()
                    # det followed by another det = repetition / false start -> not a token
                    if nl in dets and cat != "possessive" and dets[nl] != "possessive":
                        continue
                    n_tok += 1
                    if outside:
                        continue
                    excl, code, note = 0, "", []
                    if skipped:
                        note.append("adjective skipped: " + " ".join(skipped))
                    if elliptical:
                        excl, code = 1, "E2"
                        note.append(
                            "adjective with no noun after it (elliptical)")
                    elif nl in UNINTEL:
                        excl, code = 1, "E3"
                    elif nl in nonnoun:
                        excl, code = 1, "E2"
                        note.append("next word not a noun (pronoun/numeral?)")
                    elif a.lang == "fr" and low in FR_ELISION_DETS:
                        if nl[:1] in FR_VOWELS:
                            excl, code = 1, "E1"
                        elif nl[:1] == "h":
                            note.append(
                                "h-initial: check h muet (E1) vs h aspire (keep)")
                    if "(" in tok or "(" in noun or ")" in noun:
                        note.append(
                            "parentheses: check transcriber convention")
                    rows.append({
                        "token_id": f"{prefix}_{corpus}_{n_tok:05d}", "language": prefix,
                        "corpus": corpus, "file": fname, "child": child,
                        "age_months": months if months is not None else "",
                        "age_bin": age_bin(months), "line_number": ln, "utterance": text,
                        "category": cat, "child_form": low, "noun": noun,
                        "noun_lemma": "", "noun_gender": "", "expected_form": "", "correct": "",
                        "error_direction": "", "noun_cue": "", "cue_support": "", "pred_class": "",
                        "stressed_a": "", "is_plural": 1 if (a.lang == "es" and low in SP_PLURAL) else 0,
                        "excluded": excl, "exclusion_code": code, "notes": "; ".join(note),
                    })
                    counts[(corpus, age_bin(months))] += 1
                    kids[(corpus, age_bin(months))].add(child)

    with open(a.out, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=COLUMNS)
        w.writeheader()
        w.writerows(rows)

    print(
        f"\nRead {nfiles} .cha files -> {len(rows)} candidate tokens -> {a.out}\n")
    print("File ages per corpus (months, before any cap):")
    for c in sorted(ages):
        print(
            f"  {c:<20} min {min(ages[c]):.2f}  max {max(ages[c]):.2f}  files {len(ages[c])}")
    print(f"\n{'corpus':<20}{'age bin':<12}{'tokens':>8}{'children':>10}")
    for (c, b) in sorted(counts):
        print(f"{c:<20}{b:<12}{counts[(c, b)]:>8}{len(kids[(c, b)]):>10}")


if __name__ == "__main__":
    sys.exit(main())