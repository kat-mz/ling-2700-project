#!/usr/bin/env python3
"""
Extract candidate gender-agreement tokens from CHILDES .cha files.

Optional:
    --max-age-months 72     drop children older than 6;0

What it does:
  * walks every .cha file under --root (all subfolders)
  * keeps only utterances by the child (speaker CHI)
  * finds each gender-marked determiner and takes the NEXT word as the candidate noun
  * pre-fills columns from the codebook; you fill in the rest by hand
  * prints a token count per corpus x age bin x child count (your pre-check)

Every row is a CANDIDATE. The next word is not always a noun (for example
French "le" can be a pronoun). You still verify each row against the codebook.
"""
import argparse, csv, os, re, sys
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
        # Spanish gendered plurals (flagged with plural_flag = 1)
        "los": "article_def", "las": "article_def",
        "unos": "article_indef", "unas": "article_indef",
    },
}
SP_PLURAL = {"los", "las", "unos", "unas"}
FR_ELISION_DETS = {"mon", "ton", "son", "cet"}   # codebook E1 when next word starts with a vowel
VOWELS = "aeiouyhàâäéèêëîïôöùûüœ"

COLUMNS = [
    "token_id", "language", "corpus", "file", "child_id", "age_months", "age_bin",
    "line_number", "utterance", "category", "child_form", "noun", "noun_lemma",
    "gold_gender", "gold_source", "expected_form", "correct", "error_type",
    "noun_ending", "predictable", "plural_flag", "self_corrected",
    "excluded", "exclusion_code", "coder", "notes",
]

def parse_age(age_str):
    """'1;09.28' -> months (floor). Returns None if unparseable."""
    m = re.match(r"^\s*(\d+);(\d+)?(?:\.(\d+))?", age_str or "")
    if not m:
        return None
    return int(m.group(1)) * 12 + int(m.group(2) or 0)

def age_bin(months):
    if months is None: return "unknown"
    if months < 30: return "<2;6"
    if months < 36: return "2;6-2;11"
    if months < 42: return "3;0-3;5"
    if months < 48: return "3;6-3;11"
    if months < 60: return "4;0-4;11"
    return "5;0+"

def read_cha(path):
    """Return (header_lines, [(line_number, speaker, text), ...])."""
    headers, utts = [], []
    cur = None
    with open(path, encoding="utf-8", errors="replace") as f:
        for n, raw in enumerate(f, 1):
            line = raw.rstrip("\n")
            if line.startswith("@"):
                headers.append(line)
            elif line.startswith("*"):
                if cur: utts.append(cur)
                m = re.match(r"^\*([A-Za-z0-9]+):\s*(.*)$", line)
                cur = [n, m.group(1), m.group(2)] if m else None
            elif line.startswith("%"):
                continue                      # dependent tier
            elif line.startswith("\t") or line.startswith(" "):
                if cur: cur[2] += " " + line.strip()   # continuation line
        if cur: utts.append(cur)
    return headers, [tuple(u) for u in utts]

def child_info(headers, fname, corpus):
    age, name = None, ""
    for h in headers:
        if h.startswith("@ID:") and "|CHI|" in h:
            parts = h[4:].strip().split("|")
            if len(parts) > 3: age = parse_age(parts[3])
        if h.startswith("@Participants:"):
            m = re.search(r"CHI\s+(\S+)\s+(?:Target_Child|Child)", h)
            if m and m.group(1) not in ("Target_Child", "Child"): name = m.group(1)
    if not name:
        stem = re.sub(r"\d+.*$", "", os.path.splitext(fname)[0])  # clemence42 -> clemence
        name = stem or corpus
    return age, name

def tokenize(text):
    text = re.sub(r"\x15[^\x15]*\x15", " ", text)       # timing bullets
    text = re.sub(r"\[[^\]]*\]", " ", text)             # [: x] [/] etc.
    text = re.sub(r"[<>]", " ", text)
    text = re.sub(r"&=\S+|&[-~+]?\S+", " ", text)       # gestures / fragments
    text = re.sub(r"[.!?,;:\"“”]+", " ", text)
    return text.split()

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--lang", choices=["fr", "es"], required=True)
    ap.add_argument("--root", required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("--max-age-months", type=int, default=None)
    a = ap.parse_args()

    dets = DETS[a.lang]
    prefix = "FR" if a.lang == "fr" else "SP"
    rows, counts, kids = [], defaultdict(int), defaultdict(set)
    nfiles = 0

    for dirpath, _, files in os.walk(a.root):
        for fn in sorted(files):
            if not fn.endswith(".cha"): continue
            nfiles += 1
            path = os.path.join(dirpath, fn)
            corpus = os.path.basename(dirpath)
            headers, utts = read_cha(path)
            months, child = child_info(headers, fn, corpus)
            if a.max_age_months is not None and months is not None and months > a.max_age_months:
                continue
            for ln, spk, text in utts:
                if spk != "CHI": continue
                toks = tokenize(text)
                for i, tok in enumerate(toks[:-1]):
                    low = tok.lower()
                    if low not in dets: continue
                    noun = toks[i + 1]
                    excl, code, note = 0, "", []
                    if re.search(r"\b(xxx|yyy|www)\b", text): excl, code = 1, "E3"
                    if "(" in tok or "(" in noun or ")" in noun:
                        note.append("parentheses: check transcriber convention")
                    if a.lang == "fr" and low in FR_ELISION_DETS and noun[:1].lower() in VOWELS:
                        excl, code = 1, "E1"
                    rid = f"{prefix}_{len(rows) + 1:05d}"
                    rows.append({
                        "token_id": rid, "language": prefix, "corpus": corpus, "file": fn,
                        "child_id": child, "age_months": months if months is not None else "",
                        "age_bin": age_bin(months), "line_number": ln, "utterance": text,
                        "category": dets[low], "child_form": low, "noun": noun,
                        "noun_lemma": "", "gold_gender": "", "gold_source": "",
                        "expected_form": "", "correct": "", "error_type": "",
                        "noun_ending": noun[-1:].lower(), "predictable": "",
                        "plural_flag": 1 if (a.lang == "es" and low in SP_PLURAL) else 0,
                        "self_corrected": "", "excluded": excl, "exclusion_code": code,
                        "coder": "", "notes": "; ".join(note),
                    })
                    counts[(corpus, age_bin(months))] += 1
                    kids[(corpus, age_bin(months))].add(child)

    with open(a.out, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=COLUMNS)
        w.writeheader(); w.writerows(rows)

    print(f"\nRead {nfiles} .cha files -> {len(rows)} candidate tokens -> {a.out}\n")
    print(f"{'corpus':<20}{'age bin':<12}{'tokens':>8}{'children':>10}")
    for (c, b) in sorted(counts):
        print(f"{c:<20}{b:<12}{counts[(c, b)]:>8}{len(kids[(c, b)]):>10}")

if __name__ == "__main__":
    sys.exit(main())
