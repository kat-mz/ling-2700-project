# Gender Assignment Acquisition in French vs. Spanish (CHILDES)

LING 2700 group project. We compare how accurately French- and Spanish-speaking children mark
grammatical gender on determiners (*le/la*, *el/la*, *un/une*, *un/una*…), using child speech from
CHILDES.

## Research questions

- **H1.** Spanish-speaking children show higher gender agreement accuracy than French-speaking
  children of comparable ages.
- **H2.** Spanish errors are concentrated on pattern-violating nouns (*la mano*, *el día*);
  French errors are more widely distributed.
- **H3.** In both languages, a noun's error rate falls as its gender becomes more predictable
  from its ending.

## Data at a glance

| | Spanish | French |
|---|---|---|
| Corpora | FernAguado, PAIDUS-Spanish | MTLN, Palasis, Paris, Kern-French, Geneva |
| Children | 66 | 176 |
| Analyzed tokens | 16,184 | 25,595 |
| Errors | 80 (0.49%) | 248 (0.97%) |

- Age window: 14.36–49.56 months (1;02–4;01), the range covered by both languages.
- Koine (Spanish) is not used, because its children are bilingual Spanish–Galician.
- The CHILDES `.cha` transcripts are in `raw-data/transcripts/`.

## Repository layout

```
admin/                      Assignment guidelines and project proposal
codebook/Codebook.pdf       Coding rules: tokens, exclusion codes (E1–E8), columns, examples
data/
  clean/                    Final token files, one row per token. Use these for analysis
    SP_clean_Dec12.csv
    FR_clean_Dec12.csv
    archive/                Earlier versions (Dec 06)
  lexicons/                 Gold-standard noun genders (Lexique for French, Kaikki/Wiktionary for Spanish)
  overrides/                Hand corrections (see "How corrections work" below)
  archive/                  Earlier extraction and review files
  Data Cleaning Notes.pdf   Age window, counts by age bin, corrections, exclusion counts
analysis/
  scripts/cleaning/         Python pipeline that builds the clean files
  scripts/r-scripts/        R scripts for H1, H2 and H3
  outputs/h1/, h2/, h3/     Tables (.csv) and figures (.png/.pdf) from the R scripts
  archive_prioranalysis/    H1 outputs from the Dec 06 data, before the coding fixes
raw-data/transcripts/       CHILDES transcripts (french-transcripts/, spanish-transcripts/)
```

## Using the clean files

Each row in `data/clean/*_clean_Dec12.csv` is one determiner + noun token. The columns used most are:

- `correct` (1/0) and `error_direction` (M_for_F / F_for_M)
- `excluded` (1/0) and `exclusion_code` (E1–E8)
- `language`, `corpus`, `child`, `age_months`, `age_bin`
- `category` (article_def, article_indef, demonstrative, possessive)
- `noun_lemma`, `noun_gender`
- `cue_support` (0–1) and `pred_class` (conforming / violating / opaque), for H2 and H3
- `is_plural`, `stressed_a` (Spanish only)

Keep rows with `excluded == 0`. Use `corpus` + `child` together as the child ID.
All columns are defined in the codebook.

## Rebuilding the clean files

You only need this if transcripts, lexicons or corrections change. Use Python 3 and run from the
repository root. The commands below reproduce `SP_clean_Dec12.csv` exactly; for French, replace
`es`/`SP`/`spanish` with `fr`/`FR`/`french` and drop `--skip Koine`.

```bash
mkdir -p work
```

1. Extract the candidate tokens:
```bash
python3 analysis/scripts/cleaning/extract_tokens.py --lang es --root raw-data/transcripts/spanish-transcripts --skip Koine --min-age-months 14.36 --max-age-months 49.56 --out work/SP_candidates.csv
```

2. Add gold-standard gender, correctness and predictability:
```bash
python3 analysis/scripts/cleaning/fill_gold.py --lang es --in work/SP_candidates.csv --root raw-data/transcripts/spanish-transcripts --lex data/lexicons --overrides data/overrides/overrides_es.csv --out work/SP_filled.csv --review-dir work/review
```

3. Apply the hand corrections and write the clean file:
```bash
python3 analysis/scripts/cleaning/apply_corrections.py --lang es --in work/SP_filled.csv --corrections data/overrides/token_corrections.csv --lex data/lexicons --overrides data/overrides/overrides_es.csv --out data/clean/SP_clean_Dec12.csv
```

Give a new build a new date in its file name instead of overwriting an old one.

Keep the age window fixed: don't recompute it with `age_overlap.py`, because a few older
play partners would widen it.

### How corrections work

- **`data/overrides/overrides_es.csv` and `overrides_fr.csv`:** dictionary fixes by word form
  (M, F, or X = not a noun).
- **`data/overrides/token_corrections.csv`:** every correction from the data review, one rule per
  row with its reason. A rule applies either to one noun everywhere (`lemma`) or to one token
  (`token`, by `token_id`). Examples:
  - wrong dictionary gender (*moto* → F)
  - object pronoun + verb read as article + noun (*la pongo*, *je le pose*)
  - Basque words (*ama*)
  - uncertain transcriptions

Never edit the clean files by hand. Add a rule instead, so that every change is recorded with
its reason.

## Scripts

**Cleaning** (`analysis/scripts/cleaning/`, Python)

| Script | What it does |
|---|---|
| `extract_tokens.py` | Finds determiner + noun tokens spoken by every target child in the transcripts |
| `fill_gold.py` | Adds noun gender, correctness, error direction and predictability; marks imitation (E4), unknown nouns (E6) and ambiguous nouns (E7) |
| `apply_corrections.py` | Applies `token_corrections.csv` and writes the clean file |
| `age_overlap.py` | Finds the age range shared by both languages (used once to set the window) |
| `build_lexicons.py` | Builds `data/lexicons/` from OpenLexicon (French) and Kaikki (Spanish) |
| `summarize_tokens.py` | Tokens and children per age bin; exclusions by code |
| `error_counts.py` | Errors by language × age bin and language × predictability class |
| `reliability.py` | Makes and scores a second-coder reliability sample (not used in the final analysis) |

**Analysis** (`analysis/scripts/r-scripts/`, R)

| Script | Tests | Model |
|---|---|---|
| `h1_age_language.R` | H1: accuracy by language and age | correct ~ language × age |
| `h2_noun_predictability.R` | H2: conforming vs. violating nouns | correct ~ language × violating + age; noun-level check; cut-off sensitivity |
| `h3_predictability.R` | H3: gender predictability as a continuous measure | correct ~ language × cue_support + age; noun-level check; sensitivity checks |

All three scripts use the same settings:
- Rows with `excluded == 0` in the four determiner categories.
- The fixed age window, 14.36–49.56 months.
- Random intercepts for child and noun.
- Standard errors with `use.hessian = FALSE`, because errors are rare.

H2 and H3 leave out Spanish stressed-a nouns (*el agua*), whose article does not show their gender.

## Running the analysis (R)

The scripts need the `lme4` and `ggplot2` packages:
```r
install.packages(c("lme4", "ggplot2"))
```

Set the working directory to the repository root, then run each script:
```r
setwd("path/to/ling-2700-project")
source("analysis/scripts/r-scripts/h1_age_language.R")
source("analysis/scripts/r-scripts/h2_noun_predictability.R")
source("analysis/scripts/r-scripts/h3_predictability.R")
```

- Results go to `analysis/outputs/h1/`, `h2/` and `h3/`.
- Each script takes a few minutes.
- Convergence warnings are expected with errors this rare. The H3 result held across three optimizers.

## Team

- Kat & Esther: data cleaning, statistics, Methods
- Izzy: abstract and introduction
- Jihoon & Arisha: literature review, theoretical framework, discussion

## Sources

- **Transcripts:** CHILDES (MacWhinney, 2000), via TalkBank. Corpus citations are on each corpus's
  TalkBank page.
- **French noun genders:** Lexique 3 / 4, via OpenLexicon (New et al., 2004).
- **Spanish noun genders:** Wiktionary, via Kaikki.org (Ylonen, 2022).
