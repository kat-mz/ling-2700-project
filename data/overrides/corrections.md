# Corrections to the Dec06 clean files (→ Dec11)

`token_corrections.csv` lists every change, each with a reason. `analysis/scripts/apply_corrections.py`
applies it to `data/clean/*_clean_Dec06.csv` and writes `*_clean_Dec11.csv`.

## What was wrong
- Wrong gender in the lexicon: SP *moto* (coded M), FR *doudou* (coded F), *fin* (coded M). FR *pilote* → E7.
- Basque words *ama/aita* were scored with the Spanish stressed-a rule → E8.
- Verbs after object pronouns read as article + noun (*la pongo*, *je le pose*) → E2.
- Other non-nouns: *une autre*, *un peu*, *la plus petite*, *la bas* (= là-bas), repeated *son [/] son* → E2.
- Proper names / made-up words (*la Pipi*, *titi@c*) → E6.
- Adjectives taken as the noun (*un p(e)tit poussin* coded as *petit*): now re-keyed to the real
  noun, or excluded (E2) if no noun follows (*un grand*, *la mía*).

Errors: Spanish 238 → 71 (1.67% → 0.51%), French 553 → 226 (2.82% → 1.21%).

Kept as real errors: SP *la arca*, *la asa*, *la hada* (marked [*] by the transcriber);
FR *une renne*, *un botte*, *un armoire*, *un épée*.
Not redone: the E4 imitation check for re-keyed tokens.