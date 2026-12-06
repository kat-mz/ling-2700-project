

## Differences from the codebook text (update the codebook/Methods)
- E4 imitation is applied automatically (previous adult utterance contains the same determiner + noun).
- `noun_lemma` is the singular form (French amie, not ami). French gender: Lexique3 genre, falling back to Lexique4 when blank.
  Spanish gender: Kaikki, ignoring regional/slang/colloquial entries and "person-sense" entries (pirata, pelota = toady).
- Manual overrides (`overrides/`): dominant-sense genders for homographs (livre, page, radio, pelota, pez, mar...), colors/adjectives as E2,
  compounds and a few missing nouns. Spanish diminutives (-ito/-ita) take the base noun's gender (noted in `notes`).
- Nouns beginning with 0 (CHAT omitted word) and runs like xxxx are E3.
- Output files are not hand-reviewed unless the team did the review in `review/` (errors, unmatched nouns, top-50 nouns).
  `scripts/reliability.py` makes the second-coder sheet and computes percent agreement and Cohen's kappa.
