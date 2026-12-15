# 4. Results

## 4.1 Overview

After exclusions, the analysis included:

- **Spanish:** 16,184 determiner + noun tokens from 66 children, with 1,046 noun types.
- **French:** 25,595 tokens from 176 children, with 1,261 noun types.

All tokens fall between 14.36 and 49.56 months. Gender errors were rare in both languages:

- **Spanish:** 80 errors, 99.5% correct.
- **French:** 248 errors, 99.0% correct.

Because errors are so rare, every model below is a mixed-effects logistic regression with random intercepts for child and noun. Effects are reported as odds ratios (ORs) of a correct response, with 95% confidence intervals and likelihood-ratio tests (LRTs).

## 4.2 H1: Accuracy by language and age

Accuracy rose with age in both languages (Figure 1).

- **French:** from 96.4% at 1;00–1;11 to 99.8% at 4;00–4;05.
- **Spanish:** from 98.3% to 99.7% over the same ages.

Age had a strong effect: each additional year multiplied the odds of a correct determiner by 2.93 (95% CI 2.15–4.00, p < .001).

Once age and the differences between children and nouns were controlled, the overall difference between the languages was not reliable:

- **Language:** OR = 0.96 (0.19–4.74), LRT χ²(1) = 0.02, p = .88.
- **Language × age:** χ²(1) = 4.59, p = .032; OR = 2.44 (1.15–5.16).

The interaction means French children improved faster with age. They started out less accurate than Spanish children and had reached the Spanish level by about age 4.

H1 is therefore partly supported. Spanish children were more accurate at the youngest ages, but not across the whole age range.

## 4.3 H2: Pattern-conforming vs. pattern-violating nouns

Table 2 shows accuracy by predictability class.

|         | Conforming        | Opaque             | Violating        |
| ------- | ----------------- | ------------------ | ---------------- |
| Spanish | 99.6% (52/13,315) | 99.5% (9/1,882)    | 99.5% (4/837)    |
| French  | 99.3% (85/11,555) | 99.0% (117/11,438) | 98.2% (46/2,602) |

_(Cell entries: % correct, with errors / tokens in parentheses.)_

Spanish stressed-a nouns (_el agua_) were left out because their article does not show their gender. There were 150 such tokens, and children were less accurate on them: 15 errors, 90.0% correct.

In the mixed model, violating nouns were not reliably harder than conforming nouns:

- **Main effect of violating:** LRT χ²(1) = 1.80, p = .18.
- **Language × violating:** χ²(1) = 1.78, p = .18.
- **Within each language:**
  - Spanish: OR = 1.16 (0.08–16.1), p = .91.
  - French: OR = 0.22 (0.02–2.42), p = .22.

The same pattern held with the predictability cut-offs moved to 0.70/0.30 (interaction p = .44) and to 0.90/0.10 (p = .21).

The wide intervals arise because predictability is a property of the noun, and a small number of nouns account for many of the errors. As a check, we modelled each noun's error count directly (a quasibinomial model at the noun level):

- **French:** violating nouns had more than twice the error rate of conforming nouns, error OR = 2.43 (1.34–4.41), p = .004.
- **Spanish:** no difference, error OR = 1.22 (0.23–6.59), p = .81.
- **Language difference in this effect:** not significant (F test p = .42).

The distribution of errors does not support the predicted contrast between the languages:

- **Violating nouns:** they drew 4 of Spanish children's 65 errors (6%), which is about their share of tokens (5%). In French they drew 46 of 248 errors (19%), almost twice their share of tokens (10%).
- **Concentration on a few nouns:** in both languages, the ten most error-prone nouns produced about a third of all errors (Spanish 35%, French 31%) while making up only 11% of tokens.

Errors were therefore concentrated on a small set of nouns in both languages, and not specifically on pattern-violating nouns in Spanish. H2 is not supported. If anything, violating nouns cost French children more than Spanish children.

## 4.4 H3: Gender predictability as a continuous measure

Across both languages, a noun's predictability (cue_support) did not reliably predict token-level accuracy:

- **Both languages:** OR = 1.07 per 10 points of cue_support (0.90–1.27), LRT χ²(1) = 1.52, p = .22.
- **Spanish:** OR = 1.00 (0.78–1.27), p = .99.
- **French:** OR = 1.13 (0.91–1.40), p = .27.
- **Language × cue_support:** χ²(1) = 0.33, p = .57.

Figure 3 shows no consistent upward trend from the least to the most predictable endings.

Some analyses point weakly the predicted way:

- **Noun level:** the error rate fell as cue_support rose, error OR = 0.94 per 10 points (0.88–0.99), p = .023.
- **Nouns produced at least five times:** the token-level effect reached significance, OR = 1.08 (1.00–1.16), p = .032.
- **Spanish plurals left out:** OR = 1.12 (0.92–1.37), LRT p = .041.

H3 therefore receives at most weak support. The predicted effect is in the right direction, but it is small, and it becomes reliable only when nouns rather than individual tokens are the unit, when rare nouns are removed, or when Spanish plurals are left out.

## Figure captions

- **Figure 1.** Proportion of correct gender marking by age bin and language, with 95% confidence intervals.
- **Figure 2.** Proportion of correct gender marking by predictability class (conforming, opaque, violating) and language, with 95% confidence intervals.
- **Figure 3.** Proportion of correct gender marking by cue_support band (width 0.1) and language. Point size shows the number of tokens; bars are 95% confidence intervals.
