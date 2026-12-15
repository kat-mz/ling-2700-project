# H2: are gender errors concentrated on nouns whose ending breaks the gender
# pattern, and does that differ between French and Spanish? 
# Part A compares pattern-conforming with pattern-violating nouns in a mixed-effects
# logistic regression; Part B describes how errors are spread across nouns.
# Run from the folder that holds FR_clean_Dec11.csv and SP_clean_Dec11.csv
# (setwd() there first). Output: outputs/h2_*.csv, outputs/h2_accuracy_by_pred_class.png/.pdf
setwd("C:/Users/Esther Appiah/Desktop/Ling 2700 Final Project")
suppressPackageStartupMessages({
  library(lme4)
  library(ggplot2)
})

dir.create("outputs", showWarnings = FALSE, recursive = TRUE)

# ---- formatting --------------------------------------------------------------
pct  <- function(x, d = 1) formatC(100 * x, format = "f", digits = d)
fnum <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")
f2   <- function(x) formatC(x, format = "f", digits = 2)
fmt_p <- function(p) {
  ifelse(p < 0.001, "<0.001", ifelse(p > 0.999, ">0.999", formatC(p, format = "f", digits = 3)))
}
or_ci <- function(est, lo, hi) sprintf("%s (%s, %s)", f2(est), f2(lo), f2(hi))

theme_paper <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), legend.position = "top",
        plot.margin = margin(4, 6, 4, 4))
lang_cols <- c("Spanish" = "#4C72B0", "French" = "#C44E52")

# ---- data (same preparation as h1_age_language.R) ----------------------------
fr  <- read.csv("FR_clean_Dec11.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
sp  <- read.csv("SP_clean_Dec11.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
stopifnot(identical(names(fr), names(sp)))
raw <- rbind(fr, sp)

primary <- c("article_def", "article_indef", "demonstrative", "possessive")
keep <- raw$excluded == 0 & raw$category %in% primary & !is.na(raw$correct)
d <- raw[keep, ]
d$language <- factor(d$language, levels = c("SP", "FR"))   # Spanish is the reference
d$child_id <- paste(d$language, d$corpus, d$child, sep = "_")
d$noun_id  <- paste(d$language, d$noun_lemma, sep = "_")

# Shared age window, computed as in H1
lo <- tapply(d$age_months, d$language, min)
hi <- tapply(d$age_months, d$language, max)
overlap <- c(max(lo), min(hi))
d <- d[d$age_months >= overlap[1] & d$age_months <= overlap[2], ]
d$age_c <- (d$age_months - 36) / 12
cat("Age window:", overlap[1], "to", overlap[2], "months;", fnum(nrow(d)), "tokens\n")

# Predictability class from the codebook (Section 8): conforming if cue_support >= 0.80,
# violating if <= 0.20, opaque in between. Recomputed from cue_support so the same
# function gives the sensitivity cutoffs.
stopifnot(!anyNA(d$cue_support))
pred_class <- function(cs, hi = 0.80, lo = 0.20) {
  factor(ifelse(cs >= hi, "conforming", ifelse(cs <= lo, "violating", "opaque")),
         levels = c("conforming", "opaque", "violating"))
}
d$pc <- pred_class(d$cue_support)
stopifnot(all(as.character(d$pc) == d$pred_class))   # matches the coded column

# ---- part A: accuracy by predictability class --------------------------------
cells <- split(d, list(d$language, d$pc), drop = TRUE)
by_pc <- do.call(rbind, lapply(cells, function(x) {
  data.frame(language = as.character(x$language[1]), pred_class = as.character(x$pc[1]),
             tokens = nrow(x), errors = sum(x$correct == 0), accuracy = mean(x$correct),
             nouns = length(unique(x$noun_id)), children = length(unique(x$child_id)))
}))
by_pc <- by_pc[order(by_pc$language != "SP", by_pc$pred_class), ]
rownames(by_pc) <- NULL
by_pc$se    <- sqrt(by_pc$accuracy * (1 - by_pc$accuracy) / by_pc$tokens)
by_pc$ci_lo <- pmax(0, by_pc$accuracy - 1.96 * by_pc$se)
by_pc$ci_hi <- pmin(1, by_pc$accuracy + 1.96 * by_pc$se)
cat("\nAccuracy by language and predictability class:\n")
print(by_pc)
write.csv(by_pc, "outputs/h2_accuracy_by_pred_class.csv", row.names = FALSE)

# ---- part A: models ----------------------------------------------------------
# H2 compares conforming with violating nouns; opaque nouns are reported in the table
# above but left out of the test (codebook, Section 8). Age is a covariate.
ctrl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))

# Standard errors from the RX matrix, as in H1, so every lme4 version agrees
or_table <- function(m) {
  b  <- fixef(m)
  se <- sqrt(diag(as.matrix(suppressWarnings(vcov(m, use.hessian = FALSE)))))
  data.frame(term = names(b), estimate = b, se = se, z = b / se,
             p = 2 * pnorm(-abs(b / se)),
             OR = exp(b), OR_lo = exp(b - 1.96 * se), OR_hi = exp(b + 1.96 * se),
             row.names = NULL)
}

# fit_h2(): main-effects and interaction models on conforming vs violating nouns,
# plus the effect of violating within each language
fit_h2 <- function(dat) {
  dat <- dat[dat$pc != "opaque", ]
  dat$violating <- as.integer(dat$pc == "violating")
  m_add <- glmer(correct ~ language + violating + age_c + (1 | child_id) + (1 | noun_id),
                 data = dat, family = binomial, control = ctrl)
  m_int <- glmer(correct ~ language * violating + age_c + (1 | child_id) + (1 | noun_id),
                 data = dat, family = binomial, control = ctrl)
  # Violating vs conforming within each language: Spanish is the coefficient on
  # violating; French adds the interaction
  b <- fixef(m_int)
  V <- as.matrix(suppressWarnings(vcov(m_int, use.hessian = FALSE)))
  within <- do.call(rbind, lapply(c("SP", "FR"), function(l) {
    L <- setNames(rep(0, length(b)), names(b))
    L["violating"] <- 1
    if (l == "FR") L["languageFR:violating"] <- 1
    est <- sum(L * b); se <- sqrt(drop(t(L) %*% V %*% L))
    data.frame(language = l, OR = exp(est), OR_lo = exp(est - 1.96 * se),
               OR_hi = exp(est + 1.96 * se), p = 2 * pnorm(-abs(est / se)))
  }))
  list(m_add = m_add, m_int = m_int, lrt = anova(m_add, m_int), within = within,
       n = nrow(dat), dat = dat)
}

h2 <- fit_h2(d)
print(summary(h2$m_int), correlation = FALSE)
cat("\nOdds ratios, interaction model:\n")
print(or_table(h2$m_int), digits = 3)
cat("\nOdds ratios, main-effects model:\n")
print(or_table(h2$m_add), digits = 3)
cat("\nLRT, language x predictability interaction:\n")
print(h2$lrt)
cat("\nViolating vs conforming nouns within each language (OR < 1 means more errors):\n")
print(h2$within, digits = 3)
# The Wald intervals above are very wide because violating is a property of the noun
# and the noun variance is large (a few nouns are almost never 'correct'). The
# likelihood ratio test for violating is more reliable here than the Wald test.
dat_cv <- h2$dat   # the same data object, which anova() requires
m_lang <- glmer(correct ~ language + age_c + (1 | child_id) + (1 | noun_id),
                data = dat_cv, family = binomial, control = ctrl)
# Likelihood ratio test by hand (anova() refuses models whose data argument is named
# differently, although the rows are the same)
chisq <- as.numeric(2 * (logLik(h2$m_add) - logLik(m_lang)))
lrt_viol <- data.frame(model = c("without violating", "with violating"),
                       logLik = c(logLik(m_lang), logLik(h2$m_add)),
                       Chisq = c(NA, chisq), Df = c(NA, 1),
                       "Pr(>Chisq)" = c(NA, pchisq(chisq, 1, lower.tail = FALSE)),
                       check.names = FALSE)
stopifnot(nobs(m_lang) == nobs(h2$m_add))
cat("\nLRT, main effect of violating vs conforming:\n")
print(lrt_viol)
write.csv(lrt_viol, "outputs/h2_lrt_violating.csv", row.names = FALSE)

# Noun-level check: each noun's error count out of its tokens, modeled with a
# quasibinomial GLM so that nouns with many tokens count more and extra variation
# between nouns widens the standard errors (no random effects needed)
noun_cv <- aggregate(cbind(errors = 1 - correct, tokens = 1) ~ language + noun_id + pc,
                     data = dat_cv, FUN = sum)
noun_cv$violating <- as.integer(noun_cv$pc == "violating")
m_noun <- glm(cbind(errors, tokens - errors) ~ language * violating,
              data = noun_cv, family = quasibinomial)
cat("\nNoun-level quasibinomial model (outcome = error, so OR > 1 means more errors):\n")
print(summary(m_noun))
noun_or <- data.frame(term = names(coef(m_noun)), OR = exp(coef(m_noun)),
                      OR_lo = exp(coef(m_noun) - 1.96 * sqrt(diag(vcov(m_noun)))),
                      OR_hi = exp(coef(m_noun) + 1.96 * sqrt(diag(vcov(m_noun)))),
                      p = summary(m_noun)$coefficients[, 4], row.names = NULL)
print(noun_or, digits = 3)
noun_ftest <- anova(glm(cbind(errors, tokens - errors) ~ language + violating,
                        data = noun_cv, family = quasibinomial), m_noun, test = "F")
print(noun_ftest)
write.csv(noun_or, "outputs/h2_noun_level_odds_ratios.csv", row.names = FALSE)

write.csv(or_table(h2$m_int), "outputs/h2_odds_ratios_interaction.csv", row.names = FALSE)
write.csv(or_table(h2$m_add), "outputs/h2_odds_ratios_additive.csv", row.names = FALSE)
write.csv(as.data.frame(h2$lrt), "outputs/h2_lrt_interaction.csv")
write.csv(h2$within, "outputs/h2_violating_within_language.csv", row.names = FALSE)

# ---- part A: sensitivity to the cutoffs --------------------------------------
# Codebook, Section 8: rerun at 0.70/0.30 and 0.90/0.10
sens <- list()
for (cut in list(c(0.70, 0.30), c(0.90, 0.10))) {
  ds <- d
  ds$pc <- pred_class(ds$cue_support, hi = cut[1], lo = cut[2])
  s <- fit_h2(ds)
  lab <- sprintf("%.2f/%.2f", cut[1], cut[2])
  sens[[lab]] <- data.frame(cutoffs = lab, language = s$within$language, OR = s$within$OR,
                            OR_lo = s$within$OR_lo, OR_hi = s$within$OR_hi, p = s$within$p,
                            lrt_chisq = s$lrt$Chisq[2], lrt_p = s$lrt$`Pr(>Chisq)`[2])
}
sens_tab <- rbind(data.frame(cutoffs = "0.80/0.20", language = h2$within$language,
                             OR = h2$within$OR, OR_lo = h2$within$OR_lo,
                             OR_hi = h2$within$OR_hi, p = h2$within$p,
                             lrt_chisq = h2$lrt$Chisq[2], lrt_p = h2$lrt$`Pr(>Chisq)`[2]),
                  do.call(rbind, sens))
rownames(sens_tab) <- NULL
cat("\nSensitivity to the predictability cutoffs:\n")
print(sens_tab, digits = 3)
write.csv(sens_tab, "outputs/h2_sensitivity_cutoffs.csv", row.names = FALSE)

# ---- part B: how errors are spread across nouns ------------------------------
noun_tab <- do.call(rbind, lapply(split(d, d$noun_id), function(x) {
  data.frame(language = as.character(x$language[1]), noun = x$noun_lemma[1],
             gender = x$noun_gender[1], pred_class = as.character(x$pc[1]),
             cue_support = x$cue_support[1], tokens = nrow(x),
             errors = sum(x$correct == 0), accuracy = mean(x$correct),
             children = length(unique(x$child_id)))
}))
rownames(noun_tab) <- NULL

# gini(): 0 if every noun has the same error count, near 1 if one noun has them all
gini <- function(x) {
  x <- sort(x); n <- length(x)
  sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x))
}
spread <- do.call(rbind, lapply(c("SP", "FR"), function(l) {
  x <- noun_tab[noun_tab$language == l, ]
  top10 <- head(sort(x$errors, decreasing = TRUE), 10)
  data.frame(language = l, nouns = nrow(x), nouns_with_error = sum(x$errors > 0),
             errors = sum(x$errors), top10_error_share = sum(top10) / sum(x$errors),
             top10_token_share = sum(x$tokens[order(-x$errors)][1:10]) / sum(x$tokens),
             gini_errors = gini(x$errors),
             # errors relative to use: Gini of the error rate among nouns with 10+ tokens
             gini_rate_10plus = gini(1 - x$accuracy[x$tokens >= 10]))
}))
cat("\nHow errors are spread across nouns:\n")
print(spread, digits = 3)
write.csv(spread, "outputs/h2_error_spread.csv", row.names = FALSE)

top_err <- noun_tab[order(noun_tab$language != "SP", -noun_tab$errors), ]
top_err <- do.call(rbind, lapply(split(top_err, top_err$language), head, 15))
cat("\nThe 15 nouns with the most errors in each language:\n")
print(top_err[, c("language", "noun", "gender", "pred_class", "tokens", "errors", "accuracy")],
      row.names = FALSE, digits = 3)
write.csv(noun_tab, "outputs/h2_noun_table.csv", row.names = FALSE)

# Spanish stressed-a nouns (el agua): the plan names them as an expected trouble spot
sa <- d[d$language == "SP" & d$stressed_a %in% 1, ]
cat("\nSpanish stressed-a nouns:", nrow(sa), "tokens,", sum(sa$correct == 0), "errors,",
    pct(mean(sa$correct)), "% correct\n")

# ---- check: tokens that look miscoded --------------------------------------
# Two routes onto the review list. (1) A noun with 5+ tokens and under 50% accuracy
# is more likely a coding problem than a real child error. (2) Some items are not
# nouns at all, or not determiner + noun, even where accuracy looks normal (autre
# is 72% correct). Each item gets a reason read from its utterances. Nothing is
# removed from the main analysis: the codebook (Sections 5 and 7) makes this a
# group decision, and H2 is refit without these items as a check only.
review_reasons <- data.frame(
  language = c(rep("FR", 13), rep("SP", 10)),
  noun = c("doudou", "fin", "bas", "haut", "plus", "autre", "pour",
           "lire", "pose", "tourne", "manger", "donner", "renne",
           "pongo", "dejo", "mira", "cierro", "era", "hemo", "he",
           "moto", "ama", "d\u00f3nde"),
  reason = c("coded F; standard French is le doudou (M)",
             "coded M; standard French is la fin (F)",
             "not a noun: la-bas transcribed as la bas",
             "not a noun: la-haut transcribed as la haut",
             "not a noun: superlative (la plus petite)",
             "not a noun: pronoun use (un autre, l'autre)",
             "preposition: la belongs to the next word (pour la ceinture)",
             "verb: le/la is an object pronoun (le lire)",
             "verb: le/la is an object pronoun (je le pose)",
             "verb: le/la is an object pronoun (tu me le tournes)",
             "verb: le/la is an object pronoun (la manger)",
             "verb: le/la is an object pronoun (la donner)",
             "few tokens; errors look like real child errors (une renne)",
             "verb: lo/la is an object pronoun (codebook E2)",
             "verb: lo/la is an object pronoun (codebook E2)",
             "verb: lo/la is an object pronoun (codebook E2)",
             "verb: lo/la is an object pronoun (codebook E2)",
             "verb: lo/la is an object pronoun (codebook E2)",
             "verb: la is an object pronoun (la hemos visto)",
             "verb: los/las is an object pronoun (los he sacado)",
             "coded M; standard Spanish is la moto (F)",
             "Basque word for mother in code-switched speech (la ama); coded stressed-a, so el is expected",
             "not a noun: la belongs to an earlier word (la otra donde)"),
  stringsAsFactors = FALSE)
stopifnot(!anyDuplicated(paste(review_reasons$language, review_reasons$noun)))

flag_low  <- noun_tab$tokens >= 5 & noun_tab$accuracy < 0.5
# A hand-listed item counts only while it still looks wrong in this file (under 90%
# correct). The Dec11 corrections fixed most of them, e.g. doudou is now coded M.
flag_hand <- paste(noun_tab$language, noun_tab$noun) %in%
  paste(review_reasons$language, review_reasons$noun) & noun_tab$accuracy < 0.9
suspect <- noun_tab[flag_low | flag_hand, ]
suspect$route  <- ifelse(flag_low[flag_low | flag_hand], "under 50% correct", "not a noun")
suspect$reason <- review_reasons$reason[match(paste(suspect$language, suspect$noun),
                                              paste(review_reasons$language, review_reasons$noun))]
# A noun caught only by the accuracy rule has no written reason yet: say so plainly
suspect$reason[is.na(suspect$reason)] <- "5+ tokens, under 50% correct; not yet checked"
suspect <- suspect[order(suspect$language, -suspect$errors), ]
cat("\nItems to review (5+ tokens under 50% correct, or not a noun):\n")
print(suspect[, c("language", "noun", "gender", "tokens", "errors", "accuracy", "reason")],
      row.names = FALSE, digits = 3)
cat("They hold", sum(suspect$errors), "of", sum(noun_tab$errors), "errors\n")
write.csv(suspect, "outputs/h2_nouns_to_review.csv", row.names = FALSE)

h2_clean <- fit_h2(d[!d$noun_id %in% paste(suspect$language, suspect$noun, sep = "_"), ])
cat("\nH2 without the nouns to review:\n")
print(h2_clean$within, digits = 3)
print(h2_clean$lrt)
write.csv(h2_clean$within, "outputs/h2_violating_within_language_no_review_nouns.csv",
          row.names = FALSE)

# ---- figure ------------------------------------------------------------------
by_pc$lang_label <- factor(ifelse(by_pc$language == "SP", "Spanish", "French"),
                           levels = c("Spanish", "French"))
by_pc$pred_class <- factor(by_pc$pred_class, levels = c("conforming", "opaque", "violating"))
p <- ggplot(by_pc, aes(pred_class, accuracy, colour = lang_label)) +
  geom_pointrange(aes(ymin = ci_lo, ymax = ci_hi), position = position_dodge(width = 0.4)) +
  scale_colour_manual(values = lang_cols) +
  labs(x = "Noun ending (predictability class)", y = "Proportion with correct gender",
       colour = NULL) +
  theme_paper
print(p)
ggsave("outputs/h2_accuracy_by_pred_class.png", p, width = 6.5, height = 3.2, dpi = 300)
ggsave("outputs/h2_accuracy_by_pred_class.pdf", p, width = 6.5, height = 3.2, device = cairo_pdf)

# ---- summary -----------------------------------------------------------------
for (l in c("SP", "FR")) {
  w <- h2$within[h2$within$language == l, ]
  cat(ifelse(l == "SP", "Spanish", "French"), "violating vs conforming OR:",
      or_ci(w$OR, w$OR_lo, w$OR_hi), ", p =", fmt_p(w$p), "\n")
}
cat("Language x predictability LRT chi2(1) =", f2(h2$lrt$Chisq[2]),
    ", p =", fmt_p(h2$lrt$`Pr(>Chisq)`[2]), "\n")
cat("Violating main effect LRT chi2(1) =", f2(lrt_viol$Chisq[2]),
    ", p =", fmt_p(lrt_viol$`Pr(>Chisq)`[2]), "\n")
for (l in c("SP", "FR")) {
  # error odds ratio for violating nouns within each language, noun-level model
  L <- c(0, 0, 1, as.numeric(l == "FR"))
  est <- sum(L * coef(m_noun)); se <- sqrt(drop(t(L) %*% vcov(m_noun) %*% L))
  cat("Noun level,", ifelse(l == "SP", "Spanish", "French"), "error OR violating vs conforming:",
      or_ci(exp(est), exp(est - 1.96 * se), exp(est + 1.96 * se)),
      ", p =", fmt_p(2 * pt(-abs(est / se), df = m_noun$df.residual)), "\n")
}
cat("Noun level language x violating F test p =", fmt_p(noun_ftest$`Pr(>F)`[2]), "\n")
