# H3: across both languages, does a noun's error rate fall as its gender becomes
# more predictable from its ending?
# Predictability = cue_support: the share of dictionary nouns with the same ending
# that have this noun's gender (codebook, Section 8). It is used here as a
# continuous predictor, not in classes as in H2.
#
# Same data preparation as h1_age_language.R and h2: excluded == 0, the four
# determiner categories, fixed age window 14.36-49.56 months, child and noun
# random effects. Spanish stressed-a nouns (el agua) are left out, as in H2:
# their article does not follow their gender.
#
# Run from the repository root (setwd() there first).
# Output: analysis/outputs/h3/
# setwd("your/repo/folder")
suppressPackageStartupMessages({
  library(lme4)
  library(ggplot2)
})

out <- "analysis/outputs/h3"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
op <- function(f) file.path(out, f)

# ---- formatting --------------------------------------------------------------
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

# ---- data --------------------------------------------------------------------
fr <- read.csv("data/clean/FR_clean_Dec12.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
sp <- read.csv("data/clean/SP_clean_Dec12.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
stopifnot(identical(names(fr), names(sp)))
raw <- rbind(fr, sp)

primary <- c("article_def", "article_indef", "demonstrative", "possessive")
keep <- raw$excluded == 0 & raw$category %in% primary & !is.na(raw$correct)
d <- raw[keep, ]
d <- d[d$age_months >= 14.36 & d$age_months <= 49.56, ]   # fixed window (cleaning notes)
d <- d[!(d$stressed_a %in% 1), ]                           # stressed-a nouns out, as in H2
stopifnot(!anyNA(d$cue_support))

d$language <- factor(d$language, levels = c("SP", "FR"))   # Spanish is the reference
d$child_id <- paste(d$language, d$corpus, d$child, sep = "_")
d$noun_id  <- paste(d$language, d$noun_lemma, sep = "_")
d$age_c    <- (d$age_months - 36) / 12                     # years from 3;00
# cue_support centred at 0.5 and scaled so that 1 unit = 10 percentage points:
# the odds ratio for cue is the change per 10 points more predictable
d$cue10    <- (d$cue_support - 0.5) * 10

cat("Tokens:", fnum(sum(d$language == "SP")), "Spanish,", fnum(sum(d$language == "FR")),
    "French (stressed-a nouns removed:", sum(raw$stressed_a %in% 1 & keep), ")\n")

# ---- descriptive: accuracy by cue_support band ------------------------------
d$band <- cut(d$cue_support, breaks = seq(0, 1, 0.1), include.lowest = TRUE,
              labels = sprintf("%.1f-%.1f", seq(0, 0.9, 0.1), seq(0.1, 1, 0.1)))
cells <- split(d, list(d$language, d$band), drop = TRUE)
by_band <- do.call(rbind, lapply(cells, function(x) {
  data.frame(language = as.character(x$language[1]), band = as.character(x$band[1]),
             mid = mean(x$cue_support), tokens = nrow(x), errors = sum(x$correct == 0),
             accuracy = mean(x$correct), nouns = length(unique(x$noun_id)),
             children = length(unique(x$child_id)))
}))
by_band <- by_band[order(by_band$language != "SP", by_band$band), ]
rownames(by_band) <- NULL
by_band$se    <- sqrt(by_band$accuracy * (1 - by_band$accuracy) / by_band$tokens)
by_band$ci_lo <- pmax(0, by_band$accuracy - 1.96 * by_band$se)
by_band$ci_hi <- pmin(1, by_band$accuracy + 1.96 * by_band$se)
cat("\nAccuracy by cue_support band:\n")
print(by_band, digits = 3)
write.csv(by_band, op("h3_accuracy_by_cue_band.csv"), row.names = FALSE)

# ---- models ------------------------------------------------------------------
ctrl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))

# A larger model can never fit worse than a model nested inside it. If the optimizer
# stops early and it does (this happens with lme4 2.0 on data with so few errors),
# refit the larger model starting from the smaller model's estimates.
refit_from <- function(big, small, data) {
  if (as.numeric(logLik(big)) >= as.numeric(logLik(small)) - 1e-4) return(big)
  X  <- colnames(getME(big, "X"))
  b0 <- setNames(rep(0, length(X)), X)
  b0[names(fixef(small))] <- fixef(small)
  best <- big
  for (o in c("bobyqa", "Nelder_Mead", "nloptwrap")) {
    m <- tryCatch(suppressWarnings(
      glmer(formula(big), data = data, family = binomial,
            control = glmerControl(optimizer = o, optCtrl = list(maxfun = 2e5)),
            start = list(theta = getME(small, "theta"), fixef = unname(b0)))),
      error = function(e) NULL)
    if (!is.null(m) && as.numeric(logLik(m)) > as.numeric(logLik(best))) best <- m
    if (as.numeric(logLik(best)) >= as.numeric(logLik(small)) - 1e-4) break
  }
  if (as.numeric(logLik(best)) < as.numeric(logLik(small)) - 1e-4)
    warning("larger model still fits worse than the smaller one; its LRT p-value is not usable")
  best
}
# Likelihood ratio test between two nested models
lrt <- function(small, big, names = c("smaller", "larger")) {
  ll <- c(as.numeric(logLik(small)), as.numeric(logLik(big)))
  df <- c(attr(logLik(small), "df"), attr(logLik(big), "df"))
  chisq <- max(0, 2 * (ll[2] - ll[1]))
  data.frame(model = names, npar = df, logLik = ll, Chisq = c(NA, chisq),
             Df = c(NA, diff(df)),
             "Pr(>Chisq)" = c(NA, pchisq(chisq, diff(df), lower.tail = FALSE)),
             check.names = FALSE)
}

# Standard errors from the RX matrix (use.hessian = FALSE), as in H1 and H2
or_table <- function(m) {
  b  <- fixef(m)
  se <- sqrt(diag(as.matrix(suppressWarnings(vcov(m, use.hessian = FALSE)))))
  data.frame(term = names(b), estimate = b, se = se, z = b / se,
             p = 2 * pnorm(-abs(b / se)),
             OR = exp(b), OR_lo = exp(b - 1.96 * se), OR_hi = exp(b + 1.96 * se),
             row.names = NULL)
}

m_base <- glmer(correct ~ language + age_c + (1 | child_id) + (1 | noun_id),
                data = d, family = binomial, control = ctrl)
m_add  <- glmer(correct ~ language + cue10 + age_c + (1 | child_id) + (1 | noun_id),
                data = d, family = binomial, control = ctrl)
m_add  <- refit_from(m_add, m_base, d)
m_int  <- glmer(correct ~ language * cue10 + age_c + (1 | child_id) + (1 | noun_id),
                data = d, family = binomial, control = ctrl)
m_int  <- refit_from(m_int, m_add, d)

print(summary(m_int), correlation = FALSE)
lrt_cue <- lrt(m_base, m_add, c("m_base", "m_add"))   # H3: does predictability matter, across languages?
lrt_int <- lrt(m_add, m_int, c("m_add", "m_int"))   # does its effect differ between the languages?
cat("\nLRT, effect of cue_support (both languages):\n"); print(lrt_cue)
cat("\nLRT, language x cue_support interaction:\n");     print(lrt_int)

tab_add <- or_table(m_add)
tab_int <- or_table(m_int)
cat("\nOdds ratios, main-effects model (cue10 = per 10 points of cue_support):\n")
print(tab_add, digits = 3)
cat("\nOdds ratios, interaction model:\n")
print(tab_int, digits = 3)

# Slope of cue_support within each language (OR > 1: more predictable, more accurate)
b <- fixef(m_int)
V <- as.matrix(suppressWarnings(vcov(m_int, use.hessian = FALSE)))
within <- do.call(rbind, lapply(c("SP", "FR"), function(l) {
  L <- setNames(rep(0, length(b)), names(b))
  L["cue10"] <- 1
  if (l == "FR") L["languageFR:cue10"] <- 1
  est <- sum(L * b); se <- sqrt(drop(t(L) %*% V %*% L))
  data.frame(language = l, OR_per_10pts = exp(est), OR_lo = exp(est - 1.96 * se),
             OR_hi = exp(est + 1.96 * se), p = 2 * pnorm(-abs(est / se)))
}))
cat("\nEffect of 10 points more cue_support, within each language:\n")
print(within, digits = 3)

write.csv(tab_add, op("h3_odds_ratios_additive.csv"), row.names = FALSE)
write.csv(tab_int, op("h3_odds_ratios_interaction.csv"), row.names = FALSE)
write.csv(lrt_cue, op("h3_lrt_cue_support.csv"), row.names = FALSE)
write.csv(lrt_int, op("h3_lrt_interaction.csv"), row.names = FALSE)
write.csv(within, op("h3_cue_within_language.csv"), row.names = FALSE)

# ---- noun-level check --------------------------------------------------------
# H3 is stated about nouns, so also model each noun's errors out of its tokens.
# Quasibinomial: nouns with more tokens count more, and extra variation between
# nouns widens the standard errors. Outcome = error, so OR < 1 means fewer errors.
noun <- aggregate(cbind(errors = 1 - correct, tokens = 1) ~ language + noun_id + cue_support,
                  data = d, FUN = sum)
noun$cue10 <- (noun$cue_support - 0.5) * 10
m_noun_add <- glm(cbind(errors, tokens - errors) ~ language + cue10,
                  data = noun, family = quasibinomial)
m_noun_int <- glm(cbind(errors, tokens - errors) ~ language * cue10,
                  data = noun, family = quasibinomial)
noun_or <- data.frame(term = names(coef(m_noun_add)), error_OR = exp(coef(m_noun_add)),
                      OR_lo = exp(coef(m_noun_add) - 1.96 * sqrt(diag(vcov(m_noun_add)))),
                      OR_hi = exp(coef(m_noun_add) + 1.96 * sqrt(diag(vcov(m_noun_add)))),
                      p = summary(m_noun_add)$coefficients[, 4], row.names = NULL)
noun_ftest <- anova(m_noun_add, m_noun_int, test = "F")
cat("\nNoun-level model (outcome = error; error_OR < 1 means fewer errors):\n")
print(noun_or, digits = 3)
cat("\nNoun level, language x cue_support F test:\n"); print(noun_ftest)
write.csv(noun_or, op("h3_noun_level_odds_ratios.csv"), row.names = FALSE)

# ---- sensitivity checks ------------------------------------------------------
# (1) without Spanish plurals; (2) without nouns used fewer than 5 times
refit <- function(dat, label) {
  mb <- glmer(formula(m_base), data = dat, family = binomial, control = ctrl)
  ma <- glmer(formula(m_add), data = dat, family = binomial, control = ctrl)
  ma <- refit_from(ma, mb, dat)
  mi <- glmer(formula(m_int), data = dat, family = binomial, control = ctrl)
  mi <- refit_from(mi, ma, dat)
  t <- or_table(ma)
  data.frame(check = label, tokens = nrow(dat),
             cue_OR = t$OR[t$term == "cue10"], cue_lo = t$OR_lo[t$term == "cue10"],
             cue_hi = t$OR_hi[t$term == "cue10"],
             lrt_cue_p = lrt(mb, ma)$`Pr(>Chisq)`[2],
             lrt_int_p = lrt(ma, mi)$`Pr(>Chisq)`[2])
}
ntok <- table(d$noun_id)
sens <- rbind(
  data.frame(check = "main analysis", tokens = nrow(d),
             cue_OR = tab_add$OR[tab_add$term == "cue10"],
             cue_lo = tab_add$OR_lo[tab_add$term == "cue10"],
             cue_hi = tab_add$OR_hi[tab_add$term == "cue10"],
             lrt_cue_p = lrt_cue$`Pr(>Chisq)`[2], lrt_int_p = lrt_int$`Pr(>Chisq)`[2]),
  refit(d[!(d$is_plural %in% 1), ], "no Spanish plurals"),
  refit(d[d$noun_id %in% names(ntok)[ntok >= 5], ], "nouns with 5+ tokens"))
cat("\nSensitivity checks:\n")
print(sens, digits = 3)
write.csv(sens, op("h3_sensitivity.csv"), row.names = FALSE)

# ---- figure ------------------------------------------------------------------
# Observed accuracy in each 0.1-wide cue_support band, with 95% confidence intervals
# (point size = tokens). Model lines are not drawn: a prediction for an "average"
# child and noun sits near 100%, above every point, because most children and nouns
# make no errors at all. The model results are in the tables.
lab <- function(x) factor(ifelse(x == "SP", "Spanish", "French"), levels = c("Spanish", "French"))
by_band$lang_label <- lab(by_band$language)
p <- ggplot(by_band, aes(mid, accuracy, colour = lang_label)) +
  geom_line(linewidth = 0.3, alpha = 0.5) +
  geom_linerange(aes(ymin = ci_lo, ymax = ci_hi), alpha = 0.6) +
  geom_point(aes(size = tokens), alpha = 0.8) +
  scale_colour_manual(values = lang_cols) +
  scale_size_area(max_size = 3.5, guide = "none") +
  labs(x = "Gender predictability of the noun's ending (cue_support)",
       y = "Proportion with correct gender", colour = NULL) +
  theme_paper
print(p)
ggsave(op("h3_accuracy_by_cue_support.png"), p, width = 6.5, height = 3.2, dpi = 300)
ggsave(op("h3_accuracy_by_cue_support.pdf"), p, width = 6.5, height = 3.2)

# ---- summary -----------------------------------------------------------------
w <- tab_add[tab_add$term == "cue10", ]
cat("\nTokens:", fnum(nrow(d)), "(", fnum(sum(d$correct == 0)), "errors )\n")
cat("cue_support, both languages: OR per 10 points =", or_ci(w$OR, w$OR_lo, w$OR_hi),
    "; LRT chi2(1) =", f2(lrt_cue$Chisq[2]), ", p =", fmt_p(lrt_cue$`Pr(>Chisq)`[2]), "\n")
for (l in c("SP", "FR")) {
  x <- within[within$language == l, ]
  cat(ifelse(l == "SP", "Spanish", "French"), "OR per 10 points =",
      or_ci(x$OR_per_10pts, x$OR_lo, x$OR_hi), ", p =", fmt_p(x$p), "\n")
}
cat("Language x cue_support LRT chi2(1) =", f2(lrt_int$Chisq[2]),
    ", p =", fmt_p(lrt_int$`Pr(>Chisq)`[2]), "\n")
x <- noun_or[noun_or$term == "cue10", ]
cat("Noun level: error OR per 10 points =", or_ci(x$error_OR, x$OR_lo, x$OR_hi),
    ", p =", fmt_p(x$p), "\n")
