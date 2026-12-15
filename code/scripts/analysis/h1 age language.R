# H3: does a noun's error rate fall as its ending becomes a more reliable cue to its
# gender, in both French and Spanish?
setwd("C:/Users/Esther Appiah/Desktop/Ling 2700 Final Project")
# cue_support is the share of lexicon nouns with the same ending that share this
# noun's gender (codebook, Section 8), used here as a sliding scale from 0 to 1.
# Part A: token-level mixed-effects logistic regression. Part B: noun-level checks.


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
# For H3 a noun is a lemma plus its gender. Nine Spanish lemmas cover a masculine and
# a feminine noun (nino/nina, amigo/amiga), and those differ in gender and cue_support,
# so they are kept apart here.
d$noun_id  <- paste(d$language, d$noun_lemma, d$noun_gender, sep = "_")

# Shared age window, computed as in H1
lo <- tapply(d$age_months, d$language, min)
hi <- tapply(d$age_months, d$language, max)
overlap <- c(max(lo), min(hi))
d <- d[d$age_months >= overlap[1] & d$age_months <= overlap[2], ]
d$age_c <- (d$age_months - 36) / 12
cat("Age window:", overlap[1], "to", overlap[2], "months;", fnum(nrow(d)), "tokens\n")

# cue_support is a property of the noun, so every token of a noun must carry one value
stopifnot(!anyNA(d$cue_support), all(d$cue_support >= 0 & d$cue_support <= 1))
stopifnot(all(tapply(d$cue_support, d$noun_id, function(x) length(unique(x))) == 1))

# Centred at 0.5 and scaled per 10 percentage points, so an odds ratio reads as
# "per 10 points more support for the noun's gender"
d$cs10 <- (d$cue_support - 0.5) * 10

# ---- how cue_support is spread -----------------------------------------------
# Most nouns sit near 1 (their ending fits their gender), so the low end of the scale
# rests on few nouns. This is worth stating in the paper.
nouns <- d[!duplicated(d$noun_id), c("language", "noun_id", "cue_support")]
cs_dist <- do.call(rbind, lapply(split(nouns, nouns$language), function(x) {
  data.frame(language = as.character(x$language[1]), nouns = nrow(x),
             mean = mean(x$cue_support), median = median(x$cue_support),
             share_at_least_0.8 = mean(x$cue_support >= 0.8),
             share_at_most_0.2 = mean(x$cue_support <= 0.2))
}))
rownames(cs_dist) <- NULL
cat("\ncue_support across noun types:\n")
print(cs_dist, digits = 3)
write.csv(cs_dist, "outputs/h3_cue_support_distribution.csv", row.names = FALSE)

# ---- error rate by cue_support band ------------------------------------------
# Five bands of 0.2 for the table and figure only; the models use the full scale
breaks <- c(0, 0.2, 0.4, 0.6, 0.8, 1)
d$cs_band <- cut(d$cue_support, breaks = breaks, include.lowest = TRUE,
                 labels = c("0-0.2", "0.2-0.4", "0.4-0.6", "0.6-0.8", "0.8-1"))
cells <- split(d, list(d$language, d$cs_band), drop = TRUE)
by_band <- do.call(rbind, lapply(cells, function(x) {
  data.frame(language = as.character(x$language[1]), cs_band = as.character(x$cs_band[1]),
             tokens = nrow(x), errors = sum(x$correct == 0), error_rate = mean(x$correct == 0),
             nouns = length(unique(x$noun_id)), children = length(unique(x$child_id)))
}))
by_band <- by_band[order(by_band$language != "SP", by_band$cs_band), ]
rownames(by_band) <- NULL
by_band$se    <- sqrt(by_band$error_rate * (1 - by_band$error_rate) / by_band$tokens)
by_band$ci_lo <- pmax(0, by_band$error_rate - 1.96 * by_band$se)
by_band$ci_hi <- pmin(1, by_band$error_rate + 1.96 * by_band$se)
cat("\nError rate by language and cue_support band:\n")
print(by_band, digits = 3)
write.csv(by_band, "outputs/h3_error_by_cue_support_band.csv", row.names = FALSE)

# ---- part A: token-level models ----------------------------------------------
ctrl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))

# Standard errors from the RX matrix, as in H1 and H2, so every lme4 version agrees
or_table <- function(m) {
  b  <- fixef(m)
  se <- sqrt(diag(as.matrix(suppressWarnings(vcov(m, use.hessian = FALSE)))))
  data.frame(term = names(b), estimate = b, se = se, z = b / se,
             p = 2 * pnorm(-abs(b / se)),
             OR = exp(b), OR_lo = exp(b - 1.96 * se), OR_hi = exp(b + 1.96 * se),
             row.names = NULL)
}

# fit_h3(): models without cue_support, with it, and with a language interaction.
# An odds ratio above 1 means a correct form gets more likely (errors fewer) as the
# ending supports the noun's gender more strongly, which is what H3 predicts.
fit_h3 <- function(dat) {
  m0    <- glmer(correct ~ language + age_c + (1 | child_id) + (1 | noun_id),
                 data = dat, family = binomial, control = ctrl)
  m_add <- glmer(correct ~ language + cs10 + age_c + (1 | child_id) + (1 | noun_id),
                 data = dat, family = binomial, control = ctrl)
  m_int <- glmer(correct ~ language * cs10 + age_c + (1 | child_id) + (1 | noun_id),
                 data = dat, family = binomial, control = ctrl)
  # Slope within each language: Spanish is the cs10 coefficient; French adds the
  # interaction
  b <- fixef(m_int)
  V <- as.matrix(suppressWarnings(vcov(m_int, use.hessian = FALSE)))
  within <- do.call(rbind, lapply(c("SP", "FR"), function(l) {
    L <- setNames(rep(0, length(b)), names(b))
    L["cs10"] <- 1
    if (l == "FR") L["languageFR:cs10"] <- 1
    est <- sum(L * b); se <- sqrt(drop(t(L) %*% V %*% L))
    data.frame(language = l, OR_per_10pts = exp(est), OR_lo = exp(est - 1.96 * se),
               OR_hi = exp(est + 1.96 * se), p = 2 * pnorm(-abs(est / se)))
  }))
  list(m0 = m0, m_add = m_add, m_int = m_int,
       lrt_cs = anova(m0, m_add), lrt_int = anova(m_add, m_int), within = within)
}

h3 <- fit_h3(d)
print(summary(h3$m_int), correlation = FALSE)
cat("\nOdds ratios, additive model (per 10 points of cue_support):\n")
print(or_table(h3$m_add), digits = 3)
cat("\nOdds ratios, interaction model:\n")
print(or_table(h3$m_int), digits = 3)
cat("\nLRT, main effect of cue_support:\n");      print(h3$lrt_cs)
cat("\nLRT, language x cue_support:\n");          print(h3$lrt_int)
cat("\ncue_support slope within each language:\n"); print(h3$within, digits = 3)
print(VarCorr(h3$m_int))

write.csv(or_table(h3$m_add), "outputs/h3_odds_ratios_additive.csv", row.names = FALSE)
write.csv(or_table(h3$m_int), "outputs/h3_odds_ratios_interaction.csv", row.names = FALSE)
write.csv(as.data.frame(h3$lrt_cs),  "outputs/h3_lrt_cue_support.csv")
write.csv(as.data.frame(h3$lrt_int), "outputs/h3_lrt_interaction.csv")
write.csv(h3$within, "outputs/h3_slope_within_language.csv", row.names = FALSE)

# ---- part B: noun-level checks -----------------------------------------------
# One row per noun. The plan describes H3 as a regression of error rate on
# cue_support, so this is the direct version: errors out of tokens per noun, with
# a quasibinomial family because counts vary more than a binomial allows.
noun_tab <- do.call(rbind, lapply(split(d, d$noun_id), function(x) {
  data.frame(language = as.character(x$language[1]), noun = x$noun_lemma[1],
             gender = x$noun_gender[1], cue_support = x$cue_support[1],
             tokens = nrow(x), errors = sum(x$correct == 0))
}))
rownames(noun_tab) <- NULL
noun_tab$language <- factor(noun_tab$language, levels = c("SP", "FR"))
noun_tab$cs10 <- (noun_tab$cue_support - 0.5) * 10
noun_tab$error_rate <- noun_tab$errors / noun_tab$tokens
write.csv(noun_tab, "outputs/h3_noun_table.csv", row.names = FALSE)

m_noun     <- glm(cbind(errors, tokens - errors) ~ language * cs10,
                  family = quasibinomial, data = noun_tab)
m_noun_add <- glm(cbind(errors, tokens - errors) ~ language + cs10,
                  family = quasibinomial, data = noun_tab)
f_int <- anova(m_noun_add, m_noun, test = "F")
print(summary(m_noun))
print(f_int)

# Error odds per 10 points within each language (below 1 means fewer errors, as H3
# predicts; note this is the error scale, the opposite of part A)
b <- coef(m_noun); V <- vcov(m_noun)
noun_within <- do.call(rbind, lapply(c("SP", "FR"), function(l) {
  L <- setNames(rep(0, length(b)), names(b))
  L["cs10"] <- 1
  if (l == "FR") L["languageFR:cs10"] <- 1
  est <- sum(L * b); se <- sqrt(drop(t(L) %*% V %*% L))
  data.frame(language = l, error_OR_per_10pts = exp(est), OR_lo = exp(est - 1.96 * se),
             OR_hi = exp(est + 1.96 * se), p = 2 * pt(-abs(est / se), df = m_noun$df.residual))
}))
cat("\nNoun level, error odds per 10 points of cue_support:\n")
print(noun_within, digits = 3)
write.csv(noun_within, "outputs/h3_noun_level_slopes.csv", row.names = FALSE)

# Rank correlation for nouns with 5+ tokens, where an error rate means something.
# Spearman, because error rates are mostly 0 and far from normal.
noun5 <- noun_tab[noun_tab$tokens >= 5, ]
spear <- do.call(rbind, lapply(split(noun5, noun5$language), function(x) {
  ct <- suppressWarnings(cor.test(x$cue_support, x$error_rate, method = "spearman"))
  data.frame(language = as.character(x$language[1]), nouns = nrow(x),
             rho = unname(ct$estimate), p = ct$p.value)
}))
rownames(spear) <- NULL
cat("\nSpearman correlation, cue_support vs error rate (nouns with 5+ tokens):\n")
print(spear, digits = 3)
write.csv(spear, "outputs/h3_spearman.csv", row.names = FALSE)

# ---- sensitivity: Spanish stressed-a nouns removed ---------------------------
# Feminine nouns that start with stressed a take el (el agua). Their article is set
# by sound, not by the ending, so they could pull the Spanish slope either way.
d_sa <- d[!(d$language == "SP" & d$stressed_a %in% 1), ]
cat("\nDropping", fnum(nrow(d) - nrow(d_sa)), "Spanish stressed-a tokens\n")
h3_sa <- fit_h3(d_sa)
cat("cue_support slope within each language, stressed-a nouns removed:\n")
print(h3_sa$within, digits = 3)
print(h3_sa$lrt_int)
write.csv(h3_sa$within, "outputs/h3_slope_within_language_no_stressed_a.csv",
          row.names = FALSE)

# ---- figure ------------------------------------------------------------------
by_band$lang_label <- factor(ifelse(by_band$language == "SP", "Spanish", "French"),
                             levels = c("Spanish", "French"))
p <- ggplot(by_band, aes(cs_band, 100 * error_rate, colour = lang_label, group = lang_label)) +
  geom_line(position = position_dodge(width = 0.4), alpha = 0.6) +
  geom_pointrange(aes(ymin = 100 * ci_lo, ymax = 100 * ci_hi),
                  position = position_dodge(width = 0.4)) +
  scale_colour_manual(values = lang_cols) +
  labs(x = "Support for the noun's gender from its ending (cue_support)",
       y = "Error rate (%)", colour = NULL) +
  theme_paper
ggsave("outputs/h3_error_by_cue_support.png", p, width = 6.5, height = 3.2, dpi = 300)
ggsave("outputs/h3_error_by_cue_support.pdf", p, width = 6.5, height = 3.2, device = cairo_pdf)

# ---- summary -----------------------------------------------------------------
w  <- h3$within
ra <- or_table(h3$m_add)
cat("\n---- H3 summary ----\n")
cat("cue_support main effect (per 10 points):",
    or_ci(ra$OR[ra$term == "cs10"], ra$OR_lo[ra$term == "cs10"], ra$OR_hi[ra$term == "cs10"]),
    "; LRT chi2(1) =", f2(h3$lrt_cs$Chisq[2]), ", p =", fmt_p(h3$lrt_cs[2, "Pr(>Chisq)"]), "\n")
cat("Language x cue_support LRT chi2(1) =", f2(h3$lrt_int$Chisq[2]), ", p =",
    fmt_p(h3$lrt_int[2, "Pr(>Chisq)"]), "\n")
for (i in 1:2) {
  cat(ifelse(w$language[i] == "SP", "Spanish", "French"), "slope (odds of correct per 10 points):",
      or_ci(w$OR_per_10pts[i], w$OR_lo[i], w$OR_hi[i]), ", p =", fmt_p(w$p[i]), "\n")
}
for (i in 1:2) {
  cat("Noun level,", ifelse(noun_within$language[i] == "SP", "Spanish", "French"),
      "error odds per 10 points:", or_ci(noun_within$error_OR_per_10pts[i],
                                         noun_within$OR_lo[i], noun_within$OR_hi[i]), ", p =", fmt_p(noun_within$p[i]), "\n")
}
cat("Noun level language x cue_support F test p =", fmt_p(f_int[2, "Pr(>F)"]), "\n")
for (i in 1:2) {
  cat("Spearman rho,", ifelse(spear$language[i] == "SP", "Spanish", "French"), ":",
      f2(spear$rho[i]), "(", spear$nouns[i], "nouns ), p =", fmt_p(spear$p[i]), "\n")
}
