# H1: determiner gender accuracy by language and age 
# Mixed-effects logistic regression of correct gender on language, age and their
# interaction, with crossed random intercepts for child and noun.

# Run from the repository root: setwd("your/repo/folder")
suppressPackageStartupMessages({
  library(lme4)
  library(ggplot2)
})

dir.create("analysis/outputs/h1", showWarnings = FALSE, recursive = TRUE)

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

# ---- data --------------------------------------------------------------------
fr  <- read.csv("data/clean/FR_clean_Dec12.csv", stringsAsFactors = FALSE)
sp  <- read.csv("data/clean/SP_clean_Dec12.csv", stringsAsFactors = FALSE)
stopifnot(identical(names(fr), names(sp)))   # both files follow the codebook columns
raw <- rbind(fr, sp)
print(table(raw$language))

# Analyzed tokens: not excluded (codes E1-E9 are kept in the files but flagged)
# and in one of the four primary determiner categories (codebook, Section 2)
primary <- c("article_def", "article_indef", "demonstrative", "possessive")
keep <- raw$excluded == 0 & raw$category %in% primary & !is.na(raw$correct)
d <- raw[keep, ]

d$language <- factor(d$language, levels = c("SP", "FR"))   # Spanish is the reference
# child and noun IDs carry the language, so a French and a Spanish noun spelled
# the same way (19 lemmas) are treated as different words
d$child_id <- paste(d$language, d$corpus, d$child, sep = "_")
d$noun_id  <- paste(d$language, d$noun_lemma, sep = "_")

# ---- age window --------------------------------------------------------------
# Both languages are restricted to the age range they share (cleaning notes, Section 1)
age_range <- function(x) {
  data.frame(language = levels(x$language),
             min_age  = tapply(x$age_months, x$language, min),
             max_age  = tapply(x$age_months, x$language, max),
             tokens   = as.vector(table(x$language)), row.names = NULL)
}
cat("\nAge range before restricting (months):\n")
before <- age_range(d)
print(before)

overlap <- c(14.36, 49.56)   # fixed window (Data Cleaning Notes)
cat("Overlap window:", overlap[1], "to", overlap[2], "months\n")
d <- d[d$age_months >= overlap[1] & d$age_months <= overlap[2], ]

cat("\nAge range after restricting (months):\n")
print(age_range(d))

# Age centred at 3;00 and in years, so the age coefficient is the change per year
d$age_c <- (d$age_months - 36) / 12

# The 1;00-1;05 bin has under 20 tokens per language, so it is pooled with 1;06-1;11
d$age_bin2 <- ifelse(d$age_bin %in% c("1;00-1;05", "1;06-1;11"), "1;00-1;11", d$age_bin)

# ---- descriptive accuracy ----------------------------------------------------
overall <- data.frame(
  language = levels(d$language),
  tokens   = as.vector(tapply(d$correct, d$language, length)),
  errors   = as.vector(tapply(d$correct == 0, d$language, sum)),
  accuracy = as.vector(tapply(d$correct, d$language, mean)),
  children = as.vector(tapply(d$child_id, d$language, function(x) length(unique(x)))),
  nouns    = as.vector(tapply(d$noun_id, d$language, function(x) length(unique(x))))
)
cat("\nOverall accuracy by language:\n")
print(overall)

cells  <- split(d, list(d$language, d$age_bin2), drop = TRUE)
by_bin <- do.call(rbind, lapply(cells, function(x) {
  data.frame(language = as.character(x$language[1]), age_bin = x$age_bin2[1],
             tokens = nrow(x), errors = sum(x$correct == 0), accuracy = mean(x$correct),
             children = length(unique(x$child_id)))
}))
by_bin <- by_bin[order(by_bin$language != "SP", by_bin$age_bin), ]
rownames(by_bin) <- NULL
# Binomial (Wald) 95% intervals for the token-level accuracy in each cell
by_bin$se    <- sqrt(by_bin$accuracy * (1 - by_bin$accuracy) / by_bin$tokens)
by_bin$ci_lo <- pmax(0, by_bin$accuracy - 1.96 * by_bin$se)
by_bin$ci_hi <- pmin(1, by_bin$accuracy + 1.96 * by_bin$se)
cat("\nAccuracy by language and age bin:\n")
print(by_bin)

write.csv(overall, "analysis/outputs/h1/h1_overall_accuracy.csv", row.names = FALSE)
write.csv(by_bin,  "analysis/outputs/h1/h1_accuracy_by_age_bin.csv", row.names = FALSE)

# ---- models ------------------------------------------------------------------
# bobyqa with a raised iteration limit avoids the convergence warnings the
# default optimizer gives with crossed random effects and rare errors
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


m_age  <- glmer(correct ~ age_c + (1 | child_id) + (1 | noun_id),
                data = d, family = binomial, control = ctrl)
m_add  <- glmer(correct ~ language + age_c + (1 | child_id) + (1 | noun_id),
                data = d, family = binomial, control = ctrl)
m_add  <- refit_from(m_add, m_age, d)
m_full <- glmer(correct ~ language * age_c + (1 | child_id) + (1 | noun_id),
                data = d, family = binomial, control = ctrl)
m_full <- refit_from(m_full, m_add, d)

print(summary(m_full), correlation = FALSE)
cat("Singular fit:", isSingular(m_full), "\n")

# Odds ratios with Wald 95% intervals
or_table <- function(m) {
  b  <- fixef(m)
  se <- sqrt(diag(as.matrix(vcov(m, use.hessian = FALSE))))
  data.frame(term = names(b), estimate = b, se = se, z = b / se,
             p = 2 * pnorm(-abs(b / se)),
             OR = exp(b), OR_lo = exp(b - 1.96 * se), OR_hi = exp(b + 1.96 * se),
             row.names = NULL)
}
tab_full <- or_table(m_full)
tab_add  <- or_table(m_add)
cat("\nOdds ratios, full model (language x age):\n")
print(tab_full, digits = 3)
cat("\nOdds ratios, additive model (no interaction):\n")
print(tab_add, digits = 3)
write.csv(tab_full, "analysis/outputs/h1/h1_odds_ratios_full.csv", row.names = FALSE)
write.csv(tab_add,  "analysis/outputs/h1/h1_odds_ratios_additive.csv", row.names = FALSE)

# ---- likelihood ratio tests --------------------------------------------------
lrt_int  <- lrt(m_add, m_full, c("m_add", "m_full"))   # does the age effect differ by language?
lrt_lang <- lrt(m_age, m_add, c("m_age", "m_add"))   # is there a language difference at all?
cat("\nLRT, language x age interaction:\n")
print(lrt_int)
cat("\nLRT, main effect of language:\n")
print(lrt_lang)
write.csv(lrt_int,  "analysis/outputs/h1/h1_lrt_interaction.csv", row.names = FALSE)
write.csv(lrt_lang, "analysis/outputs/h1/h1_lrt_language.csv", row.names = FALSE)

# Random-effect sizes (SD on the log-odds scale)
print(VarCorr(m_full))

# ---- figure ------------------------------------------------------------------
by_bin$lang_label <- factor(ifelse(by_bin$language == "SP", "Spanish", "French"),
                            levels = c("Spanish", "French"))
p <- ggplot(by_bin, aes(age_bin, accuracy, colour = lang_label, group = lang_label)) +
  geom_line(position = position_dodge(width = 0.3)) +
  geom_pointrange(aes(ymin = ci_lo, ymax = ci_hi), position = position_dodge(width = 0.3)) +
  scale_colour_manual(values = lang_cols) +
  labs(x = "Age bin (years;months)", y = "Proportion with correct gender", colour = NULL) +
  theme_paper
print(p)
ggsave("analysis/outputs/h1/h1_accuracy_by_age_bin.png", p, width = 6.5, height = 3.2, dpi = 300)
ggsave("analysis/outputs/h1/h1_accuracy_by_age_bin.pdf", p, width = 6.5, height = 3.2)

# ---- summary -----------------------------------------------------------------
fr_row  <- tab_add[tab_add$term == "languageFR", ]
age_row <- tab_add[tab_add$term == "age_c", ]
cat("\nAccuracy: Spanish", pct(overall$accuracy[1]), "% of", fnum(overall$tokens[1]),
    "tokens; French", pct(overall$accuracy[2]), "% of", fnum(overall$tokens[2]), "tokens\n")
cat("French vs Spanish OR:", or_ci(fr_row$OR, fr_row$OR_lo, fr_row$OR_hi),
    "; LRT chi2(1) =", f2(lrt_lang$Chisq[2]), ", p =", fmt_p(lrt_lang$`Pr(>Chisq)`[2]), "\n")
cat("Age OR per year:", or_ci(age_row$OR, age_row$OR_lo, age_row$OR_hi),
    ", p =", fmt_p(age_row$p), "\n")
cat("Language x age LRT chi2(1) =", f2(lrt_int$Chisq[2]), ", p =", fmt_p(lrt_int$`Pr(>Chisq)`[2]), "\n")
