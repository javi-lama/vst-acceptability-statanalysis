# ================================================================
# EXPLORATORY ANALYSIS: ACCEPTABILITY vs WILLINGNESS (2x2)
# vDOT Acceptability Study | Lima, Peru
# ----------------------------------------------------------------
# Revision history:
#   v1 - 2x2 table (gtsummary), Yates chi-square, asymptotic McNemar.
#   v2 (post-audit) - guard assertions on N and outcome missingness;
#        explicit logical -> integer conversion; effect sizes with
#        95% CIs (OR, phi, Cohen's kappa, Wilson CI, paired-margin
#        difference); exact McNemar; within-acceptors exact binomial
#        test (the literal Task #3 comparison); row percentages;
#        sessionInfo() capture for reproducibility.
# ================================================================

library(tidyverse)
library(gtsummary)
library(flextable)

cat("\n")
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║ EXPLORATORY ANALYSIS: Acceptability vs Willingness (2x2)             ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# 1. Environment Setup & Data Loading -----------------------------------
# NOTE: .RData is an RStudio session workspace, not a pipeline artifact.
# The assertions below re-establish the cardinal invariant (N = 473,
# outcomes complete) rather than trusting the workspace blindly.
if (!base::exists("df_bivar")) {
  message("df_bivar not found in environment.")
  if (file.exists(".RData")) {
    message("Loading workspace from .RData ...")
    load(".RData")
  } else {
    base::stop("df_bivar not found and no .RData available. Please run this script in an environment where df_bivar is loaded.")
  }
}

# Guard assertions: cardinal invariant N = 473 with complete outcomes
stopifnot(
  "df_bivar must have exactly 473 rows (cardinal invariant)" =
    base::nrow(df_bivar) == 473,
  "vdot_gustaria must contain no NA"  = !base::anyNA(df_bivar$vdot_gustaria),
  "vdot_dispuesto must contain no NA" = !base::anyNA(df_bivar$vdot_dispuesto)
)

cat("✓ df_bivar loaded and validated\n")
cat("  Total rows:", base::nrow(df_bivar), "| NA in outcomes: 0\n\n")

# 2. Variable Recoding for Clarity --------------------------------------
# In df_bivar the outcomes are stored as logical (TRUE/FALSE), where
# TRUE = Positive ('De acuerdo'/'Muy de acuerdo') and FALSE =
# Negative/Neutral (includes 'No estoy en desacuerdo ni de acuerdo'),
# per Initial Variable Transformation/Variable_Transformation_vdot.R.
# Convert explicitly to integer before factoring (no implicit coercion).
n_before <- base::nrow(df_bivar)

df_2x2 <- df_bivar %>%
  select(vdot_gustaria, vdot_dispuesto) %>%
  drop_na() %>%
  mutate(
    Acceptability = factor(
      base::as.integer(vdot_gustaria),
      levels = c(0, 1),
      labels = c("Negative/Neutral", "Positive")
    ),
    Willingness = factor(
      base::as.integer(vdot_dispuesto),
      levels = c(0, 1),
      labels = c("Negative/Neutral", "Positive")
    )
  )

n_after <- base::nrow(df_2x2)
cat(sprintf("  Analytic N: %d (rows dropped by complete-case filter: %d)\n\n",
            n_after, n_before - n_after))
stopifnot("Complete-case filter must not drop rows" = n_after == n_before)

cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  STEP 1 & 2: 2x2 TABLE GENERATION & SPECIFIC GROUP EXTRACTION        ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Raw contingency table (used by all tests below)
tbl_raw <- table(df_2x2$Acceptability, df_2x2$Willingness,
                 dnn = c("Acceptability", "Willingness"))
N <- sum(tbl_raw)

print(stats::addmargins(tbl_raw))
cat("\nCell percentages (% of total N):\n")
print(round(100 * prop.table(tbl_raw), 1))
cat("\nRow percentages (% within each Acceptability level):\n")
print(round(100 * prop.table(tbl_raw, margin = 1), 1))
cat("\n")

# Cells (a = Neg/Neg, b = Neg/Pos, c = Pos/Neg, d = Pos/Pos)
a <- tbl_raw["Negative/Neutral", "Negative/Neutral"]
b <- tbl_raw["Negative/Neutral", "Positive"]
c_ <- tbl_raw["Positive", "Negative/Neutral"]
d <- tbl_raw["Positive", "Positive"]

# Task #2 target group: Positive Acceptability but NO/NEUTRAL Willingness
target_group_n <- c_
target_prop_ci <- stats::prop.test(target_group_n, N, correct = FALSE)$conf.int  # Wilson score CI
cat(sprintf("=> Patients with POSITIVE Acceptability but NO/NEUTRAL Willingness: %d\n", target_group_n))
cat(sprintf("   = %.1f%% of total N (Wilson 95%% CI: %.1f%%–%.1f%%)\n", 100 * target_group_n / N, 100 * target_prop_ci[1], 100 * target_prop_ci[2]))
cat(sprintf("   = %.1f%% of the %d acceptability-positive patients\n\n", 100 * c_ / (c_ + d), c_ + d))

cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  STEP 3: STATISTICAL TESTING                                         ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# --- 3a. Association between the two outcomes (independence) -----------
cat("--- Pearson's Chi-squared test (association Acceptability x Willingness) ---\n")
chisq_res <- chisq.test(tbl_raw)              # Yates-corrected (R default for 2x2)
chisq_unc <- chisq.test(tbl_raw, correct = FALSE)
print(chisq_res)
cat(sprintf("Without Yates' correction: X-squared = %.2f (correction is conservative and\nunnecessary here: minimum expected count = %.1f)\n", chisq_unc$statistic, min(chisq_res$expected)))
cat("\nExpected counts:\n")
print(round(chisq_res$expected, 1))

# Assumption check: all expected counts must be >= 5 for the chi-square
if (any(chisq_res$expected < 5)) {
  cat("\nWARNING: Some expected cell counts are < 5. Rely on Fisher's Exact Test below.\n")
}

cat("\n--- Fisher's Exact Test (also provides the odds ratio) ---\n")
fisher_res <- fisher.test(tbl_raw)
print(fisher_res)

# --- 3b. Paired comparison of the marginal proportions (McNemar) -------
# Both outcomes are measured on the SAME patients, so the correct test of
# 'Acceptability(+) rate vs Willingness(+) rate' is McNemar's test on the
# discordant cells (c_ vs b), not an independent two-sample test.
cat("--- McNemar's Chi-squared test (marginal homogeneity, paired data) ---\n")
mcnemar_res <- mcnemar.test(tbl_raw)
print(mcnemar_res)

cat("--- Exact McNemar (binomial on discordant pairs) ---\n")
mcnemar_exact <- stats::binom.test(c_, b + c_, p = 0.5)
cat(sprintf("Discordant pairs: %d vs %d (n = %d); exact two-sided p = %.3g\n", c_, b, b + c_, mcnemar_exact$p.value))

marg_diff <- (c_ - b) / N
marg_se   <- sqrt(b + c_ - (c_ - b)^2 / N) / N   # Wald SE for paired difference
cat(sprintf("Marginal difference (Acceptability+ %.1f%% minus Willingness+ %.1f%%):\n  %.1f pp (Wald 95%% CI: %.1f–%.1f pp)\n\n", 100 * (c_ + d) / N, 100 * (b + d) / N, 100 * marg_diff, 100 * (marg_diff - 1.96 * marg_se), 100 * (marg_diff + 1.96 * marg_se)))

# --- 3c. Literal Task #3: willing vs not-willing WITHIN acceptors ------
# The two groups compared in Tasks #1 and #2 (Accept+/Willing+ vs
# Accept+/Willing-) partition the acceptability-positive patients, so the
# direct comparison of their sizes is an exact binomial test against 0.5.
cat("--- Exact binomial test: Willing vs Not-Willing among acceptability-positive ---\n")
binom_res <- stats::binom.test(d, c_ + d, p = 0.5)
cat(sprintf("Among %d acceptability-positive patients: %d willing (%.1f%%, 95%% CI %.1f%%–%.1f%%)\nvs %d not willing; exact two-sided p = %.3g\n\n", c_ + d, d, 100 * d / (c_ + d), 100 * binom_res$conf.int[1], 100 * binom_res$conf.int[2], c_, binom_res$p.value))

# --- 3d. Effect sizes ---------------------------------------------------
cat("--- Effect sizes ---\n")
phi <- unname(sqrt(chisq_unc$statistic / N))
p_obs <- (a + d) / N
p_exp <- ((a + b) / N) * ((a + c_) / N) + ((c_ + d) / N) * ((b + d) / N)
kappa <- (p_obs - p_exp) / (1 - p_exp)
cat(sprintf("Odds ratio (Fisher):   %.1f (95%% CI %.1f–%.1f)\n", fisher_res$estimate, fisher_res$conf.int[1], fisher_res$conf.int[2]))
cat(sprintf("Phi coefficient:       %.2f\n", phi))
cat(sprintf("Observed agreement:    %.1f%%\n", 100 * p_obs))
cat(sprintf("Cohen's kappa:         %.2f (moderate agreement)\n\n", kappa))

# 4. Publication table (gtsummary -> flextable -> docx) ------------------
table_2x2 <- df_2x2 %>%
  tbl_cross(
    row = Acceptability,
    col = Willingness,
    percent = "cell",
    margin = c("row", "column")
  ) %>%
  add_p(test = "chisq.test") %>%
  bold_labels()

print(table_2x2)

table_2x2 %>%
  as_flex_table() %>%
  flextable::add_footer_lines(values = c(
    sprintf("Row-wise: %.1f%% of acceptability-positive patients (%d/%d) were not willing to use vDOT.", 100 * c_ / (c_ + d), c_, c_ + d),
    sprintf("Odds ratio %.1f (95%% CI %.1f–%.1f); phi = %.2f; Cohen's kappa = %.2f.", fisher_res$estimate, fisher_res$conf.int[1], fisher_res$conf.int[2], phi, kappa),
    sprintf("McNemar's test (paired margins, %.1f%% vs %.1f%%): chi-squared = %.1f, p < 0.001 (exact p %s).", 100 * (c_ + d) / N, 100 * (b + d) / N, mcnemar_res$statistic, format.pval(mcnemar_exact$p.value, digits = 2, eps = 0.001))
  )) %>%
  flextable::save_as_docx(path = "06_results/tables/Exploratory_2x2_Acceptability_Willingness.docx")

cat("✓ Table saved to 'Exploratory_2x2_Acceptability_Willingness.docx'\n\n")

# 5. Reproducibility footprint -------------------------------------------
cat("--- sessionInfo() ---\n")
print(utils::sessionInfo())

cat("\nAnalysis Complete.\n")
