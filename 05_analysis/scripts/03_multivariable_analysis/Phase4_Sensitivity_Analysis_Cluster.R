# ================================================================
# PHASE 4: SENSITIVITY ANALYSIS — vcovCL vs vcovHC(HC0)
# vDOT Acceptability Study | Lima, Peru
# ================================================================
#
# PURPOSE:
# Compare PRIMARY analysis (cluster-robust SEs, vcovCL HC1) to
# SENSITIVITY analysis (heteroskedasticity-consistent SEs, vcovHC HC0):
#
# 1. Quantify impact of cluster correction on standard errors
# 2. Identify variables with discordant significance conclusions
# 3. Document robustness of findings to SE estimation method
#
# Run this script AFTER Phase 3 scripts have been executed.
#
# Author: Statistical Audit - February 2026
# ================================================================

# ==== LIBRARIES ====
library(tidyverse)
library(sandwich)
library(lmtest)
library(broom)
library(flextable)
library(officer)

# ==== HEADER ====
cat("\n")
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║           PHASE 4: SENSITIVITY ANALYSIS                             ║\n")
cat("║           vcovCL (HC1, Cluster) vs vcovHC (HC0, Individual)         ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# ==== VERIFY PREREQUISITES ====
models_exist <- TRUE

if (!base::exists("mv_vdot_gustaria_final")) {
  cat("⚠️ mv_vdot_gustaria_final not found.\n")
  cat("   Run Phase3_MV_vdot_gustaria_FINAL.R first.\n\n")
  models_exist <- FALSE
}

if (!base::exists("mv_vdot_dispuesto_final")) {
  cat("⚠️ mv_vdot_dispuesto_final not found.\n")
  cat("   Run Phase3_MV_vdot_dispuesto_FINAL.R first.\n\n")
  models_exist <- FALSE
}

if (!models_exist) {
  base::stop("Missing required models. Run Phase 3 scripts first.")
}

cat("✓ Both final models loaded\n\n")

# ==== COMPREHENSIVE COMPARISON FUNCTION ====

build_comprehensive_comparison <- function(model, outcome_name) {

  cat("╔══════════════════════════════════════════════════════════════════════╗\n")
  base::cat("║   SENSITIVITY ANALYSIS:", outcome_name,
            base::rep(" ", 45 - base::nchar(outcome_name)), "║\n")
  cat("╠══════════════════════════════════════════════════════════════════════╣\n")
  cat("║   PRIMARY:     vcovCL (HC1, cluster = codigo_EESS)                  ║\n")
  cat("║   SENSITIVITY: vcovHC (HC0, individual-level)                       ║\n")
  cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

  # --- PRIMARY: Cluster-robust SEs (vcovCL, HC1) ---
  cov_cl <- sandwich::vcovCL(model, cluster = ~codigo_EESS, type = "HC1")

  res_cl <- lmtest::coeftest(model, vcov = cov_cl) %>%
    broom::tidy(conf.int = TRUE) %>%
    dplyr::filter(term != "(Intercept)") %>%
    dplyr::mutate(
      se_CL = std.error,
      pval_CL = p.value,
      aPR = base::exp(estimate),
      CI_low_CL = base::exp(conf.low),
      CI_high_CL = base::exp(conf.high),
      sig_CL = base::ifelse(p.value < 0.05, "*", "")
    ) %>%
    dplyr::select(term, aPR, se_CL, CI_low_CL, CI_high_CL, pval_CL, sig_CL)

  # --- SENSITIVITY: Heteroskedasticity-consistent SEs (vcovHC, HC0) ---
  cov_hc0 <- sandwich::vcovHC(model, type = "HC0")

  res_hc0 <- lmtest::coeftest(model, vcov = cov_hc0) %>%
    broom::tidy(conf.int = TRUE) %>%
    dplyr::filter(term != "(Intercept)") %>%
    dplyr::mutate(
      se_HC0 = std.error,
      pval_HC0 = p.value,
      CI_low_HC0 = base::exp(conf.low),
      CI_high_HC0 = base::exp(conf.high),
      sig_HC0 = base::ifelse(p.value < 0.05, "*", "")
    ) %>%
    dplyr::select(term, se_HC0, CI_low_HC0, CI_high_HC0, pval_HC0, sig_HC0)

  # --- Merge and compute metrics ---
  comparison <- dplyr::left_join(res_cl, res_hc0, by = "term") %>%
    dplyr::mutate(
      # SE ratio: >1 means cluster-robust gives larger (more conservative) SEs
      SE_ratio = se_CL / se_HC0,

      # CI width ratio
      CI_width_CL = CI_high_CL - CI_low_CL,
      CI_width_HC0 = CI_high_HC0 - CI_low_HC0,
      CI_ratio = CI_width_CL / CI_width_HC0,

      # P-value difference
      pval_diff = pval_CL - pval_HC0,

      # Significance discordance
      discordance = base::ifelse(sig_CL != sig_HC0, "DISCORDANT", "concordant"),

      # Flag for review
      FLAG = dplyr::case_when(
        discordance == "DISCORDANT" ~ "REVIEW",
        SE_ratio > 1.5 ~ "HIGH_SE_INFLATION",
        pval_CL > 0.01 & pval_CL < 0.10 ~ "BORDERLINE",
        TRUE ~ "OK"
      )
    )

  # --- Summary statistics ---
  n_total <- base::nrow(comparison)
  n_discordant <- base::sum(comparison$discordance == "DISCORDANT")
  n_high_inflation <- base::sum(comparison$SE_ratio > 1.5, na.rm = TRUE)
  mean_se_ratio <- base::mean(comparison$SE_ratio, na.rm = TRUE)
  median_se_ratio <- stats::median(comparison$SE_ratio, na.rm = TRUE)
  min_se_ratio <- base::min(comparison$SE_ratio, na.rm = TRUE)
  max_se_ratio <- base::max(comparison$SE_ratio, na.rm = TRUE)

  # --- Print summary ---
  cat("SUMMARY STATISTICS:\n")
  cat("─────────────────────────────────────────────\n")
  cat("  Total variables:", n_total, "\n")
  cat("  Mean SE ratio (CL/HC0):", base::round(mean_se_ratio, 3), "\n")
  cat("  Median SE ratio:", base::round(median_se_ratio, 3), "\n")
  cat("  SE ratio range:", base::round(min_se_ratio, 3), "-", base::round(max_se_ratio, 3), "\n")
  cat("  Variables with SE ratio > 1.5:", n_high_inflation, "\n")
  cat("  Discordant variables:", n_discordant, "\n\n")

  # --- Detailed comparison table ---
  cat("DETAILED COMPARISON:\n")
  cat("─────────────────────────────────────────────\n\n")

  comparison_print <- comparison %>%
    dplyr::mutate(
      aPR = base::round(aPR, 3),
      se_CL = base::round(se_CL, 4),
      se_HC0 = base::round(se_HC0, 4),
      SE_ratio = base::round(SE_ratio, 2),
      pval_CL = base::round(pval_CL, 4),
      pval_HC0 = base::round(pval_HC0, 4),
      pval_diff = base::round(pval_diff, 4),
      CI_CL = base::paste0(base::round(CI_low_CL, 2), "-", base::round(CI_high_CL, 2)),
      CI_HC0 = base::paste0(base::round(CI_low_HC0, 2), "-", base::round(CI_high_HC0, 2))
    ) %>%
    dplyr::select(term, aPR, CI_CL, pval_CL, sig_CL, CI_HC0, pval_HC0, sig_HC0,
                  SE_ratio, discordance, FLAG)

  base::print(comparison_print, n = 100)

  # --- Discordant variables ---
  if (n_discordant > 0) {
    cat("\n\n⚠️  DISCORDANT VARIABLES (significance changed):\n")
    cat("─────────────────────────────────────────────\n\n")

    discordant_vars <- comparison %>%
      dplyr::filter(discordance == "DISCORDANT") %>%
      dplyr::select(term, aPR, pval_CL, sig_CL, pval_HC0, sig_HC0, SE_ratio) %>%
      dplyr::mutate(
        aPR = base::round(aPR, 3),
        pval_CL = base::round(pval_CL, 4),
        pval_HC0 = base::round(pval_HC0, 4),
        SE_ratio = base::round(SE_ratio, 2)
      )
    base::print(discordant_vars)

    cat("\nINTERPRETATION:\n")
    cat("These variables should be interpreted with caution.\n")
    cat("Report both p-values in the manuscript and note as 'borderline'.\n")

  } else {
    cat("\n✅ No discordant variables. Results are robust to SE estimation method.\n")
  }

  # --- SE inflation interpretation ---
  cat("\n\nSE RATIO INTERPRETATION:\n")
  cat("─────────────────────────────────────────────\n")
  cat("  SE ratio = 1.0: No clustering effect\n")
  cat("  SE ratio = 1.2: 20% SE inflation due to clustering\n")
  cat("  SE ratio = 1.5: 50% SE inflation - moderate clustering\n")
  cat("  SE ratio > 2.0: Strong clustering - cluster correction essential\n\n")

  return(base::list(
    comparison = comparison,
    n_discordant = n_discordant,
    n_high_inflation = n_high_inflation,
    mean_se_ratio = mean_se_ratio,
    median_se_ratio = median_se_ratio,
    outcome = outcome_name
  ))
}

# ==== EXECUTE SENSITIVITY ANALYSIS ====

sens_gustaria <- build_comprehensive_comparison(mv_vdot_gustaria_final, "vdot_gustaria")
sens_dispuesto <- build_comprehensive_comparison(mv_vdot_dispuesto_final, "vdot_dispuesto")

# ==== EXPORT SENSITIVITY TABLES ====

cat("\n╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║         EXPORTING SENSITIVITY TABLES                                ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Function to create formatted flextable
create_sensitivity_flextable <- function(comparison_df, title) {

  ft <- comparison_df %>%
    dplyr::mutate(
      aPR = base::round(aPR, 3),
      CI_CL = base::paste0(base::round(CI_low_CL, 2), "-", base::round(CI_high_CL, 2)),
      CI_HC0 = base::paste0(base::round(CI_low_HC0, 2), "-", base::round(CI_high_HC0, 2)),
      SE_ratio = base::round(SE_ratio, 2),
      pval_CL = base::round(pval_CL, 4),
      pval_HC0 = base::round(pval_HC0, 4)
    ) %>%
    dplyr::select(term, aPR, CI_CL, pval_CL, sig_CL, CI_HC0, pval_HC0, sig_HC0,
                  SE_ratio, discordance) %>%
    flextable::flextable() %>%
    flextable::set_header_labels(
      term = "Variable",
      aPR = "aPR",
      CI_CL = "95% CI (CL)",
      pval_CL = "p (CL)",
      sig_CL = "Sig",
      CI_HC0 = "95% CI (HC0)",
      pval_HC0 = "p (HC0)",
      sig_HC0 = "Sig",
      SE_ratio = "SE Ratio",
      discordance = "Status"
    ) %>%
    flextable::font(fontname = "Times New Roman", part = "all") %>%
    flextable::fontsize(size = 9, part = "all") %>%
    flextable::bg(part = "header", bg = "#EFEFEF") %>%
    flextable::bold(part = "header") %>%
    # Highlight discordant rows in red
    flextable::bg(i = ~ discordance == "DISCORDANT", bg = "#FFCCCC") %>%
    # Highlight high SE inflation in yellow
    flextable::bg(i = ~ SE_ratio > 1.5, j = "SE_ratio", bg = "#FFFFCC") %>%
    flextable::set_table_properties(layout = "autofit") %>%
    flextable::add_header_lines(values = title) %>%
    flextable::add_footer_lines(
      values = "CL = Cluster-robust (vcovCL, HC1); HC0 = Heteroskedasticity-consistent (vcovHC)"
    )

  return(ft)
}

# Export gustaria
ft_gustaria <- create_sensitivity_flextable(
  sens_gustaria$comparison,
  "Sensitivity Analysis: vdot_gustaria — vcovCL vs vcovHC(HC0)"
)
flextable::save_as_docx(ft_gustaria, path = "06_results/tables/SENS_vdot_gustaria.docx")
cat("✓ Exported: SENS_vdot_gustaria.docx\n")

# Export dispuesto
ft_dispuesto <- create_sensitivity_flextable(
  sens_dispuesto$comparison,
  "Sensitivity Analysis: vdot_dispuesto — vcovCL vs vcovHC(HC0)"
)
flextable::save_as_docx(ft_dispuesto, path = "06_results/tables/SENS_vdot_dispuesto.docx")
cat("✓ Exported: SENS_vdot_dispuesto.docx\n\n")

# Export as CSV for data archive
readr::write_csv(sens_gustaria$comparison, "04_data/processed/SENS_vdot_gustaria.csv")
readr::write_csv(sens_dispuesto$comparison, "04_data/processed/SENS_vdot_dispuesto.csv")
cat("✓ Exported: SENS_vdot_gustaria.csv\n")
cat("✓ Exported: SENS_vdot_dispuesto.csv\n\n")

# ==== SUMMARY FOR METHODS SECTION ====

cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║       SUMMARY FOR METHODS SECTION                                   ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

cat("SUGGESTED TEXT FOR MANUSCRIPT:\n\n")

cat("\"A sensitivity analysis compared cluster-robust standard errors\n")
cat("(Liang-Zeger sandwich estimator, HC1 finite-sample correction,\n")
cat("clustering at the healthcare establishment level) to\n")
cat("heteroskedasticity-consistent standard errors (HC0) that do not\n")
cat("account for clustering. The mean standard error ratio (cluster-robust\n")
cat("/ HC0) was [X.XX] for vdot_gustaria and [X.XX] for vdot_dispuesto,\n")
cat("indicating [minimal/moderate/substantial] standard error inflation\n")
cat("due to the clustered sampling design. [N] variables showed discordant\n")
cat("significance conclusions between methods, which are noted as borderline\n")
cat("findings.\"\n\n")

# Fill in values
cat("VALUES TO INSERT:\n")
cat("─────────────────────────────────────────────\n")
cat("  Mean SE ratio (gustaria):", base::round(sens_gustaria$mean_se_ratio, 2), "\n")
cat("  Mean SE ratio (dispuesto):", base::round(sens_dispuesto$mean_se_ratio, 2), "\n")
cat("  Median SE ratio (gustaria):", base::round(sens_gustaria$median_se_ratio, 2), "\n")
cat("  Median SE ratio (dispuesto):", base::round(sens_dispuesto$median_se_ratio, 2), "\n")
cat("  Discordant variables (gustaria):", sens_gustaria$n_discordant, "\n")
cat("  Discordant variables (dispuesto):", sens_dispuesto$n_discordant, "\n")
cat("  High SE inflation (gustaria):", sens_gustaria$n_high_inflation, "\n")
cat("  High SE inflation (dispuesto):", sens_dispuesto$n_high_inflation, "\n\n")

# Interpretation guide
mean_ratio_overall <- (sens_gustaria$mean_se_ratio + sens_dispuesto$mean_se_ratio) / 2

cat("INTERPRETATION:\n")
if (mean_ratio_overall < 1.1) {
  cat("  Mean SE ratio < 1.1: MINIMAL clustering effect.\n")
  cat("  Cluster correction had little practical impact on inference.\n")
} else if (mean_ratio_overall < 1.3) {
  cat("  Mean SE ratio 1.1-1.3: MODERATE clustering effect.\n")
  cat("  Cluster correction appropriately widened CIs.\n")
} else if (mean_ratio_overall < 1.5) {
  cat("  Mean SE ratio 1.3-1.5: SUBSTANTIAL clustering effect.\n")
  cat("  Cluster correction was important for valid inference.\n")
} else {
  cat("  Mean SE ratio > 1.5: STRONG clustering effect.\n")
  cat("  Cluster correction was ESSENTIAL for valid inference.\n")
}
cat("\n")

# ==== FINAL SUMMARY ====

cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║       PHASE 4 COMPLETE — SENSITIVITY ANALYSIS SUMMARY               ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

cat("OUTCOME                | Mean SE Ratio | Discordant | High Inflation\n")
cat("─────────────────────────────────────────────────────────────────────\n")
cat("vdot_gustaria          |",
    base::sprintf("%13.2f", sens_gustaria$mean_se_ratio), "|",
    base::sprintf("%10d", sens_gustaria$n_discordant), "|",
    base::sprintf("%14d", sens_gustaria$n_high_inflation), "\n")
cat("vdot_dispuesto         |",
    base::sprintf("%13.2f", sens_dispuesto$mean_se_ratio), "|",
    base::sprintf("%10d", sens_dispuesto$n_discordant), "|",
    base::sprintf("%14d", sens_dispuesto$n_high_inflation), "\n")
cat("─────────────────────────────────────────────────────────────────────\n\n")

total_discordant <- sens_gustaria$n_discordant + sens_dispuesto$n_discordant

if (total_discordant == 0) {
  cat("✅ ROBUSTNESS CONFIRMED: No discordant variables across both outcomes.\n")
  cat("   Results are robust to SE estimation method choice.\n\n")
} else {
  cat("⚠️  CAUTION:", total_discordant, "discordant variable(s) detected.\n")
  cat("   These should be reported as borderline findings in the manuscript.\n\n")
}

# ==== SESSION INFO ====

cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║                   SESSION INFO                                      ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

base::print(utils::sessionInfo())
