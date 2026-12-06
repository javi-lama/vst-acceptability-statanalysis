# ================================================================
# PHASE 3: MULTIVARIABLE MODEL — vdot_dispuesto (FINAL)
# vDOT Acceptability Study | Lima, Peru
# ================================================================
#
# PURPOSE:
# Fit the CORRECTED multivariable robust Poisson regression model for
# vdot_dispuesto with:
# 1. Cluster-robust standard errors (vcovCL, HC1)
# 2. FIXED analytic sample (N constant throughout elimination)
# 3. jurisdiccion as a priori protected covariate
# 4. MNAR variables EXCLUDED
# 5. Technology skip-logic recoded
#
# CRITICAL: Sample creep prevention via fixed_data
#
# Author: Statistical Audit - February 2026
# ================================================================

# ==== LIBRARIES ====
library(tidyverse)
library(sandwich)
library(lmtest)
library(gtsummary)
library(broom)
library(flextable)
library(officer)

# ==== HEADER ====
cat("\n")
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║     PHASE 3: MULTIVARIABLE MODEL — vdot_dispuesto (FINAL)           ║\n")
cat("║     vDOT Acceptability Study | Lima, Peru                           ║\n")
cat("║     Cluster-Robust Standard Errors (vcovCL, HC1)                    ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# ==== VERIFY PREREQUISITES ====
if (!base::exists("df_bivar")) {
  base::stop("ERROR: df_bivar not found. Run Phase 1 and Phase 2 first.")
}

cat("✓ df_bivar loaded\n")
cat("  Total rows:", base::nrow(df_bivar), "\n\n")

# ==== FULL MODEL FORMULA ====
# MNAR variables EXCLUDED: ingreso_mens_familiar, dinero_total_invertido,
#                          dinero_deja_ganar, eess_ir_hora

full_formula <- vdot_dispuesto ~
  # A priori protected
  edad + sexo + jurisdiccion +
  # Demographics
  nivel_educacion + estudiante +
  # Clinical
  diabetes + enf_pulmonar + enf_cardiovascular + dislipidemia +
  enf_renal + drogas + tto_irregular + tto_sensible_conf +
  # TB knowledge/beliefs
  medtrad_ayudan + medtrad_utilizado + tto_exp_general +
  tto_mejora + efectadv_experimenta + tto_dejarlo +
  cree_curarse + cree_morirse + cree_reinf + tb_problemasalud +
  # Barriers (MNAR excluded)
  tiempo_total_invertido + eess_ir_gastadinero + eess_salir_gastadinero +
  tto_afecta_presente + tto_afecta_futuro + tto_dificultad + tto_lugar_vdot +
  # Technology (skip-logic recoded)
  tlf_acceso + tlf_internet_acceso + tlf_internet_comoconecta +
  tlf_internet_sininter + tlf_video_acceso + tlf_video_sabe +
  tlf_video_fr + tlf_app_acceso + tlf_noacceso + tlf_acceso_futuro +
  # Stigma
  stigma_tiene

# ==== FIT FULL MODEL ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  FITTING FULL MODEL                                                 ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

full_model <- stats::glm(
  formula = full_formula,
  family = stats::poisson(link = "log"),
  data = df_bivar
)

N_full <- stats::nobs(full_model)
cat("✓ Full model fitted\n")
cat("  N (complete cases):", N_full, "\n")
cat("  Coefficients:", base::length(stats::coef(full_model)), "\n\n")

# ==== CRITICAL: FIX ANALYTIC SAMPLE ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  CRITICAL: FIXING ANALYTIC SAMPLE                                   ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Extract complete cases used by full model
fixed_data <- df_bivar[stats::complete.cases(
  stats::model.frame(full_formula, data = df_bivar)
), ]

N_FIXED <- base::nrow(fixed_data)

cat("✓ Fixed analytic sample created\n")
cat("  N_FIXED:", N_FIXED, "\n")
cat("  This N will be maintained throughout backward elimination.\n\n")

# Verify codigo_EESS is in fixed_data for vcovCL
if (!"codigo_EESS" %in% base::names(fixed_data)) {
  base::stop("ERROR: codigo_EESS not found in fixed_data")
}
cat("✓ codigo_EESS available for cluster-robust SEs\n")
cat("  Number of clusters:", base::length(base::unique(fixed_data$codigo_EESS)), "\n\n")

# ==== CLUSTER-ROBUST SE FUNCTION ====

get_clusterrobust_poisson <- function(x, exponentiate = TRUE, conf.level = 0.95, ...) {
  # Compute cluster-robust variance-covariance matrix
  cov_matrix <- sandwich::vcovCL(x, cluster = ~codigo_EESS, type = "HC1")

  # Perform coefficient test with cluster-robust SEs
  robust_test <- lmtest::coeftest(x, vcov = cov_matrix)

  # Tidy results
  result <- broom::tidy(robust_test, conf.int = TRUE, conf.level = conf.level)

  if (exponentiate) {
    result <- result %>%
      dplyr::mutate(
        estimate = base::exp(estimate),
        conf.low = base::exp(conf.low),
        conf.high = base::exp(conf.high)
      )
  }

  return(result)
}

# ==== BACKWARD ELIMINATION FUNCTION (FIXED ANALYTIC SAMPLE) ====

auto_backward_elimination_cluster <- function(initial_model, data_source, threshold = 0.05) {

  # A priori protected variables (never eliminated)
  keep_vars <- c("edad", "sexo", "jurisdiccion")

  # CRITICAL: Fix analytic sample at full model complete cases
  fixed_data <- data_source[stats::complete.cases(
    stats::model.frame(initial_model, data = data_source)
  ), ]
  N_fixed <- base::nrow(fixed_data)

  cat("╔══════════════════════════════════════════════════════════════════════╗\n")
  cat("║  BACKWARD ELIMINATION (Fixed N =", N_fixed, ")                            ║\n")
  cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

  # Refit initial model on fixed_data
  # NOTE: use do.call so the EVALUATED fixed_data is embedded in the model's
  # call. This lets sandwich::vcovCL() recover the data across iterations and in
  # downstream scripts (Phase 4), avoiding the "object 'fixed_data' not found"
  # lexical-scoping crash. No effect on the fitted coefficients.
  current_model <- do.call(
    stats::glm,
    base::list(
      formula = stats::formula(initial_model),
      family = stats::poisson(link = "log"),
      data = fixed_data
    )
  )

  iteration <- 0

  repeat {
    iteration <- iteration + 1
    cat("━━━ Iteration", iteration, "━━━\n")

    # Get cluster-robust p-values
    cov_matrix <- sandwich::vcovCL(current_model, cluster = ~codigo_EESS, type = "HC1")
    robust_test <- lmtest::coeftest(current_model, vcov = cov_matrix)

    # Extract p-values (exclude intercept)
    pvals <- robust_test[-1, "Pr(>|z|)"]
    names_pvals <- base::names(pvals)

    # Identify candidates for elimination (not protected, p >= threshold)
    # Handle factor variables: base variable name
    base_names <- base::gsub("TRUE$|FALSE$|[0-9]+$|\\.[0-9]+$", "", names_pvals)

    # Check protected status
    is_protected <- base::sapply(base_names, function(bn) {
      base::any(base::sapply(keep_vars, function(kv) base::grepl(kv, bn, fixed = TRUE)))
    })

    # Find max p-value among non-protected
    candidate_pvals <- pvals[!is_protected]

    if (base::length(candidate_pvals) == 0) {
      cat("  No more candidates for elimination.\n\n")
      break
    }

    max_p <- base::max(candidate_pvals, na.rm = TRUE)
    max_var <- base::names(candidate_pvals)[base::which.max(candidate_pvals)]

    cat("  Max p-value:", base::round(max_p, 4), "(", max_var, ")\n")

    if (max_p < threshold) {
      cat("  All remaining variables p <", threshold, ". Stopping.\n\n")
      break
    }

    # Identify the base variable to remove
    # For factors, find the original variable name
    current_terms <- base::attr(stats::terms(current_model), "term.labels")

    # Find which term to remove
    var_to_remove <- NULL
    for (term in current_terms) {
      if (base::grepl(base::paste0("^", term), max_var) ||
          base::grepl(term, max_var, fixed = TRUE)) {
        var_to_remove <- term
        break
      }
    }

    if (base::is.null(var_to_remove)) {
      # Fallback: use base name
      var_to_remove <- base::gsub("TRUE$|FALSE$|[0-9]+$|\\.[0-9]+$", "", max_var)
    }

    cat("  Removing:", var_to_remove, "\n")

    # Update formula
    new_formula <- stats::update.formula(
      stats::formula(current_model),
      stats::as.formula(base::paste0("~ . - ", var_to_remove))
    )

    # CRITICAL: Refit on FIXED data (not data_source)
    current_model <- do.call(
      stats::glm,
      base::list(
        formula = new_formula,
        family = stats::poisson(link = "log"),
        data = fixed_data
      )
    )

    # SAFETY CHECK: N must not change
    N_current <- stats::nobs(current_model)
    if (N_current != N_fixed) {
      base::stop("CRITICAL ERROR: N changed during elimination (",
                 N_fixed, " → ", N_current, "). This should not happen with fixed_data!")
    }

    cat("  N after removal:", N_current, "(unchanged ✓)\n\n")
  }

  # Final summary
  cat("╔══════════════════════════════════════════════════════════════════════╗\n")
  cat("║  ELIMINATION COMPLETE                                               ║\n")
  cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

  final_terms <- base::attr(stats::terms(current_model), "term.labels")
  cat("Final model terms:", base::length(final_terms), "\n")
  cat(base::paste(final_terms, collapse = ", "), "\n\n")
  cat("Final N:", stats::nobs(current_model), "\n\n")

  return(current_model)
}

# ==== RUN BACKWARD ELIMINATION ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  RUNNING BACKWARD ELIMINATION                                       ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

mv_vdot_dispuesto_final <- auto_backward_elimination_cluster(
  initial_model = full_model,
  data_source = df_bivar,
  threshold = 0.05
)

# ==== FINAL MODEL SUMMARY ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  FINAL MODEL: vdot_dispuesto                                        ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Cluster-robust results
final_robust <- get_clusterrobust_poisson(mv_vdot_dispuesto_final)
base::print(final_robust, n = 50)

# ==== CARDINAL INVARIANT CHECK ====
cat("\n╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  CARDINAL INVARIANT CHECK                                           ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

N_final <- stats::nobs(mv_vdot_dispuesto_final)

cat("N at full model:", N_full, "\n")
cat("N at final model:", N_final, "\n")

if (N_final == N_FIXED) {
  cat("\n✅ CARDINAL INVARIANT SATISFIED — No sample creep!\n\n")
} else {
  cat("\n❌ CARDINAL INVARIANT VIOLATED — Sample creep detected!\n\n")
}

# ==== GENERATE PUBLICATION TABLE ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  GENERATING PUBLICATION TABLE                                       ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Create gtsummary table with cluster-robust SEs
tbl_dispuesto <- gtsummary::tbl_regression(
  mv_vdot_dispuesto_final,
  exponentiate = TRUE,
  tidy_fun = get_clusterrobust_poisson,
  label = base::list(
    edad ~ "Age (years)",
    sexo ~ "Sex",
    jurisdiccion ~ "Health jurisdiction"
  )
) %>%
  gtsummary::bold_labels() %>%
  gtsummary::bold_p(t = 0.05) %>%
  gtsummary::modify_header(
    label = "**Variable**",
    estimate = "**aPR**",
    ci = "**95% CI**",
    p.value = "**p-value**"
  ) %>%
  gtsummary::modify_footnote(
    estimate = "aPR = Adjusted Prevalence Ratio; CI = Confidence Interval"
  ) %>%
  gtsummary::modify_caption(
    paste0("**Table: Multivariable Robust Poisson Regression — vdot_dispuesto (N = ", N_final, ")**")
  )

# Print to console
base::print(tbl_dispuesto)

# ==== EXPORT TO WORD ====
cat("\n╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  EXPORTING TO WORD                                                  ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Convert to flextable and export
ft_dispuesto <- gtsummary::as_flex_table(tbl_dispuesto) %>%
  flextable::font(fontname = "Times New Roman", part = "all") %>%
  flextable::fontsize(size = 10, part = "all") %>%
  flextable::bg(part = "header", bg = "#EFEFEF") %>%
  flextable::add_footer_lines(
    values = paste0(
      "Standard errors computed using Liang-Zeger sandwich estimator ",
      "with HC1 finite-sample correction, clustering at healthcare ",
      "establishment level (codigo_EESS, k = ",
      base::length(base::unique(fixed_data$codigo_EESS)), ")."
    )
  )

# Export
flextable::save_as_docx(ft_dispuesto, path = "06_results/tables/MV_vdot_dispuesto_FINAL.docx")
cat("✓ Exported: MV_vdot_dispuesto_FINAL.docx\n\n")

# ==== SAVE MODEL OBJECT ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  MODEL SAVED TO GLOBAL ENVIRONMENT                                  ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

cat("✓ mv_vdot_dispuesto_final saved for sensitivity analysis (Phase 4)\n")
cat("  Formula:", base::deparse(stats::formula(mv_vdot_dispuesto_final)), "\n")
cat("  N:", N_final, "\n\n")

cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  PHASE 3 (vdot_dispuesto) COMPLETE                                  ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")
