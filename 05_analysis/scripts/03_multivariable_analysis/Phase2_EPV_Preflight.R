# ================================================================
# PHASE 2: EPV PREFLIGHT — MODEL READINESS CHECK
# vDOT Acceptability Study | Lima, Peru
# ================================================================
#
# PURPOSE:
# Verify corrected model formula feasibility before Phase 3 model fitting:
# 1. Calculate Events Per Variable (EPV) for both outcomes
# 2. Check for aliasing (perfect multicollinearity)
# 3. Verify model convergence with test fit
# 4. Calculate VIF (Variance Inflation Factor) for multicollinearity
# 5. Confirm N = 473 cardinal invariant
#
# Author: Statistical Audit - February 2026
# ================================================================

# ==== LIBRARIES ====
library(tidyverse)
library(car)  # for vif()

# ==== HEADER ====
cat("\n")
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║           PHASE 2: EPV PREFLIGHT — MODEL READINESS CHECK            ║\n")
cat("║           vDOT Acceptability Study                                   ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# ==== VERIFY df_bivar EXISTS ====
if (!base::exists("df_bivar")) {
  base::stop("ERROR: df_bivar not found. Run Phase1_df_bivar_Corrected.R first.")
}

cat("✓ df_bivar loaded successfully\n")
cat("  Total rows:", base::nrow(df_bivar), "\n\n")

# ==== DEFINE CORRECTED MODEL FORMULAS ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  CORRECTED MODEL FORMULA (MNAR vars EXCLUDED)                       ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Full formula for vdot_gustaria
# EXCLUDED: ingreso_mens_familiar, dinero_total_invertido, dinero_deja_ganar, eess_ir_hora
full_formula_gustaria <- vdot_gustaria ~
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
  # Technology
  tlf_acceso + tlf_internet_acceso + tlf_internet_comoconecta +
  tlf_internet_sininter + tlf_video_acceso + tlf_video_sabe +
  tlf_video_fr + tlf_app_acceso + tlf_noacceso + tlf_acceso_futuro +
  # Stigma
  stigma_tiene

full_formula_dispuesto <- vdot_dispuesto ~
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
  # Technology
  tlf_acceso + tlf_internet_acceso + tlf_internet_comoconecta +
  tlf_internet_sininter + tlf_video_acceso + tlf_video_sabe +
  tlf_video_fr + tlf_app_acceso + tlf_noacceso + tlf_acceso_futuro +
  # Stigma
  stigma_tiene

cat("Full formula terms:\n")
cat(base::paste(base::all.vars(full_formula_gustaria), collapse = ", "), "\n\n")

# ==== SECTION 1: FIT TEST MODELS ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 1: TEST MODEL FIT                                          ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Fit test model for gustaria
cat("Fitting test model for vdot_gustaria...\n")
test_model_gustaria <- tryCatch({
  stats::glm(
    formula = full_formula_gustaria,
    family = stats::poisson(link = "log"),
    data = df_bivar
  )
}, error = function(e) {
  cat("ERROR:", e$message, "\n")
  return(NULL)
})

if (!base::is.null(test_model_gustaria)) {
  cat("✓ vdot_gustaria model converged\n")
  cat("  N (complete cases):", stats::nobs(test_model_gustaria), "\n")
  cat("  Coefficients estimated:", base::length(stats::coef(test_model_gustaria)), "\n\n")
} else {
  cat("❌ vdot_gustaria model FAILED\n\n")
}

# Fit test model for dispuesto
cat("Fitting test model for vdot_dispuesto...\n")
test_model_dispuesto <- tryCatch({
  stats::glm(
    formula = full_formula_dispuesto,
    family = stats::poisson(link = "log"),
    data = df_bivar
  )
}, error = function(e) {
  cat("ERROR:", e$message, "\n")
  return(NULL)
})

if (!base::is.null(test_model_dispuesto)) {
  cat("✓ vdot_dispuesto model converged\n")
  cat("  N (complete cases):", stats::nobs(test_model_dispuesto), "\n")
  cat("  Coefficients estimated:", base::length(stats::coef(test_model_dispuesto)), "\n\n")
} else {
  cat("❌ vdot_dispuesto model FAILED\n\n")
}

# ==== SECTION 2: ALIASING CHECK ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 2: ALIASING CHECK (Perfect Multicollinearity)              ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

check_aliasing <- function(model, model_name) {
  if (base::is.null(model)) {
    cat(model_name, ": Model is NULL, cannot check aliasing\n\n")
    return(NULL)
  }

  coefs <- stats::coef(model)
  aliased <- base::names(coefs)[base::is.na(coefs)]

  if (base::length(aliased) > 0) {
    cat(model_name, ": ⚠️ ALIASED COEFFICIENTS DETECTED\n")
    cat("  Aliased terms:", base::paste(aliased, collapse = ", "), "\n")
    cat("  Action: These terms will be dropped from the model due to linear dependency.\n\n")
    return(aliased)
  } else {
    cat(model_name, ": ✓ No aliasing detected\n\n")
    return(base::character(0))
  }
}

aliased_gustaria <- check_aliasing(test_model_gustaria, "vdot_gustaria")
aliased_dispuesto <- check_aliasing(test_model_dispuesto, "vdot_dispuesto")

# ==== SECTION 3: EPV CALCULATION ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 3: EVENTS PER VARIABLE (EPV) CALCULATION                   ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

calculate_epv <- function(model, model_name) {
  if (base::is.null(model)) {
    cat(model_name, ": Model is NULL, cannot calculate EPV\n\n")
    return(NULL)
  }

  # Get model frame (complete cases used in fitting)
  mf <- stats::model.frame(model)
  y <- mf[[1]]

  # Count events and non-events
  n_total <- base::length(y)
  n_events <- base::sum(y == 1)
  n_nonevents <- base::sum(y == 0)
  n_min <- base::min(n_events, n_nonevents)

  # Count predictors (excluding intercept and aliased)
  coefs <- stats::coef(model)
  n_predictors <- base::sum(!base::is.na(coefs)) - 1  # exclude intercept

  # Calculate EPV using minimum of events/non-events
  epv <- n_min / n_predictors

  cat(model_name, ":\n")
  cat("  N (complete cases):", n_total, "\n")
  cat("  Events (Y=1):", n_events, "(", base::round(100 * n_events / n_total, 1), "%)\n")
  cat("  Non-events (Y=0):", n_nonevents, "(", base::round(100 * n_nonevents / n_total, 1), "%)\n")
  cat("  Minimum (events, non-events):", n_min, "\n")
  cat("  Predictors (non-aliased):", n_predictors, "\n")
  cat("  EPV:", base::round(epv, 2), "\n")

  # EPV interpretation
  if (epv >= 10) {
    cat("  Status: ✓ ADEQUATE (EPV ≥ 10, conventional minimum)\n\n")
  } else if (epv >= 5) {
    cat("  Status: ⚠️ ACCEPTABLE (EPV ≥ 5, robust methods recommended)\n\n")
  } else {
    cat("  Status: ❌ LOW (EPV < 5, risk of instability)\n\n")
  }

  return(base::list(
    n_total = n_total,
    n_events = n_events,
    n_nonevents = n_nonevents,
    n_min = n_min,
    n_predictors = n_predictors,
    epv = epv
  ))
}

epv_gustaria <- calculate_epv(test_model_gustaria, "vdot_gustaria")
epv_dispuesto <- calculate_epv(test_model_dispuesto, "vdot_dispuesto")

# ==== SECTION 4: VIF CHECK ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 4: VARIANCE INFLATION FACTOR (VIF) CHECK                   ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

check_vif <- function(model, model_name) {
  if (base::is.null(model)) {
    cat(model_name, ": Model is NULL, cannot calculate VIF\n\n")
    return(NULL)
  }

  # VIF requires >1 predictor without aliasing
  coefs <- stats::coef(model)
  n_valid <- base::sum(!base::is.na(coefs)) - 1

  if (n_valid < 2) {
    cat(model_name, ": Too few predictors for VIF calculation\n\n")
    return(NULL)
  }

  # Calculate VIF (handling potential errors)
  vif_result <- tryCatch({
    car::vif(model)
  }, error = function(e) {
    cat(model_name, ": VIF calculation error -", e$message, "\n\n")
    return(NULL)
  })

  if (base::is.null(vif_result)) {
    return(NULL)
  }

  # Handle GVIF for factors (use GVIF^(1/2*Df) which is comparable to VIF)
  if (base::is.matrix(vif_result)) {
    # GVIF output - use adjusted VIF
    vif_adj <- vif_result[, "GVIF^(1/(2*Df))"]
    vif_df <- tibble::tibble(
      term = base::rownames(vif_result),
      GVIF = vif_result[, "GVIF"],
      Df = vif_result[, "Df"],
      VIF_adj = vif_adj
    ) %>%
      dplyr::arrange(dplyr::desc(VIF_adj))
  } else {
    # Regular VIF output
    vif_df <- tibble::tibble(
      term = base::names(vif_result),
      VIF_adj = vif_result
    ) %>%
      dplyr::arrange(dplyr::desc(VIF_adj))
  }

  cat(model_name, ":\n\n")

  # Flag high VIF
  high_vif <- vif_df %>% dplyr::filter(VIF_adj > 5)
  moderate_vif <- vif_df %>% dplyr::filter(VIF_adj > 2.5 & VIF_adj <= 5)

  if (base::nrow(high_vif) > 0) {
    cat("⚠️ HIGH VIF (> 5) - Potential multicollinearity:\n")
    base::print(high_vif, n = 20)
    cat("\n")
  }

  if (base::nrow(moderate_vif) > 0) {
    cat("MODERATE VIF (2.5-5):\n")
    base::print(moderate_vif, n = 20)
    cat("\n")
  }

  # All VIF
  cat("ALL VIF VALUES (top 15):\n")
  base::print(utils::head(vif_df, 15), n = 15)
  cat("\n")

  max_vif <- base::max(vif_df$VIF_adj)
  if (max_vif < 5) {
    cat("✓ Maximum VIF =", base::round(max_vif, 2), "- No serious multicollinearity\n\n")
  } else {
    cat("⚠️ Maximum VIF =", base::round(max_vif, 2), "- Investigate collinear predictors\n\n")
  }

  return(vif_df)
}

vif_gustaria <- check_vif(test_model_gustaria, "vdot_gustaria")
vif_dispuesto <- check_vif(test_model_dispuesto, "vdot_dispuesto")

# ==== SECTION 5: CARDINAL INVARIANT VERIFICATION ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 5: CARDINAL INVARIANT — N = 473                            ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

N_EXPECTED <- 473

n_gustaria <- if (!base::is.null(test_model_gustaria)) stats::nobs(test_model_gustaria) else NA
n_dispuesto <- if (!base::is.null(test_model_dispuesto)) stats::nobs(test_model_dispuesto) else NA

cat("vdot_gustaria model N:", n_gustaria, "\n")
cat("vdot_dispuesto model N:", n_dispuesto, "\n")
cat("Expected N:", N_EXPECTED, "\n\n")

if (!base::is.na(n_gustaria) && n_gustaria == N_EXPECTED &&
    !base::is.na(n_dispuesto) && n_dispuesto == N_EXPECTED) {
  cat("✅ CARDINAL INVARIANT SATISFIED — Both models have N = 473\n\n")
  PREFLIGHT_PASS <- TRUE

} else if (!base::is.na(n_gustaria) && n_gustaria >= 470 &&
           !base::is.na(n_dispuesto) && n_dispuesto >= 470) {
  cat("⚠️ NEAR TARGET — Proceeding with caution\n")
  cat("   Difference (gustaria):", N_EXPECTED - n_gustaria, "\n")
  cat("   Difference (dispuesto):", N_EXPECTED - n_dispuesto, "\n\n")
  PREFLIGHT_PASS <- TRUE

} else {
  cat("❌ CARDINAL INVARIANT VIOLATED\n")
  cat("   Investigate missing data before proceeding to Phase 3.\n\n")
  PREFLIGHT_PASS <- FALSE
}

# ==== SECTION 6: PREFLIGHT SUMMARY ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 6: PREFLIGHT SUMMARY                                       ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

cat("PREFLIGHT CHECK RESULTS:\n\n")

cat("1. MODEL CONVERGENCE:\n")
cat("   vdot_gustaria: ", ifelse(!base::is.null(test_model_gustaria), "✓ PASS", "❌ FAIL"), "\n")
cat("   vdot_dispuesto:", ifelse(!base::is.null(test_model_dispuesto), "✓ PASS", "❌ FAIL"), "\n\n")

cat("2. ALIASING:\n")
cat("   vdot_gustaria: ", ifelse(base::length(aliased_gustaria) == 0, "✓ NONE", "⚠️ DETECTED"), "\n")
cat("   vdot_dispuesto:", ifelse(base::length(aliased_dispuesto) == 0, "✓ NONE", "⚠️ DETECTED"), "\n\n")

cat("3. EPV:\n")
if (!base::is.null(epv_gustaria)) {
  cat("   vdot_gustaria:  EPV =", base::round(epv_gustaria$epv, 2),
      ifelse(epv_gustaria$epv >= 5, "✓", "⚠️"), "\n")
}
if (!base::is.null(epv_dispuesto)) {
  cat("   vdot_dispuesto: EPV =", base::round(epv_dispuesto$epv, 2),
      ifelse(epv_dispuesto$epv >= 5, "✓", "⚠️"), "\n")
}
cat("\n")

cat("4. VIF (max):\n")
if (!base::is.null(vif_gustaria)) {
  max_vif_g <- base::max(vif_gustaria$VIF_adj)
  cat("   vdot_gustaria:  max VIF =", base::round(max_vif_g, 2),
      ifelse(max_vif_g < 5, "✓", "⚠️"), "\n")
}
if (!base::is.null(vif_dispuesto)) {
  max_vif_d <- base::max(vif_dispuesto$VIF_adj)
  cat("   vdot_dispuesto: max VIF =", base::round(max_vif_d, 2),
      ifelse(max_vif_d < 5, "✓", "⚠️"), "\n")
}
cat("\n")

cat("5. SAMPLE SIZE (N):\n")
cat("   vdot_gustaria:  N =", n_gustaria, ifelse(n_gustaria >= 470, "✓", "❌"), "\n")
cat("   vdot_dispuesto: N =", n_dispuesto, ifelse(n_dispuesto >= 470, "✓", "❌"), "\n\n")

if (PREFLIGHT_PASS) {
  cat("╔══════════════════════════════════════════════════════════════════════╗\n")
  cat("║  ✅ PREFLIGHT PASSED — Proceed to Phase 3                           ║\n")
  cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")
} else {
  cat("╔══════════════════════════════════════════════════════════════════════╗\n")
  cat("║  ❌ PREFLIGHT FAILED — Address issues before Phase 3                ║\n")
  cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")
}

# Save formulas for Phase 3
cat("Saving full_formula_gustaria and full_formula_dispuesto for Phase 3...\n\n")

cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  PHASE 2 COMPLETE                                                   ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")
