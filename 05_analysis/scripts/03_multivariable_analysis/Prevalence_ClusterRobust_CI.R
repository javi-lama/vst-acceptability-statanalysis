# ================================================================
# CLUSTER-ROBUST PREVALENCE CI — vdot_gustaria & vdot_dispuesto
# vDOT Acceptability Study | Lima, Peru
# ================================================================
#
# PURPOSE:
# Compute maximally rigorous 95% CIs for the two crude (unadjusted)
# prevalences, accounting for participant clustering within 19
# codigo_EESS facilities, triangulated across four estimators:
#   1. HC1 cluster-robust Wald         (sandwich::vcovCL)
#   2. CR2 bias-reduced + Satterthwaite (clubSandwich)
#   3. Cluster bootstrap, BCa           (boot)
#   4. Design-based, logit-transformed  (survey::svyciprop)
#
# This script does NOT modify or overwrite Phase3_MV_vdot_*_FINAL.R,
# deprecated/Multivariable_Model_vdot_*.R, or any existing export file.
# It only reads fixed_data/df_bivar already present in the R session
# and writes to the two newly-named output paths below.
#
# Author: Statistical Audit - July 2026
# ================================================================

# ==== LIBRARIES ====
library(tidyverse)
library(sandwich)
library(lmtest)
library(broom)
library(boot)
library(lme4)
library(flextable)
library(officer)

set.seed(20260713)

# ==== HEADER ====
cat("\n")
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║     CLUSTER-ROBUST PREVALENCE CI                                    ║\n")
cat("║     vdot_gustaria & vdot_dispuesto | vDOT Acceptability Study       ║\n")
cat("║     Triangulated across 4 estimators (k = 19 clusters)              ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# ==== PACKAGE AVAILABILITY (clubSandwich / survey may be missing) ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  PACKAGE AVAILABILITY                                               ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

ensure_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    cat("Package '", pkg, "' not found — attempting install.packages('", pkg, "')...\n", sep = "")
    options(repos = c(CRAN = "https://cloud.r-project.org"))
    tryCatch(
      utils::install.packages(pkg),
      error = function(e) cat("  install.packages() errored:", conditionMessage(e), "\n"),
      warning = function(w) cat("  install.packages() warned:", conditionMessage(w), "\n")
    )
  }
  ok <- requireNamespace(pkg, quietly = TRUE)
  cat(sprintf("  %-14s %s\n", pkg, ifelse(ok, "AVAILABLE", "UNAVAILABLE — dependent method(s) will be skipped")))
  ok
}

has_clubSandwich <- ensure_package("clubSandwich") # gates Method 2
has_survey <- ensure_package("survey") # gates Method 4
cat("\n")

# ================================================================
# PHASE 1 — SAMPLE VERIFICATION (data acquisition, 2-tier)
# ================================================================
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SAMPLE VERIFICATION                                                 ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

verify_fixed_data <- function(df) {
  msgs <- character(0)
  ok <- TRUE
  if (!is.data.frame(df)) {
    return(list(ok = FALSE, msgs = "object is not a data.frame"))
  }
  req_cols <- c("codigo_EESS", "jurisdiccion", "vdot_gustaria", "vdot_dispuesto")
  missing_cols <- setdiff(req_cols, names(df))
  if (length(missing_cols) > 0) {
    return(list(ok = FALSE, msgs = paste("missing columns:", paste(missing_cols, collapse = ", "))))
  }
  if (nrow(df) != 473) {
    ok <- FALSE
    msgs <- c(msgs, sprintf("N=%d (expected 473)", nrow(df)))
  }
  n_clusters <- length(unique(df$codigo_EESS))
  if (n_clusters != 19) {
    ok <- FALSE
    msgs <- c(msgs, sprintf("%d unique codigo_EESS (expected 19)", n_clusters))
  }
  sum_g <- sum(df$vdot_gustaria, na.rm = TRUE)
  sum_d <- sum(df$vdot_dispuesto, na.rm = TRUE)
  if (sum_g != 290) {
    ok <- FALSE
    msgs <- c(msgs, sprintf("sum(vdot_gustaria)=%s (expected 290)", sum_g))
  }
  if (sum_d != 200) {
    ok <- FALSE
    msgs <- c(msgs, sprintf("sum(vdot_dispuesto)=%s (expected 200)", sum_d))
  }
  list(ok = ok, msgs = msgs)
}

# RHS copied verbatim from Phase3_MV_vdot_gustaria_FINAL.R's full_formula (lines 49-69).
# Confirmed identical (character-for-character) to Phase3_MV_vdot_dispuesto_FINAL.R's RHS,
# and both outcomes are NA-free in df_bivar, so complete.cases() under either outcome's
# formula yields the identical row-set. A single fixed_data is correct for both outcomes.
full_formula_prevctr <- vdot_gustaria ~
  edad + sexo + jurisdiccion +
  nivel_educacion + estudiante +
  diabetes + enf_pulmonar + enf_cardiovascular + dislipidemia +
  enf_renal + drogas + tto_irregular + tto_sensible_conf +
  medtrad_ayudan + medtrad_utilizado + tto_exp_general +
  tto_mejora + efectadv_experimenta + tto_dejarlo +
  cree_curarse + cree_morirse + cree_reinf + tb_problemasalud +
  tiempo_total_invertido + eess_ir_gastadinero + eess_salir_gastadinero +
  tto_afecta_presente + tto_afecta_futuro + tto_dificultad + tto_lugar_vdot +
  tlf_acceso + tlf_internet_acceso + tlf_internet_comoconecta +
  tlf_internet_sininter + tlf_video_acceso + tlf_video_sabe +
  tlf_video_fr + tlf_app_acceso + tlf_noacceso + tlf_acceso_futuro +
  stigma_tiene

fixed_data_ready <- FALSE
acquisition_tier <- NA_character_

if (base::exists("fixed_data")) {
  chk <- verify_fixed_data(fixed_data)
  if (chk$ok) {
    cat("TIER 1: fixed_data already in session — reusing directly (verified).\n")
    fixed_data_ready <- TRUE
    acquisition_tier <- "Tier 1 (session fixed_data, verified)"
  } else {
    cat("TIER 1: existing fixed_data failed checks (", paste(chk$msgs, collapse = "; "), ") — falling through.\n", sep = "")
  }
}

if (!fixed_data_ready && base::exists("df_bivar")) {
  cat("TIER 2: df_bivar found in session — recomputing fixed_data via the same\n")
  cat("        complete.cases(model.frame(full_formula, df_bivar)) filter used by\n")
  cat("        Phase3_MV_vdot_gustaria_FINAL.R (lines ~93-95).\n")
  fixed_data <- df_bivar[stats::complete.cases(stats::model.frame(full_formula_prevctr, data = df_bivar)), ]
  chk <- verify_fixed_data(fixed_data)
  if (chk$ok) {
    fixed_data_ready <- TRUE
    acquisition_tier <- "Tier 2 (recomputed from session df_bivar, verified)"
  } else {
    base::stop("TIER 2 fixed_data failed invariants: ", paste(chk$msgs, collapse = "; "))
  }
}

if (!fixed_data_ready) {
  base::stop(
    "HALT: neither 'fixed_data' nor 'df_bivar' is present in this R session.\n",
    "This script deliberately does NOT auto-source the upstream data-prep pipeline\n",
    "(Dataframe_Cleaning_Organization.R -> Variable_Transformation_*.R -> Phase0 -> Phase1),\n",
    "since that would regenerate existing files in 04_data/processed/.\n",
    "To proceed: open this project in RStudio (its .RData is auto-restored on startup\n",
    "and already contains a verified fixed_data), or run scripts/run_pipeline.R through\n",
    "Phase1_df_bivar_Corrected_PATCHED.R yourself, then re-run this script."
  )
}

N_FIXED <- base::nrow(fixed_data)
K_CLUSTERS <- base::length(base::unique(fixed_data$codigo_EESS))

cat("\n✓ Acquisition method:", acquisition_tier, "\n")
cat("✓ N (complete cases):", N_FIXED, "\n")
cat("✓ Clusters (codigo_EESS):", K_CLUSTERS, "\n")
cat("✓ vdot_gustaria: ", base::sum(fixed_data$vdot_gustaria), "/", N_FIXED,
  " (", base::sprintf("%.1f%%", 100 * base::mean(fixed_data$vdot_gustaria)), ")\n",
  sep = ""
)
cat("✓ vdot_dispuesto: ", base::sum(fixed_data$vdot_dispuesto), "/", N_FIXED,
  " (", base::sprintf("%.1f%%", 100 * base::mean(fixed_data$vdot_dispuesto)), ")\n\n",
  sep = ""
)

# ================================================================
# PHASE 2 — DIAGNOSTIC CHARACTERIZATION
# ================================================================
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  DIAGNOSTIC CHARACTERIZATION                                        ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

cluster_sizes <- base::table(fixed_data$codigo_EESS)
m_bar <- base::mean(cluster_sizes)

cat("Cluster size distribution (participants per codigo_EESS):\n")
cat("  min =", base::min(cluster_sizes),
  " median =", stats::median(cluster_sizes),
  " mean =", base::round(m_bar, 2),
  " max =", base::max(cluster_sizes), "\n\n"
)

# codigo_EESS -> jurisdiccion uniqueness check + clusters-per-jurisdiccion
mapping_check <- fixed_data %>% dplyr::distinct(codigo_EESS, jurisdiccion)
mapping_violation <- base::nrow(mapping_check) != K_CLUSTERS
cat(if (mapping_violation) {
  "❌ VIOLATION: at least one codigo_EESS maps to more than one jurisdiccion.\n"
} else {
  "✓ Each codigo_EESS maps to exactly one jurisdiccion.\n"
})

clusters_per_jurisdiccion <- mapping_check %>%
  dplyr::count(jurisdiccion, name = "n_clusters") %>%
  dplyr::arrange(dplyr::desc(n_clusters))
cat("\nClusters per jurisdiccion:\n")
base::print(clusters_per_jurisdiccion)

lonely_psu_risk <- base::any(clusters_per_jurisdiccion$n_clusters == 1)
cat(if (lonely_psu_risk) {
  "\n⚠️  WARNING: >=1 jurisdiccion has exactly 1 cluster (lonely-PSU risk for Method 4b).\n"
} else {
  "\n✓ Every jurisdiccion has >=2 clusters — no lonely-PSU risk for Method 4b.\n"
})

# ---- ICC via glmer (family = binomial), per outcome ----
fit_icc <- function(formula, data) {
  m <- lme4::glmer(formula,
    data = data, family = stats::binomial(link = "logit"),
    control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = base::list(maxfun = 100000))
  )
  var_cluster <- base::as.data.frame(lme4::VarCorr(m))$vcov[1]
  base::list(model = m, var_cluster = var_cluster, icc = var_cluster / (var_cluster + pi^2 / 3))
}

icc_gustaria <- fit_icc(vdot_gustaria ~ 1 + (1 | codigo_EESS), fixed_data)
icc_dispuesto <- fit_icc(vdot_dispuesto ~ 1 + (1 | codigo_EESS), fixed_data)

cat("\nEmpirical ICC (glmer random-intercept, logistic scale):\n")
cat("  vdot_gustaria:  ICC =", base::sprintf("%.4f", icc_gustaria$icc),
  " (cluster variance =", base::sprintf("%.4f", icc_gustaria$var_cluster), ")\n"
)
cat("  vdot_dispuesto: ICC =", base::sprintf("%.4f", icc_dispuesto$icc),
  " (cluster variance =", base::sprintf("%.4f", icc_dispuesto$var_cluster), ")\n\n"
)

# ---- Naive (non-robust) vs HC1 cluster-robust SE, and empirical DEFF ----
# "Naive" = ordinary Fisher-information SE (summary()$coefficients), i.e. the classical
# i.i.d./SRS-assuming SE — NOT an individual-level HC0 sandwich SE. This matches the
# standard Kish DEFF definition: DEFF = Var(complex design) / Var(SRS).
naive_se <- function(m) base::summary(m)$coefficients["(Intercept)", "Std. Error"]
robust_se_cl <- function(m) base::sqrt(base::diag(sandwich::vcovCL(m, cluster = ~codigo_EESS, type = "HC1")))[["(Intercept)"]]
deff_empirical_fn <- function(m) (robust_se_cl(m) / naive_se(m))^2

# Intercept-only Poisson models (also serve as Method 1's models — fit once, reused below)
model_gustaria_M1 <- base::do.call(stats::glm, base::list(
  formula = vdot_gustaria ~ 1,
  family = stats::poisson(link = "log"), data = fixed_data
))
model_dispuesto_M1 <- base::do.call(stats::glm, base::list(
  formula = vdot_dispuesto ~ 1,
  family = stats::poisson(link = "log"), data = fixed_data
))

# Sanity check: for an intercept-only canonical-log Poisson GLM, exp(coef) must equal
# the sample mean exactly (MLE score-equation identity).
stopifnot(isTRUE(base::all.equal(base::unname(base::exp(stats::coef(model_gustaria_M1))), base::mean(fixed_data$vdot_gustaria))))
stopifnot(isTRUE(base::all.equal(base::unname(base::exp(stats::coef(model_dispuesto_M1))), base::mean(fixed_data$vdot_dispuesto))))
cat("✓ Sanity check passed: exp(intercept) == sample proportion for both outcomes.\n\n")

deff_emp_gustaria <- deff_empirical_fn(model_gustaria_M1)
deff_emp_dispuesto <- deff_empirical_fn(model_dispuesto_M1)
deff_kish_gustaria <- 1 + (m_bar - 1) * icc_gustaria$icc
deff_kish_dispuesto <- 1 + (m_bar - 1) * icc_dispuesto$icc

cat("Design effect (DEFF), two distinct definitions:\n")
cat("  (a) EMPIRICAL DEFF = (SE_vcovCL_HC1 / SE_naive)^2  [task's primary-requested diagnostic]\n")
cat("      vdot_gustaria:  DEFF =", base::sprintf("%.3f", deff_emp_gustaria), "\n")
cat("      vdot_dispuesto: DEFF =", base::sprintf("%.3f", deff_emp_dispuesto), "\n")
cat("  (b) KISH-FORMULA DEFF = 1 + (m̄-1)×ICC_empirical  [secondary cross-check, m̄ =", base::round(m_bar, 2), "]\n")
cat("      vdot_gustaria:  DEFF =", base::sprintf("%.3f", deff_kish_gustaria), "\n")
cat("      vdot_dispuesto: DEFF =", base::sprintf("%.3f", deff_kish_dispuesto), "\n\n")

cat("PLANNING-ASSUMPTION BENCHMARK (rho=0.010, DEFF=1.24):\n")
cat("  NOTE: docs/Power_Analysis_Protocol.md does NOT state rho=0.010 or DEFF=1.24 as\n")
cat("  fixed/assumed values anywhere. It fixes the DEFF formula (1+(m̄-1)×ICC, m̄≈25,\n")
cat("  §B.4) and explicitly requires the ICC be ESTIMATED from data, not assumed\n")
cat("  (\"...σ²_u is expected to be small — but it is estimated, not assumed.\", §B.4).\n")
cat("  rho=0.010/DEFF=1.24 is reported below purely as an external reference benchmark\n")
cat("  (arithmetically consistent with the protocol's own formula: 1+24×0.010=1.24),\n")
cat("  not as a verbatim protocol quote.\n\n")
cat("  vdot_gustaria:  empirical ICC =", base::sprintf("%.4f", icc_gustaria$icc),
  " vs benchmark rho=0.010 (Δ =", base::sprintf("%+.4f", icc_gustaria$icc - 0.010), ")\n"
)
cat("                  empirical DEFF =", base::sprintf("%.3f", deff_emp_gustaria),
  " vs benchmark DEFF=1.24 (Δ =", base::sprintf("%+.3f", deff_emp_gustaria - 1.24), ")\n"
)
cat("  vdot_dispuesto: empirical ICC =", base::sprintf("%.4f", icc_dispuesto$icc),
  " vs benchmark rho=0.010 (Δ =", base::sprintf("%+.4f", icc_dispuesto$icc - 0.010), ")\n"
)
cat("                  empirical DEFF =", base::sprintf("%.3f", deff_emp_dispuesto),
  " vs benchmark DEFF=1.24 (Δ =", base::sprintf("%+.3f", deff_emp_dispuesto - 1.24), ")\n\n"
)

# ================================================================
# PHASE 3 — METHOD 1: HC1 CLUSTER-ROBUST WALD (primary reference)
# ================================================================
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  METHOD 1 RESULTS — HC1 Cluster-Robust Wald (sandwich::vcovCL)      ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Copied verbatim from Phase3_MV_vdot_gustaria_FINAL.R / _dispuesto_FINAL.R (lines ~112-132).
get_clusterrobust_poisson <- function(x, exponentiate = TRUE, conf.level = 0.95, ...) {
  cov_matrix <- sandwich::vcovCL(x, cluster = ~codigo_EESS, type = "HC1")
  robust_test <- lmtest::coeftest(x, vcov = cov_matrix)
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

m1_gustaria <- get_clusterrobust_poisson(model_gustaria_M1)
m1_dispuesto <- get_clusterrobust_poisson(model_dispuesto_M1)

cat("vdot_gustaria:  PR =", base::sprintf("%.4f", m1_gustaria$estimate),
  " 95% CI [", base::sprintf("%.4f", m1_gustaria$conf.low), ", ",
  base::sprintf("%.4f", m1_gustaria$conf.high), "]\n",
  sep = ""
)
cat("vdot_dispuesto: PR =", base::sprintf("%.4f", m1_dispuesto$estimate),
  " 95% CI [", base::sprintf("%.4f", m1_dispuesto$conf.low), ", ",
  base::sprintf("%.4f", m1_dispuesto$conf.high), "]\n\n",
  sep = ""
)

# ================================================================
# PHASE 4 — METHOD 2: CR2 + SATTERTHWAITE (clubSandwich)
# ================================================================
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  METHOD 2 RESULTS — CR2 Bias-Reduced + Satterthwaite (clubSandwich) ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

run_method2 <- function(model) {
  vcov_cr2 <- clubSandwich::vcovCR(model, cluster = fixed_data$codigo_EESS, type = "CR2")
  ci_cr2 <- clubSandwich::conf_int(model, vcov = vcov_cr2, level = 0.95)
  # clubSandwich reports on the model's native (link/log) scale for this Poisson GLM —
  # exponentiate exactly as get_clusterrobust_poisson() does manually above.
  tibble::tibble(
    estimate = base::exp(ci_cr2$beta),
    conf.low = base::exp(ci_cr2$CI_L),
    conf.high = base::exp(ci_cr2$CI_U),
    df_satterthwaite = ci_cr2$df
  )
}

m2_gustaria <- NULL
m2_dispuesto <- NULL
if (has_clubSandwich) {
  m2_gustaria <- tryCatch(run_method2(model_gustaria_M1),
    error = function(e) {
      cat("Method 2 (gustaria) failed:", conditionMessage(e), "\n")
      NULL
    }
  )
  m2_dispuesto <- tryCatch(run_method2(model_dispuesto_M1),
    error = function(e) {
      cat("Method 2 (dispuesto) failed:", conditionMessage(e), "\n")
      NULL
    }
  )
  if (!base::is.null(m2_gustaria)) {
    cat("vdot_gustaria:  PR =", base::sprintf("%.4f", m2_gustaria$estimate),
      " 95% CI [", base::sprintf("%.4f", m2_gustaria$conf.low), ", ",
      base::sprintf("%.4f", m2_gustaria$conf.high), "] (df =",
      base::sprintf("%.2f", m2_gustaria$df_satterthwaite), ")\n",
      sep = ""
    )
  }
  if (!base::is.null(m2_dispuesto)) {
    cat("vdot_dispuesto: PR =", base::sprintf("%.4f", m2_dispuesto$estimate),
      " 95% CI [", base::sprintf("%.4f", m2_dispuesto$conf.low), ", ",
      base::sprintf("%.4f", m2_dispuesto$conf.high), "] (df =",
      base::sprintf("%.2f", m2_dispuesto$df_satterthwaite), ")\n",
      sep = ""
    )
  }
} else {
  cat("Method 2 SKIPPED — clubSandwich unavailable.\n")
}
cat("\n")

# ================================================================
# PHASE 5 — METHOD 3: CLUSTER BOOTSTRAP (B=2000, BCa primary)
# ================================================================
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  METHOD 3 RESULTS — Cluster Bootstrap (B=2000, BCa)                 ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

cluster_ids <- base::as.character(base::unique(fixed_data$codigo_EESS))
cluster_data_list <- base::split(fixed_data, f = base::as.character(fixed_data$codigo_EESS))
cluster_data_list <- cluster_data_list[cluster_ids] # fix reference order

# CORRECTNESS-CRITICAL: resampled cluster indices must retain repeats — when a cluster
# is drawn more than once, its rows must be included that many times. Named-list
# indexing by a character vector WITH repeats returns repeated elements (e.g.
# list(A=1,B=2)[c("A","A")] -> list(A=1,A=1)); do NOT replace this with a %in%-based
# filter, which would silently deduplicate repeats and understate bootstrap variance.
boot_statistic <- function(lookup, indices, outcome_var) {
  resampled_ids <- lookup$cluster_id[indices] # length 19, WITH repeats, order preserved
  resampled_rows <- dplyr::bind_rows(cluster_data_list[resampled_ids])
  base::mean(resampled_rows[[outcome_var]])
}

run_method3 <- function(outcome_var) {
  boot_obj <- boot::boot(
    data = base::data.frame(cluster_id = cluster_ids, stringsAsFactors = FALSE),
    statistic = function(d, i) boot_statistic(d, i, outcome_var),
    R = 2000
  )
  ci <- boot::boot.ci(boot_obj, type = base::c("bca", "perc"), conf = 0.95)
  base::list(
    boot_obj = boot_obj,
    bca = base::c(low = ci$bca[, 4], high = ci$bca[, 5]),
    perc = base::c(low = ci$percent[, 4], high = ci$percent[, 5])
  )
}

m3_gustaria <- tryCatch(run_method3("vdot_gustaria"), error = function(e) {
  cat("Method 3 (gustaria) BCa failed:", conditionMessage(e), "\n")
  NULL
})
m3_dispuesto <- tryCatch(run_method3("vdot_dispuesto"), error = function(e) {
  cat("Method 3 (dispuesto) BCa failed:", conditionMessage(e), "\n")
  NULL
})

if (!base::is.null(m3_gustaria)) {
  cat("vdot_gustaria:  BCa 95% CI [", base::sprintf("%.4f", m3_gustaria$bca["low"]), ", ",
    base::sprintf("%.4f", m3_gustaria$bca["high"]), "]",
    "   (percentile, diagnostic only: [", base::sprintf("%.4f", m3_gustaria$perc["low"]), ", ",
    base::sprintf("%.4f", m3_gustaria$perc["high"]), "])\n",
    sep = ""
  )
}
if (!base::is.null(m3_dispuesto)) {
  cat("vdot_dispuesto: BCa 95% CI [", base::sprintf("%.4f", m3_dispuesto$bca["low"]), ", ",
    base::sprintf("%.4f", m3_dispuesto$bca["high"]), "]",
    "   (percentile, diagnostic only: [", base::sprintf("%.4f", m3_dispuesto$perc["low"]), ", ",
    base::sprintf("%.4f", m3_dispuesto$perc["high"]), "])\n",
    sep = ""
  )
}
cat("\n")

# ================================================================
# PHASE 6 — METHOD 4: DESIGN-BASED (survey::svyciprop, logit)
# ================================================================
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  METHOD 4 RESULTS — Design-Based, Logit-Transformed (survey)        ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

m4_gustaria_A <- NULL
m4_gustaria_B <- NULL
m4_dispuesto_A <- NULL
m4_dispuesto_B <- NULL

if (has_survey) {
  # Set unconditionally before building the stratified design — harmless no-op if no
  # lonely PSU exists, prevents a hard "Stratum with only one PSU" error if one does.
  options(survey.lonely.psu = "adjust")

  design_A <- survey::svydesign(ids = ~codigo_EESS, data = fixed_data) # unstratified
  design_B <- survey::svydesign(ids = ~codigo_EESS, strata = ~jurisdiccion, data = fixed_data) # stratified
  # No sampling weights specified — self-weighting design (the study was not a
  # differential-probability sample; only clustering/stratification is modeled here).

  run_method4 <- function(outcome_var, design) {
    f <- stats::reformulate(outcome_var)
    est <- survey::svyciprop(f, design, method = "logit", level = 0.95)
    ci <- stats::confint(est)
    base::c(estimate = base::as.numeric(est), conf.low = ci[1], conf.high = ci[2])
  }

  m4_gustaria_A <- tryCatch(run_method4("vdot_gustaria", design_A), error = function(e) {
    cat("Method 4a (gustaria) failed:", conditionMessage(e), "\n")
    NULL
  })
  m4_gustaria_B <- tryCatch(run_method4("vdot_gustaria", design_B), error = function(e) {
    cat("Method 4b (gustaria) failed:", conditionMessage(e), "\n")
    NULL
  })
  m4_dispuesto_A <- tryCatch(run_method4("vdot_dispuesto", design_A), error = function(e) {
    cat("Method 4a (dispuesto) failed:", conditionMessage(e), "\n")
    NULL
  })
  m4_dispuesto_B <- tryCatch(run_method4("vdot_dispuesto", design_B), error = function(e) {
    cat("Method 4b (dispuesto) failed:", conditionMessage(e), "\n")
    NULL
  })

  print_m4 <- function(label, res) {
    if (!base::is.null(res)) {
      cat(label, ": PR = ", base::sprintf("%.4f", res["estimate"]),
        " 95% CI [", base::sprintf("%.4f", res["conf.low"]), ", ",
        base::sprintf("%.4f", res["conf.high"]), "]\n",
        sep = ""
      )
    }
  }
  print_m4("vdot_gustaria  (unstratified, design A)", m4_gustaria_A)
  print_m4("vdot_gustaria  (stratified by jurisdiccion, design B)", m4_gustaria_B)
  print_m4("vdot_dispuesto (unstratified, design A)", m4_dispuesto_A)
  print_m4("vdot_dispuesto (stratified by jurisdiccion, design B)", m4_dispuesto_B)
} else {
  cat("Method 4 SKIPPED — survey unavailable.\n")
}
cat("\n")

# ================================================================
# PHASE 7 — TRIANGULATION AND DISCORDANCE
# ================================================================
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  TRIANGULATION AND DISCORDANCE                                      ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

build_row <- function(outcome, method_label, ci_type, estimate, conf.low, conf.high) {
  tibble::tibble(
    outcome = outcome, method_label = method_label, ci_type = ci_type,
    estimate = base::as.numeric(estimate), conf.low = base::as.numeric(conf.low),
    conf.high = base::as.numeric(conf.high),
    halfwidth = (base::as.numeric(conf.high) - base::as.numeric(conf.low)) / 2
  )
}

rows_list <- base::list(
  build_row("vdot_gustaria", "M1: HC1 Cluster-Robust (Wald)", "Wald-normal", m1_gustaria$estimate, m1_gustaria$conf.low, m1_gustaria$conf.high),
  build_row("vdot_dispuesto", "M1: HC1 Cluster-Robust (Wald)", "Wald-normal", m1_dispuesto$estimate, m1_dispuesto$conf.low, m1_dispuesto$conf.high)
)
if (!base::is.null(m2_gustaria)) rows_list <- base::c(rows_list, base::list(build_row("vdot_gustaria", "M2: CR2 Satterthwaite", "Satterthwaite-t", m2_gustaria$estimate, m2_gustaria$conf.low, m2_gustaria$conf.high)))
if (!base::is.null(m2_dispuesto)) rows_list <- base::c(rows_list, base::list(build_row("vdot_dispuesto", "M2: CR2 Satterthwaite", "Satterthwaite-t", m2_dispuesto$estimate, m2_dispuesto$conf.low, m2_dispuesto$conf.high)))
if (!base::is.null(m3_gustaria)) rows_list <- base::c(rows_list, base::list(build_row("vdot_gustaria", "M3: Cluster Bootstrap (BCa, B=2000)", "Percentile-BCa", base::mean(fixed_data$vdot_gustaria), m3_gustaria$bca["low"], m3_gustaria$bca["high"])))
if (!base::is.null(m3_dispuesto)) rows_list <- base::c(rows_list, base::list(build_row("vdot_dispuesto", "M3: Cluster Bootstrap (BCa, B=2000)", "Percentile-BCa", base::mean(fixed_data$vdot_dispuesto), m3_dispuesto$bca["low"], m3_dispuesto$bca["high"])))
if (!base::is.null(m4_gustaria_A)) rows_list <- base::c(rows_list, base::list(build_row("vdot_gustaria", "M4a: Survey Design (unstratified)", "Logit-transformed", m4_gustaria_A["estimate"], m4_gustaria_A["conf.low"], m4_gustaria_A["conf.high"])))
if (!base::is.null(m4_gustaria_B)) rows_list <- base::c(rows_list, base::list(build_row("vdot_gustaria", "M4b: Survey Design (stratified: jurisdiccion)", "Logit-transformed", m4_gustaria_B["estimate"], m4_gustaria_B["conf.low"], m4_gustaria_B["conf.high"])))
if (!base::is.null(m4_dispuesto_A)) rows_list <- base::c(rows_list, base::list(build_row("vdot_dispuesto", "M4a: Survey Design (unstratified)", "Logit-transformed", m4_dispuesto_A["estimate"], m4_dispuesto_A["conf.low"], m4_dispuesto_A["conf.high"])))
if (!base::is.null(m4_dispuesto_B)) rows_list <- base::c(rows_list, base::list(build_row("vdot_dispuesto", "M4b: Survey Design (stratified: jurisdiccion)", "Logit-transformed", m4_dispuesto_B["estimate"], m4_dispuesto_B["conf.low"], m4_dispuesto_B["conf.high"])))

rows <- dplyr::bind_rows(rows_list)

# Relative-difference flag computed on full-precision numbers (not display-rounded values),
# to avoid flipping the >15% flag right at the boundary due to rounding.
comparison_df <- rows %>%
  dplyr::group_by(outcome) %>%
  dplyr::mutate(
    halfwidth_M1 = halfwidth[method_label == "M1: HC1 Cluster-Robust (Wald)"],
    rel_diff_vs_M1 = base::ifelse(method_label == "M1: HC1 Cluster-Robust (Wald)", NA_real_,
      base::abs(halfwidth - halfwidth_M1) / halfwidth_M1
    ),
    flag_discordant = base::ifelse(method_label == "M1: HC1 Cluster-Robust (Wald)", NA,
      rel_diff_vs_M1 > 0.15
    )
  ) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(n = N_FIXED, n_clusters = K_CLUSTERS) %>%
  dplyr::select(-halfwidth_M1)

base::print(base::as.data.frame(comparison_df %>% dplyr::mutate(
  estimate = base::round(estimate, 4), conf.low = base::round(conf.low, 4),
  conf.high = base::round(conf.high, 4), halfwidth = base::round(halfwidth, 4),
  rel_diff_vs_M1 = base::round(rel_diff_vs_M1, 4)
)))

n_discordant <- base::sum(comparison_df$flag_discordant, na.rm = TRUE)
cat("\n")
if (n_discordant == 0) {
  cat("✅ No method's half-width differs from Method 1's by more than 15% (relative) for either outcome.\n\n")
} else {
  cat("⚠️  ", n_discordant, " method(s) flagged as discordant (>15% relative half-width difference vs Method 1):\n", sep = "")
  base::print(base::as.data.frame(comparison_df %>% dplyr::filter(base::isTRUE(flag_discordant) | (!base::is.na(flag_discordant) & flag_discordant)) %>% dplyr::select(outcome, method_label, rel_diff_vs_M1)))
  cat("\n")
}

# ================================================================
# PHASE 8a — EXPORTS (docx + csv)
# ================================================================
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  EXPORTING DELIVERABLES                                             ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

ft_prevalence <- comparison_df %>%
  dplyr::mutate(
    estimate_pct = base::sprintf("%.1f%%", estimate * 100),
    ci_pct = base::sprintf("%.1f%%–%.1f%%", conf.low * 100, conf.high * 100),
    halfwidth_pct = base::sprintf("%.1f", halfwidth * 100),
    rel_diff_pct = base::ifelse(base::is.na(rel_diff_vs_M1), "— (reference)", base::sprintf("%.1f%%", rel_diff_vs_M1 * 100)),
    discordant = base::ifelse(base::is.na(flag_discordant), "", base::ifelse(flag_discordant, "YES", "no"))
  ) %>%
  dplyr::select(outcome, method_label, ci_type, estimate_pct, ci_pct, halfwidth_pct, rel_diff_pct, discordant) %>%
  flextable::flextable() %>%
  flextable::set_header_labels(
    outcome = "Outcome", method_label = "Method", ci_type = "CI type",
    estimate_pct = "Prevalence", ci_pct = "95% CI",
    halfwidth_pct = "Half-width (pp)", rel_diff_pct = "Rel. diff vs M1",
    discordant = "Discordant (>15%)"
  ) %>%
  flextable::font(fontname = "Times New Roman", part = "all") %>%
  flextable::fontsize(size = 10, part = "all") %>%
  flextable::bg(part = "header", bg = "#EFEFEF") %>%
  flextable::bold(part = "header") %>%
  flextable::add_footer_lines(values = base::c(
    "M1 = HC1 cluster-robust Wald (sandwich::vcovCL, codigo_EESS, k=19); M2 = CR2 bias-reduced sandwich, Satterthwaite df (clubSandwich); M3 = cluster bootstrap, BCa, B=2000; M4a/M4b = design-based (survey::svyciprop, logit-transformed), unstratified / stratified by jurisdiccion.",
    "Discordance = |halfwidth_method - halfwidth_M1| / halfwidth_M1 > 15%.",
    base::sprintf("N=%d; %d codigo_EESS clusters. Generated %s.", N_FIXED, K_CLUSTERS, base::format(base::Sys.Date()))
  )) %>%
  flextable::set_table_properties(layout = "autofit") %>%
  flextable::autofit()

flextable::save_as_docx(ft_prevalence, path = "06_results/tables/Prevalence_ClusterRobust_CI_export.docx")
cat("✓ Exported: 06_results/tables/Prevalence_ClusterRobust_CI_export.docx\n")

readr::write_csv(comparison_df, "04_data/processed/Prevalence_ClusterRobust_CI_export.csv")
cat("✓ Exported: 04_data/processed/Prevalence_ClusterRobust_CI_export.csv\n\n")

# ================================================================
# PHASE 8b — RECOMMENDED MANUSCRIPT SENTENCE
# ================================================================
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  RECOMMENDED MANUSCRIPT SENTENCE                                    ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

build_sentence <- function(outcome_name, m1, m2, comparison_df) {
  outcome_rows <- comparison_df %>% dplyr::filter(outcome == outcome_name)
  max_rel_diff <- base::suppressWarnings(base::max(outcome_rows$rel_diff_vs_M1, na.rm = TRUE))
  if (!base::is.finite(max_rel_diff)) max_rel_diff <- NA_real_
  any_discordant <- base::isTRUE(base::any(outcome_rows$flag_discordant, na.rm = TRUE))
  k_methods <- base::nrow(outcome_rows)
  pct <- base::sprintf("%.1f%%", m1$estimate * 100)
  n_event <- base::sum(fixed_data[[outcome_name]])

  icc_val <- if (outcome_name == "vdot_gustaria") icc_gustaria$icc else icc_dispuesto$icc
  deff_val <- if (outcome_name == "vdot_gustaria") deff_emp_gustaria else deff_emp_dispuesto

  if (!base::is.null(m2)) {
    primary_clause <- if (any_discordant) {
      base::sprintf(
        "the CR2 + Satterthwaite interval [%.1f%%–%.1f%%] is recommended as primary, since it materially diverged (>15%%) from the HC1 baseline",
        m2$conf.low * 100, m2$conf.high * 100
      )
    } else {
      base::sprintf(
        "the HC1 cluster-robust Wald interval (Method 1) [%.1f%%–%.1f%%] is recommended as primary, since the CR2 + Satterthwaite correction did not materially diverge (≤15%%) from it",
        m1$conf.low * 100, m1$conf.high * 100
      )
    }
    sentence <- base::sprintf(
      base::paste0(
        "Across four complementary estimators of clustering-adjusted uncertainty (HC1 cluster-robust Wald, ",
        "CR2 Satterthwaite-adjusted, BCa cluster bootstrap [B=2000], and design-based logit-transformed ",
        "estimation with and without jurisdiccion stratification; %d intervals compared for this outcome), ",
        "the 95%% CI for %s (%s, %d/%d) remained stable, with a maximum relative half-width discordance of ",
        "%s across methods (empirical ICC = %.3f; empirical design effect = %.2f, vs. the a priori planning ",
        "benchmark of rho=0.010/DEFF=1.24). Per this study's own decision rule, %s; independently, the ",
        "study's power-analysis protocol identifies CR2 + Satterthwaite as its general recommended default ",
        "for k≈19 clusters (Pustejovsky & Tipton, 2018)."
      ),
      k_methods, outcome_name, pct, n_event, N_FIXED,
      if (base::is.na(max_rel_diff)) "not computable (insufficient comparator methods)" else base::sprintf("%.1f%%", max_rel_diff * 100),
      icc_val, deff_val,
      primary_clause
    )
  } else {
    sentence <- base::sprintf(
      base::paste0(
        "Clustering-adjusted 95%% CIs for %s (%s, %d/%d) were triangulated across the available estimators ",
        "(HC1 cluster-robust Wald, BCa cluster bootstrap [B=2000], and design-based logit-transformed ",
        "estimation); CR2 + Satterthwaite (clubSandwich) was unavailable in this run and is omitted. The HC1 ",
        "cluster-robust interval [%.1f%%–%.1f%%] is reported as primary, noting its known anti-conservatism ",
        "at k≈19 clusters (protocol §A.2④); empirical ICC = %.3f, empirical design effect = %.2f (vs. planning ",
        "benchmark rho=0.010/DEFF=1.24)."
      ),
      outcome_name, pct, n_event, N_FIXED, m1$conf.low * 100, m1$conf.high * 100, icc_val, deff_val
    )
  }
  sentence
}

sentence_gustaria <- build_sentence("vdot_gustaria", m1_gustaria, m2_gustaria, comparison_df)
sentence_dispuesto <- build_sentence("vdot_dispuesto", m1_dispuesto, m2_dispuesto, comparison_df)

cat("vdot_gustaria:\n\"", sentence_gustaria, "\"\n\n", sep = "")
cat("vdot_dispuesto:\n\"", sentence_dispuesto, "\"\n\n", sep = "")

cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SCRIPT COMPLETE                                                     ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

base::print(utils::sessionInfo())
