# ================================================================
# PHASE 0: N FORENSIC AUDIT
# vDOT Acceptability Study | Lima, Peru
# ================================================================
#
# PURPOSE:
# Diagnose EXACTLY why N=374 for vdot_gustaria and N=471 for vdot_dispuesto
# instead of the expected N=473 (df_stat complete cases).
#
# This script traces listwise deletion step-by-step to identify:
# 1. Which variables cause the most exclusions
# 2. Specific participants lost at each variable addition
# 3. Sample creep during backward elimination
# 4. sexo NA investigation (should be exactly 1)
#
# Author: Statistical Audit - February 2026
# ================================================================

# ==== LIBRARIES ====
library(tidyverse)

# ==== HEADER ====
cat("\n")
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║           PHASE 0: N FORENSIC AUDIT                                  ║\n")
cat("║           vDOT Acceptability Study                                   ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# ==== VERIFY df_stat EXISTS ====
if (!base::exists("df_stat")) {
  base::stop("ERROR: df_stat not found. Source the Variable_Transformation scripts first.")
}

cat("✓ df_stat loaded successfully\n")
cat("  Total rows in df_stat:", base::nrow(df_stat), "\n\n")

# ==== SECTION 1: BASELINE COMPLETE CASES ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 1: BASELINE — df_stat Structure                            ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Outcomes
cat("OUTCOME VARIABLES:\n")
cat("  vdot_gustaria  — N valid:", base::sum(!base::is.na(df_stat$vdot_gustaria)), "\n")
cat("  vdot_dispuesto — N valid:", base::sum(!base::is.na(df_stat$vdot_dispuesto)), "\n\n")

# A priori variables
cat("A PRIORI PROTECTED VARIABLES:\n")
cat("  edad           — N valid:", base::sum(!base::is.na(df_stat$edad)), "\n")
cat("  sexo           — N valid:", base::sum(!base::is.na(df_stat$sexo)),
    " | NA count:", base::sum(base::is.na(df_stat$sexo)), "\n")
if (base::exists("jurisdiccion", where = df_stat)) {
  cat("  jurisdiccion   — N valid:", base::sum(!base::is.na(df_stat$jurisdiccion)), "\n")
} else {
  cat("  jurisdiccion   — NOT IN df_stat (check transformation scripts)\n")
}
cat("\n")

# ==== SECTION 2: MNAR VARIABLE INVESTIGATION ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 2: MNAR VARIABLES — Missing Data Analysis                  ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

mnar_vars <- c("ingreso_mens_familiar", "dinero_total_invertido",
               "dinero_deja_ganar", "eess_ir_hora")

mnar_report <- tibble::tibble(

  variable = mnar_vars,
  n_total = base::nrow(df_stat),
  n_valid = base::sapply(mnar_vars, function(v) {
    if (v %in% base::names(df_stat)) {
      base::sum(!base::is.na(df_stat[[v]]))
    } else {
      NA_integer_
    }
  }),
  n_missing = n_total - n_valid,
  pct_missing = base::round(100 * n_missing / n_total, 1)
)

cat("MNAR VARIABLE MISSINGNESS:\n\n")
base::print(mnar_report, n = 10)
cat("\n")

# ==== SECTION 3: TECHNOLOGY SKIP-LOGIC INVESTIGATION ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 3: TECHNOLOGY SKIP-LOGIC — NA Analysis                     ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Phone access base variable
if ("tlf_acceso" %in% base::names(df_stat)) {
  n_no_phone <- base::sum(df_stat$tlf_acceso == FALSE, na.rm = TRUE)
  n_has_phone <- base::sum(df_stat$tlf_acceso == TRUE, na.rm = TRUE)
  cat("tlf_acceso (base variable):\n")
  cat("  No phone access (FALSE):", n_no_phone, "\n")
  cat("  Has phone access (TRUE):", n_has_phone, "\n")
  cat("  NA:", base::sum(base::is.na(df_stat$tlf_acceso)), "\n\n")
} else {
  cat("WARNING: tlf_acceso not found in df_stat\n\n")
}

# Downstream tech variables
tech_vars <- c("tlf_internet_acceso", "tlf_plan", "tlf_internet_comoconecta",
               "tlf_internet_sininter", "tlf_video_acceso", "tlf_video_sabe",
               "tlf_video_fr", "tlf_app_acceso", "tlf_noacceso", "tlf_acceso_futuro")

tech_report <- tibble::tibble(
  variable = tech_vars,
  exists_in_df = tech_vars %in% base::names(df_stat),
  n_na = base::sapply(tech_vars, function(v) {
    if (v %in% base::names(df_stat)) {
      base::sum(base::is.na(df_stat[[v]]))
    } else {
      NA_integer_
    }
  })
)

cat("TECHNOLOGY VARIABLE NA COUNTS:\n\n")
base::print(tech_report, n = 20)
cat("\n")

# Cross-tabulation: tlf_acceso vs downstream NA
if ("tlf_acceso" %in% base::names(df_stat) && "tlf_video_sabe" %in% base::names(df_stat)) {
  cat("SKIP-LOGIC VALIDATION (tlf_acceso vs tlf_video_sabe NA):\n")
  xtab <- base::table(
    phone = df_stat$tlf_acceso,
    video_sabe_na = base::is.na(df_stat$tlf_video_sabe),
    useNA = "ifany"
  )
  base::print(xtab)
  cat("\n")
  cat("Interpretation: If tlf_acceso=FALSE always has tlf_video_sabe=NA,\n")
  cat("then the NAs are skip-logic (should be recoded to FALSE).\n\n")
}

# ==== SECTION 4: sexo NA INVESTIGATION ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 4: sexo NA INVESTIGATION                                   ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

n_sexo_na <- base::sum(base::is.na(df_stat$sexo))
cat("sexo NA count:", n_sexo_na, "\n\n")

if (n_sexo_na == 1) {
  cat("✓ CONFIRMED: Exactly 1 sexo NA — eligible for mode imputation\n\n")

  # Find the participant
  sexo_na_row <- df_stat %>% dplyr::filter(base::is.na(sexo))
  cat("Participant with missing sexo:\n")
  cat("  Row index:", base::which(base::is.na(df_stat$sexo)), "\n")
  if ("codigo_unico_encuesta" %in% base::names(sexo_na_row)) {
    cat("  codigo_unico_encuesta:", sexo_na_row$codigo_unico_encuesta, "\n")
  }
  if ("codigo_EESS" %in% base::names(sexo_na_row)) {
    cat("  codigo_EESS:", sexo_na_row$codigo_EESS, "\n")
  }
  cat("\n")

  # Mode of sexo
  sexo_mode <- df_stat %>%
    dplyr::filter(!base::is.na(sexo)) %>%
    dplyr::count(sexo) %>%
    dplyr::arrange(dplyr::desc(n)) %>%
    dplyr::slice(1) %>%
    dplyr::pull(sexo)

  cat("sexo distribution (excluding NA):\n")
  base::print(base::table(df_stat$sexo, useNA = "no"))
  cat("\nMode (for imputation):", base::as.character(sexo_mode), "\n")

} else if (n_sexo_na == 0) {
  cat("✓ No sexo NA — no imputation needed\n\n")
} else {
  cat("⚠️ WARNING:", n_sexo_na, "sexo NAs found — investigate before proceeding!\n\n")
  sexo_na_rows <- df_stat %>% dplyr::filter(base::is.na(sexo))
  base::print(sexo_na_rows)
}

# ==== SECTION 5: STEP-BY-STEP LISTWISE DELETION TRACE ====
cat("\n╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 5: LISTWISE DELETION TRACE — Variable by Variable          ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Define the OLD full model variables (from v2 scripts)
old_model_vars_gustaria <- c(
  # Outcome
  "vdot_gustaria",
  # A priori
  "edad", "sexo",
  # Demographics
  "nivel_educacion", "estudiante", "ingreso_mens_familiar",
  # Clinical
  "diabetes", "enf_pulmonar", "enf_cardiovascular", "dislipidemia",
  "enf_renal", "drogas", "tto_irregular", "tto_sensible_conf",
  # TB knowledge
  "medtrad_ayudan", "medtrad_utilizado", "tto_exp_general",
  "tto_mejora", "efectadv_experimenta", "tto_dejarlo",
  "cree_curarse", "cree_morirse", "cree_reinf", "tb_problemasalud",
  # Barriers
  "tiempo_total_invertido", "dinero_total_invertido", "dinero_deja_ganar",
  "eess_ir_hora", "eess_ir_gastadinero", "eess_salir_gastadinero",
  "tto_afecta_presente", "tto_afecta_futuro", "tto_dificultad", "tto_lugar_vdot",
  # Tech
  "tlf_acceso", "tlf_internet_acceso", "tlf_internet_comoconecta",
  "tlf_internet_sininter", "tlf_video_acceso", "tlf_video_sabe",
  "tlf_video_fr", "tlf_app_acceso", "tlf_noacceso", "tlf_acceso_futuro",
  # Stigma
  "stigma_tiene"
)

cat("Tracing listwise deletion for OLD vdot_gustaria model...\n\n")

# Function to trace deletion step by step
trace_deletion <- function(data, vars) {
  results <- tibble::tibble(
    step = base::integer(),
    variable = base::character(),
    n_before = base::integer(),
    n_after = base::integer(),
    n_lost = base::integer(),
    cumulative_lost = base::integer()
  )

  # Start with full data
  current_data <- data
  n_start <- base::nrow(current_data)
  cumulative_lost <- 0

  for (i in base::seq_along(vars)) {
    v <- vars[i]

    if (!(v %in% base::names(current_data))) {
      cat("  WARNING: Variable", v, "not found in data — skipping\n")
      next
    }

    n_before <- base::nrow(current_data)
    current_data <- current_data %>% dplyr::filter(!base::is.na(.data[[v]]))
    n_after <- base::nrow(current_data)
    n_lost <- n_before - n_after
    cumulative_lost <- n_start - n_after

    results <- results %>%
      dplyr::add_row(
        step = i,
        variable = v,
        n_before = n_before,
        n_after = n_after,
        n_lost = n_lost,
        cumulative_lost = cumulative_lost
      )
  }

  return(results)
}

# Run trace
deletion_trace_gustaria <- trace_deletion(df_stat, old_model_vars_gustaria)

cat("DELETION TRACE — vdot_gustaria OLD model:\n\n")
base::print(deletion_trace_gustaria, n = 60)

# Identify problematic variables
problem_vars <- deletion_trace_gustaria %>%
  dplyr::filter(n_lost > 0) %>%
  dplyr::arrange(dplyr::desc(n_lost))

cat("\n\nPROBLEM VARIABLES (sorted by exclusions):\n\n")
base::print(problem_vars, n = 20)

# Final N
final_n_gustaria <- deletion_trace_gustaria %>%
  dplyr::slice(dplyr::n()) %>%
  dplyr::pull(n_after)

cat("\n\nFINAL N for OLD vdot_gustaria model:", final_n_gustaria, "\n")
cat("Expected N (df_stat):", base::nrow(df_stat), "\n")
cat("Total lost:", base::nrow(df_stat) - final_n_gustaria, "\n\n")

# ==== SECTION 6: CORRECTED MODEL PROJECTION ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 6: CORRECTED MODEL PROJECTION — After MNAR Exclusions      ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Define CORRECTED full model variables (MNAR excluded, jurisdiccion added)
corrected_model_vars <- c(
  # Outcome
  "vdot_gustaria",
  # A priori (jurisdiccion added)
  "edad", "sexo", "jurisdiccion",
  # Demographics (NO ingreso_mens_familiar)
  "nivel_educacion", "estudiante",
  # Clinical
  "diabetes", "enf_pulmonar", "enf_cardiovascular", "dislipidemia",
  "enf_renal", "drogas", "tto_irregular", "tto_sensible_conf",
  # TB knowledge
  "medtrad_ayudan", "medtrad_utilizado", "tto_exp_general",
  "tto_mejora", "efectadv_experimenta", "tto_dejarlo",
  "cree_curarse", "cree_morirse", "cree_reinf", "tb_problemasalud",
  # Barriers (NO dinero_total, dinero_deja_ganar, eess_ir_hora)
  "tiempo_total_invertido", "eess_ir_gastadinero", "eess_salir_gastadinero",
  "tto_afecta_presente", "tto_afecta_futuro", "tto_dificultad", "tto_lugar_vdot",
  # Tech (skip-logic vars will be recoded in Phase 1)
  "tlf_acceso", "tlf_internet_acceso", "tlf_internet_comoconecta",
  "tlf_internet_sininter", "tlf_video_acceso", "tlf_video_sabe",
  "tlf_video_fr", "tlf_app_acceso", "tlf_noacceso", "tlf_acceso_futuro",
  # Stigma
  "stigma_tiene"
)

cat("Projecting listwise deletion for CORRECTED model (MNAR excluded)...\n\n")

deletion_trace_corrected <- trace_deletion(df_stat, corrected_model_vars)

cat("DELETION TRACE — CORRECTED model (before skip-logic recoding):\n\n")
base::print(deletion_trace_corrected, n = 60)

final_n_corrected <- deletion_trace_corrected %>%
  dplyr::slice(dplyr::n()) %>%
  dplyr::pull(n_after)

cat("\n\nPROJECTED N for CORRECTED model:", final_n_corrected, "\n")
cat("After Phase 1 skip-logic recoding, expect N ≈ 473 (minus sexo NA)\n")

# ==== SECTION 7: EXPORT FORENSIC REPORT ====
cat("\n╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 7: EXPORT FORENSIC REPORT                                  ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Combine reports
forensic_report <- dplyr::bind_rows(
  deletion_trace_gustaria %>% dplyr::mutate(model = "OLD_gustaria"),
  deletion_trace_corrected %>% dplyr::mutate(model = "CORRECTED")
)

# Export
readr::write_csv(forensic_report, "04_data/processed/Phase0_Forensic_Report.csv")
cat("✓ Exported: Phase0_Forensic_Report.csv\n\n")

# Export MNAR report
readr::write_csv(mnar_report, "04_data/processed/Phase0_MNAR_Report.csv")
cat("✓ Exported: Phase0_MNAR_Report.csv\n\n")

# ==== SECTION 8: SUMMARY ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  SECTION 8: FORENSIC AUDIT SUMMARY                                  ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

cat("FINDINGS:\n\n")

cat("1. OLD MODEL N:\n")
cat("   - vdot_gustaria OLD model: N =", final_n_gustaria, "\n")
cat("   - Expected (df_stat): N =", base::nrow(df_stat), "\n")
cat("   - Lost participants:", base::nrow(df_stat) - final_n_gustaria, "\n\n")

cat("2. PRIMARY EXCLUSION SOURCES:\n")
base::print(problem_vars %>% dplyr::select(variable, n_lost), n = 10)
cat("\n")

cat("3. MNAR VARIABLE IMPACT:\n")
cat("   - ingreso_mens_familiar:",
    mnar_report %>% dplyr::filter(variable == "ingreso_mens_familiar") %>% dplyr::pull(pct_missing),
    "% missing\n")
cat("   - dinero_total_invertido:",
    mnar_report %>% dplyr::filter(variable == "dinero_total_invertido") %>% dplyr::pull(pct_missing),
    "% missing\n")
cat("   - dinero_deja_ganar:",
    mnar_report %>% dplyr::filter(variable == "dinero_deja_ganar") %>% dplyr::pull(pct_missing),
    "% missing\n")
cat("   - eess_ir_hora:",
    mnar_report %>% dplyr::filter(variable == "eess_ir_hora") %>% dplyr::pull(pct_missing),
    "% missing\n\n")

cat("4. sexo NA STATUS:\n")
cat("   - Count:", n_sexo_na, "\n")
if (n_sexo_na == 1) {
  cat("   - Action: Impute by mode in Phase 1\n\n")
} else if (n_sexo_na == 0) {
  cat("   - Action: None required\n\n")
} else {
  cat("   - Action: INVESTIGATE — unexpected count\n\n")
}

cat("5. PROJECTED CORRECTED MODEL N:", final_n_corrected, "\n")
cat("   - After Phase 1 skip-logic recoding + sexo imputation, expect N ≈ 473\n\n")

cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  PHASE 0 COMPLETE — Proceed to Phase 1                              ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# ==== SESSION INFO ====
cat("SESSION INFO:\n\n")
base::print(utils::sessionInfo())
