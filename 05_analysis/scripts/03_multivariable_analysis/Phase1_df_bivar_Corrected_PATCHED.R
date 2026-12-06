# ================================================================
# PHASE 1: df_bivar CONSTRUCTION — CORRECTED (PATCHED V3)
# vDOT Acceptability Study | Lima, Peru
# ================================================================
#
# PURPOSE:
# Create the corrected df_bivar dataframe with:
# 1. codigo_EESS as factor (for vcovCL clustering)
# 2. jurisdiccion releveled (Lima Centro as reference)
# 3. sexo NA imputation (if exactly 1 NA)
# 4. Technology imputation (Global conservative imputation)
# 5. General imputation (Mode) for remaining scattered NAs
# 6. Numeric variable scaling (for interpretability)
# 7. MNAR variables EXCLUDED from model formulas
#
# TARGET: N = 473 complete cases for corrected model formula
#
# Author: Statistical Audit - February 2026
# ================================================================

# ==== LIBRARIES ====
library(tidyverse)
library(forcats)

# ==== HEADER ====
cat("\n")
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║           PHASE 1: df_bivar CONSTRUCTION — CORRECTED (PATCHED V3)    ║\n")
cat("║           vDOT Acceptability Study                                   ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# ==== VERIFY df_stat EXISTS ====
if (!base::exists("df_stat")) {
    base::stop("ERROR: df_stat not found. Source the Variable_Transformation scripts first.")
}

cat("✓ df_stat loaded successfully\n")
cat("  Starting N:", base::nrow(df_stat), "\n\n")

# ==== HELPER: MODE IMPUTATION ====
get_mode <- function(x) {
    ux <- base::unique(x)
    ux <- ux[!base::is.na(ux)]
    if (base::length(ux) == 0) {
        return(NA)
    }
    tab <- base::tabulate(base::match(x, ux))
    ux[tab == base::max(tab)][1]
}

# ==== STEP 1: sexo NA RESOLUTION ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  STEP 1: sexo NA RESOLUTION                                         ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

n_sexo_na <- base::sum(base::is.na(df_stat$sexo))
cat("sexo NA count:", n_sexo_na, "\n")

if (n_sexo_na == 1) {
    sexo_mode <- get_mode(df_stat$sexo)
    cat("sexo mode:", base::as.character(sexo_mode), "\n")
    cat("Action: Imputing 1 NA with mode\n\n")

    df_stat <- df_stat %>%
        dplyr::mutate(sexo = dplyr::if_else(base::is.na(sexo), sexo_mode, sexo))
} else if (n_sexo_na == 0) {
    cat("✓ No sexo NA — no imputation needed\n\n")
} else {
    base::stop("HALT: Unexpected sexo NA count (", n_sexo_na, "). Investigate before proceeding.")
}

# ==== STEP 2: TECHNOLOGY GLOBAL IMPUTATION ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  STEP 2: TECHNOLOGY GLOBAL IMPUTATION                               ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# 1. LOGICAL VARIABLES -> Recode NA to FALSE
tech_recode_logical <- c(
    "tlf_internet_acceso",
    "tlf_internet_sininter",
    "tlf_video_acceso",
    "tlf_video_sabe",
    "tlf_app_acceso",
    "tlf_noacceso"
)

cat("1. Recoding LOGICAL variables (NA -> FALSE) - GLOBAL:\n")
base::print(tech_recode_logical)

df_stat <- df_stat %>%
    dplyr::mutate(
        dplyr::across(
            .cols = dplyr::any_of(tech_recode_logical),
            .fns = ~ dplyr::if_else(base::is.na(.), FALSE, .)
        )
    )

cat("✓ Logical recoding complete.\n\n")

cat("2. Recoding CATEGORICAL variables - GLOBAL:\n")

if ("tlf_internet_comoconecta" %in% names(df_stat)) {
    cat("  - tlf_internet_comoconecta -> 'No se conecta/otros'\n")
    df_stat <- df_stat %>%
        dplyr::mutate(
            tlf_internet_comoconecta = dplyr::if_else(
                base::is.na(tlf_internet_comoconecta), "No se conecta/otros", tlf_internet_comoconecta
            )
        )
}

if ("tlf_video_fr" %in% names(df_stat)) {
    cat("  - tlf_video_fr -> 'Infrecuentemente'\n")
    df_stat <- df_stat %>%
        dplyr::mutate(
            tlf_video_fr = as.character(tlf_video_fr),
            tlf_video_fr = dplyr::if_else(
                base::is.na(tlf_video_fr), "Infrecuentemente", tlf_video_fr
            ),
            tlf_video_fr = factor(tlf_video_fr, levels = c("Infrecuentemente", "Frecuentemente"))
        )
}

if ("tlf_plan" %in% names(df_stat)) {
    cat("  - tlf_plan -> 'No aplica'\n")
    df_stat <- df_stat %>%
        dplyr::mutate(
            tlf_plan = dplyr::if_else(
                base::is.na(tlf_plan), "No aplica", tlf_plan
            )
        )
}

cat("✓ Technology imputation complete\n\n")

# ==== STEP 2.5: GENERAL IMPUTATION (SCATTERED MISSINGNESS) ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  STEP 2.5: GENERAL IMPUTATION (SCATTERED MISSINGNESS)               ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

# Variables identified as having < 10 NAs in previous audit runs
general_impute_vars <- c(
    "medtrad_utilizado",
    "nivel_educacion",
    "tto_mejora",
    "eess_salir_gastadinero",
    "medtrad_ayudan",
    "efectadv_experimenta",
    "cree_curarse",
    "cree_morirse",
    "tto_afecta_futuro"
)

# Also check for any other NAs in the corrected formula vars
chk_vars <- c(
    "diabetes", "enf_pulmonar", "enf_cardiovascular", "dislipidemia",
    "enf_renal", "drogas", "tto_irregular", "tto_sensible_conf",
    "tto_exp_general", "tto_dejarlo", "cree_reinf", "tb_problemasalud",
    "tiempo_total_invertido", "eess_ir_gastadinero", "tto_afecta_presente",
    "tto_dificultad", "tto_lugar_vdot", "tlf_acceso_futuro", "stigma_tiene"
)

all_check_vars <- base::unique(c(general_impute_vars, chk_vars))
existing_chk_vars <- all_check_vars[all_check_vars %in% names(df_stat)]

cat("Checking and imputing scattered NAs (Mode Imputation) for:\n")
cat(paste(existing_chk_vars, collapse = ", "), "\n\n")

for (v in existing_chk_vars) {
    n_na <- base::sum(base::is.na(df_stat[[v]]))
    if (n_na > 0) {
        mode_val <- get_mode(df_stat[[v]])
        cat(sprintf("  - %s: %d NAs -> Imputing Mode: %s\n", v, n_na, as.character(mode_val)))

        # Handle factor vs other types
        if (base::is.factor(df_stat[[v]])) {
            df_stat[[v]][base::is.na(df_stat[[v]])] <- mode_val
        } else {
            df_stat[[v]] <- dplyr::if_else(base::is.na(df_stat[[v]]), mode_val, df_stat[[v]])
        }
    }
}

cat("\n✓ General imputation complete\n\n")


# ==== STEP 3: CREATE df_bivar WITH ALL CORRECTIONS ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  STEP 3: CREATE df_bivar                                            ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

df_bivar <- df_stat %>%
    dplyr::mutate(
        # === CLUSTERING VARIABLE ===
        codigo_EESS = base::as.factor(codigo_EESS),

        # === GEOGRAPHIC: jurisdiccion ===
        jurisdiccion = forcats::fct_relevel(jurisdiccion, "Lima Centro"),

        # === DEMOGRAPHIC: sexo ===
        sexo = forcats::fct_rev(forcats::fct_infreq(sexo)),

        # === NUMERIC SCALING ===
        ingreso_mens_familiar = ingreso_mens_familiar / 1000,
        tiempo_total_invertido = tiempo_total_invertido / 60,
        dinero_total_invertido = dinero_total_invertido / 50,
        dinero_deja_ganar = dinero_deja_ganar / 500,

        # === OUTCOMES ===
        vdot_gustaria = base::as.numeric(vdot_gustaria),
        vdot_dispuesto = base::as.numeric(vdot_dispuesto)
    )

cat("✓ df_bivar created\n\n")

# ==== STEP 5: COMPLETE CASES CHECK (CORRECTED FORMULA) ====
cat("╔══════════════════════════════════════════════════════════════════════╗\n")
cat("║  STEP 5: COMPLETE CASES — FINAL CHECK                               ║\n")
cat("╚══════════════════════════════════════════════════════════════════════╝\n\n")

corrected_formula_vars <- c(
    "vdot_gustaria", "edad", "sexo", "jurisdiccion",
    "nivel_educacion", "estudiante",
    "diabetes", "enf_pulmonar", "enf_cardiovascular", "dislipidemia",
    "enf_renal", "drogas", "tto_irregular", "tto_sensible_conf",
    "medtrad_ayudan", "medtrad_utilizado", "tto_exp_general",
    "tto_mejora", "efectadv_experimenta", "tto_dejarlo",
    "cree_curarse", "cree_morirse", "cree_reinf", "tb_problemasalud",
    "tiempo_total_invertido", "eess_ir_gastadinero", "eess_salir_gastadinero",
    "tto_afecta_presente", "tto_afecta_futuro", "tto_dificultad", "tto_lugar_vdot",
    "tlf_acceso", "tlf_internet_acceso", "tlf_internet_comoconecta",
    "tlf_internet_sininter", "tlf_video_acceso", "tlf_video_sabe",
    "tlf_video_fr", "tlf_app_acceso", "tlf_noacceso", "tlf_acceso_futuro",
    "stigma_tiene"
)

df_check <- df_bivar %>%
    dplyr::select(dplyr::any_of(corrected_formula_vars))

n_complete <- base::sum(stats::complete.cases(df_check))

cat("COMPLETE CASES: ", n_complete, " / ", base::nrow(df_bivar), "\n")

if (n_complete == base::nrow(df_bivar)) {
    cat("✅ CARDINAL INVARIANT SATISFIED (N=", n_complete, ")\n\n")
} else {
    cat("❌ FAIL: Still missing ", base::nrow(df_bivar) - n_complete, " cases.\n")
    na_counts <- base::sapply(df_check, function(x) base::sum(base::is.na(x)))
    base::print(na_counts[na_counts > 0])
    cat("\n")
}

# ==== SAVE VARIABLES ====
corrected_formula_gustaria <- corrected_formula_vars
corrected_formula_dispuesto <- corrected_formula_vars
corrected_formula_dispuesto[1] <- "vdot_dispuesto"

cat("✓ Variables saved to environment\n")
cat("PHASE 1 COMPLETE.\n")
