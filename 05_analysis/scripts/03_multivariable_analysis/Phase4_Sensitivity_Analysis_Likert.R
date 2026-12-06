# ================================================================
# SENSITIVITY ANALYSIS — LIKERT DICHOTOMIZATION CUT-POINT
# vDOT Acceptability Study | Lima, Peru
# ================================================================
#
# PURPOSE (jury Major Observation 2-iii):
# Re-run the EXACT production multivariable procedure
# (Phase3_MV_*_FINAL: cluster-robust Poisson, vcovCL HC1 on
#  codigo_EESS, a-priori protected {edad, sexo, jurisdiccion},
#  MNAR excluded, fixed-N backward elimination) changing ONLY the
# outcome dichotomization, then compare aPR / 95% CI / significance
# side-by-side against the original final models.
#
#   ORIGINAL cut : 1-2-3 -> No ; 4-5 -> Yes  (neutral -> No)
#   ALTERNATE cut: 1-2   -> No ; 3-4-5 -> Yes (neutral -> Yes)
#
# GROUND-TRUTH / SAFETY CONTRACT:
#   * No original script is source()-d or executed; logic is
#     re-implemented here from a fresh read of the raw CSV.
#   * Every object uses the sens_ prefix or _sens suffix; none
#     collides with df_clean / df_stat / df_bivar / vdot_gustaria /
#     vdot_dispuesto / full_model / mv_vdot_* / the original helper
#     function names.
#   * The ORIGINAL comparison column is READ (read.csv) from the
#     existing read-only SENS_vdot_*.csv (cluster-robust CL columns);
#     the original models are NOT re-fit or reproduced here.
#   * Only new files are written:
#       06_results/tables/tab_sensitivity_dichotomization_comparison_export.docx
#       04_data/processed/sensitivity_dichotomization_comparison.csv
#
# Run from the PROJECT ROOT:
#   Rscript scripts/03_multivariable_analysis/Sensitivity_Dichotomization_Analysis.R
# ================================================================

# ---- Guard stray graphics (cleaning logic draws none here, but be safe) ----
grDevices::pdf(NULL)

# ---- Libraries (quiet) ----
suppressWarnings(suppressMessages({
  library(tidyverse)   # dplyr, tidyr, readr, stringr, forcats, purrr
  library(janitor)
  library(sandwich)
  library(lmtest)
  library(broom)
  library(flextable)
  library(officer)
}))
options(readr.show_col_types = FALSE, dplyr.summarise.inform = FALSE)

sens_hr <- function(msg) {
  cat("\n========================================================================\n")
  cat("  ", msg, "\n", sep = "")
  cat("========================================================================\n")
}

# ================================================================
# PHASE 0 — PREREQUISITE FILE VERIFICATION (halt if absent)
# ================================================================
sens_hr("PHASE 0 — PREREQUISITE FILE VERIFICATION")

sens_prereqs <- c(
  raw_csv          = "04_data/raw/Encuesta_vDOT_RAWDATA.csv",
  sens_csv_gust    = "04_data/processed/SENS_vdot_gustaria.csv",
  sens_csv_disp    = "04_data/processed/SENS_vdot_dispuesto.csv",
  clean_script     = "05_analysis/scripts/01_data_transformation/Dataframe_Cleaning_Organization.R",
  vt_vdot          = "05_analysis/scripts/01_data_transformation/Variable_Transformation_vdot.R",
  vt_demog         = "05_analysis/scripts/01_data_transformation/Variable_Transformation_demog.R",
  vt_barfac        = "05_analysis/scripts/01_data_transformation/Variable_Transformation_barfac.R",
  vt_tech          = "05_analysis/scripts/01_data_transformation/Variable_Transformation_tech.R",
  vt_stigma        = "05_analysis/scripts/01_data_transformation/Variable_Transformation_stigma.R",
  vt_tbkb          = "05_analysis/scripts/01_data_transformation/Variable_Transformation_tbkb.R",
  phase1_bivar     = "05_analysis/scripts/03_multivariable_analysis/Phase1_df_bivar_Corrected_PATCHED.R",
  phase3_gustaria  = "05_analysis/scripts/03_multivariable_analysis/Phase3_MV_vdot_gustaria_FINAL.R",
  phase3_dispuesto = "05_analysis/scripts/03_multivariable_analysis/Phase3_MV_vdot_dispuesto_FINAL.R"
)

sens_missing <- sens_prereqs[!file.exists(sens_prereqs)]
if (length(sens_missing) > 0) {
  stop(
    "HALT (Phase 0): prerequisite file(s) absent/unreadable:\n  ",
    paste(sprintf("%s -> %s", names(sens_missing), sens_missing), collapse = "\n  ")
  )
}
cat("All", length(sens_prereqs), "prerequisite paths present and readable.\n")

# ================================================================
# REUSABLE, SIDE-EFFECT-FREE HELPERS
# (logic copied verbatim from Phase3_MV_vdot_gustaria_FINAL.R,
#  renamed under the sens_ prefix to avoid any object collision)
# ================================================================

# Cluster-robust (Liang-Zeger HC1) tidy on the aPR scale.
sens_get_clusterrobust_poisson <- function(x, exponentiate = TRUE, conf.level = 0.95, ...) {
  cov_matrix  <- sandwich::vcovCL(x, cluster = ~codigo_EESS, type = "HC1")
  robust_test <- lmtest::coeftest(x, vcov = cov_matrix)
  result <- broom::tidy(robust_test, conf.int = TRUE, conf.level = conf.level)
  if (exponentiate) {
    result <- result %>%
      dplyr::mutate(
        estimate  = base::exp(estimate),
        conf.low  = base::exp(conf.low),
        conf.high = base::exp(conf.high)
      )
  }
  return(result)
}

# Backward elimination with FIXED analytic sample and cluster-robust
# Wald p-values. Decision logic identical to the production function;
# only bookkeeping (removed/iterations) is added so we can REPORT it.
sens_auto_backward_elimination_cluster <- function(initial_model, data_source, threshold = 0.05) {
  keep_vars <- c("edad", "sexo", "jurisdiccion")

  fixed_data <- data_source[stats::complete.cases(
    stats::model.frame(initial_model, data = data_source)
  ), ]
  N_fixed <- base::nrow(fixed_data)

  cat("  Backward elimination (fixed N =", N_fixed, ")\n")

  current_model <- do.call(
    stats::glm,
    base::list(
      formula = stats::formula(initial_model),
      family  = stats::poisson(link = "log"),
      data    = fixed_data
    )
  )

  iteration    <- 0
  removed_vars <- character(0)

  repeat {
    iteration <- iteration + 1

    cov_matrix  <- sandwich::vcovCL(current_model, cluster = ~codigo_EESS, type = "HC1")
    robust_test <- lmtest::coeftest(current_model, vcov = cov_matrix)

    pvals       <- robust_test[-1, "Pr(>|z|)"]
    names_pvals <- base::names(pvals)

    base_names <- base::gsub("TRUE$|FALSE$|[0-9]+$|\\.[0-9]+$", "", names_pvals)
    is_protected <- base::sapply(base_names, function(bn) {
      base::any(base::sapply(keep_vars, function(kv) base::grepl(kv, bn, fixed = TRUE)))
    })

    candidate_pvals <- pvals[!is_protected]
    if (base::length(candidate_pvals) == 0) {
      cat("    No more candidates for elimination.\n")
      break
    }

    max_p   <- base::max(candidate_pvals, na.rm = TRUE)
    max_var <- base::names(candidate_pvals)[base::which.max(candidate_pvals)]

    if (max_p < threshold) {
      cat("    All remaining non-protected vars p <", threshold, ". Stopping.\n")
      break
    }

    current_terms <- base::attr(stats::terms(current_model), "term.labels")
    var_to_remove <- NULL
    for (term in current_terms) {
      if (base::grepl(base::paste0("^", term), max_var) ||
        base::grepl(term, max_var, fixed = TRUE)) {
        var_to_remove <- term
        break
      }
    }
    if (base::is.null(var_to_remove)) {
      var_to_remove <- base::gsub("TRUE$|FALSE$|[0-9]+$|\\.[0-9]+$", "", max_var)
    }

    cat(sprintf("    Iter %2d: remove %-26s (worst p = %.4f)\n", iteration, var_to_remove, max_p))
    removed_vars <- c(removed_vars, var_to_remove)

    new_formula <- stats::update.formula(
      stats::formula(current_model),
      stats::as.formula(base::paste0("~ . - ", var_to_remove))
    )
    current_model <- do.call(
      stats::glm,
      base::list(
        formula = new_formula,
        family  = stats::poisson(link = "log"),
        data    = fixed_data
      )
    )

    N_current <- stats::nobs(current_model)
    if (N_current != N_fixed) {
      base::stop(
        "HALT (Phase 5): N changed during elimination (",
        N_fixed, " -> ", N_current, "). fixed_data invariant violated."
      )
    }
  }

  final_terms <- base::attr(stats::terms(current_model), "term.labels")
  base::list(
    final_model  = current_model,
    n_iterations = iteration,
    removed      = removed_vars,
    retained     = final_terms,
    N            = stats::nobs(current_model)
  )
}

# ================================================================
# PHASE 2a — FRESH DATA CLEANING  ->  sens_df_clean
# (re-implements Dataframe_Cleaning_Organization.R; no vis_miss,
#  no section splits, no side effects)
# ================================================================
sens_hr("PHASE 2a — DATA CLEANING (fresh read of raw CSV)")

sens_df_raw <- read.csv("04_data/raw/Encuesta_vDOT_RAWDATA.csv")

sens_df_clean <- janitor::clean_names(sens_df_raw)

sens_df_clean <- sens_df_clean %>%
  select(-c(start_time, completion_time, email,
            iniciales_del_participante, fecha_de_nacimiento_del_participante))

sens_df_clean <- sens_df_clean %>%
  rename(
    codigo_EESS = codigo_del_establecimiento_de_salud,
    codigo_participante = codigo_del_participante,
    edad = x_cuantos_anos_tienes,
    sexo = x_cual_es_su_sexo_de_nacimiento,
    etnia = por_sus_costumbres_y_antepasados_de_que_grupo_se_siente_parte,
    estado_civil = x_cual_es_su_estado_civil_actual,
    nivel_educacion = x_cual_es_el_nivel_de_educacion_mas_alto_que_ha_logrado,
    ocupacion = x_como_calificaria_su_ocupacion_trabajo_actual,
    estudiante = x_actualmente_estudia,
    ingreso_mens_familiar = aproximadamente_cuanto_dinero_ganaron_en_total_usted_y_las_personas_que_viven_con_usted_en_el_ultimo_mes,
    diabetes = diabetes,
    enf_pulmonar = x_alguna_enfermedad_o_condicion_que_afecte_a_los_pulmones_asma_bronquitis_cronica_enfisema_fibrosis_pulmonar_bronquiectasias_etc,
    enf_cardiovascular = x_alguna_enfermedad_o_condicion_que_afecte_el_corazon_hipertension_falla_cardiaca_enfermedad_coronaria_angina_de_pecho_infarto_cardiaco_arritmias_etc,
    dislipidemia = colesterol_y_o_trigliceridos_altos,
    enf_hepatica = x_alguna_enfermedad_o_condicion_que_afecte_el_higado_hepatitis_higado_graso_cirrosis_hepatica_etc,
    enf_renal = x_alguna_enfermedad_o_condicion_que_afecte_los_rinones_insuficiencia_renal_calculos_renales_enfermedad_renal_cronica_necesidad_de_dialisis_etc,
    neoplasia = x_algun_cancer_tumor_o_neoplasia,
    enf_psiquiatrica = x_alguna_enfermedad_o_condicion_que_afecte_la_salud_mental_depresion_ansiedad_trastornos_alimenticios_trastornos_de_personalidad_y_conducta_bipolaridad_esquizofrenia_etc,
    oh_fr_consumo = x_con_que_frecuencia_consume_bebidas_alcoholicas,
    oh_cant_consumo = en_un_dia_tipico_en_que_bebe_bebidas_alcoholicas_cuantas_bebidas_consume,
    fumar_fr = actualmente_con_que_frecuencia_fuma_cigarrillos_actualmente,
    drogas = x_ha_consumido_alguna_vez_drogas_o_sustancias_recreativas_o_ilegales_en_el_ultimo_ano,
    tb_es_infecciosa = x_es_la_tuberculosis_una_enfermedad_infecciosa,
    tb_tiene_cura = x_tiene_cura_la_tuberculosis,
    tb_tratamiento_duracion = x_cuantos_meses_durara_en_total_su_tratamiento_contra_la_tuberculosis,
    tb_contagio_manos = dando_apretones_de_manos_a_una_persona_con_tuberculosis,
    tb_contagio_cubiertosvasosplatos = usando_cubiertos_vasos_o_platos_que_usa_una_persona_con_tuberculosis,
    tb_contagio_ropasabanastoallas = usando_ropa_sabanas_o_toallas_que_usa_una_persona_con_tuberculosis,
    tb_contagio_aire = respirando_el_aire_de_lugares_con_poca_ventilacion_donde_estuvo_una_persona_con_tuberculosis,
    tb_contagio_beso = besando_a_una_persona_con_tuberculosis,
    tb_contagio_contacto = tocando_manijas_y_pasamanos_en_lugares_publicos_muy_concurridos_como_oficinas_tiendas_mototaxis_combis_omnibus_metropolitano_tren_etc,
    tb_contagio_mosquito = siendo_picado_por_un_mosquito,
    tb_riesgo_comerirregular = desayunar_almorzar_y_cenar_en_horarios_irregulares,
    tb_riesgo_alimentovencido = comer_alimentos_vencidos,
    tb_riesgo_pobreza = la_pobreza,
    tb_riesgo_desnutricion = la_desnutricion,
    tb_riesgo_hacinamiento = estar_en_lugares_cerrados_con_muchas_personas_y_poca_ventilacion,
    tb_riesgo_transportepublico = viajar_en_combi_omnibus_metropolitano_o_tren_con_las_ventanas_cerradas,
    tb_riesgo_invierno = la_epoca_de_invierno_y_clima_frio,
    tb_riesgo_vih = tener_infeccion_por_el_vih_el_virus_que_causa_el_sida,
    tb_riesgo_fumardrogasoh = fumar_cigarrillos_tomar_bebidas_alcoholicas_o_consumir_drogas,
    tb_riesgo_nolavadomanos = no_lavarse_las_manos_con_frecuencia,
    tb_riesgo_sobrepeso = el_sobrepeso_o_la_obesidad,
    tto_evita_diseminacion = para_evitar_que_la_enfermedad_se_esparza_en_mi,
    tto_evita_recaida = para_prevenir_la_recaida_de_la_enfermedad,
    tto_evita_resistencia = para_evitar_que_la_enfermedad_se_vuelva_resistente_a_los_medicamentos,
    tto_evita_complicaciones = para_curarme_completamente_y_evitar_complicaciones_futuras,
    tto_evita_muerte = para_evitar_que_muera_por_la_enfermedad,
    medtrad_ayudan = x_cree_que_las_medicinas_tradicionales_pueden_ayudar_a_curar_la_tuberculosis,
    medtrad_utilizado = x_ha_utilizado_alguna_vez_medicinas_tradicionales_como_parte_de_su_tratamiento_para_la_tuberculosis,
    medtrad_recomendado = x_quien_le_recomendo_el_uso_de_medicinas_tradicionales,
    medtrad_informado = x_ha_informado_a_su_medico_o_enfermero_a_que_ha_tomado_o_esta_tomando_medicinas_tradicionales_junto_con_el_tratamiento_para_tuberculosis,
    medtrad_interfiere = x_cree_que_las_medicinas_tradicionales_que_ha_tomado_o_esta_tomando_pueden_interferir_con_el_tratamiento_contra_la_tuberculosis,
    tto_exp_general = hasta_ahora_como_describiria_su_experiencia_en_general_con_el_tratamiento_contra_la_tuberculosis,
    tto_mejora = x_que_tan_de_acuerdo_esta_con_la_siguiente_afirmacion_el_tratamiento_contra_la_tuberculosis_se_esta_mejorando_mi_salud,
    tto_entiendeimportancia = que_tan_de_acuerdo_esta_con_la_afirmacion_entiendo_la_importancia_de_tomarme_tratamiento_contra_la_tuberculosis_todos_los_dias,
    efectadv_experimenta = x_ha_experimentado_efectos_secundarios_debido_al_tratamiento_contra_la_tuberculosis,
    efectadv_afecta = x_que_tanto_le_afectan_estos_efectos_secundarios_su_vida_diaria,
    tto_dejarlo = que_tan_de_acuerdo_esta_con_la_siguiente_afirmacion_que_considerado_dejar_de_tomar_mi_tratamiento_contra_la_tuberculosis,
    cree_curarse = complete_la_siguiente_frase_yo_creo_que_la_posibilidad_de_que_me_cure_de_la_tuberculosis_es,
    cree_morirse = complete_la_siguiente_frase_yo_creo_que_la_posibilidad_de_que_muera_por_tuberculosis_es,
    cree_reinf = complete_la_siguiente_frase_yo_creo_que_la_posibilidad_que_me_infecte_otra_vez_de_tuberculosis_es,
    tb_problemasalud = x_considera_usted_que_la_tuberculosis_es_un_problema_de_salud_importante_en_el_peru,
    eess_ir_hora = usualmente_a_que_hora_viene_al_establecimiento_de_salud_para_recibir_su_tratamiento_contra_la_tuberculosis,
    eess_ir_propuso = x_quien_propuso_la_hora_a_la_que_tiene_que_venir_al_establecimiento_de_salud_a_recibir_su_tratamiento_contra_la_tuberculosis,
    eess_ir_demora_min = usualmente_cuantos_minutos_demora_en_venir_al_establecimiento_de_salud_para_recibir_su_tratamiento_contra_la_tuberculosis,
    eess_ir_gastadinero = usualmente_gasta_dinero_en_transporte_para_venir_al_establecimiento_de_salud_para_recibir_su_tratamiento_contra_la_tuberculosis,
    eess_ir_cuantodinero = en_un_mes_cuanto_dinero_gasta_o_cree_que_gastara_aproximadamente_en_transporte_para_venir_al_establecimiento_de_salud_a_recibir_su_tratamiento_contra_la_tuberculosis,
    eess_demora_min = usualmente_cuantos_minutos_demora_en_el_establecimiento_de_salud_cuando_viene_para_recibir_su_tratamiento_contra_la_tuberculosis,
    eess_salir_demora_min = luego_de_recibir_su_tratamiento_contra_la_tuberculosis_usualmente_cuanto_se_demora_en_ir_desde_el_establecimiento_de_salud_hacia_su_siguiente_destino,
    eess_salir_gastadinero = luego_de_recibir_su_tratamiento_contra_la_tuberculosis_usualmente_gasta_dinero_en_transporte_en_ir_desde_el_establecimiento_de_salud_hacia_su_siguiente_destino,
    eess_salir_cuantodinero = en_un_mes_cuanto_dinero_gasta_o_cree_que_gastara_aproximadamente_en_transporte_en_ir_desde_el_establecimiento_de_salud_hacia_su_siguiente_destino,
    dinero_deja_ganar = en_un_mes_cuanto_dinero_deja_de_ganar_o_cree_que_dejara_de_ganar_aproximadamente_por_tener_que_venir_al_establecimiento_de_salud_para_recibir_su_tratamiento_contra_la_tuberculosis,
    tto_afecta_presente = x_considera_que_por_tener_que_venir_al_establecimiento_de_salud_todos_los_dias_las_actividades_que_realiza_normalmente_en_la_actualidad_se_han_visto_afectadas,
    tto_afecta_futuro = considerando_que_aun_tiene_que_venir_al_establecimiento_de_salud_por_mas_tiempo_para_completar_su_tratamiento_contra_la_tuberculosis_considera_que_las_actividades_que_tenia_planificado_realizar,
    sospecha_lohanvisto = x_cree_que_algun_amigo_o_vecino_sospecha_o_ha_descubierto_que_usted_tiene_tuberculosis_porque_lo_ha_visto_dentro_del_establecimiento_de_salud_o_lo_ha_visto_venir_o_salir_del_establecimiento_de_salud,
    tto_dificultad = x_que_tan_facil_o_dificil_es_venir_al_establecimiento_de_salud_todos_los_dias_esperar_y_recibir_su_tratamiento_contra_la_tuberculosis_y_luego_ir_hacia_su_siguiente_destino,
    tto_lugar_vdot = supongamos_que_para_recibir_su_tratamiento_contra_la_tuberculosis_ya_no_sea_necesario_venir_al_establecimiento_de_salud_todos_los_dias_en_cambio_usted_podria_llevarse_los_medicamentos_y_tomarl,
    tlf_acceso = actualmente_tiene_acceso_a_un_telefono_celular_con_un_servicio_activo,
    tlf_internet_acceso = x_tiene_ese_telefono_celular_acceso_a_internet,
    tlf_plan = x_que_tipo_de_plan_de_acceso_a_internet_tiene_ese_telefono,
    tlf_internet_comoconecta = cuando_se_conecta_a_internet_con_ese_telefono_como_lo_hace_con_mayor_frecuencia,
    tlf_internet_sininter = en_los_ultimos_6_meses_ese_telefono_celular_se_ha_quedado_sin_acceso_a_internet_alguna_vez,
    tlf_video_acceso = x_su_telefono_celular_tiene_la_capacidad_de_grabar_y_enviar_videos,
    tlf_video_sabe = x_sabe_grabar_y_enviar_videos_con_ese_telefono_celular,
    tlf_video_fr = x_con_que_frecuencia_graba_y_envia_videos_con_ese_telefono_celular,
    tlf_app_acceso = x_su_telefono_celular_tiene_capacidad_para_instalar_aplicaciones_apps,
    tlf_noacceso = en_los_ultimos_6_meses_dejo_de_tener_acceso_a_ese_telefono_celular,
    tlf_acceso_futuro = x_que_tan_probable_es_que_tenga_un_telefono_celular_que_le_permita_navegar_por_internet_tomar_fotos_grabar_videos_mandar_mensajes_e_instalar_aplicaciones_en_los_siguientes_6_meses,
    stigma_avergonzado = x_me_siento_avergonzado_de_tener_tuberculosis,
    stigma_nocontar = x_prefiero_no_contarles_a_mis_amistades_y_o_vecinos_que_tengo_tuberculosis,
    stigma_piensomenos = x_pienso_menos_en_mi_mismo_ahora_que_tengo_tuberculosis,
    stigma_fammirararo = x_siento_que_mis_familiares_me_miran_raro_y_diferente_ahora_que_tengo_tuberculosis,
    stigma_amistmirararo = x_siento_que_mis_amistades_y_o_vecinos_me_miran_raro_y_diferente_ahora_que_tengo_tuberculosis,
    stigma_amistmirafam = x_siento_que_mis_amistades_y_o_vecinos_miran_raro_y_diferente_a_mi_familia_ahora_que_tengo_tuberculosis,
    stigma_amistevitan = x_tengo_el_presentimiento_que_mis_amistades_y_o_vecinos_me_evitan_ahora_que_tengo_tuberculosis,
    stigma_evitojuntarme = x_ahora_que_tengo_tuberculosis_evito_juntarme_con_mis_amistades_y_o_vecinos,
    stigma_evitoeess = x_evito_ir_a_los_centros_de_salud_en_donde_tratan_la_tuberculosis_porque_familiares_amigos_y_o_vecinos_pueden_verme_ahi,
    vdot_gustaria = x_me_gustaria_utilizar_la_terapia_directamente_observada_por_video,
    vdot_facil = x_mi_rutina_diaria_seria_mas_facil_con_la_terapia_directamente_observada_por_video,
    vdot_privacidad = x_confio_en_que_la_terapia_directamente_observada_por_video_no_amenazaria_mi_informacion_personal_ni_privacidad,
    vdot_entiendo = x_entiendo_como_funciona_la_terapia_directamente_observada_por_video_y_sus_beneficios,
    vdot_ahorro = x_ahorraria_tiempo_y_dinero_con_la_terapia_directamente_observada_por_video,
    vdot_cura = x_la_terapia_directamente_observada_por_video_me_ayudaria_a_tomar_mi_tratamiento_todos_los_dias_y_a_curarme_de_la_tuberculosis,
    vdot_dispuesto = x_estaria_dispuesto_a_grabar_un_video_tomando_mis_medicamentos_y_enviarlo_al_establecimiento_de_salud_todos_los_dias_y_solucionar_posibles_problemas_tecnicos_por_ejemplo_cuando_el_celular_no_teng,
    tto_mes = mes_de_tratamiento_actual_con_anti_tb,
    tto_irregular = x_diagnostico_previo_o_actual_de_paciente_irregular_al_tratamiento,
    tto_sensible_conf = confirmacion_microbiologica_de_sensibilidad_a_terapia_estandar_2hrze_4_hr,
    vih = diagnostico_de_infeccion_por_vih
  )

# Empty / whitespace strings -> NA
sens_df_clean <- sens_df_clean %>%
  mutate(across(where(is.character), ~ case_when(
    . == "" ~ NA_character_,
    str_trim(.) == "" ~ NA_character_,
    TRUE ~ .
  )))

# Type conversion (as in the original: once, drop the 2 bad tto_mes rows, again)
suppressMessages({ sens_df_clean <- readr::type_convert(sens_df_clean) })

sens_df_clean <- sens_df_clean %>%
  filter(!(codigo_EESS == "S-05" & codigo_participante == "S-025")) %>%
  filter(!(codigo_EESS == "C-01" & codigo_participante == "C-022"))

suppressMessages({ sens_df_clean <- readr::type_convert(sens_df_clean) })

# codigo_EESS miscoding fixes
sens_df_clean <- sens_df_clean %>%
  mutate(codigo_EESS = case_when(
    str_starts(codigo_EESS, "N-03<") ~ "N-03",
    str_starts(codigo_EESS, "N-05")  ~ "N-04",
    str_starts(codigo_EESS, "N-20")  ~ "N-02",
    TRUE ~ codigo_EESS
  ))

# Drop the duplicated survey row (id == 88), then fix out-of-range ages
sens_df_clean <- sens_df_clean %>%
  filter(!(id == 88)) %>%
  mutate(edad = case_when(
    edad == 17 ~ 18,
    edad == 8  ~ 18,
    TRUE ~ edad
  ))

cat("sens_df_clean rows:", nrow(sens_df_clean), "(expected 473)\n")

# Rename the two RAW outcome columns to sens_ names and drop the other
# vDOT items — guarantees no live column named vdot_gustaria/vdot_dispuesto.
sens_df_clean <- sens_df_clean %>%
  rename(sens_raw_gustaria = vdot_gustaria,
         sens_raw_dispuesto = vdot_dispuesto) %>%
  select(-c(vdot_facil, vdot_privacidad, vdot_entiendo, vdot_ahorro, vdot_cura))

# ================================================================
# PHASE 2b — COVARIATE TRANSFORMS (only what the FINAL formula uses)
#            ->  sens_df_stat
# ================================================================
sens_hr("PHASE 2b — COVARIATE TRANSFORMS")

sens_df_stat <- sens_df_clean

# --- demographics ---
sens_df_stat <- sens_df_stat %>%
  mutate(
    nivel_educacion = case_when(
      nivel_educacion %in% c("Primaria incompleta", "Primaria completa") ~ "Primaria",
      nivel_educacion %in% c("Secundaria incompleta", "Secundaria completa") ~ "Secundaria",
      nivel_educacion %in% c("Superior tecnica incompleta", "Superior tecnica completa") ~ "Superior tecnica",
      nivel_educacion %in% c("Superior universitaria incompleta", "Superior universitaria completa",
                             "Maestria o Doctorado") ~ "Superior universitaria",
      TRUE ~ nivel_educacion
    ),
    nivel_educacion = factor(nivel_educacion,
      levels = c("Primaria", "Secundaria", "Superior tecnica", "Superior universitaria")),
    estudiante = case_when(estudiante == "No" ~ FALSE, estudiante == "Si" ~ TRUE)
  )

sens_demog_comorb <- c("diabetes", "enf_pulmonar", "enf_cardiovascular", "dislipidemia", "enf_renal")
sens_df_stat <- sens_df_stat %>%
  mutate(across(all_of(sens_demog_comorb), ~ case_when(
    .x %in% c("No", "No estoy seguro(a)") ~ FALSE,
    .x == "Si" ~ TRUE
  )))

sens_df_stat <- sens_df_stat %>%
  mutate(
    drogas = case_when(drogas == "No" ~ FALSE, drogas == "Si" ~ TRUE),
    tto_irregular = case_when(tto_irregular %in% c("No", "No es seguro") ~ FALSE,
                              tto_irregular == "Si" ~ TRUE),
    tto_sensible_conf = case_when(tto_sensible_conf == "No" ~ FALSE,
                                  tto_sensible_conf == "Si" ~ TRUE),
    jurisdiccion = case_when(
      startsWith(codigo_EESS, "S") ~ "Lima Sur",
      startsWith(codigo_EESS, "C") ~ "Lima Centro",
      startsWith(codigo_EESS, "N") ~ "Lima Norte",
      startsWith(codigo_EESS, "K") ~ "Callao",
      startsWith(codigo_EESS, "E") ~ "Lima Este",
      TRUE ~ NA_character_
    )
  )

# --- TB knowledge & beliefs ---
sens_df_stat <- sens_df_stat %>%
  mutate(
    medtrad_ayudan = case_when(
      medtrad_ayudan %in% c("No, solo confio en los medicamentos medicos",
                            "No estoy seguro(a)") ~ FALSE,
      medtrad_ayudan %in% c("Si, en combinacion con los medicamentos medicos",
                            "Si, por si solos pueden ayudar a curar la tuberculosis") ~ TRUE
    ),
    medtrad_utilizado = case_when(medtrad_utilizado == "No" ~ FALSE,
                                  medtrad_utilizado == "Si" ~ TRUE),
    tto_exp_general = case_when(
      tto_exp_general %in% c("Muy mala", "Mala", "Regular") ~ "Mala-regular",
      tto_exp_general %in% c("Buena", "Muy buena") ~ "Buena"
    ),
    tto_exp_general = factor(tto_exp_general, levels = c("Mala-regular", "Buena")),
    tto_mejora = case_when(
      tto_mejora %in% c("Totalmente en desacuerdo", "En desacuerdo",
                        "Ni de acuerdo ni en desacuerdo") ~ "Desacuerdo",
      tto_mejora %in% c("De acuerdo", "Totalmente de acuerdo") ~ "De acuerdo"
    ),
    tto_mejora = factor(tto_mejora, levels = c("Desacuerdo", "De acuerdo")),
    efectadv_experimenta = case_when(
      efectadv_experimenta %in% c("No", "No estoy seguro(a)") ~ FALSE,
      efectadv_experimenta == "Si" ~ TRUE
    ),
    tto_dejarlo = case_when(
      tto_dejarlo %in% c("Totalmente en desacuerdo", "En desacuerdo",
                         "Ni de acuerdo ni en desacuerdo") ~ "Desacuerdo",
      tto_dejarlo %in% c("De acuerdo", "Totalmente de acuerdo") ~ "De acuerdo"
    ),
    tto_dejarlo = factor(tto_dejarlo, levels = c("Desacuerdo", "De acuerdo")),
    tb_problemasalud = case_when(
      tb_problemasalud %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tb_problemasalud == "Si" ~ TRUE
    )
  )

# cree_* collapsed to (unordered) character, exactly as the original
sens_df_stat <- sens_df_stat %>%
  mutate(across(c(cree_curarse, cree_morirse, cree_reinf), ~ case_when(
    .x %in% c("Muy baja", "Baja", "Ni baja ni alta") ~ "Baja",
    .x %in% c("Alta", "Muy alta") ~ "Alta"
  )))

# --- barriers & facilitators ---
sens_df_stat <- sens_df_stat %>%
  mutate(
    tiempo_total_invertido = rowSums(pick(eess_ir_demora_min, eess_demora_min,
                                          eess_salir_demora_min), na.rm = TRUE),
    eess_ir_gastadinero = case_when(
      eess_ir_gastadinero %in% c("No", "No estoy seguro(a)") ~ FALSE,
      eess_ir_gastadinero == "Si" ~ TRUE
    ),
    eess_salir_gastadinero = case_when(
      eess_salir_gastadinero %in% c("No", "No estoy seguro(a)") ~ FALSE,
      eess_salir_gastadinero == "Si" ~ TRUE
    ),
    tto_afecta_presente = case_when(
      tto_afecta_presente %in% c("No estoy seguro(a)",
                                 "No se han visto afectadas",
                                 "Se han visto muy poco afectadas, mantengo muchas de ellas") ~ "Nada-poco",
      tto_afecta_presente %in% c("Se han visto moderadamente afectadas, tuve que ajustar mi horario y cambiar de prioridades",
                                 "Se han visto muy afectadas, tuve que suspender algunas",
                                 "Se han visto completamente afectadas, no puedo realizar ninguna") ~ "Moderado-mucho"
    ),
    tto_afecta_presente = factor(tto_afecta_presente, levels = c("Nada-poco", "Moderado-mucho")),
    tto_afecta_futuro = case_when(
      tto_afecta_futuro %in% c("No estoy seguro(a)",
                               "No se han visto afectadas",
                               "Se han visto muy poco afectadas, mantendre muchas de ellas") ~ "Nada-poco",
      tto_afecta_futuro %in% c("Se han visto moderadamente afectadas, tendre que ajustar mi horario y cambiar de prioridades",
                               "Se han visto muy afectadas, tendre que suspender algunas",
                               "Se han visto completamente afectadas, no podre realizar ninguna") ~ "Moderado-mucho"
    ),
    tto_afecta_futuro = factor(tto_afecta_futuro, levels = c("Nada-poco", "Moderado-mucho")),
    tto_dificultad = case_when(
      tto_dificultad %in% c("Muy facil", "Facil", "Ni facil ni dificil") ~ "Facil",
      tto_dificultad %in% c("Dificil", "Muy dificil") ~ "Dificil"
    ),
    tto_dificultad = factor(tto_dificultad, levels = c("Facil", "Dificil")),
    tto_lugar_vdot = case_when(
      tto_lugar_vdot %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tto_lugar_vdot == "Si" ~ TRUE
    )
  )

# --- technology access ---
sens_df_stat <- sens_df_stat %>%
  mutate(
    tlf_acceso = case_when(
      tlf_acceso %in% c("No") ~ FALSE,
      tlf_acceso %in% c("Si, es un telefono celular propio",
                        "Si, es un telefono compartido con alguien mas (familiar, compañero de trabajo, otras personas)") ~ TRUE
    ),
    tlf_internet_acceso = case_when(
      tlf_internet_acceso %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tlf_internet_acceso %in% c("Si") ~ TRUE
    ),
    tlf_internet_comoconecta = case_when(
      tlf_internet_comoconecta %in% c("Alguien me comparte internet desde otro telefono celular",
                                      "No me conecto a internet",
                                      "No estoy seguro(a)") ~ "No se conecta/otros",
      TRUE ~ tlf_internet_comoconecta
    ),
    tlf_internet_sininter = case_when(
      tlf_internet_sininter %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tlf_internet_sininter == "Si" ~ TRUE
    ),
    tlf_video_acceso = case_when(
      tlf_video_acceso %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tlf_video_acceso == "Si" ~ TRUE
    ),
    tlf_video_sabe = case_when(
      tlf_video_sabe %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tlf_video_sabe == "Si" ~ TRUE
    ),
    tlf_video_fr = case_when(
      tlf_video_fr %in% c("Nunca", "Pocas veces al año", "Pocas veces al mes",
                          "No estoy seguro(a)") ~ "Infrecuentemente",
      tlf_video_fr %in% c("Pocas veces a la semana", "Diariamente") ~ "Frecuentemente"
    ),
    tlf_video_fr = factor(tlf_video_fr, levels = c("Infrecuentemente", "Frecuentemente")),
    tlf_app_acceso = case_when(
      tlf_app_acceso %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tlf_app_acceso == "Si" ~ TRUE
    ),
    tlf_noacceso = case_when(
      tlf_noacceso %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tlf_noacceso == "Si" ~ TRUE
    ),
    tlf_acceso_futuro = case_when(
      tlf_acceso_futuro %in% c("Muy poco probable", "Poco probable", "No estoy seguro(a)") ~ "Improbable",
      tlf_acceso_futuro %in% c("Probable", "Muy probable") ~ "Probable"
    ),
    tlf_acceso_futuro = factor(tlf_acceso_futuro, levels = c("Improbable", "Probable"))
  )

# --- stigma (data-derived mean split, as in the original) ---
sens_df_stat <- sens_df_stat %>%
  mutate(across(starts_with("stigma_"), ~ case_when(
    .x == "Muy en desacuerdo" ~ 0,
    .x == "En desacuerdo" ~ 1,
    .x == "De acuerdo" ~ 2,
    .x == "Muy de acuerdo" ~ 3
  )))
sens_df_stat <- sens_df_stat %>%
  mutate(sens_stigma_score = rowSums(pick(starts_with("stigma_")), na.rm = TRUE))
sens_mean_stigma_score <- mean(sens_df_stat$sens_stigma_score)
sens_df_stat <- sens_df_stat %>%
  mutate(stigma_tiene = ifelse(sens_stigma_score > sens_mean_stigma_score, TRUE, FALSE))
cat("stigma mean threshold:", round(sens_mean_stigma_score, 6), "\n")

# ================================================================
# PHASE 2c — ALTERNATE DICHOTOMIZATION (neutral -> Yes)
# ================================================================
sens_hr("PHASE 2c — ALTERNATE DICHOTOMIZATION")

sens_df_stat <- sens_df_stat %>%
  mutate(
    vdot_gustaria_sens = case_when(
      sens_raw_gustaria %in% c("Muy en desacuerdo", "En desacuerdo") ~ FALSE,
      sens_raw_gustaria %in% c("No estoy en desacuerdo ni de acuerdo",
                               "De acuerdo", "Muy de acuerdo") ~ TRUE
    ),
    vdot_dispuesto_sens = case_when(
      sens_raw_dispuesto %in% c("Muy en desacuerdo", "En desacuerdo") ~ FALSE,
      sens_raw_dispuesto %in% c("No estoy en desacuerdo ni de acuerdo",
                                "De acuerdo", "Muy de acuerdo") ~ TRUE
    )
  )

# ================================================================
# PHASE 2d — df_bivar CONSTRUCTION (imputation + factor prep + scaling)
#            re-implements Phase1_df_bivar_Corrected_PATCHED.R
# ================================================================
sens_hr("PHASE 2d — df_bivar CONSTRUCTION")

sens_get_mode <- function(x) {
  ux <- base::unique(x)
  ux <- ux[!base::is.na(ux)]
  if (base::length(ux) == 0) return(NA)
  tab <- base::tabulate(base::match(x, ux))
  ux[tab == base::max(tab)][1]
}

# STEP 1: sexo NA resolution (impute mode iff exactly 1 NA)
sens_n_sexo_na <- base::sum(base::is.na(sens_df_stat$sexo))
cat("sexo NA count:", sens_n_sexo_na, "\n")
if (sens_n_sexo_na == 1) {
  sens_sexo_mode <- sens_get_mode(sens_df_stat$sexo)
  sens_df_stat <- sens_df_stat %>%
    mutate(sexo = if_else(is.na(sexo), sens_sexo_mode, sexo))
} else if (sens_n_sexo_na != 0) {
  stop("HALT (Phase 2d): unexpected sexo NA count (", sens_n_sexo_na, ").")
}

# STEP 2: technology global imputation
sens_tech_recode_logical <- c("tlf_internet_acceso", "tlf_internet_sininter",
                              "tlf_video_acceso", "tlf_video_sabe",
                              "tlf_app_acceso", "tlf_noacceso")
sens_df_stat <- sens_df_stat %>%
  mutate(across(any_of(sens_tech_recode_logical), ~ if_else(is.na(.), FALSE, .)))

if ("tlf_internet_comoconecta" %in% names(sens_df_stat)) {
  sens_df_stat <- sens_df_stat %>%
    mutate(tlf_internet_comoconecta = if_else(is.na(tlf_internet_comoconecta),
                                              "No se conecta/otros", tlf_internet_comoconecta))
}
if ("tlf_video_fr" %in% names(sens_df_stat)) {
  sens_df_stat <- sens_df_stat %>%
    mutate(
      tlf_video_fr = as.character(tlf_video_fr),
      tlf_video_fr = if_else(is.na(tlf_video_fr), "Infrecuentemente", tlf_video_fr),
      tlf_video_fr = factor(tlf_video_fr, levels = c("Infrecuentemente", "Frecuentemente"))
    )
}

# STEP 2.5: general (mode) imputation for scattered missingness
sens_general_impute_vars <- c("medtrad_utilizado", "nivel_educacion", "tto_mejora",
                              "eess_salir_gastadinero", "medtrad_ayudan", "efectadv_experimenta",
                              "cree_curarse", "cree_morirse", "tto_afecta_futuro")
sens_chk_vars <- c("diabetes", "enf_pulmonar", "enf_cardiovascular", "dislipidemia",
                   "enf_renal", "drogas", "tto_irregular", "tto_sensible_conf",
                   "tto_exp_general", "tto_dejarlo", "cree_reinf", "tb_problemasalud",
                   "tiempo_total_invertido", "eess_ir_gastadinero", "tto_afecta_presente",
                   "tto_dificultad", "tto_lugar_vdot", "tlf_acceso_futuro", "stigma_tiene")
sens_all_check_vars <- base::unique(c(sens_general_impute_vars, sens_chk_vars))
sens_existing_chk_vars <- sens_all_check_vars[sens_all_check_vars %in% names(sens_df_stat)]

for (v in sens_existing_chk_vars) {
  n_na <- base::sum(base::is.na(sens_df_stat[[v]]))
  if (n_na > 0) {
    mode_val <- sens_get_mode(sens_df_stat[[v]])
    cat(sprintf("  impute %-24s : %d NA -> mode %s\n", v, n_na, as.character(mode_val)))
    if (base::is.factor(sens_df_stat[[v]])) {
      sens_df_stat[[v]][base::is.na(sens_df_stat[[v]])] <- mode_val
    } else {
      sens_df_stat[[v]] <- if_else(is.na(sens_df_stat[[v]]), mode_val, sens_df_stat[[v]])
    }
  }
}

# STEP 3: build df_bivar (factor prep, scaling of the in-formula numeric)
#   NOTE: the production scaling of the three MNAR money/income vars is
#   omitted here because those variables are EXCLUDED from the FINAL
#   formula and never enter the model or the complete-case sample; only
#   tiempo_total_invertido (in the formula) is scaled /60, matching prod.
sens_df_bivar <- sens_df_stat %>%
  mutate(
    codigo_EESS = as.factor(codigo_EESS),
    jurisdiccion = forcats::fct_relevel(jurisdiccion, "Lima Centro"),
    sexo = forcats::fct_rev(forcats::fct_infreq(sexo)),
    tiempo_total_invertido = tiempo_total_invertido / 60,
    vdot_gustaria_sens = as.numeric(vdot_gustaria_sens),
    vdot_dispuesto_sens = as.numeric(vdot_dispuesto_sens)
  )

# ================================================================
# PHASE 3 — VERIFICATION BATTERY (halt before any model fit)
# ================================================================
sens_hr("PHASE 3 — VERIFICATION BATTERY")

sens_rhs_vars <- c(
  "edad", "sexo", "jurisdiccion", "nivel_educacion", "estudiante",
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

sens_check <- function(label, ok, observed) {
  cat(sprintf("  [%s] %-52s observed: %s\n", ifelse(ok, "PASS", "FAIL"), label, observed))
  if (!ok) stop("HALT (Phase 3): verification failed -> ", label, " | observed: ", observed)
}

sens_N_total <- nrow(sens_df_bivar)

# (1) total analytic N
sens_check("Total analytic N == 473", sens_N_total == 473, sens_N_total)

# (2) non-missing N for each _sens outcome
sens_nmiss_g <- sum(!is.na(sens_df_bivar$vdot_gustaria_sens))
sens_nmiss_d <- sum(!is.na(sens_df_bivar$vdot_dispuesto_sens))
sens_check("Non-missing N (vdot_gustaria_sens) == 473", sens_nmiss_g == 473, sens_nmiss_g)
sens_check("Non-missing N (vdot_dispuesto_sens) == 473", sens_nmiss_d == 473, sens_nmiss_d)

# (3) complete-case N on the FINAL formula variable set == 473 (cardinal invariant)
sens_cc_g <- sum(complete.cases(sens_df_bivar[, c("vdot_gustaria_sens", sens_rhs_vars)]))
sens_cc_d <- sum(complete.cases(sens_df_bivar[, c("vdot_dispuesto_sens", sens_rhs_vars)]))
sens_check("Complete-case N (gustaria formula) == 473", sens_cc_g == 473, sens_cc_g)
sens_check("Complete-case N (dispuesto formula) == 473", sens_cc_d == 473, sens_cc_d)

# (4) positive counts (alternate cut can only raise them vs 290 / 200)
sens_pos_g <- sum(sens_df_bivar$vdot_gustaria_sens == 1)
sens_pos_d <- sum(sens_df_bivar$vdot_dispuesto_sens == 1)
sens_check("Positives vdot_gustaria_sens >= 290", sens_pos_g >= 290, sens_pos_g)
sens_check("Positives vdot_dispuesto_sens >= 200", sens_pos_d >= 200, sens_pos_d)

# (5) every raw category-3 case is coded TRUE
sens_cat3_g <- which(sens_df_stat$sens_raw_gustaria == "No estoy en desacuerdo ni de acuerdo")
sens_cat3_d <- which(sens_df_stat$sens_raw_dispuesto == "No estoy en desacuerdo ni de acuerdo")
sens_cat3_g_ok <- length(sens_cat3_g) > 0 && all(sens_df_stat$vdot_gustaria_sens[sens_cat3_g] == TRUE)
sens_cat3_d_ok <- length(sens_cat3_d) > 0 && all(sens_df_stat$vdot_dispuesto_sens[sens_cat3_d] == TRUE)
sens_check(sprintf("All %d cat-3 (gustaria) coded TRUE", length(sens_cat3_g)), sens_cat3_g_ok,
           sprintf("%d/%d TRUE", sum(sens_df_stat$vdot_gustaria_sens[sens_cat3_g] == TRUE), length(sens_cat3_g)))
sens_check(sprintf("All %d cat-3 (dispuesto) coded TRUE", length(sens_cat3_d)), sens_cat3_d_ok,
           sprintf("%d/%d TRUE", sum(sens_df_stat$vdot_dispuesto_sens[sens_cat3_d] == TRUE), length(sens_cat3_d)))

cat("\n  Original positives (reference): gustaria = 290, dispuesto = 200\n")
cat(sprintf("  Alternate positives          : gustaria = %d (+%d), dispuesto = %d (+%d)\n",
            sens_pos_g, sens_pos_g - 290, sens_pos_d, sens_pos_d - 200))
cat("\n  VERIFICATION BATTERY PASSED — proceeding to model fitting.\n")

# ================================================================
# PHASE 4 — FIT FULL INITIAL MODELS (FINAL specification)
# ================================================================
sens_hr("PHASE 4 — FULL INITIAL MODELS")

sens_full_formula_gustaria <- vdot_gustaria_sens ~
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

sens_full_formula_dispuesto <- update(sens_full_formula_gustaria, vdot_dispuesto_sens ~ .)

model_sens_gustaria_full <- stats::glm(
  formula = sens_full_formula_gustaria,
  family  = stats::poisson(link = "log"),
  data    = sens_df_bivar
)
model_sens_dispuesto_full <- stats::glm(
  formula = sens_full_formula_dispuesto,
  family  = stats::poisson(link = "log"),
  data    = sens_df_bivar
)
cat("Full model gustaria : N =", stats::nobs(model_sens_gustaria_full),
    "| coefs =", length(coef(model_sens_gustaria_full)), "\n")
cat("Full model dispuesto: N =", stats::nobs(model_sens_dispuesto_full),
    "| coefs =", length(coef(model_sens_dispuesto_full)), "\n")

# ================================================================
# PHASE 5 — BACKWARD ELIMINATION (identical procedure)
# ================================================================
sens_hr("PHASE 5 — BACKWARD ELIMINATION (vdot_gustaria_sens)")
sens_elim_gustaria <- sens_auto_backward_elimination_cluster(
  initial_model = model_sens_gustaria_full, data_source = sens_df_bivar, threshold = 0.05)
model_sens_gustaria_final <- sens_elim_gustaria$final_model

sens_hr("PHASE 5 — BACKWARD ELIMINATION (vdot_dispuesto_sens)")
sens_elim_dispuesto <- sens_auto_backward_elimination_cluster(
  initial_model = model_sens_dispuesto_full, data_source = sens_df_bivar, threshold = 0.05)
model_sens_dispuesto_final <- sens_elim_dispuesto$final_model

cat("\nGUSTARIA  : iterations =", sens_elim_gustaria$n_iterations,
    "| removed =", length(sens_elim_gustaria$removed),
    "| retained terms =", length(sens_elim_gustaria$retained),
    "| N =", sens_elim_gustaria$N, "\n")
cat("  retained:", paste(sens_elim_gustaria$retained, collapse = ", "), "\n")
cat("DISPUESTO : iterations =", sens_elim_dispuesto$n_iterations,
    "| removed =", length(sens_elim_dispuesto$removed),
    "| retained terms =", length(sens_elim_dispuesto$retained),
    "| N =", sens_elim_dispuesto$N, "\n")
cat("  retained:", paste(sens_elim_dispuesto$retained, collapse = ", "), "\n")

# ================================================================
# PHASE 6 — SIDE-BY-SIDE COMPARISON (union of terms)
# ================================================================
sens_hr("PHASE 6 — COMPARISON TABLE")

sens_map_variable <- function(terms) {
  vapply(terms, function(t) {
    hit <- sens_rhs_vars[startsWith(t, sens_rhs_vars)]
    if (length(hit) == 0) return(t)
    hit[which.max(nchar(hit))]
  }, character(1), USE.NAMES = FALSE)
}

sens_build_comparison <- function(orig_csv_path, final_model, outcome_label) {
  orig <- read.csv(orig_csv_path, stringsAsFactors = FALSE) %>%
    transmute(term,
              aPR_orig = aPR,
              ci_low_orig = CI_low_CL,
              ci_high_orig = CI_high_CL,
              p_orig = pval_CL,
              sig_orig = pval_CL < 0.05,
              retained_orig = TRUE)

  sens <- sens_get_clusterrobust_poisson(final_model) %>%
    filter(term != "(Intercept)") %>%
    transmute(term,
              aPR_sens = estimate,
              ci_low_sens = conf.low,
              ci_high_sens = conf.high,
              p_sens = p.value,
              sig_sens = p.value < 0.05,
              retained_sens = TRUE)

  ord <- c(orig$term, setdiff(sens$term, orig$term))

  cmp <- full_join(orig, sens, by = "term") %>%
    mutate(
      retained_orig = coalesce(retained_orig, FALSE),
      retained_sens = coalesce(retained_sens, FALSE),
      sig_orig_f = coalesce(sig_orig, FALSE),
      sig_sens_f = coalesce(sig_sens, FALSE),
      sig_flip = sig_orig_f != sig_sens_f,
      outcome = outcome_label,
      variable = sens_map_variable(term)
    ) %>%
    slice(match(ord, term)) %>%
    select(outcome, variable, term,
           aPR_orig, ci_low_orig, ci_high_orig, p_orig, sig_orig, retained_orig,
           aPR_sens, ci_low_sens, ci_high_sens, p_sens, sig_sens, retained_sens,
           sig_flip)
  cmp
}

sens_cmp_gustaria <- sens_build_comparison(
  "04_data/processed/SENS_vdot_gustaria.csv", model_sens_gustaria_final, "vdot_gustaria")
sens_cmp_dispuesto <- sens_build_comparison(
  "04_data/processed/SENS_vdot_dispuesto.csv", model_sens_dispuesto_final, "vdot_dispuesto")

sens_cmp_all <- bind_rows(sens_cmp_gustaria, sens_cmp_dispuesto)

# Explicit significance-flip list
sens_flips <- sens_cmp_all %>% filter(sig_flip)
cat("\nSignificance flips (alpha = 0.05):", nrow(sens_flips), "\n")
if (nrow(sens_flips) > 0) {
  for (i in seq_len(nrow(sens_flips))) {
    r <- sens_flips[i, ]
    cat(sprintf("  %-14s %-28s original[sig=%s ret=%s] -> alternate[sig=%s ret=%s]\n",
                r$outcome, r$term,
                ifelse(isTRUE(r$sig_orig), "Y", "N"), ifelse(r$retained_orig, "Y", "N"),
                ifelse(isTRUE(r$sig_sens), "Y", "N"), ifelse(r$retained_sens, "Y", "N")))
  }
} else {
  cat("  (none — statistical significance unchanged for every compared term)\n")
}

# ================================================================
# PHASE 7 — RENDER (CSV + Spanish DOCX)
# ================================================================
sens_hr("PHASE 7 — RENDER OUTPUTS")

# --- CSV (machine-readable, both outcomes stacked) ---
write.csv(sens_cmp_all, "04_data/processed/sensitivity_dichotomization_comparison.csv",
          row.names = FALSE)
cat("Wrote: 04_data/processed/sensitivity_dichotomization_comparison.csv\n")

# --- DOCX (Spanish, styled per Freq_Table_vdot.R conventions) ---
sens_fmt_pr <- function(pr, lo, hi) {
  ifelse(is.na(pr), "—", sprintf("%.2f (%.2f–%.2f)", pr, lo, hi))
}
sens_fmt_p <- function(p) {
  ifelse(is.na(p), "—", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
}

sens_disp <- sens_cmp_all %>%
  transmute(
    Desenlace = outcome,
    Variable = term,
    `aPR (IC 95%) — esquema original`    = sens_fmt_pr(aPR_orig, ci_low_orig, ci_high_orig),
    `p original`                              = sens_fmt_p(p_orig),
    `aPR (IC 95%) — esquema alternativo` = sens_fmt_pr(aPR_sens, ci_low_sens, ci_high_sens),
    `p alternativo`                           = sens_fmt_p(p_sens),
    `Cambio de significancia`                 = ifelse(sig_flip, "Sí", "No")
  )

sens_flip_rows <- which(sens_cmp_all$sig_flip)

sens_title <- "Analisis de sensibilidad: dicotomizacion de la escala de Likert (razones de prevalencia ajustadas)"

sens_ft <- flextable::flextable(sens_disp) %>%
  flextable::merge_v(j = "Desenlace") %>%
  flextable::valign(j = "Desenlace", valign = "top", part = "body") %>%
  flextable::font(fontname = "Times New Roman", part = "all") %>%
  flextable::fontsize(size = 10, part = "all") %>%
  flextable::bold(part = "header") %>%
  flextable::add_header_lines(values = sens_title) %>%
  flextable::bg(part = "header", bg = "#EFEFEF") %>%
  flextable::align(align = "center", part = "header") %>%
  flextable::align(j = c("Desenlace", "Variable"), align = "left", part = "body")

if (length(sens_flip_rows) > 0) {
  sens_ft <- flextable::bg(sens_ft, i = sens_flip_rows, bg = "#FFCCCC", part = "body")
}

sens_ft <- sens_ft %>%
  flextable::add_footer_lines(values = c(
    "aPR = razon de prevalencia ajustada; IC = intervalo de confianza. Modelo de Poisson robusto (log).",
    "Esquema original (1-2-3 = No; 4-5 = Si): resultados del modelo final de produccion, leidos de SENS_vdot_*.csv (errores estandar robustos a conglomerados, estimador Liang-Zeger HC1, conglomerado = codigo_EESS).",
    "Esquema alternativo (1-2 = No; 3-4-5 = Si): la categoria neutral 'No estoy en desacuerdo ni de acuerdo' se reasigno a Si; modelos reajustados con procedimiento identico (eliminacion hacia atras, variables protegidas a priori: edad, sexo, jurisdiccion; N = 473).",
    "Filas resaltadas: cambio en la significancia estadistica (alpha = 0.05) entre esquemas. Los terminos se muestran tal como aparecen en los modelos (nivel de referencia omitido)."
  )) %>%
  flextable::autofit()

flextable::save_as_docx(
  sens_ft,
  path = "06_results/tables/tab_sensitivity_dichotomization_comparison_export.docx")
cat("Wrote: 06_results/tables/tab_sensitivity_dichotomization_comparison_export.docx\n")

sens_hr("DONE — sensitivity dichotomization analysis complete")
