# ================================================================
# DONNER (1984) SOLVE-FOR-POWER ANALYSIS  —  vDOT Acceptability Study
# Type-II design-analysis (post-hoc power) for the retained terms of the
# two FINAL cluster-robust prevalence-ratio models.
# ================================================================
#
# METHOD (UNADJUSTED TWO-PROPORTION APPROXIMATION — READ CAVEAT):
#   This script implements Donner's (1984) sample-size formula for two
#   independent proportions with unequal group allocation, framed on the
#   prevalence ratio, and REVERSE-SOLVES it for statistical power (Z_{1-b})
#   given each term's ACHIEVED group sizes.
#
#   *** THIS IS A CRUDE, UNADJUSTED TWO-PROPORTION APPROXIMATION. ***
#   It does NOT represent the study's cluster-robust (sandwich::vcovCL, HC1,
#   codigo_EESS) multivariable analysis. Its crude PR is NOT numerically
#   comparable with the adjusted aPR of the final models. It is an accessible
#   complement to — not a substitute for — the primary design analysis.
#
# GROUP FRAME (exact, per Dr. JRL's document):
#   n1 = outcome-NEGATIVE participants (the p0 / reference group)
#   n2 = r * n1 = outcome-POSITIVE participants ;  r = n2 / n1
#   p0 = covariate prevalence among outcome-negative
#   p1 = covariate prevalence among outcome-positive ;  PR = p1 / p0
#
# CONSTRAINTS honoured:
#   - Reads existing .R scripts as TEXT only and the raw CSV via read.csv();
#     NEVER source()s any pipeline script. The analytic sample is rebuilt
#     in-line from the raw data by re-implementing the pipeline transforms.
#   - Every new object uses the `donner_` prefix (zero collision).
#   - alpha = 0.05 two-sided (z = 1.959964); 80% power reference (z_b = 0.842).
#
# OUTPUTS:
#   04_data/processed/tab_donner_power_export.csv
#   06_results/tables/tab_donner_power_export.docx   (overwrites the stale file)
#
# Author: Biostatistics implementation for UPCH thesis (Major Observation 1).
# ================================================================

# ==== LIBRARIES ====
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(janitor)
  library(flextable)
  library(officer)
})

# ==== CONSTANTS ====
donner_z_alpha <- 1.959964            # qnorm(0.975): two-sided alpha = 0.05
donner_z_beta_080 <- 0.842            # power = 0.80 reference (Donner table)
donner_power_target <- 0.80

donner_path_raw <- "04_data/raw/Encuesta_vDOT_RAWDATA.csv"
donner_path_sens_gust <- "04_data/processed/SENS_vdot_gustaria.csv"
donner_path_sens_disp <- "04_data/processed/SENS_vdot_dispuesto.csv"
donner_path_csv <- "04_data/processed/tab_donner_power_export.csv"
donner_path_docx <- "06_results/tables/tab_donner_power_export.docx"

donner_caveat <- paste0(
  "Aproximacion CRUDA de dos proporciones (Donner 1984); NO representa el ",
  "analisis multivariable robusto por conglomerados del estudio y su PR cruda ",
  "no es numericamente comparable con la aPR ajustada."
)

donner_line <- function(ch = "=", n = 66) cat(strrep(ch, n), "\n", sep = "")
donner_hdr <- function(txt) { cat("\n"); donner_line("="); cat(txt, "\n"); donner_line("=") }

# ================================================================
# ==== DONNER FUNCTIONS ====
# ================================================================

# Variance factor A (unequal allocation, PR framing).
donner_A <- function(p0, p1, r) {
  (1 - p1) / (r * p1) + (1 - p0) / p0
}

# Ceiling with a tiny epsilon so mathematically-integer results are not
# pushed up by floating-point noise (matches the validated convention).
donner_ceil <- function(x) ceiling(x - 1e-9)

# Per-REFERENCE-GROUP (outcome-negative) real requirement.
donner_n1_real <- function(p0, p1, r, z_beta, z_alpha = donner_z_alpha) {
  PR <- p1 / p0
  (z_alpha + z_beta)^2 * donner_A(p0, p1, r) / (log(PR))^2
}

# Published TABLE total = ceil(n1) + ceil(r*n1) (ceil each group independently).
donner_table_total <- function(p0, p1, r, z_beta = donner_z_beta_080,
                               z_alpha = donner_z_alpha) {
  n1 <- donner_n1_real(p0, p1, r, z_beta, z_alpha)
  donner_ceil(n1) + donner_ceil(r * n1)
}

# CLOSED-FORM power solve-back: find z_beta such that the per-reference-group
# real requirement equals the achieved n1_obs, then power = Phi(z_beta).
# Uses the ACTUAL (p0, p1, r) orientation (two-sided; direction-symmetric via
# log(PR)^2). Returns NA for degenerate / undefined cells.
donner_power <- function(n1_obs, p0, p1, r, z_alpha = donner_z_alpha) {
  if (is.na(p0) || is.na(p1) || p0 <= 0 || p1 <= 0 || p0 >= 1 || p1 >= 1) return(NA_real_)
  PR <- p1 / p0
  if (abs(log(PR)) < 1e-8) return(NA_real_)          # PR = 1: no effect, undefined
  A <- donner_A(p0, p1, r)
  z_beta <- sqrt(n1_obs * (log(PR))^2 / A) - z_alpha
  min(max(pnorm(z_beta), 0), 1)
}

# Redundant cross-check: solve z_beta numerically with uniroot.
donner_power_uniroot <- function(n1_obs, p0, p1, r, z_alpha = donner_z_alpha) {
  if (is.na(p0) || is.na(p1) || p0 <= 0 || p1 <= 0 || p0 >= 1 || p1 >= 1) return(NA_real_)
  PR <- p1 / p0
  if (abs(log(PR)) < 1e-8) return(NA_real_)
  g <- function(zb) donner_n1_real(p0, p1, r, zb, z_alpha) - n1_obs
  # n1_real is increasing in zb on [-z_alpha, Inf); root is bracketed there.
  lo <- -z_alpha
  hi <- 40
  if (g(lo) > 0 || g(hi) < 0) return(NA_real_)
  zb <- stats::uniroot(g, interval = c(lo, hi), tol = 1e-10)$root
  min(max(pnorm(zb), 0), 1)
}

# ================================================================
# ==== ANCHOR GATE (58 embedded values) ====
# Dr. JRL's published TOTAL-N sample-size table (alpha=0.05 two-sided,
# power=0.80). Columns are r = 1.0,1.5,2.0,2.5,3.0,3.5,4.0.
# The forward formula MUST reproduce every value to +/-1 or we HALT.
# ================================================================

donner_run_anchor_gate <- function() {
  donner_hdr("ANCHOR-REPRODUCTION GATE (Donner 1984 published table)")

  r_cols <- c(1.0, 1.5, 2.0, 2.5, 3.0, 3.5, 4.0)

  # Full p0 = 0.20 panel (all 7 r columns) --------------------------------
  panel_020 <- list(
    `1.25` = c(2208, 2367, 2603, 2870, 3155, 3447, 3745),
    `1.50` = c(606, 664, 741, 825, 914, 1003, 1095),
    `1.75` = c(294, 329, 372, 417, 464, 512, 560),
    `2.00` = c(180, 205, 234, 264, 295, 327, 358),
    `2.25` = c(126, 145, 167, 188, 211, 234, 258),
    `2.50` = c(94, 110, 128, 145, 163, 182, 199)
  )
  anchors <- data.frame(p0 = numeric(0), PR = numeric(0), r = numeric(0),
                        N_pub = numeric(0))
  for (pr in names(panel_020)) {
    anchors <- rbind(anchors, data.frame(
      p0 = 0.20, PR = as.numeric(pr), r = r_cols, N_pub = panel_020[[pr]]))
  }

  # Cross-panel r = 1.0 column only ---------------------------------------
  cross <- list(
    c(0.25, 1.25, 1640), c(0.25, 1.50, 446), c(0.25, 1.75, 216),
    c(0.25, 2.00, 132),  c(0.25, 2.25, 92),  c(0.25, 2.50, 68),
    c(0.30, 1.50, 340),  c(0.30, 1.75, 164), c(0.30, 2.00, 100),
    c(0.30, 2.25, 68),   c(0.30, 2.50, 50),
    c(0.35, 1.50, 264),  c(0.35, 1.75, 126), c(0.35, 2.00, 76),
    c(0.35, 2.25, 52),   c(0.35, 2.50, 38)
  )
  for (x in cross) {
    anchors <- rbind(anchors, data.frame(p0 = x[1], PR = x[2], r = 1.0, N_pub = x[3]))
  }

  anchors$N_calc <- mapply(function(p0, PR, r) {
    donner_table_total(p0, PR * p0, r)
  }, anchors$p0, anchors$PR, anchors$r)
  anchors$dev <- abs(anchors$N_calc - anchors$N_pub)

  n_total <- nrow(anchors)
  n_exact <- sum(anchors$dev == 0)
  n_within1 <- sum(anchors$dev <= 1)
  worst <- max(anchors$dev)

  cat(sprintf("Anchors checked : %d\n", n_total))
  cat(sprintf("Exact (dev = 0) : %d / %d\n", n_exact, n_total))
  cat(sprintf("Within +/-1     : %d / %d\n", n_within1, n_total))
  cat(sprintf("Worst deviation : %d\n", worst))

  if (n_within1 < n_total) {
    cat("\nOFFENDING ANCHORS (dev > 1):\n")
    print(anchors[anchors$dev > 1, c("p0", "PR", "r", "N_pub", "N_calc", "dev")])
    stop("ANCHOR GATE FAILED: formula did not reproduce the published table to +/-1. HALT.")
  }
  cat(sprintf("\n[PASS] ANCHOR GATE: %d/%d within +/-1 (%d/%d exact).\n",
              n_within1, n_total, n_exact, n_total))
  invisible(anchors)
}

# ================================================================
# ==== RECONSTRUCT ANALYTIC SAMPLE (N = 473) ====
# Re-implements the pipeline transforms in-line (read from script text):
#   Dataframe_Cleaning_Organization.R -> Variable_Transformation_* ->
#   Phase1_df_bivar_Corrected_PATCHED.R. NEVER source()s any script.
# ================================================================

# Mode helper — byte-faithful to Phase1 get_mode() (first mode on ties).
donner_get_mode <- function(x) {
  ux <- base::unique(x)
  ux <- ux[!base::is.na(ux)]
  if (base::length(ux) == 0) return(NA)
  tab <- base::tabulate(base::match(x, ux))
  ux[tab == base::max(tab)][1]
}

donner_reconstruct_sample <- function() {
  donner_hdr("RECONSTRUCTING N=473 ANALYTIC SAMPLE FROM RAW CSV")

  # ---- Dataframe_Cleaning_Organization.R (data-modifying steps) ----------
  df <- utils::read.csv(donner_path_raw)
  df <- janitor::clean_names(df)
  df <- df %>%
    dplyr::select(-c(start_time, completion_time, email,
                     iniciales_del_participante,
                     fecha_de_nacimiento_del_participante))

  # Full rename map (verbatim from Dataframe_Cleaning_Organization.R L46-155).
  df <- df %>%
    dplyr::rename(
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

  # Change '' / whitespace-only character cells to NA.
  df <- df %>%
    dplyr::mutate(dplyr::across(where(is.character), ~ dplyr::case_when(
      . == "" ~ NA_character_,
      stringr::str_trim(.) == "" ~ NA_character_,
      TRUE ~ .
    )))

  df <- suppressMessages(readr::type_convert(df))

  # Drop 2 participants with non-sensical tto_mes (476 -> 474).
  df <- df %>%
    dplyr::filter(!(codigo_EESS == "S-05" & codigo_participante == "S-025")) %>%
    dplyr::filter(!(codigo_EESS == "C-01" & codigo_participante == "C-022"))

  df <- suppressMessages(readr::type_convert(df))

  # codigo_EESS prefix fixes (yields the 19 valid clusters).
  df <- df %>%
    dplyr::mutate(codigo_EESS = dplyr::case_when(
      stringr::str_starts(codigo_EESS, "N-03<") ~ "N-03",
      stringr::str_starts(codigo_EESS, "N-05") ~ "N-04",
      stringr::str_starts(codigo_EESS, "N-20") ~ "N-02",
      TRUE ~ codigo_EESS
    ))

  # Drop duplicated E-001 entry, id == 88 (474 -> 473).
  df <- df %>% dplyr::filter(!(id == 88))

  # Age fixes (two under-18 values -> 18).
  df <- df %>%
    dplyr::mutate(edad = dplyr::case_when(
      edad == 17 ~ 18, edad == 8 ~ 18, TRUE ~ edad))

  # ---- Variable_Transformation_*.R recodes (retained covariates only) -----

  # nivel_educacion (Variable_Transformation_demog_PATCHED.R L117-159)
  df <- df %>%
    dplyr::mutate(nivel_educacion = dplyr::case_when(
      nivel_educacion %in% c("Primaria incompleta", "Primaria completa") ~ "Primaria",
      nivel_educacion %in% c("Secundaria incompleta", "Secundaria completa") ~ "Secundaria",
      nivel_educacion %in% c("Superior tecnica incompleta", "Superior tecnica completa") ~ "Superior tecnica",
      nivel_educacion %in% c("Superior universitaria incompleta", "Superior universitaria completa", "Maestria o Doctorado") ~ "Superior universitaria",
      TRUE ~ nivel_educacion
    )) %>%
    dplyr::mutate(nivel_educacion = factor(nivel_educacion,
      levels = c("Primaria", "Secundaria", "Superior tecnica", "Superior universitaria")))

  # diabetes (comorbidity recode; demog_PATCHED L258-266)
  df <- df %>%
    dplyr::mutate(diabetes = dplyr::case_when(
      diabetes %in% c("No", "No estoy seguro(a)") ~ FALSE,
      diabetes == "Si" ~ TRUE
    ))

  # drogas (demog_PATCHED L419-426)
  df <- df %>%
    dplyr::mutate(drogas = dplyr::case_when(
      drogas == "No" ~ FALSE,
      drogas == "Si" ~ TRUE
    ))

  # jurisdiccion (demog_PATCHED L546-554)
  df <- df %>%
    dplyr::mutate(jurisdiccion = dplyr::case_when(
      startsWith(codigo_EESS, "S") ~ "Lima Sur",
      startsWith(codigo_EESS, "C") ~ "Lima Centro",
      startsWith(codigo_EESS, "N") ~ "Lima Norte",
      startsWith(codigo_EESS, "K") ~ "Callao",
      startsWith(codigo_EESS, "E") ~ "Lima Este",
      TRUE ~ NA_character_
    ))

  # tto_dejarlo (Variable_Transformation_tbkb.R L492-516)
  df <- df %>%
    dplyr::mutate(tto_dejarlo = dplyr::case_when(
      tto_dejarlo %in% c("Totalmente en desacuerdo", "En desacuerdo", "Ni de acuerdo ni en desacuerdo") ~ "Desacuerdo",
      tto_dejarlo %in% c("De acuerdo", "Totalmente de acuerdo") ~ "De acuerdo"
    )) %>%
    dplyr::mutate(tto_dejarlo = factor(tto_dejarlo, levels = c("Desacuerdo", "De acuerdo")))

  # tto_afecta_presente (Variable_Transformation_barfac.R L223-247)
  df <- df %>%
    dplyr::mutate(tto_afecta_presente = dplyr::case_when(
      tto_afecta_presente %in% c("No estoy seguro(a)", "No se han visto afectadas",
        "Se han visto muy poco afectadas, mantengo muchas de ellas") ~ "Nada-poco",
      tto_afecta_presente %in% c("Se han visto moderadamente afectadas, tuve que ajustar mi horario y cambiar de prioridades",
        "Se han visto muy afectadas, tuve que suspender algunas",
        "Se han visto completamente afectadas, no puedo realizar ninguna") ~ "Moderado-mucho"
    )) %>%
    dplyr::mutate(tto_afecta_presente = factor(tto_afecta_presente,
      levels = c("Nada-poco", "Moderado-mucho")))

  # tto_dificultad (Variable_Transformation_barfac.R L334-357)
  df <- df %>%
    dplyr::mutate(tto_dificultad = dplyr::case_when(
      tto_dificultad %in% c("Muy facil", "Facil", "Ni facil ni dificil") ~ "Facil",
      tto_dificultad %in% c("Dificil", "Muy dificil") ~ "Dificil"
    )) %>%
    dplyr::mutate(tto_dificultad = factor(tto_dificultad, levels = c("Facil", "Dificil")))

  # tto_lugar_vdot (Variable_Transformation_barfac.R L370-376)
  df <- df %>%
    dplyr::mutate(tto_lugar_vdot = dplyr::case_when(
      tto_lugar_vdot %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tto_lugar_vdot == "Si" ~ TRUE
    ))

  # tlf_internet_sininter (Variable_Transformation_tech.R L151-157)
  df <- df %>%
    dplyr::mutate(tlf_internet_sininter = dplyr::case_when(
      tlf_internet_sininter %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tlf_internet_sininter == "Si" ~ TRUE
    ))

  # tlf_video_acceso (Variable_Transformation_tech.R L177-183) — validation only
  df <- df %>%
    dplyr::mutate(tlf_video_acceso = dplyr::case_when(
      tlf_video_acceso %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tlf_video_acceso == "Si" ~ TRUE
    ))

  # tlf_video_sabe (Variable_Transformation_tech.R L203-209)
  df <- df %>%
    dplyr::mutate(tlf_video_sabe = dplyr::case_when(
      tlf_video_sabe %in% c("No", "No estoy seguro(a)") ~ FALSE,
      tlf_video_sabe == "Si" ~ TRUE
    ))

  # tlf_acceso_futuro (Variable_Transformation_tech.R L330-353)
  df <- df %>%
    dplyr::mutate(tlf_acceso_futuro = dplyr::case_when(
      tlf_acceso_futuro %in% c("Muy poco probable", "Poco probable", "No estoy seguro(a)") ~ "Improbable",
      tlf_acceso_futuro %in% c("Probable", "Muy probable") ~ "Probable"
    )) %>%
    dplyr::mutate(tlf_acceso_futuro = factor(tlf_acceso_futuro, levels = c("Improbable", "Probable")))

  # Outcomes (Variable_Transformation_vdot.R L47-54): logical dichotomization.
  df <- df %>%
    dplyr::mutate(dplyr::across(c(vdot_gustaria, vdot_dispuesto), ~ dplyr::case_when(
      .x %in% c("Muy en desacuerdo", "En desacuerdo", "No estoy en desacuerdo ni de acuerdo") ~ FALSE,
      .x %in% c("De acuerdo", "Muy de acuerdo") ~ TRUE
    )))

  # ---- Phase1_df_bivar_Corrected_PATCHED.R imputation --------------------

  # STEP 1: sexo NA resolution (impute mode iff exactly 1 NA).
  n_sexo_na <- sum(is.na(df$sexo))
  if (n_sexo_na == 1) {
    df$sexo <- dplyr::if_else(is.na(df$sexo), donner_get_mode(df$sexo), df$sexo)
  } else if (n_sexo_na > 1) {
    stop(sprintf("HALT: Unexpected sexo NA count (%d).", n_sexo_na))
  }

  # STEP 2: technology logicals NA -> FALSE (global conservative imputation).
  # Restricted to the logicals actually built here (the retained tech terms
  # tlf_internet_sininter/tlf_video_sabe + tlf_video_acceso for validation);
  # the pipeline's other tech logicals are not used in this analysis.
  tech_recode_logical <- c("tlf_internet_sininter", "tlf_video_sabe",
                           "tlf_video_acceso")
  # Record NA->FALSE recodes for the two RETAINED tech logicals (for flagging).
  donner_tech_flag <- character(0)
  for (v in c("tlf_internet_sininter", "tlf_video_sabe")) {
    n_na <- sum(is.na(df[[v]]))
    if (n_na > 0) donner_tech_flag <- c(donner_tech_flag, sprintf("%s(%d,NA->FALSE)", v, n_na))
  }
  df <- df %>%
    dplyr::mutate(dplyr::across(dplyr::any_of(tech_recode_logical),
                                ~ dplyr::if_else(is.na(.), FALSE, .)))

  # STEP 2.5: general mode imputation for scattered NAs in retained covariates.
  donner_impute_vars <- c("nivel_educacion", "diabetes", "drogas", "tto_dejarlo",
                          "tto_afecta_presente", "tto_dificultad", "tto_lugar_vdot",
                          "tlf_acceso_futuro")
  donner_imputed_flag <- character(0)
  for (v in donner_impute_vars) {
    n_na <- sum(is.na(df[[v]]))
    if (n_na > 0) {
      mode_val <- donner_get_mode(df[[v]])
      if (is.factor(df[[v]])) {
        df[[v]][is.na(df[[v]])] <- mode_val
      } else {
        df[[v]] <- dplyr::if_else(is.na(df[[v]]), mode_val, df[[v]])
      }
      donner_imputed_flag <- c(donner_imputed_flag, sprintf("%s(%d)", v, n_na))
    }
  }
  # Outcomes -> numeric 0/1.
  df <- df %>%
    dplyr::mutate(vdot_gustaria = as.numeric(vdot_gustaria),
                  vdot_dispuesto = as.numeric(vdot_dispuesto))

  attr(df, "donner_imputed") <- c(donner_imputed_flag, donner_tech_flag)
  df
}

# ==== HALT-VERIFY achieved group counts / structure ====
donner_verify_sample <- function(df) {
  donner_hdr("HALT-VERIFY: analytic sample structure")
  n_row <- nrow(df)
  n_clu <- length(unique(df$codigo_EESS))
  g_pos <- sum(df$vdot_gustaria == 1)
  g_neg <- sum(df$vdot_gustaria == 0)
  d_pos <- sum(df$vdot_dispuesto == 1)
  d_neg <- sum(df$vdot_dispuesto == 0)

  cat(sprintf("N (rows)                 : %d  (expected 473)\n", n_row))
  cat(sprintf("codigo_EESS clusters     : %d  (expected 19)\n", n_clu))
  cat(sprintf("vdot_gustaria  pos / neg : %d / %d  (expected 290 / 183)\n", g_pos, g_neg))
  cat(sprintf("vdot_dispuesto pos / neg : %d / %d  (expected 200 / 273)\n", d_pos, d_neg))
  imp <- attr(df, "donner_imputed")
  cat(sprintf("Mode-imputed covariates  : %s\n",
              if (length(imp)) paste(imp, collapse = ", ") else "(none)"))

  ok <- (n_row == 473) && (n_clu == 19) &&
    (g_pos == 290) && (g_neg == 183) && (d_pos == 200) && (d_neg == 273)
  if (!ok) {
    stop("HALT: analytic sample does not match the required achieved counts ",
         "(473; 19 clusters; 290/183; 200/273). Investigate reconstruction.")
  }
  cat("\n[PASS] Group counts and structure match.\n")

  # Independent spot-checks vs docs/Donner_Power_Texto_Tesis.md (retained: sexo)
  donner_spot_check(df)
  invisible(ok)
}

donner_spot_check <- function(df) {
  cat("\nReconstruction spot-checks (independent anchors from thesis text):\n")
  chk <- function(label, val, ref, tol = 0.01) {
    flag <- if (abs(val - ref) <= tol) "OK" else "WARN"
    cat(sprintf("  [%s] %-38s obs=%.3f ref=%.3f\n", flag, label, val, ref))
  }
  prev <- function(outcome, expo, grp) {
    # prevalence of expo (logical) among outcome group grp (0/1)
    mean(expo[df[[outcome]] == grp], na.rm = TRUE)
  }
  # sexo (retained in BOTH models): exposure = Masculino
  mas <- df$sexo == "Masculino"
  chk("gustaria sexo p0 (Masc|neg)", prev("vdot_gustaria", mas, 0), 0.536)
  chk("gustaria sexo p1 (Masc|pos)", prev("vdot_gustaria", mas, 1), 0.500)
  chk("dispuesto sexo p0 (Masc|neg)", prev("vdot_dispuesto", mas, 0), 0.495)
  chk("dispuesto sexo p1 (Masc|pos)", prev("vdot_dispuesto", mas, 1), 0.540)
  # tlf_video_acceso (NOT retained; validation only) exposure = TRUE
  vid <- df$tlf_video_acceso == TRUE
  chk("gustaria tlf_video_acceso p0", prev("vdot_gustaria", vid, 0), 0.563)
  chk("gustaria tlf_video_acceso p1", prev("vdot_gustaria", vid, 1), 0.928)
  chk("dispuesto tlf_video_acceso p0", prev("vdot_dispuesto", vid, 0), 0.714)
  chk("dispuesto tlf_video_acceso p1", prev("vdot_dispuesto", vid, 1), 0.885)
}

# ================================================================
# ==== TERM REGISTRY ====
# One row per non-intercept model coefficient. `term` matches the SENS CSV.
# type: continua | binaria (logical) | factor2 | factormulti (needs subset)
# ================================================================

donner_registry <- function() {
  add <- function(outcome, outcome_col, term, var, level, ref, type, label) {
    data.frame(outcome = outcome, outcome_col = outcome_col, term = term,
               var = var, level = level, ref = ref, type = type, label = label,
               stringsAsFactors = FALSE)
  }
  jur <- c("Callao", "Lima Este", "Lima Norte", "Lima Sur")
  edu <- c("Secundaria", "Superior tecnica", "Superior universitaria")

  reg <- list()
  # ---- gustaria (Aceptabilidad de uso) ----
  oc <- "vdot_gustaria"; ol <- "Aceptabilidad de uso"
  reg[[length(reg) + 1]] <- add(ol, oc, "edad", "edad", NA, NA, "continua", "Edad (anios)")
  reg[[length(reg) + 1]] <- add(ol, oc, "sexoMasculino", "sexo", "Masculino", "Femenino", "factor2", "Sexo: Masculino (ref. Femenino)")
  for (l in jur) reg[[length(reg) + 1]] <- add(ol, oc, paste0("jurisdiccion", l), "jurisdiccion", l, "Lima Centro", "factormulti", paste0("Jurisdiccion: ", l, " (ref. Lima Centro)"))
  for (l in edu) reg[[length(reg) + 1]] <- add(ol, oc, paste0("nivel_educacion", l), "nivel_educacion", l, "Primaria", "factormulti", paste0("Educacion: ", l, " (ref. Primaria)"))
  reg[[length(reg) + 1]] <- add(ol, oc, "tto_dejarloDe acuerdo", "tto_dejarlo", "De acuerdo", "Desacuerdo", "factor2", "Ha considerado dejar el tto: De acuerdo (ref. Desacuerdo)")
  reg[[length(reg) + 1]] <- add(ol, oc, "tto_afecta_presenteModerado-mucho", "tto_afecta_presente", "Moderado-mucho", "Nada-poco", "factor2", "Tto afecta el presente: Moderado-mucho (ref. Nada-poco)")
  reg[[length(reg) + 1]] <- add(ol, oc, "tto_lugar_vdotTRUE", "tto_lugar_vdot", "TRUE", "FALSE", "binaria", "Preferiria tomar tto fuera del EESS: Si (ref. No)")
  reg[[length(reg) + 1]] <- add(ol, oc, "tlf_video_sabeTRUE", "tlf_video_sabe", "TRUE", "FALSE", "binaria", "Sabe grabar/enviar videos: Si (ref. No)")

  # ---- dispuesto (Disposicion al cumplimiento) ----
  oc <- "vdot_dispuesto"; ol <- "Disposicion al cumplimiento"
  reg[[length(reg) + 1]] <- add(ol, oc, "edad", "edad", NA, NA, "continua", "Edad (anios)")
  reg[[length(reg) + 1]] <- add(ol, oc, "sexoMasculino", "sexo", "Masculino", "Femenino", "factor2", "Sexo: Masculino (ref. Femenino)")
  for (l in jur) reg[[length(reg) + 1]] <- add(ol, oc, paste0("jurisdiccion", l), "jurisdiccion", l, "Lima Centro", "factormulti", paste0("Jurisdiccion: ", l, " (ref. Lima Centro)"))
  for (l in edu) reg[[length(reg) + 1]] <- add(ol, oc, paste0("nivel_educacion", l), "nivel_educacion", l, "Primaria", "factormulti", paste0("Educacion: ", l, " (ref. Primaria)"))
  reg[[length(reg) + 1]] <- add(ol, oc, "diabetesTRUE", "diabetes", "TRUE", "FALSE", "binaria", "Diabetes: Si (ref. No)")
  reg[[length(reg) + 1]] <- add(ol, oc, "drogasTRUE", "drogas", "TRUE", "FALSE", "binaria", "Consumo de drogas (ult. anio): Si (ref. No)")
  reg[[length(reg) + 1]] <- add(ol, oc, "tto_dejarloDe acuerdo", "tto_dejarlo", "De acuerdo", "Desacuerdo", "factor2", "Ha considerado dejar el tto: De acuerdo (ref. Desacuerdo)")
  reg[[length(reg) + 1]] <- add(ol, oc, "tto_afecta_presenteModerado-mucho", "tto_afecta_presente", "Moderado-mucho", "Nada-poco", "factor2", "Tto afecta el presente: Moderado-mucho (ref. Nada-poco)")
  reg[[length(reg) + 1]] <- add(ol, oc, "tto_dificultadDificil", "tto_dificultad", "Dificil", "Facil", "factor2", "Dificultad del tto: Dificil (ref. Facil)")
  reg[[length(reg) + 1]] <- add(ol, oc, "tto_lugar_vdotTRUE", "tto_lugar_vdot", "TRUE", "FALSE", "binaria", "Preferiria tomar tto fuera del EESS: Si (ref. No)")
  reg[[length(reg) + 1]] <- add(ol, oc, "tlf_internet_sininterTRUE", "tlf_internet_sininter", "TRUE", "FALSE", "binaria", "Se quedo sin internet (ult. 6m): Si (ref. No)")
  reg[[length(reg) + 1]] <- add(ol, oc, "tlf_acceso_futuroProbable", "tlf_acceso_futuro", "Probable", "Improbable", "factor2", "Tendra telefono adecuado (6m): Probable (ref. Improbable)")

  do.call(rbind, reg)
}

# ==== Build the achieved 2x2 for one term ====
donner_build_2x2 <- function(df, outcome_col, var, level, ref, type) {
  if (type == "factormulti") {
    keep <- as.character(df[[var]]) %in% c(level, ref)
    df <- df[keep & !is.na(df[[var]]), , drop = FALSE]
  }
  y <- df[[outcome_col]]
  if (type == "binaria") {
    expo <- df[[var]] == TRUE
  } else {
    expo <- as.character(df[[var]]) == level
  }
  neg <- which(y == 0)
  pos <- which(y == 1)
  n1 <- length(neg); n2 <- length(pos)
  list(
    n1 = n1, n2 = n2, r = n2 / n1,
    p0 = mean(expo[neg], na.rm = TRUE),
    p1 = mean(expo[pos], na.rm = TRUE),
    # cell counts for zero-cell detection
    a_pos_exp = sum(expo[pos], na.rm = TRUE),
    b_neg_exp = sum(expo[neg], na.rm = TRUE)
  )
}

# ================================================================
# ==== PER-TERM COMPUTE LOOP ====
# ================================================================

donner_verdict <- function(power) {
  if (is.na(power)) return(NA_character_)
  if (power >= donner_power_target) "adecuada" else "insuficiente"
}

donner_compute <- function(df, reg, sens) {
  rows <- list()
  for (i in seq_len(nrow(reg))) {
    ri <- reg[i, ]
    flags <- character(0)
    protector <- NA
    n1 <- n2 <- r <- p0 <- p1 <- crude_PR <- crude_power <- NA_real_
    aPR <- ci_lo <- ci_hi <- adj_PR <- adj_p1 <- adj_power <- NA_real_
    crude_verdict <- adj_verdict <- NA_character_

    # aPR / CI from SENS (matched by exact term string)
    srow <- sens[[ri$outcome_col]][sens[[ri$outcome_col]]$term == ri$term, ]
    if (nrow(srow) == 1) {
      aPR <- srow$aPR; ci_lo <- srow$CI_low_CL; ci_hi <- srow$CI_high_CL
    }

    if (ri$type == "continua") {
      flags <- c(flags, "no aplicable (continua)")
    } else {
      cell <- donner_build_2x2(df, ri$outcome_col, ri$var, ri$level, ri$ref, ri$type)
      n1 <- cell$n1; n2 <- cell$n2; r <- cell$r; p0 <- cell$p0; p1 <- cell$p1

      zero_cell <- (cell$a_pos_exp == 0) || (cell$b_neg_exp == 0) ||
        (p0 <= 0) || (p1 <= 0) || (p0 >= 1) || (p1 >= 1)

      # ---- CRUDE arm ----
      if (zero_cell) {
        flags <- c(flags, "no estimable (celda cero)")
      } else {
        crude_PR <- p1 / p0
        protector <- crude_PR < 1
        if (abs(log(crude_PR)) < 1e-8) {
          flags <- c(flags, "no estimable (PR=1)")
        } else {
          crude_power <- donner_power(n1, p0, p1, r)
          crude_verdict <- donner_verdict(crude_power)
        }
      }

      # ---- ADJUSTED arm ----
      if (!is.na(aPR)) {
        adj_PR <- aPR
        if (!is.na(p0) && p0 > 0) {
          adj_p1 <- aPR * p0
          if (adj_p1 >= 1) {
            flags <- c(flags, "no estimable adj (p1>=1)")
          } else if (adj_p1 <= 0) {
            flags <- c(flags, "no estimable adj (p1<=0)")
          } else if (abs(log(adj_PR)) < 1e-8) {
            flags <- c(flags, "no estimable adj (PR=1)")
          } else {
            adj_power <- donner_power(n1, p0, adj_p1, r)
            adj_verdict <- donner_verdict(adj_power)
          }
        }
      }
    }

    if (ri$var %in% donner_imputed_global) flags <- c(flags, "imputado")

    rows[[i]] <- data.frame(
      term = ri$term, outcome = ri$outcome, etiqueta = ri$label, type = ri$type,
      n1 = n1, n2 = n2, r = r, p0 = p0, p1 = p1,
      crude_PR = crude_PR, crude_power = crude_power, crude_verdict = crude_verdict,
      aPR = aPR, CI_low_CL = ci_lo, CI_high_CL = ci_hi,
      adj_PR = adj_PR, adj_p1 = adj_p1, adj_power = adj_power, adj_verdict = adj_verdict,
      protector = protector,
      flags = if (length(flags)) paste(flags, collapse = "; ") else "",
      nota = donner_caveat,
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, rows)
}

# ==== Closed-form vs uniroot cross-check ====
donner_crosscheck <- function(res, df) {
  max_d <- 0
  reg <- donner_registry()
  for (i in seq_len(nrow(res))) {
    ri <- reg[i, ]
    if (ri$type == "continua") next
    row <- res[i, ]
    for (arm in c("crude", "adj")) {
      pw <- if (arm == "crude") row$crude_power else row$adj_power
      p1u <- if (arm == "crude") row$p1 else row$adj_p1
      if (is.na(pw) || is.na(p1u)) next
      pu <- donner_power_uniroot(row$n1, row$p0, p1u, row$r)
      if (!is.na(pu)) max_d <- max(max_d, abs(pw - pu))
    }
  }
  cat(sprintf("\nClosed-form vs uniroot agreement: max |delta| = %.3e", max_d))
  if (max_d < 1e-6) cat("  [PASS]\n") else { cat("  [WARN]\n"); warning("closed-form/uniroot disagreement > 1e-6") }
  invisible(max_d)
}

# ================================================================
# ==== OUTPUT BUILDERS ====
# ================================================================

donner_write_csv <- function(res) {
  out <- res %>%
    dplyr::select(term, outcome, etiqueta, type, n1, n2, r, p0, p1,
                  crude_PR, crude_power, crude_verdict,
                  aPR, CI_low_CL, CI_high_CL, adj_PR, adj_p1, adj_power, adj_verdict,
                  protector, flags, nota)
  readr::write_csv(out, donner_path_csv)
  cat(sprintf("\n[OK] CSV written: %s\n", donner_path_csv))
}

donner_fmt_pct <- function(x) ifelse(is.na(x), "—", sprintf("%.1f%%", 100 * x))
donner_fmt_num <- function(x, d = 3) ifelse(is.na(x), "—", formatC(x, format = "f", digits = d))

# Terms retained a priori as adjustment/confounder variables (protected from
# backward elimination regardless of significance) — NOT exploratory targets.
donner_apriori_regex <- "^edad$|^sexo|^jurisdiccion"

donner_build_display <- function(res) {
  res %>%
    dplyr::transmute(
      Desenlace = outcome,
      `Termino (nivel vs referencia)` = etiqueta,
      Tipo = type,
      `n1 (neg)` = ifelse(is.na(n1), "—", as.character(n1)),
      `n2 (pos)` = ifelse(is.na(n2), "—", as.character(n2)),
      r = donner_fmt_num(r, 3),
      p0 = donner_fmt_num(p0, 3),
      p1 = donner_fmt_num(p1, 3),
      `PR cruda` = donner_fmt_num(crude_PR, 2),
      `Poder crudo` = donner_fmt_pct(crude_power),
      `Veredicto crudo` = ifelse(is.na(crude_verdict), "—", crude_verdict),
      `aPR (IC95%)` = ifelse(is.na(aPR), "—",
        sprintf("%.2f (%.2f–%.2f)", aPR, CI_low_CL, CI_high_CL)),
      `Poder ajustado` = donner_fmt_pct(adj_power),
      `Veredicto ajustado` = ifelse(is.na(adj_verdict), "—", adj_verdict),
      Notas = ifelse(flags == "", "", flags)
    )
}

donner_style_ft <- function(disp, footer_lines) {
  flextable::flextable(disp) %>%
    flextable::font(fontname = "Times New Roman", part = "all") %>%
    flextable::fontsize(size = 9, part = "all") %>%
    flextable::bg(part = "header", bg = "#EFEFEF") %>%
    flextable::bold(part = "header") %>%
    flextable::add_footer_lines(values = footer_lines) %>%
    flextable::set_table_properties(layout = "autofit") %>%
    flextable::autofit()
}

# One summary line per outcome: mean (median) power, crude and adjusted arms.
donner_power_summary_lines <- function(res) {
  vapply(base::split(res, res$outcome), function(d) {
    base::sprintf(
      "%s: poder crudo promedio (mediana) = %.1f%% (%.1f%%); poder ajustado promedio (mediana) = %.1f%% (%.1f%%).",
      d$outcome[1],
      100 * base::mean(d$crude_power, na.rm = TRUE), 100 * stats::median(d$crude_power, na.rm = TRUE),
      100 * base::mean(d$adj_power, na.rm = TRUE), 100 * stats::median(d$adj_power, na.rm = TRUE)
    )
  }, character(1), USE.NAMES = FALSE)
}

donner_write_docx <- function(res, meta) {
  res_excl <- res[!base::grepl(donner_apriori_regex, res$term), ]

  footer_common <- base::c(
    donner_caveat,
    base::sprintf(paste0("Parametros: alfa = 0.05 (bilateral, z = 1.959964), poder objetivo = 0.80 (z_beta = 0.842). ",
      "Marco de dos grupos: n1 = sin voluntad (desenlace negativo, grupo p0), n2 = r*n1 = con voluntad (positivo). ",
      "Aceptabilidad: n1 = 183, r = %.3f. Disposicion: n1 = 273, r = %.3f."),
      meta$r_gust, meta$r_disp),
    base::paste0("Arm CRUDA: p0, p1 empiricos del 2x2. Arm AJUSTADA: p1 = aPR*p0 (aPR robusta por conglomerados de los modelos finales). ",
      "'protector' = PR < 1. Terminos multinivel: contraste nivel vs referencia sobre el subconjunto de dos niveles. ",
      "edad: no aplicable (continua)."),
    base::sprintf("N = 473; %d conglomerados codigo_EESS. Generado %s.",
      meta$k, base::format(base::Sys.Date()))
  )

  ft_full <- donner_style_ft(donner_build_display(res), footer_common)

  footer_excl <- base::c(
    base::paste0("Se excluyen los terminos edad, sexo y jurisdiccion: variables de ajuste retenidas a priori en ambos ",
      "modelos multivariables (protegidas de la eliminacion hacia atras independientemente de su significancia), y no ",
      "asociaciones de interes exploratorio. Este subconjunto resume unicamente los terminos evaluados por eliminacion ",
      "hacia atras basada en significancia estadistica."),
    donner_power_summary_lines(res_excl),
    footer_common
  )

  ft_excl <- donner_style_ft(donner_build_display(res_excl), footer_excl)

  flextable::save_as_docx(
    `Tabla 1. Potencia de Donner (1984) por termino retenido, todos los terminos de ambos modelos multivariables finales` = ft_full,
    `Tabla 2. Potencia de Donner (1984) por termino, excluyendo variables de ajuste a priori (edad, sexo, jurisdiccion)` = ft_excl,
    path = donner_path_docx
  )
  cat(sprintf("[OK] DOCX written (overwrites prior, 2 tables): %s\n", donner_path_docx))
}

# ================================================================
# ==== VALIDATION SUMMARY (per-model, per-arm tallies) ====
# ================================================================

donner_summary <- function(res) {
  donner_hdr("PER-MODEL / PER-ARM TALLIES")
  for (oc in unique(res$outcome)) {
    sub <- res[res$outcome == oc, ]
    for (arm in c("crude", "adj")) {
      v <- if (arm == "crude") sub$crude_verdict else sub$adj_verdict
      pw <- if (arm == "crude") sub$crude_power else sub$adj_power
      n_adeq <- sum(v == "adecuada", na.rm = TRUE)
      n_insu <- sum(v == "insuficiente", na.rm = TRUE)
      n_na   <- sum(is.na(pw))
      cat(sprintf("%-30s [%-5s]  >=80%%: %2d | <80%%: %2d | no estimable/aplicable: %2d\n",
                  oc, arm, n_adeq, n_insu, n_na))
    }
  }
}

# ================================================================
# ==== MAIN ====
# ================================================================

donner_hdr("DONNER (1984) SOLVE-FOR-POWER  —  vDOT ACCEPTABILITY STUDY")
cat(donner_caveat, "\n")

# 1) Anchor gate (HALT on failure) BEFORE any data use.
donner_run_anchor_gate()

# 2) Reconstruct analytic sample + HALT-verify.
donner_df <- donner_reconstruct_sample()
donner_imputed_global <- gsub("\\(.*$", "", attr(donner_df, "donner_imputed"))
donner_verify_sample(donner_df)

# 3) Load authoritative aPR/CI.
donner_sens <- list(
  vdot_gustaria = utils::read.csv(donner_path_sens_gust, check.names = FALSE),
  vdot_dispuesto = utils::read.csv(donner_path_sens_disp, check.names = FALSE)
)

# 4) Registry + compute.
donner_reg <- donner_registry()
cat(sprintf("\nRetained coefficient rows: gustaria = %d, dispuesto = %d (total %d)\n",
            sum(donner_reg$outcome == "Aceptabilidad de uso"),
            sum(donner_reg$outcome == "Disposicion al cumplimiento"),
            nrow(donner_reg)))

donner_results <- donner_compute(donner_df, donner_reg, donner_sens)

# 5) Cross-check + tallies.
donner_crosscheck(donner_results, donner_df)
donner_summary(donner_results)

# 6) Outputs.
donner_meta <- list(
  r_gust = 290 / 183, r_disp = 200 / 273, k = length(unique(donner_df$codigo_EESS))
)
donner_write_csv(donner_results)
donner_write_docx(donner_results, donner_meta)

donner_hdr("DONE")
cat("Deliverables:\n")
cat("  -", donner_path_csv, "\n")
cat("  -", donner_path_docx, "\n")
