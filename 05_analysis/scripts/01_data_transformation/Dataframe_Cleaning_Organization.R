# ==== DATAFRAME CLEANING PLANNING ====

# Loading libraries:
library(dplyr)
library(readr)
library(tidyr)
library(janitor)
library(stringr)

# Set the working director as the project file directory.

# Introducing the raw data as a variable:
df_raw <- read.csv('04_data/raw/Encuesta_vDOT_RAWDATA.csv')

# Visualizing data-type of raw_df:
str(df_raw)

# Observations about data-types:
# 1) Trailing points in column names
# 2) Eliminate useless columns
# 3) Correct renaming of columns
# 4) Change all non-responses to NA
# 5) Check for correct data type
# 6) Visualize missing data
# 7) Check for incoherent or incorrect answers in critical columns

# ==== DATAFRAME CLEANING EXECUTION ====

# 1) Trailing points in column names

# Fix by replacing '.' with '_':
df_clean <- clean_names(df_raw)

# 2) Eliminate useless columns

# Identifying them:
# Start time, Completition time, Email, Iniciales del participante, Fecha de nacimiento.

# Eliminating those columns:
df_clean <- df_clean %>%
  select(-c(start_time, completion_time, email, iniciales_del_participante, fecha_de_nacimiento_del_participante))

# 3) Correct re-naming of columns

df_clean <- df_clean %>%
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
    vih = diagnostico_de_infeccion_por_vih)

# Now, with shorter column names, its easier to handle data. 

# 4) Change all non-responses to NA

df_clean <- df_clean %>%
  mutate( 
    across(
      where(is.character), # Across all columns that are chr type
      ~ case_when( 
        . == '' ~ NA_character_, # If the column entry is a space, define as a NA
        str_trim(.) == '' ~ NA_character_, # Cut all spaces at the beginning and end of a column, and if that is a space, define as a NA 
        TRUE ~ . # Else, keep all the same
  )))

# 5) Check for correct data type

# Initial safe auto-convertor for chr and num type of data:
df_clean <- df_clean %>%
  type_convert()

# Data-type visualization
glimpse(df_clean) 

# Identification of conflicting columns:
# - Column 'tto_mes' is chr. Should be num
# - Rest is okay.

# Identification of row inside tto_mes column that is creating conflict: 
df_clean %>%
  select(codigo_EESS, codigo_participante, tto_mes) %>% # Select only tto_mes (conflicting column) and participant code to see culprit row.
  filter(!is.na(tto_mes), # De-select all rows that are NA in tto_mes
         is.na(as.numeric(tto_mes))) # Select all columns that, when forced to be numeric (as.numeric(tto_mes)), gives as NA (chr data will be created as NA)

# Identified 2 participants: 
# - S-05 S-025 (tto_mes = 1< [non-sense])
# - C-01 C-022 (tto_mes = 01/04/1989 [non-sense])

# Eliminating dose participants because lack of essential data:
df_clean <- df_clean %>%
  filter(!(codigo_EESS == 'S-05' & codigo_participante == 'S-025')) %>% # Eliminating participant 1
  filter(!(codigo_EESS == 'C-01' & codigo_participante == 'C-022')) # Eliminating participant 2

# With 476 - 2, we should have 474 rows in df_clean:
nrow(df_clean) # [1] 474

# Safety conversion of tto_mes as num type:
df_clean <- type_convert(df_clean)

# Checking if tto_mes is now num type:
glimpse(df_clean) # It is now num!

# 6) Visualize missing data

# First, using naniar heatmap, we will visualize NAs
library(naniar)

# Creation of heatmap:
vis_miss(df_clean) # 4.9% of the data is NA

# 7) Check for incoherent or incorrect answers in critical typed columns

# Critical columns are:

# - codigo_EESS: only 19 valid codes according to research protocol
df_clean %>%
  select(codigo_EESS) %>% # Selecting column
  distinct() %>% # Search for unique values
  pull() %>% # Pull unique values as a vector
  sort() # Sorting alphanumerically

## Findings:
## - C is correct.
## - E is correct.
## - K is correct.
## - There is 'N-03<' value. Error.
## - There is 'N-020' value. Error
## - All 'N-05' should be 'N-04'. Error.

## Solvoing: There is 'N-03<' and All 'N-05' should be 'N-04'
df_clean <- df_clean %>%
  mutate(codigo_EESS = case_when(
    str_starts(codigo_EESS, 'N-03<') ~ 'N-03',
    str_starts(codigo_EESS, 'N-05') ~ 'N-04',
    str_starts(codigo_EESS, 'N-20') ~ 'N-02',
    TRUE ~ codigo_EESS
  ))

## Re-checking again:
df_clean %>%
  select(codigo_EESS) %>%
  distinct() %>% 
  pull() %>% 
  sort() # Now all codes are correct.

## Lets check if everycode has n = 25 (except C-01 and S-05 that should have 24 because of elimination before).
df_clean %>%
  group_by(codigo_EESS) %>%
  summarise(count = n())

## Findings: E-03 has n = 26. Rest is correct.

## Checking the codes E-03:
df_clean %>%
  select(id, codigo_EESS, codigo_participante) %>%
  filter(codigo_EESS == 'E-03')

## Findings: there is a duplicate 'E-001' code.

## After reviewing the survey, 'E-001' is a duplicated entry. There entries are row number 88 and 89. We will eliminate one of them.
df_clean <- df_clean %>%
  filter(!(id == 88)) # Elimination of id = 88.

## Re-check for n in every codigo_EESS:
df_clean %>%
  group_by(codigo_EESS) %>%
  summarise(count = n())

nrow(df_clean) # [1] 473

## Every EESS has now 25. The fact that there is 473 rows makes more sense, as 19*25 - 2 = 473.

# - edad: > 18
df_clean %>%
  select(id, edad) %>%
  filter(edad < 18)

## Findings: there 2 rows (id = 127 and id = 151) that report age < 18. 
## Reviewing the surveys, their age should be = 18.

## Changing their age:
df_clean <- df_clean %>%
  mutate(edad = case_when(
    edad == 17 ~ 18,
    edad == 8 ~ 18,
    TRUE ~ edad))

## Re-check if all edad >= 18
df_clean %>%
  select(id, edad) %>%
  filter(edad < 18) # Now there are 0 rows.

# - ingreso_mens_fam: >= 0 (no negative values)
df_clean %>%
  select(id, ingreso_mens_familiar) %>%
  filter(ingreso_mens_familiar < 0) # No issues identified.

# - tb_tratamiento_duracion: >= 0 (no negative values)
df_clean %>%
  select(id, tb_tratamiento_duracion) %>%
  filter(tb_tratamiento_duracion < 0) # No issues identified.

# - eess_ir_demora_min: >= 0 (no negative values)
df_clean %>%
  select(id, eess_ir_demora_min) %>%
  filter(eess_ir_demora_min < 0) # No issues identified.

# - eess_ir_cuantodinero: >= 0 (no negative values)
df_clean %>%
  select(id, eess_ir_cuantodinero) %>%
  filter(eess_ir_cuantodinero < 0) # No issues identified.

# - eess_demora_min: >= 0 (no negative values)
df_clean %>%
  select(id, eess_demora_min) %>%
  filter(eess_demora_min < 0) # No issues identified.

# - eess_salir_demora_min: >= 0 (no negative values)
df_clean %>%
  select(id, eess_salir_demora_min) %>%
  filter(eess_salir_demora_min < 0) # No issues identified.

# - eess_salir_cuantodinero: >= 0 (no negative values)
df_clean %>%
  select(id, eess_salir_cuantodinero) %>%
  filter(eess_salir_cuantodinero < 0) # No issues identified.

# - dinero_deja_ganar: >= 0 (no negative values)
df_clean %>%
  select(id, dinero_deja_ganar) %>%
  filter(dinero_deja_ganar < 0) # No issues identified.

# - all that start with 'vdot_': no NA
df_clean %>%
  select(c(id,
           starts_with('vdot_'))) %>% # Selecting all vDOT columns
  filter(if_any(starts_with('vdot_'), is.na)) # Looking for NA values

## No issues identified.

# - tto_mes: >= 1 & <= 6
df_clean %>%
  select(id, tto_mes) %>%
  filter(tto_mes < 1 | tto_mes > 6) ## No issues identified.

# Now, df_clean is clean!

# ==== DATAFRAME ORGANIZATION ====

# After dataframe cleaning, we will split data into 5 clean sub_dataframes accordingly to the survey
# Columns codigo_EESS and codigo_participante will remain always.

# Participant demographics
df_demog_clean <- df_clean %>%
  select(codigo_EESS,
         codigo_participante,
         edad,
         sexo,
         etnia,
         estado_civil,
         nivel_educacion,
         ocupacion,
         estudiante,
         ingreso_mens_familiar,
         diabetes,
         enf_pulmonar,
         enf_cardiovascular,
         dislipidemia,
         enf_hepatica,
         enf_renal,
         neoplasia,
         enf_psiquiatrica,
         oh_fr_consumo,
         oh_cant_consumo,
         fumar_fr,
         drogas,
         tto_mes,
         tto_irregular,
         tto_sensible_conf,
         vih)

# TB knowledge and beliefs
df_tbkb_clean <- df_clean %>%
  select(codigo_EESS,
         codigo_participante,
         tb_es_infecciosa,
         tb_tiene_cura,
         tb_tratamiento_duracion,
         tb_contagio_manos,
         tb_contagio_cubiertosvasosplatos,
         tb_contagio_ropasabanastoallas,
         tb_contagio_aire,
         tb_contagio_beso,
         tb_contagio_contacto,
         tb_contagio_mosquito,
         tb_riesgo_comerirregular,
         tb_riesgo_alimentovencido,
         tb_riesgo_pobreza,
         tb_riesgo_desnutricion,
         tb_riesgo_hacinamiento,
         tb_riesgo_transportepublico,
         tb_riesgo_invierno,
         tb_riesgo_vih,
         tb_riesgo_fumardrogasoh,
         tb_riesgo_nolavadomanos,
         tb_riesgo_sobrepeso,
         tto_evita_diseminacion,
         tto_evita_recaida,
         tto_evita_resistencia,
         tto_evita_complicaciones,
         tto_evita_muerte,
         medtrad_ayudan,
         medtrad_utilizado,
         medtrad_recomendado,
         medtrad_informado,
         medtrad_interfiere,
         tto_exp_general,
         tto_mejora,
         tto_entiendeimportancia,
         efectadv_experimenta,
         efectadv_afecta,
         tto_dejarlo,
         cree_curarse,
         cree_morirse,
         cree_reinf,
         tb_problemasalud)

# vDOT barriers and facilitators
df_barfac_clean <- df_clean %>%
  select(codigo_EESS,
         codigo_participante,
         eess_ir_hora,
         eess_ir_propuso,
         eess_ir_demora_min,
         eess_ir_gastadinero,
         eess_ir_cuantodinero,
         eess_demora_min,
         eess_salir_demora_min,
         eess_salir_gastadinero,
         eess_salir_cuantodinero,
         dinero_deja_ganar,
         tto_afecta_presente,
         tto_afecta_futuro,
         sospecha_lohanvisto,
         tto_dificultad,
         tto_lugar_vdot)

# vDOT technology access
df_tech_clean <- df_clean %>%
  select(codigo_EESS,
         codigo_participante,
         tlf_acceso,
         tlf_internet_acceso,
         tlf_plan,
         tlf_internet_comoconecta,
         tlf_internet_sininter,
         tlf_video_acceso,
         tlf_video_sabe,
         tlf_video_fr,
         tlf_app_acceso,
         tlf_noacceso,
         tlf_acceso_futuro)

# Perceived stigma
df_stigma_clean <- df_clean %>%
  select(codigo_EESS,
         codigo_participante,
         stigma_avergonzado,
         stigma_nocontar,
         stigma_piensomenos,
         stigma_fammirararo,
         stigma_amistmirararo,
         stigma_amistmirafam,
         stigma_amistevitan,
         stigma_evitojuntarme,
         stigma_evitoeess)

# vDOT acceptability
df_vdot_clean <- df_clean %>%
  select(codigo_EESS,
         codigo_participante,
         vdot_gustaria,
         vdot_facil,
         vdot_privacidad,
         vdot_entiendo,
         vdot_ahorro,
         vdot_cura,
         vdot_dispuesto)

# Checking NA heatmap by section:

# Demog variables
vis_miss(df_demog_clean)
miss_var_summary(df_demog_clean)

# TBKB variables
vis_miss(df_tbkb_clean)
miss_var_summary(df_tbkb_clean)

# BARFAC variables
vis_miss(df_barfac_clean)
miss_var_summary(df_barfac_clean)

# Tech variables
vis_miss(df_tech_clean)
miss_var_summary(df_tech_clean)

# Stigma variables
vis_miss(df_stigma_clean)
miss_var_summary(df_stigma_clean)

# vDOT variables
vis_miss(df_vdot_clean)
miss_var_summary(df_vdot_clean)
