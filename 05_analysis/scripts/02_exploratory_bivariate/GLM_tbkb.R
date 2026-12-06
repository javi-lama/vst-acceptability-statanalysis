# ==== REGRESSION MODEL - TB Knowledge and beliefs vs. VDOT - SETUP ====

# Libraries:
library(tidyverse)
library(gtsummary)
library(sandwich)
library(lmtest)
library(broom)
library(flextable)
library(officer)
library(forcats)
library(sandwich)
library(lmtest)
library(broom)

# Robust Variance function definition:
get_robust_poisson <- function(x, exponentiate = FALSE, conf.level = 0.95, ...) {
  # 1. Calcular la matriz de covarianza robusta (Sandwich)
  # Usamos "HC0" o "HC1", HC0 es el estándar clásico de Huber-White
  cov_matrix <- sandwich::vcovHC(x, type = "HC0")
  # 2. Obtener coeficientes y p-values corregidos
  # coeftest nos da la inferencia estadística corregida
  res <- lmtest::coeftest(x, vcov = cov_matrix) %>%
    broom::tidy(conf.int = TRUE, conf.level = conf.level)
  # 3. EXPONENCIACIÓN MANUAL (El paso crítico)
  # Si en la tabla pides exponentiate = TRUE, esta lógica transforma Beta -> PR
  if (exponentiate) {
    res <- res %>%
      mutate(
        estimate = exp(estimate),
        conf.low = exp(conf.low),
        conf.high = exp(conf.high)
      )
  }
  return(res)
}

# ==== REGRESSION MODEL - TB knowledge and beliefs vs. VDOT_gustaria - EXECUTION ====
glm_tbkb_vdot_gustaria <- df_bivar %>%
  select(tb_es_infecciosa,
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
         tto_exp_general,
         tto_mejora,
         tto_entiendeimportancia,
         efectadv_experimenta,
         efectadv_afecta,
         tto_dejarlo,
         cree_curarse,
         cree_morirse,
         cree_reinf,
         tb_problemasalud,
         vdot_gustaria) %>%
  tbl_uvregression(
    method = glm,
    y = vdot_gustaria,
    method.args = list(family = poisson(link = "log")),
    exponentiate = TRUE,
    hide_n = TRUE,
    pvalue_fun = function(x) style_pvalue(x, digits = 3),
    tidy_fun = get_robust_poisson,
    label = list(tb_es_infecciosa ~ 'La TB es una enfermedad infecciosa',
                 tb_tiene_cura ~ 'La TB tiene cura',
                 tb_tratamiento_duracion ~ 'La TB dura 6 meses',
                 tb_contagio_manos ~ 'Dando apretones de manos a una persona con TB',
                 tb_contagio_cubiertosvasosplatos ~ 'Usando cubiertos, vasos o platos que usa una persona con TB',
                 tb_contagio_ropasabanastoallas ~ 'Usando ropa, sabanas o toallas que usa una persona con TB',
                 tb_contagio_aire ~ 'Respirando el aire de lugares con poca ventilacion donde estuvo una persona con TB',
                 tb_contagio_beso ~ 'Besando a una persona con TB',
                 tb_contagio_contacto ~ 'Tocando manijas de lugares publicos muy concurridos',
                 tb_contagio_mosquito ~ 'Siendo picado por un mosquito',
                 tb_riesgo_comerirregular ~ 'Comer en horarios irregulares',
                 tb_riesgo_alimentovencido ~ 'Comer alimentos vencidos',
                 tb_riesgo_pobreza ~ 'La pobreza',
                 tb_riesgo_desnutricion ~ 'La desnutricion',
                 tb_riesgo_hacinamiento ~ 'El hacinamiento',
                 tb_riesgo_transportepublico ~ 'Viajar en transporte publico sin ventilacion',
                 tb_riesgo_invierno ~ 'El invierno o las epocas de frio',
                 tb_riesgo_vih ~ 'Tener infeccion por el VIH',
                 tb_riesgo_fumardrogasoh ~ 'Fumar, tomar alcohol o consumir drogas',
                 tb_riesgo_nolavadomanos ~ 'No lavarse las manos con frecuencia',
                 tb_riesgo_sobrepeso ~ 'El sobrepeso u obesidad',
                 tto_evita_diseminacion ~ 'La enfermedad se disemine',
                 tto_evita_recaida ~ 'Recaiga la enfermedad',
                 tto_evita_resistencia ~ 'La TB se vuelva resistente a los medicamentos',
                 tto_evita_complicaciones ~ 'Ocurran complicaciones futuras',
                 tto_evita_muerte ~ 'Muera por la TB',
                 medtrad_ayudan ~ 'Las medicinas tradicionales ayudan a curar la TB',
                 medtrad_utilizado ~ 'Ha utilizado medicinas tradicionales',
                 tto_exp_general ~ 'Como describiria su experiencia en general con el tratamiento contra la TB',
                 tto_mejora ~ 'El tratamiento contra la TB esta mejorando su salud',
                 tto_entiendeimportancia ~ 'Entiende la importancia de tomar todos los dias el tratamiento contra la TB',
                 efectadv_experimenta ~ 'Ha experimentado efectos adversos debido al tratamiento contra la TB',
                 efectadv_afecta ~ 'Que tanto le afectan los efectos adversos debido al tratamiento contra la TB',
                 tto_dejarlo ~ 'Ha considerado dejar el tratamiento contra la TB',
                 cree_curarse ~ 'Cree que se curara de TB',
                 cree_morirse ~ 'Cree que morira por TB',
                 cree_reinf ~ 'Cree que se reinfectara de TB en un futuro',
                 tb_problemasalud ~ 'Considera que la TB es un problema de salud importante en el Peru')
    ) %>%
  # Formatting
  modify_header(estimate = "**PR**", p.value = "**p-value**") %>%
  modify_footnote(estimate ~ "PR: Prevalence Ratio (Robust Poisson)")

# Exporting the table:
glm_tbkb_vdot_gustaria_export <- glm_tbkb_vdot_gustaria %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(glm_tbkb_vdot_gustaria_export, path = "06_results/tables/glm_tbkb_vdot_gustaria_export.docx")

# ==== REGRESSION MODEL - TB knowledge and beliefs vs. VDOT_dispuesto - EXECUTION ====
glm_tbkb_vdot_dispuesto <- df_bivar %>%
  select(tb_es_infecciosa,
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
         tto_exp_general,
         tto_mejora,
         tto_entiendeimportancia,
         efectadv_experimenta,
         efectadv_afecta,
         tto_dejarlo,
         cree_curarse,
         cree_morirse,
         cree_reinf,
         tb_problemasalud,
         vdot_dispuesto) %>%
  tbl_uvregression(
    method = glm,
    y = vdot_dispuesto,
    method.args = list(family = poisson(link = "log")),
    exponentiate = TRUE,
    hide_n = TRUE,
    pvalue_fun = function(x) style_pvalue(x, digits = 3),
    tidy_fun = get_robust_poisson,
    label = list(tb_es_infecciosa ~ 'La TB es una enfermedad infecciosa',
                 tb_tiene_cura ~ 'La TB tiene cura',
                 tb_tratamiento_duracion ~ 'La TB dura 6 meses',
                 tb_contagio_manos ~ 'Dando apretones de manos a una persona con TB',
                 tb_contagio_cubiertosvasosplatos ~ 'Usando cubiertos, vasos o platos que usa una persona con TB',
                 tb_contagio_ropasabanastoallas ~ 'Usando ropa, sabanas o toallas que usa una persona con TB',
                 tb_contagio_aire ~ 'Respirando el aire de lugares con poca ventilacion donde estuvo una persona con TB',
                 tb_contagio_beso ~ 'Besando a una persona con TB',
                 tb_contagio_contacto ~ 'Tocando manijas de lugares publicos muy concurridos',
                 tb_contagio_mosquito ~ 'Siendo picado por un mosquito',
                 tb_riesgo_comerirregular ~ 'Comer en horarios irregulares',
                 tb_riesgo_alimentovencido ~ 'Comer alimentos vencidos',
                 tb_riesgo_pobreza ~ 'La pobreza',
                 tb_riesgo_desnutricion ~ 'La desnutricion',
                 tb_riesgo_hacinamiento ~ 'El hacinamiento',
                 tb_riesgo_transportepublico ~ 'Viajar en transporte publico sin ventilacion',
                 tb_riesgo_invierno ~ 'El invierno o las epocas de frio',
                 tb_riesgo_vih ~ 'Tener infeccion por el VIH',
                 tb_riesgo_fumardrogasoh ~ 'Fumar, tomar alcohol o consumir drogas',
                 tb_riesgo_nolavadomanos ~ 'No lavarse las manos con frecuencia',
                 tb_riesgo_sobrepeso ~ 'El sobrepeso u obesidad',
                 tto_evita_diseminacion ~ 'La enfermedad se disemine',
                 tto_evita_recaida ~ 'Recaiga la enfermedad',
                 tto_evita_resistencia ~ 'La TB se vuelva resistente a los medicamentos',
                 tto_evita_complicaciones ~ 'Ocurran complicaciones futuras',
                 tto_evita_muerte ~ 'Muera por la TB',
                 medtrad_ayudan ~ 'Las medicinas tradicionales ayudan a curar la TB',
                 medtrad_utilizado ~ 'Ha utilizado medicinas tradicionales',
                 tto_exp_general ~ 'Como describiria su experiencia en general con el tratamiento contra la TB',
                 tto_mejora ~ 'El tratamiento contra la TB esta mejorando su salud',
                 tto_entiendeimportancia ~ 'Entiende la importancia de tomar todos los dias el tratamiento contra la TB',
                 efectadv_experimenta ~ 'Ha experimentado efectos adversos debido al tratamiento contra la TB',
                 efectadv_afecta ~ 'Que tanto le afectan los efectos adversos debido al tratamiento contra la TB',
                 tto_dejarlo ~ 'Ha considerado dejar el tratamiento contra la TB',
                 cree_curarse ~ 'Cree que se curara de TB',
                 cree_morirse ~ 'Cree que morira por TB',
                 cree_reinf ~ 'Cree que se reinfectara de TB en un futuro',
                 tb_problemasalud ~ 'Considera que la TB es un problema de salud importante en el Peru')
  ) %>%
  # Formatting
  modify_header(estimate = "**PR**", p.value = "**p-value**") %>%
  modify_footnote(estimate ~ "PR: Prevalence Ratio (Robust Poisson)")

# Exporting the table:
glm_tbkb_vdot_dispuesto_export <- glm_tbkb_vdot_dispuesto %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(glm_tbkb_vdot_dispuesto_export, path = "06_results/tables/glm_tbkb_vdot_dispuesto_export.docx")
