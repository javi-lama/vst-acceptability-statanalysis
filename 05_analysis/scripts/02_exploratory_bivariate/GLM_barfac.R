# ==== REGRESSION MODEL - Barriers and facilitators vs. VDOT - SETUP ====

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

# Scale numeric variables for meaningfull PR and IC calculation:
df_bivar <- df_bivar %>%
  mutate(
    tiempo_total_invertido = tiempo_total_invertido/60,
    dinero_total_invertido = dinero_total_invertido/50,
    dinero_deja_ganar = dinero_deja_ganar/500
  )

# ==== REGRESSION MODEL - Barriers and facilitators vs. VDOT_gustaria - EXECUTION ====
glm_barfac_vdot_gustaria <- df_bivar %>%
  select(eess_ir_hora,
         eess_ir_gastadinero,
         tiempo_total_invertido,
         dinero_total_invertido,
         eess_salir_gastadinero,
         dinero_deja_ganar,
         tto_afecta_presente,
         tto_afecta_futuro,
         sospecha_lohanvisto,
         tto_dificultad,
         tto_lugar_vdot,
         vdot_gustaria) %>%
  tbl_uvregression(
    method = glm,
    y = vdot_gustaria,
    method.args = list(family = poisson(link = "log")),
    exponentiate = TRUE,
    hide_n = TRUE,
    pvalue_fun = function(x) style_pvalue(x, digits = 3),
    tidy_fun = get_robust_poisson,
    label = list(
      eess_ir_hora ~ 'Hora que va al EESS para recibir su tratamiento contra la TB',
      eess_ir_gastadinero ~ 'Gasta dinero en ir al EESS a recibir tratamiento contra la TB',
      eess_salir_gastadinero ~ 'Gasta dinero en ir desde EESS hacia su siguiente destino',
      dinero_total_invertido ~ 'Dinero invertido total en DOT (por cada 50 Soles adicionales)',
      dinero_deja_ganar ~ 'Dinero dejado de ganar por tener que ir al EESS todos los dias (por cada 500 Soles adicionales)',
      tiempo_total_invertido ~ 'Tiempo invertido total en DOT (por cada 60 minutos adicionales)',
      tto_afecta_presente ~ 'Que tanto sus actividades de la actualidad se han visto afectadas por tener que venir al EESS todos los dias?',
      tto_afecta_futuro ~ 'Que tanto sus actividades futuras se han visto afectadas por tener que venir al EESS todos los dias?',
      sospecha_lohanvisto ~ 'Sospecha que algún amigo o vecino lo ha visto ir o salir del EESS',
      tto_dificultad ~ 'Dificultad para ir al EESS todos los días, esperar, recibir tratamiento contra la TB y luego ir a siguiente destino',
      tto_lugar_vdot ~ 'Tiene un lugar seguro y privado para guardar medicación contra la TB en lugar donde vive'
    )) %>%
  modify_header(estimate = "**PR**", p.value = "**p-value**") %>%
  modify_footnote(estimate ~ "PR: Prevalence Ratio (Robust Poisson)")

# Exporting the table:
glm_barfac_vdot_gustaria_export <- glm_barfac_vdot_gustaria %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(glm_barfac_vdot_gustaria_export, path = "06_results/tables/glm_barfac_vdot_gustaria_export.docx")

# ==== REGRESSION MODEL - Barriers and facilitators vs. VDOT_dispuesto - EXECUTION ====
glm_barfac_vdot_dispuesto <- df_bivar %>%
  select(eess_ir_hora,
         eess_ir_gastadinero,
         tiempo_total_invertido,
         dinero_total_invertido,
         eess_salir_gastadinero,
         dinero_deja_ganar,
         tto_afecta_presente,
         tto_afecta_futuro,
         sospecha_lohanvisto,
         tto_dificultad,
         tto_lugar_vdot,
         vdot_dispuesto) %>%
  tbl_uvregression(
    method = glm,
    y = vdot_dispuesto,
    method.args = list(family = poisson(link = "log")),
    exponentiate = TRUE,
    hide_n = TRUE,
    pvalue_fun = function(x) style_pvalue(x, digits = 3),
    tidy_fun = get_robust_poisson,
    label = list(
      eess_ir_hora ~ 'Hora que va al EESS para recibir su tratamiento contra la TB',
      eess_ir_gastadinero ~ 'Gasta dinero en ir al EESS a recibir tratamiento contra la TB',
      eess_salir_gastadinero ~ 'Gasta dinero en ir desde EESS hacia su siguiente destino',
      dinero_total_invertido ~ 'Dinero invertido total en DOT (por cada 50 Soles adicionales)',
      dinero_deja_ganar ~ 'Dinero dejado de ganar por tener que ir al EESS todos los dias (por cada 500 Soles adicionales)',
      tiempo_total_invertido ~ 'Tiempo invertido total en DOT (por cada 60 minutos adicionales)',
      tto_afecta_presente ~ 'Que tanto sus actividades de la actualidad se han visto afectadas por tener que venir al EESS todos los dias?',
      tto_afecta_futuro ~ 'Que tanto sus actividades futuras se han visto afectadas por tener que venir al EESS todos los dias?',
      sospecha_lohanvisto ~ 'Sospecha que algún amigo o vecino lo ha visto ir o salir del EESS',
      tto_dificultad ~ 'Dificultad para ir al EESS todos los días, esperar, recibir tratamiento contra la TB y luego ir a siguiente destino',
      tto_lugar_vdot ~ 'Tiene un lugar seguro y privado para guardar medicación contra la TB en lugar donde vive'
    )) %>%
  modify_header(estimate = "**PR**", p.value = "**p-value**") %>%
  modify_footnote(estimate ~ "PR: Prevalence Ratio (Robust Poisson)")

# Exporting the table:
glm_barfac_vdot_dispuesto_export <- glm_barfac_vdot_dispuesto %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(glm_barfac_vdot_dispuesto_export, path = "06_results/tables/glm_barfac_vdot_dispuesto_export.docx")
