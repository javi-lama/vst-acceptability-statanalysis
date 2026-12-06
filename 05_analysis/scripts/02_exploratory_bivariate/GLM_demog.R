# ==== REGRESSION MODEL - Demography vs. VDOT - SETUP ====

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

# Update dataframe with df_bivar to stare PR reference:
df_bivar <- df_stat %>%
  mutate(
    sexo = fct_rev(fct_infreq(sexo)),
    etnia = fct_rev(fct_infreq(etnia)),
    estado_civil = fct_rev(fct_infreq(estado_civil)),
    ocupacion = fct_rev(fct_infreq(ocupacion)),
    jurisdiccion = fct_rev(fct_infreq(jurisdiccion))
  )

# Scale ingreso_mens_familiar to /1000 for meaningfull PR and IC calculation:
df_bivar <- df_bivar %>%
  mutate(
    ingreso_mens_familiar = ingreso_mens_familiar/1000
  )

# ==== REGRESSION MODEL - Demography vs. VDOT_gustaria - EXECUTION ====
glm_demog_vdot_gustaria <- df_bivar %>%
  select(edad,
         sexo,
         etnia,
         estado_civil,
         nivel_educacion,
         ocupacion,
         estudiante,
         ingreso_mens_familiar,
         jurisdiccion,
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
         vih,
         vdot_gustaria) %>%
  tbl_uvregression(
    method = glm,
    y = vdot_gustaria,
    method.args = list(family = poisson(link = "log")),
    exponentiate = TRUE,
    pvalue_fun = function(x) style_pvalue(x, digits = 3),
    hide_n = TRUE,
    
    # This one line activates the Robust Engine we defined above
    tidy_fun = get_robust_poisson,
    label = list( 
      edad ~ 'Edad (anos)',
      sexo ~ 'Sexo',
      etnia ~ 'Etnia autodescrita',
      estado_civil ~ 'Estado civil',
      nivel_educacion ~ 'Nivel de educacion mas alto alcanzado',
      ocupacion ~ 'Ocupacion',
      estudiante ~ 'Estudia actualmente',
      ingreso_mens_familiar ~ 'Ingreso familiar mensual (por cada 1000 Soles adicionales)',
      jurisdiccion ~ 'Jurisdiccion',
      diabetes ~ 'Diabetes',
      enf_pulmonar ~ 'Enfermedad pulmonar',
      enf_cardiovascular ~ 'Enfermedad cardiovascular',
      dislipidemia ~ 'Dislipidemia',
      enf_hepatica ~ 'Enfermedad hepatica',
      enf_renal ~ 'Enfermedad renal',
      neoplasia ~ 'Cancer o neoplasia',
      enf_psiquiatrica ~ 'Enfermedad psiquiatrica',
      oh_fr_consumo ~ 'Consumo de alcohol',
      oh_cant_consumo ~ 'Consumo de alcohol en un dia tipico que bebe (numero de "vasos")',
      fumar_fr ~ 'Habito de fumar actualmente',
      drogas ~ 'Uso de drogas o sustancias ilegales en los ultimos 6 meses',
      tto_mes ~ 'Mes de tratamiento anti-tuberculosis',
      tto_irregular ~ 'Paciente "irregular al tratamiento"',
      tto_sensible_conf ~ 'Confirmacion microbiologica de tuberculosis sensible',
      vih ~ 'Diagnostico de infeccion por VIH')) %>%
  # Formatting
  modify_header(estimate = "**PR**", p.value = "**p-value**") %>%
  modify_footnote(estimate ~ "PR: Prevalence Ratio (Robust Poisson)")

# Exporting the table:
glm_demog_vdot_gustaria_export <- glm_demog_vdot_gustaria %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(glm_demog_vdot_gustaria_export, path = "06_results/tables/glm_demog_vdot_gustaria_export.docx")

# ==== REGRESSION MODEL - Demography vs. VDOT_dispuesto - EXECUTION ====
glm_demog_vdot_dispuesto <- df_bivar %>%
  select(edad,
         sexo,
         etnia,
         estado_civil,
         nivel_educacion,
         ocupacion,
         estudiante,
         ingreso_mens_familiar,
         jurisdiccion,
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
         vih,
         vdot_dispuesto) %>%
  tbl_uvregression(
    method = glm,
    y = vdot_dispuesto,
    method.args = list(family = poisson(link = "log")),
    exponentiate = TRUE,
    pvalue_fun = function(x) style_pvalue(x, digits = 3),
    hide_n = TRUE,
    
    # This one line activates the Robust Engine we defined above
    tidy_fun = get_robust_poisson,
    label = list( 
      edad ~ 'Edad (anos)',
      sexo ~ 'Sexo',
      etnia ~ 'Etnia autodescrita',
      estado_civil ~ 'Estado civil',
      nivel_educacion ~ 'Nivel de educacion mas alto alcanzado',
      ocupacion ~ 'Ocupacion',
      estudiante ~ 'Estudia actualmente',
      ingreso_mens_familiar ~ 'Ingreso familiar mensual (por cada 1000 Soles adicionales)',
      jurisdiccion ~ 'Jurisdiccion',
      diabetes ~ 'Diabetes',
      enf_pulmonar ~ 'Enfermedad pulmonar',
      enf_cardiovascular ~ 'Enfermedad cardiovascular',
      dislipidemia ~ 'Dislipidemia',
      enf_hepatica ~ 'Enfermedad hepatica',
      enf_renal ~ 'Enfermedad renal',
      neoplasia ~ 'Cancer o neoplasia',
      enf_psiquiatrica ~ 'Enfermedad psiquiatrica',
      oh_fr_consumo ~ 'Consumo de alcohol',
      oh_cant_consumo ~ 'Consumo de alcohol en un dia tipico que bebe (numero de "vasos")',
      fumar_fr ~ 'Habito de fumar actualmente',
      drogas ~ 'Uso de drogas o sustancias ilegales en los ultimos 6 meses',
      tto_mes ~ 'Mes de tratamiento anti-tuberculosis',
      tto_irregular ~ 'Paciente "irregular al tratamiento"',
      tto_sensible_conf ~ 'Confirmacion microbiologica de tuberculosis sensible',
      vih ~ 'Diagnostico de infeccion por VIH')) %>%
  # Formatting
  modify_header(estimate = "**PR**", p.value = "**p-value**") %>%
  modify_footnote(estimate ~ "PR: Prevalence Ratio (Robust Poisson)")

# Exporting the table:
glm_demog_vdot_dispuesto_export <- glm_demog_vdot_dispuesto %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(glm_demog_vdot_dispuesto_export, path = "06_results/tables/glm_demog_vdot_dispuesto_export.docx")

