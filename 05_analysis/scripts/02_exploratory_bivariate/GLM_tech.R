# ==== REGRESSION MODEL - Technology access vs. VDOT - SETUP ====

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
    tlf_plan = fct_relevel(tlf_plan, 'No estoy seguro(a)'),
    tlf_internet_comoconecta = fct_rev(fct_infreq(tlf_internet_comoconecta))
  )

# ==== REGRESSION MODEL - Technology access vs. VDOT_gustaria - EXECUTION ====
glm_tech_vdot_gustaria <- df_bivar %>%
  select(tlf_acceso,
         tlf_internet_acceso,
         tlf_plan,
         tlf_internet_comoconecta,
         tlf_internet_sininter,
         tlf_video_acceso,
         tlf_video_sabe,
         tlf_video_fr,
         tlf_app_acceso,
         tlf_noacceso,
         tlf_acceso_futuro,
         vdot_gustaria) %>%
  tbl_uvregression(
    method = glm,
    y = vdot_gustaria,
    method.args = list(family = poisson(link = "log")),
    exponentiate = TRUE,
    hide_n = TRUE,
    tidy_fun = get_robust_poisson,
    pvalue_fun = function(x) style_pvalue(x, digits = 3),
    label = list(
      tlf_acceso ~ 'Tiene acceso a un telefono celular con servicio activo?',
      tlf_internet_acceso ~ 'Telefono tiene acceso a internet',
      tlf_plan ~ 'Tipo de plan de acceso a internet',
      tlf_internet_comoconecta ~ 'Metodo de conexion a internet mas frecuente',
      tlf_internet_sininter ~ 'Telefono celular se ha quedado sin acceso a internet en ultimos 6 meses',
      tlf_video_acceso ~ 'Telefono celular tiene la capacidad de grabar y enviar videos',
      tlf_video_sabe ~ 'Sabe grabar y enviar videos con telefono celular',
      tlf_video_fr ~ 'Frecuencia con la que graba y envia videos con telefono celular',
      tlf_app_acceso ~ 'Telefono celular tiene la capacidad de descargar apps',
      tlf_noacceso ~ 'Ha dejado de tener acceso a telefono celular en los ultimos 6 meses',
      tlf_acceso_futuro ~ 'Probabilidad de tener un telefono celular capaz de navegar por internet, grabar y enviar videos e instalar apps en los siguientes 6 meses'
    )) %>%
  modify_header(estimate = "**PR**", p.value = "**p-value**") %>%
  modify_footnote(estimate ~ "PR: Prevalence Ratio (Robust Poisson)")

# Exporting the table:
glm_tech_vdot_gustaria_export <- glm_tech_vdot_gustaria %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(glm_tech_vdot_gustaria_export, path = "06_results/tables/glm_tech_vdot_gustaria_export.docx")

# ==== REGRESSION MODEL - Technology access vs. VDOT_dispuesto - EXECUTION ====
glm_tech_vdot_dispuesto <- df_bivar %>%
  select(tlf_acceso,
         tlf_internet_acceso,
         tlf_plan,
         tlf_internet_comoconecta,
         tlf_internet_sininter,
         tlf_video_acceso,
         tlf_video_sabe,
         tlf_video_fr,
         tlf_app_acceso,
         tlf_noacceso,
         tlf_acceso_futuro,
         vdot_dispuesto) %>%
  tbl_uvregression(
    method = glm,
    y = vdot_dispuesto,
    method.args = list(family = poisson(link = "log")),
    exponentiate = TRUE,
    hide_n = TRUE,
    tidy_fun = get_robust_poisson,
    pvalue_fun = function(x) style_pvalue(x, digits = 3),
    label = list(
      tlf_acceso ~ 'Tiene acceso a un telefono celular con servicio activo?',
      tlf_internet_acceso ~ 'Telefono tiene acceso a internet',
      tlf_plan ~ 'Tipo de plan de acceso a internet',
      tlf_internet_comoconecta ~ 'Metodo de conexion a internet mas frecuente',
      tlf_internet_sininter ~ 'Telefono celular se ha quedado sin acceso a internet en ultimos 6 meses',
      tlf_video_acceso ~ 'Telefono celular tiene la capacidad de grabar y enviar videos',
      tlf_video_sabe ~ 'Sabe grabar y enviar videos con telefono celular',
      tlf_video_fr ~ 'Frecuencia con la que graba y envia videos con telefono celular',
      tlf_app_acceso ~ 'Telefono celular tiene la capacidad de descargar apps',
      tlf_noacceso ~ 'Ha dejado de tener acceso a telefono celular en los ultimos 6 meses',
      tlf_acceso_futuro ~ 'Probabilidad de tener un telefono celular capaz de navegar por internet, grabar y enviar videos e instalar apps en los siguientes 6 meses'
    )) %>%
  modify_header(estimate = "**PR**", p.value = "**p-value**") %>%
  modify_footnote(estimate ~ "PR: Prevalence Ratio (Robust Poisson)")

# Exporting the table:
glm_tech_vdot_dispuesto_export <- glm_tech_vdot_dispuesto %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(glm_tech_vdot_dispuesto_export, path = "06_results/tables/glm_tech_vdot_dispuesto_export.docx")
