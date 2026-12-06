# ==== REGRESSION MODEL - Stigma vs. VDOT - SETUP ====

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

# ==== REGRESSION MODEL - Stigma vs. VDOT_gustaria - EXECUTION ====
glm_stigma_vdot_gustaria <- df_bivar %>%
  select(stigma_tiene,
         vdot_gustaria) %>%
  tbl_uvregression(
    method = glm,
    y = vdot_gustaria,
    method.args = list(family = poisson(link = "log")),
    exponentiate = TRUE,
    hide_n = TRUE,
    pvalue_fun = function(x) style_pvalue(x, digits = 3),
    tidy_fun = get_robust_poisson,
    label = list(stigma_tiene ~ 'Percibe estigma social')
    ) %>%
  modify_header(estimate = "**PR**", p.value = "**p-value**") %>%
  modify_footnote(estimate ~ "PR: Prevalence Ratio (Robust Poisson)")

# Exporting the table:
glm_stigma_vdot_gustaria_export <- glm_stigma_vdot_gustaria %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(glm_stigma_vdot_gustaria_export, path = "06_results/tables/glm_stigma_vdot_gustaria_export.docx")

# ==== REGRESSION MODEL - Stigma vs. VDOT_dispuesto - EXECUTION ====
glm_stigma_vdot_dispuesto <- df_bivar %>%
  select(stigma_tiene,
         vdot_dispuesto) %>%
  tbl_uvregression(
    method = glm,
    y = vdot_dispuesto,
    method.args = list(family = poisson(link = "log")),
    exponentiate = TRUE,
    hide_n = TRUE,
    pvalue_fun = function(x) style_pvalue(x, digits = 3),
    tidy_fun = get_robust_poisson,
    label = list(stigma_tiene ~ 'Percibe estigma social')
  ) %>%
  modify_header(estimate = "**PR**", p.value = "**p-value**") %>%
  modify_footnote(estimate ~ "PR: Prevalence Ratio (Robust Poisson)")

# Exporting the table:
glm_stigma_vdot_dispuesto_export <- glm_stigma_vdot_dispuesto %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(glm_stigma_vdot_dispuesto_export, path = "06_results/tables/glm_stigma_vdot_dispuesto_export.docx")
