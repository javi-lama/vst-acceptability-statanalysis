# ==== BIVARIATE ANALYSIS - Stigma vs. vDOT_gustaria ==== 

# Libraries:
library(dplyr)
library(tidyr)
library(gtsummary)
library(officer)
library(flextable)

# Creating the table:
bv_stigma_vdot_gustaria <- df_stat %>%
  select(stigma_tiene,
         vdot_gustaria) %>%
  tbl_summary(
    by = vdot_gustaria,
    missing = 'no',
    type = list(stigma_tiene ~ 'dichotomous'),
    statistic = list(all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      stigma_tiene ~ 'Percibe estigma social'),
    digits = list(all_dichotomous() ~ 1),
    value = list(stigma_tiene ~ TRUE),
    sort = list(all_dichotomous() ~ 'frequency')
  ) %>%
  add_p()

# Exporting bv_demog_vdot_gustaria:
bv_stigma_vdot_gustaria_export <- bv_stigma_vdot_gustaria %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_stigma_vdot_gustaria_export, path = "06_results/tables/bv_stigma_vdot_gustaria_export.docx")

# ==== BIVARIATE ANALYSIS - Stigma vs. vDOT_cura ====

# Creating the table:
bv_stigma_vdot_cura <- df_stat %>%
  select(stigma_tiene,
         vdot_cura) %>%
  tbl_summary(
    by = vdot_cura,
    missing = 'no',
    type = list(stigma_tiene ~ 'dichotomous'),
    statistic = list(all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      stigma_tiene ~ 'Percibe estigma social'),
    digits = list(all_dichotomous() ~ 1),
    value = list(stigma_tiene ~ TRUE),
    sort = list(all_dichotomous() ~ 'frequency')
  ) %>%
  add_p()

# Exporting bv_demog_vdot_gustaria:
bv_stigma_vdot_cura_export <- bv_stigma_vdot_cura %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_stigma_vdot_cura_export, path = "06_results/tables/bv_stigma_vdot_cura_export.docx")

# ==== BIVARIATE ANALYSIS - Stigma vs. VDOT_dispuesto ====

# Creating the table:
bv_stigma_vdot_dispuesto <- df_stat %>%
  select(stigma_tiene,
         vdot_dispuesto) %>%
  tbl_summary(
    by = vdot_dispuesto,
    missing = 'no',
    type = list(stigma_tiene ~ 'dichotomous'),
    statistic = list(all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      stigma_tiene ~ 'Percibe estigma social'),
    digits = list(all_dichotomous() ~ 1),
    value = list(stigma_tiene ~ TRUE),
    sort = list(all_dichotomous() ~ 'frequency')
  ) %>%
  add_p()

# Exporting bv_demog_vdot_gustaria:
bv_stigma_vdot_dispuesto_export <- bv_stigma_vdot_dispuesto %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_stigma_vdot_dispuesto_export, path = "06_results/tables/bv_stigma_vdot_dispuesto_export.docx")
