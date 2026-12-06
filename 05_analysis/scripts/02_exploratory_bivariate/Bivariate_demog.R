# ==== BIVARIATE ANALYSIS - Demography vs. vDOT_gustaria ==== 

# Libraries:
library(dplyr)
library(tidyr)
library(gtsummary)
library(officer)
library(flextable)

# Creating the table:
bv_demog_vdot_gustaria <- df_stat %>%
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
  tbl_summary(
    by = vdot_gustaria,
    missing = 'no',
    type = list(
      edad ~ 'continuous',
      ingreso_mens_familiar ~ 'continuous',
      all_of(var_stat_demog_dich) ~ 'dichotomous',
      all_of(var_stat_demog_cat) ~ 'categorical'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_continuous() ~ '{median} [{p25}, {p75}]',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      edad ~ 'Edad (anos)',
      sexo ~ 'Sexo',
      etnia ~ 'Etnia autodescrita',
      estado_civil ~ 'Estado civil',
      nivel_educacion ~ 'Nivel de educacion mas alto alcanzado',
      ocupacion ~ 'Ocupacion',
      estudiante ~ 'Estudia actualmente',
      ingreso_mens_familiar ~ 'Ingreso familiar mensual (Soles)',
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
      vih ~ 'Diagnostico de infeccion por VIH'),
    digits = list( 
      all_continuous() ~ 1,
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_demog_dich) ~ TRUE),
    sort = list(all_of(var_stat_demog_cat) ~ 'frequency', 
                all_dichotomous() ~ 'frequency')
  ) %>%
  add_p()

# Exporting bv_demog_vdot_gustaria:
bv_demog_vdot_gustaria_export <- bv_demog_vdot_gustaria %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_demog_vdot_gustaria_export, path = "06_results/tables/bv_demog_vdot_gustaria_export.docx")

# ==== BIVARIATE ANALYSIS - Demography vs. vDOT_cura ====

# Creating the table:
bv_demog_vdot_cura <- df_stat %>%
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
         vdot_cura) %>%
  tbl_summary(
    by = vdot_cura,
    missing = 'no',
    type = list(
      edad ~ 'continuous',
      ingreso_mens_familiar ~ 'continuous',
      all_of(var_stat_demog_dich) ~ 'dichotomous',
      all_of(var_stat_demog_cat) ~ 'categorical'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_continuous() ~ '{median} [{p25}, {p75}]',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      edad ~ 'Edad (anos)',
      sexo ~ 'Sexo',
      etnia ~ 'Etnia autodescrita',
      estado_civil ~ 'Estado civil',
      nivel_educacion ~ 'Nivel de educacion mas alto alcanzado',
      ocupacion ~ 'Ocupacion',
      estudiante ~ 'Estudia actualmente',
      ingreso_mens_familiar ~ 'Ingreso familiar mensual (Soles)',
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
      vih ~ 'Diagnostico de infeccion por VIH'),
    digits = list( 
      all_continuous() ~ 1,
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_demog_dich) ~ TRUE),
    sort = list(all_of(var_stat_demog_cat) ~ 'frequency', 
                all_dichotomous() ~ 'frequency')
  ) %>%
  add_p()

# Exporting bv_demog_vdot_gustaria:
bv_demog_vdot_cura_export <- bv_demog_vdot_cura %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_demog_vdot_cura_export, path = "06_results/tables/bv_demog_vdot_cura_export.docx")

# ==== BIVARIATE ANALYSIS - Demography vs. VDOT_dispuesto ====

# Creating the table:
bv_demog_vdot_dispuesto <- df_stat %>%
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
  tbl_summary(
    by = vdot_dispuesto,
    missing = 'no',
    type = list(
      edad ~ 'continuous',
      ingreso_mens_familiar ~ 'continuous',
      all_of(var_stat_demog_dich) ~ 'dichotomous',
      all_of(var_stat_demog_cat) ~ 'categorical'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_continuous() ~ '{median} [{p25}, {p75}]',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      edad ~ 'Edad (anos)',
      sexo ~ 'Sexo',
      etnia ~ 'Etnia autodescrita',
      estado_civil ~ 'Estado civil',
      nivel_educacion ~ 'Nivel de educacion mas alto alcanzado',
      ocupacion ~ 'Ocupacion',
      estudiante ~ 'Estudia actualmente',
      ingreso_mens_familiar ~ 'Ingreso familiar mensual (Soles)',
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
      vih ~ 'Diagnostico de infeccion por VIH'),
    digits = list( 
      all_continuous() ~ 1,
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_demog_dich) ~ TRUE),
    sort = list(all_of(var_stat_demog_cat) ~ 'frequency', 
                all_dichotomous() ~ 'frequency')
  ) %>%
  add_p()

# Exporting bv_demog_vdot_dispuesto:
bv_demog_vdot_dispuesto_export <- bv_demog_vdot_dispuesto %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_demog_vdot_dispuesto_export, path = "06_results/tables/bv_demog_vdot_dispuesto_export.docx")
