# ==== BIVARIATE ANALYSIS - Barriers and Facilitators vs. vDOT_gustaria ==== 

# Libraries:
library(dplyr)
library(tidyr)
library(gtsummary)
library(officer)
library(flextable)

# Grouping dichotomous variables:
var_stat_barfac_dich <- c('eess_ir_gastadinero',
                          'eess_salir_gastadinero',
                          'sospecha_lohanvisto',
                          'tto_lugar_vdot')

# Creating the table:
bv_barfac_vdot_gustaria <- df_stat %>%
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
  tbl_summary(
    by = vdot_gustaria,
    missing = 'no',
    type = list(
      tiempo_total_invertido ~ 'continuous',
      dinero_total_invertido ~ 'continuous',
      dinero_deja_ganar ~ 'continuous',
      all_of(var_stat_barfac_dich) ~ 'dichotomous'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_continuous() ~ '{median} [{p25}, {p75}]',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      eess_ir_hora ~ 'Hora que va al EESS para recibir su tratamiento contra la TB',
      eess_ir_gastadinero ~ 'Gasta dinero en ir al EESS a recibir tratamiento contra la TB',
      eess_salir_gastadinero ~ 'Gasta dinero en ir desde EESS hacia su siguiente destino',
      dinero_total_invertido ~ 'Dinero (S/) invertido total en DOT',
      dinero_deja_ganar ~ 'Dinero (S/) dejado de ganar por tener que ir al EESS todos los dias',
      tiempo_total_invertido ~ 'Tiempo (minutos) invertido total en DOT',
      tto_afecta_presente ~ 'Que tanto sus actividades de la actualidad se han visto afectadas por tener que venir al EESS todos los dias?',
      tto_afecta_futuro ~ 'Que tanto sus actividades futuras se han visto afectadas por tener que venir al EESS todos los dias?',
      sospecha_lohanvisto ~ 'Sospecha que algún amigo o vecino lo ha visto ir o salir del EESS',
      tto_dificultad ~ 'Dificultad para ir al EESS todos los días, esperar, recibir tratamiento contra la TB y luego ir a siguiente destino',
      tto_lugar_vdot ~ 'Tiene un lugar seguro y privado para guardar medicación contra la TB en lugar donde vive'),
    digits = list( 
      all_continuous() ~ 1,
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_barfac_dich) ~ TRUE),
    sort = list(all_dichotomous() ~ 'frequency')
  ) %>%
  add_p()

# Exporting bv_demog_vdot_gustaria:
bv_barfac_vdot_gustaria_export <- bv_barfac_vdot_gustaria %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_barfac_vdot_gustaria_export, path = "06_results/tables/bv_barfac_vdot_gustaria_export.docx")

# ==== BIVARIATE ANALYSIS - Barriers and Facilitators vs. vDOT_cura ==== 

# Creating the table:
bv_barfac_vdot_cura <- df_stat %>%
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
         vdot_cura) %>%
  tbl_summary(
    by = vdot_cura,
    missing = 'no',
    type = list(
      tiempo_total_invertido ~ 'continuous',
      dinero_total_invertido ~ 'continuous',
      dinero_deja_ganar ~ 'continuous',
      all_of(var_stat_barfac_dich) ~ 'dichotomous'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_continuous() ~ '{median} [{p25}, {p75}]',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      eess_ir_hora ~ 'Hora que va al EESS para recibir su tratamiento contra la TB',
      eess_ir_gastadinero ~ 'Gasta dinero en ir al EESS a recibir tratamiento contra la TB',
      eess_salir_gastadinero ~ 'Gasta dinero en ir desde EESS hacia su siguiente destino',
      dinero_total_invertido ~ 'Dinero (S/) invertido total en DOT',
      dinero_deja_ganar ~ 'Dinero (S/) dejado de ganar por tener que ir al EESS todos los dias',
      tiempo_total_invertido ~ 'Tiempo (minutos) invertido total en DOT',
      tto_afecta_presente ~ 'Que tanto sus actividades de la actualidad se han visto afectadas por tener que venir al EESS todos los dias?',
      tto_afecta_futuro ~ 'Que tanto sus actividades futuras se han visto afectadas por tener que venir al EESS todos los dias?',
      sospecha_lohanvisto ~ 'Sospecha que algún amigo o vecino lo ha visto ir o salir del EESS',
      tto_dificultad ~ 'Dificultad para ir al EESS todos los días, esperar, recibir tratamiento contra la TB y luego ir a siguiente destino',
      tto_lugar_vdot ~ 'Tiene un lugar seguro y privado para guardar medicación contra la TB en lugar donde vive'),
    digits = list( 
      all_continuous() ~ 1,
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_barfac_dich) ~ TRUE),
    sort = list(all_dichotomous() ~ 'frequency')
  ) %>%
  add_p()

# Exporting bv_demog_vdot_cura:
bv_barfac_vdot_cura_export <- bv_barfac_vdot_cura %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_barfac_vdot_cura_export, path = "06_results/tables/bv_barfac_vdot_cura_export.docx")

# ==== BIVARIATE ANALYSIS - Barriers and Facilitators vs. vDOT_dispuesto ==== 

# Creating the table:
bv_barfac_vdot_dispuesto <- df_stat %>%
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
  tbl_summary(
    by = vdot_dispuesto,
    missing = 'no',
    type = list(
      tiempo_total_invertido ~ 'continuous',
      dinero_total_invertido ~ 'continuous',
      dinero_deja_ganar ~ 'continuous',
      all_of(var_stat_barfac_dich) ~ 'dichotomous'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_continuous() ~ '{median} [{p25}, {p75}]',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      eess_ir_hora ~ 'Hora que va al EESS para recibir su tratamiento contra la TB',
      eess_ir_gastadinero ~ 'Gasta dinero en ir al EESS a recibir tratamiento contra la TB',
      eess_salir_gastadinero ~ 'Gasta dinero en ir desde EESS hacia su siguiente destino',
      dinero_total_invertido ~ 'Dinero (S/) invertido total en DOT',
      dinero_deja_ganar ~ 'Dinero (S/) dejado de ganar por tener que ir al EESS todos los dias',
      tiempo_total_invertido ~ 'Tiempo (minutos) invertido total en DOT',
      tto_afecta_presente ~ 'Que tanto sus actividades de la actualidad se han visto afectadas por tener que venir al EESS todos los dias?',
      tto_afecta_futuro ~ 'Que tanto sus actividades futuras se han visto afectadas por tener que venir al EESS todos los dias?',
      sospecha_lohanvisto ~ 'Sospecha que algún amigo o vecino lo ha visto ir o salir del EESS',
      tto_dificultad ~ 'Dificultad para ir al EESS todos los días, esperar, recibir tratamiento contra la TB y luego ir a siguiente destino',
      tto_lugar_vdot ~ 'Tiene un lugar seguro y privado para guardar medicación contra la TB en lugar donde vive'),
    digits = list( 
      all_continuous() ~ 1,
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_barfac_dich) ~ TRUE),
    sort = list(all_dichotomous() ~ 'frequency')
  ) %>%
  add_p()

# Exporting bv_barfac_vdot_dispuesto:
bv_barfac_vdot_dispuesto_export <- bv_barfac_vdot_dispuesto %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_barfac_vdot_dispuesto_export, path = "06_results/tables/bv_barfac_vdot_dispuesto_export.docx")
