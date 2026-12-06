# ==== BIVARIATE ANALYSIS - TB Knowledge and beliefs vs. vDOT_gustaria ==== 

# Libraries:
library(dplyr)
library(tidyr)
library(gtsummary)
library(officer)
library(flextable)

df_stat %>%
  select(starts_with('cree_')) %>%
  colnames()

# Grouping dichotomous variables:
var_stat_tbkb_dich <- c('tb_es_infecciosa',
                        'tb_tiene_cura',
                        'tb_tratamiento_duracion',
                        'tb_contagio_manos',
                        'tb_contagio_cubiertosvasosplatos',
                        'tb_contagio_ropasabanastoallas',
                        'tb_contagio_aire',
                        'tb_contagio_beso',
                        'tb_contagio_contacto',
                        'tb_contagio_mosquito',
                        'tb_riesgo_comerirregular',
                        'tb_riesgo_alimentovencido',
                        'tb_riesgo_pobreza',
                        'tb_riesgo_desnutricion',
                        'tb_riesgo_hacinamiento',
                        'tb_riesgo_transportepublico',
                        'tb_riesgo_invierno',
                        'tb_riesgo_vih',
                        'tb_riesgo_fumardrogasoh',
                        'tb_riesgo_nolavadomanos',
                        'tb_riesgo_sobrepeso',
                        'tto_evita_diseminacion',
                        'tto_evita_recaida',
                        'tto_evita_resistencia',
                        'tto_evita_complicaciones',
                        'tto_evita_muerte',
                        'medtrad_ayudan',
                        'medtrad_utilizado',
                        'efectadv_experimenta',
                        'tb_problemasalud')

# Creating the table:
bv_tbkb_vdot_gustaria <- df_stat %>%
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
  tbl_summary(
    by = vdot_gustaria,
    missing = 'no',
    type = list(
      all_of(var_stat_tbkb_dich) ~ 'dichotomous'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      tb_es_infecciosa ~ 'La TB es una enfermedad infecciosa',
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
      tb_problemasalud ~ 'Considera que la TB es un problema de salud importante en el Peru'),
    digits = list( 
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_tbkb_dich) ~ TRUE)
  ) %>%
  add_p()

# Exporting bv_tech_vdot_gustaria:
bv_tbkb_vdot_gustaria_export <- bv_tbkb_vdot_gustaria %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_tbkb_vdot_gustaria_export, path = "06_results/tables/bv_tbkb_vdot_gustaria_export.docx")

# ==== BIVARIATE ANALYSIS - TB Knowledge and beliefs vs. vDOT_cura ==== 

# Creating the table:
bv_tbkb_vdot_cura <- df_stat %>%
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
         vdot_cura) %>%
  tbl_summary(
    by = vdot_cura,
    missing = 'no',
    type = list(
      all_of(var_stat_tbkb_dich) ~ 'dichotomous'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      tb_es_infecciosa ~ 'La TB es una enfermedad infecciosa',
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
      tb_problemasalud ~ 'Considera que la TB es un problema de salud importante en el Peru'),
    digits = list( 
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_tbkb_dich) ~ TRUE)
  ) %>%
  add_p()

# Exporting bv_tech_vdot_gustaria:
bv_tbkb_vdot_cura_export <- bv_tbkb_vdot_cura %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_tbkb_vdot_cura_export, path = "06_results/tables/bv_tbkb_vdot_cura_export.docx")

# ==== BIVARIATE ANALYSIS - TB Knowledge and beliefs vs. vDOT_dispuesto ==== 

# Creating the table:
bv_tbkb_vdot_dispuesto <- df_stat %>%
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
  tbl_summary(
    by = vdot_dispuesto,
    missing = 'no',
    type = list(
      all_of(var_stat_tbkb_dich) ~ 'dichotomous'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      tb_es_infecciosa ~ 'La TB es una enfermedad infecciosa',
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
      tb_problemasalud ~ 'Considera que la TB es un problema de salud importante en el Peru'),
    digits = list( 
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_tbkb_dich) ~ TRUE)
  ) %>%
  add_p()

# Exporting bv_tech_vdot_gustaria:
bv_tbkb_vdot_dispuesto_export <- bv_tbkb_vdot_dispuesto %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_tbkb_vdot_dispuesto_export, path = "06_results/tables/bv_tbkb_vdot_dispuesto_export.docx")
