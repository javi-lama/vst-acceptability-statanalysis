# ==== TB KNOWLEDGE AND BELIEFS FREQUENCY TABLE - PLANNING ====

# Library used:
library(tidyr)
library(readr)
library(dplyr)
library(ggplot2)

# I. DISPLAYING DATA:

# As all variables are categorical, we will display them as:
# - Categorical: n (%)

# II. TABLE VERSIONS:

# We will create 2 tables:
# 1) "Complete" frequency table (tab_fr_tbkb_comp). Serves as "as-survey" data visualization.
# 2) "Styled" frequency table (tab_fr_tbkb_styled). Serves for the one used in the manuscript. 

# We will manage dichotomous and ordinal variables as so ONLY in STYLED frequency table!

# Each of these tables will be exported. Exported versions will have the suffix '_export'.

# III. VARIABLE PLANNING:
# - tb_es_infecciosa (DICH)
# - tb_tiene_cura (DICH)
# - tb_tratamiento_duracion (CAT)
# - ALL 'tb_contagio_' (DICH)
# - ALL 'tb_riesgo_'comerirregular' (DICH)
# - ALL 'tto_evita_'diseminacion' (DICH)
# - medtrad_ayudan (CAT)
# - medtrad_utilizado (DICH)
# - medtrad_recomendado (CAT)
# - medtrad_informado (DICH)
# - medtrad_interfiere (DICH)
# - ALL 'tto_' (ORD)
# - efectadv_experimenta (DICH)
# - efectadv_afecta (ORD)
# - ALL 'cree_' (ORD)
# - tb_problemasalud (DICH)

# IV. PREVIOUS TASKS TO DO:

# 1) Factorize categorical ordinal columns
# 2) Separate categorical non-ordinal and dichotomous columns
# 3) Check for 'Si' existence in dichotomous columns

# ==== TB KNOWLEDGE AND BELIEFS FREQUENCY TABLE - PREVIOUS TASKS ====

# 1) Factorize categorical ordinal columns
df_tbkb_clean <- df_tbkb_clean %>%
  mutate(
    tto_exp_general = factor(tto_exp_general, 
                             levels = c("Muy mala", "Mala", "Regular", "Buena", "Muy buena")),
    tto_mejora = factor(tto_mejora,
                        levels = c("Totalmente en desacuerdo", "En desacuerdo", "Ni de acuerdo ni en desacuerdo", "De acuerdo", 'Totalmente de acuerdo')),
    tto_entiendeimportancia = factor(tto_entiendeimportancia,
                                     levels = c("Totalmente en desacuerdo", "En desacuerdo", "Ni de acuerdo ni en desacuerdo", "De acuerdo", 'Totalmente de acuerdo')),
    tto_dejarlo = factor(tto_dejarlo,
                         levels = c("Totalmente en desacuerdo", "En desacuerdo", "Ni de acuerdo ni en desacuerdo", "De acuerdo", 'Totalmente de acuerdo')),
    efectadv_afecta = factor(efectadv_afecta,
                             levels = c('No me afectan', 'Me afectan un poco', 'Me afectan moderadamente', 'Me afectan mucho', 'Me afectan muchisimo')),
    cree_curarse = factor(cree_curarse,
                          levels = c('Muy baja', 'Baja', 'Ni baja ni alta', 'Alta', 'Muy alta')),
    cree_morirse = factor(cree_morirse,
                          levels = c('Muy baja', 'Baja', 'Ni baja ni alta', 'Alta', 'Muy alta')),
    cree_reinf = factor(cree_reinf,
                          levels = c('Muy baja', 'Baja', 'Ni baja ni alta', 'Alta', 'Muy alta'))
    )

# 2) Separate categorical non-ordinal and dichotomous columns

var_tbkb_dich <- c('tb_es_infecciosa',
                   'tb_tiene_cura',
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
                   'medtrad_utilizado',
                   'medtrad_informado',
                   'medtrad_interfiere',
                   'efectadv_experimenta',
                   'tb_problemasalud')

var_tbkb_cat <- c('tb_tratamiento_duracion',
                  'medtrad_ayudan',
                  'medtrad_recomendado')

# 3) Check for 'Si' existence in dichotomous columns

for(i in var_tbkb_dich) {
  ifelse(any(pull(df_tbkb_clean, i) == 'Si'),
         TRUE,
         i) %>%
    print()
} # All true!

  # ==== TB KNOWLEDGE AND BELIEFS FREQUENCY TABLE - "COMPLETE" VERSION CREATION ====

# Libraries:
library(gtsummary)
library(flextable)
library(officer)

# Table style:
theme_gtsummary_journal(journal = 'nejm')

# Creation of "complete" frequency table:
tab_fr_tbkb_comp <- df_tbkb_clean %>%
  select(-c(codigo_EESS, # De-selecting useless columns
            codigo_participante)) %>%
  tbl_summary(missing = 'ifany', # Present an extra row if NA present
              missing_text = 'No se pudo obtener', # Change name of extra row if NA present
              statistic = list(all_categorical() ~ '{n} ({p})'), # Summary statistic for categorical values 
              type = list(tb_tratamiento_duracion ~ 'categorical'),
              label = list(
                tb_es_infecciosa ~ 'La TB es una enfermedad infecciosa',
                tb_tiene_cura ~ 'La TB tiene cura',
                tb_tratamiento_duracion ~ 'Cuantos meses dura el tratamiento contra la TB',
                tb_contagio_manos ~ 'La TB se contagia dando apretones de manos a una persona con TB',
                tb_contagio_cubiertosvasosplatos ~ 'La TB se contagia usando cubiertos, vasos o platos que usa una persona con TB',
                tb_contagio_ropasabanastoallas ~ 'La TB se contagia usando ropa, sabanas o toallas que usa una persona con TB',
                tb_contagio_aire ~ 'La TB se contagia respirando el aire de lugares con poca ventilacion donde estuvo una persona con TB',
                tb_contagio_beso ~ 'La TB se contagia besando a una persona con TB',
                tb_contagio_contacto ~ 'La TB se contagia tocando manijas de lugares publicos muy concurridos',
                tb_contagio_mosquito ~ 'La TB se contagia siendo picado por un mosquito',
                tb_riesgo_comerirregular ~ 'Comer en horarios irregulares aumenta el riesgo de contagiarse de TB',
                tb_riesgo_alimentovencido ~ 'Comer alimentos vencidos aumenta el riesgo de contagiarse de TB',
                tb_riesgo_pobreza ~ 'La pobreza aumenta el riesgo de contagiarse de TB',
                tb_riesgo_desnutricion ~ 'La desnutricion aumenta el riesgo de contagiarse de TB',
                tb_riesgo_hacinamiento ~ 'Estar en lugares cerrados con muchas personas aumenta el riesgo de contagiarse de TB',
                tb_riesgo_transportepublico ~ 'Viajar en transporte publico aumenta el riesgo de contagiarse de TB',
                tb_riesgo_invierno ~ 'El frio o el inviero aumenta el riesgo de contagiarse de TB',
                tb_riesgo_vih ~ 'Tener infeccion por el VIH aumenta el riesgo de contagiarse de TB',
                tb_riesgo_fumardrogasoh ~ 'Fumar, tomar alcohol o consumir drogas aumenta el riesgo de contagiarse de TB',
                tb_riesgo_nolavadomanos ~ 'No lavarse las manos con frecuencia aumenta el riesgo de contagiarse de TB',
                tb_riesgo_sobrepeso ~ 'El sobrepeso o la obesidad aumenta el riesgo de contagiarse de TB',
                tto_evita_diseminacion ~ 'El tratamiento contra la TB evita que la enfermedad se disemine',
                tto_evita_recaida ~ 'El tratamiento contra la TB evita recaer',
                tto_evita_resistencia ~ 'El tratamiento contra la TB evita que la TB se vuelva resistente a los medicamentos',
                tto_evita_complicaciones ~ 'El tratamiento contra la TB evita complicaciones futuras',
                tto_evita_muerte ~ 'El tratamiento contra la TB evita que muera por la enfermedad',
                medtrad_ayudan ~ 'Las medicinas tradicionales ayudan a curar la TB',
                medtrad_utilizado ~ 'Ha utilizado medicinas tradicionales',
                medtrad_recomendado ~ 'Quien le recomendo el uso de medicinas tradicionales',
                medtrad_informado ~ 'Ha informado a su medico/enfermera tratante que ha consumido medicinas tradicionales',
                medtrad_interfiere ~ 'Cree que las medicinas tradicionales pueden interferir con el tratamiento contra la TB',
                tto_exp_general ~ 'Como describiria su experiencia en general con el tratamiento contra la TB',
                tto_mejora ~ 'El tratamiento contra la TB esta mejorando mi salud',
                tto_entiendeimportancia ~ 'Entiendo la importancia de tomar todos los dias mi tratamiento contra la TB',
                efectadv_experimenta ~ 'He experimentado efectos adversos debido al tratamiento contra la TB',
                efectadv_afecta ~ 'Que tanto le afectan los efectos adversos debido al tratamiento contra la TB',
                tto_dejarlo ~ 'He considerado dejar mi tratamiento contra la TB',
                cree_curarse ~ 'Yo creo que la posibilidad de que me cure de la TB es...',
                cree_morirse ~ 'Yo creo que la posibilidad de que me muera por la TB es...',
                cree_reinf ~ 'Yo creo que la posibilidad de que me reinfecte de TB es...',
                tb_problemasalud ~ 'Consideras que la TB es un problema de salud importante en el Peru'),
              digits = list(all_categorical() ~ 1),
              sort = list(all_categorical() ~ 'frequency')) %>% # Sort rows by frequency 
  modify_header(label = '**Conocimientos y creencias**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'n(%)') # Modify footnote

# Export of "complete" frequency table:
tab_fr_tbkb_comp_export <- tab_fr_tbkb_comp %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  add_footer_lines('TB = tuberculosis; VIH = virus de inmunodeficiencia humano') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_tbkb_comp_export, path = "06_results/tables/tab_fr_tbkb_comp_export.docx") # Export

# ==== TB KNOWLEDGE AND BELIEFS FREQUENCY TABLE - "STYLED" VERSION CREATION ====

# Creation of "styled" frequency table:
tab_fr_tbkb_styled <- df_tbkb_clean %>%
  select(-c(codigo_EESS, # De-selecting useless columns
            codigo_participante)) %>%
  tbl_summary(missing = 'no', # Do NOT create new row for NA
              type = list(
                tb_tratamiento_duracion ~ 'categorical', # Explicitly state 2 numerical columns
                all_of(var_tbkb_dich) ~ 'dichotomous'), # Explicitly stating dichotomous columns
              statistic = list(
                all_categorical() ~ '{n} ({p})', # Summary statistic for categorical values 
                all_dichotomous() ~ '{n} ({p})'), # Summary statistic for dichotomous values 
              label = list( # Re-naming columns
                tb_es_infecciosa ~ 'La TB es una enfermedad infecciosa',
                tb_tiene_cura ~ 'La TB tiene cura',
                tb_tratamiento_duracion ~ 'Cuantos meses dura el tratamiento contra la TB',
                tb_contagio_manos ~ 'La TB se contagia dando apretones de manos a una persona con TB',
                tb_contagio_cubiertosvasosplatos ~ 'La TB se contagia usando cubiertos, vasos o platos que usa una persona con TB',
                tb_contagio_ropasabanastoallas ~ 'La TB se contagia usando ropa, sabanas o toallas que usa una persona con TB',
                tb_contagio_aire ~ 'La TB se contagia respirando el aire de lugares con poca ventilacion donde estuvo una persona con TB',
                tb_contagio_beso ~ 'La TB se contagia besando a una persona con TB',
                tb_contagio_contacto ~ 'La TB se contagia tocando manijas de lugares publicos muy concurridos',
                tb_contagio_mosquito ~ 'La TB se contagia siendo picado por un mosquito',
                tb_riesgo_comerirregular ~ 'Comer en horarios irregulares aumenta el riesgo de contagiarse de TB',
                tb_riesgo_alimentovencido ~ 'Comer alimentos vencidos aumenta el riesgo de contagiarse de TB',
                tb_riesgo_pobreza ~ 'La pobreza aumenta el riesgo de contagiarse de TB',
                tb_riesgo_desnutricion ~ 'La desnutricion aumenta el riesgo de contagiarse de TB',
                tb_riesgo_hacinamiento ~ 'Estar en lugares cerrados con muchas personas aumenta el riesgo de contagiarse de TB',
                tb_riesgo_transportepublico ~ 'Viajar en transporte publico aumenta el riesgo de contagiarse de TB',
                tb_riesgo_invierno ~ 'El frio o el inviero aumenta el riesgo de contagiarse de TB',
                tb_riesgo_vih ~ 'Tener infeccion por el VIH aumenta el riesgo de contagiarse de TB',
                tb_riesgo_fumardrogasoh ~ 'Fumar, tomar alcohol o consumir drogas aumenta el riesgo de contagiarse de TB',
                tb_riesgo_nolavadomanos ~ 'No lavarse las manos con frecuencia aumenta el riesgo de contagiarse de TB',
                tb_riesgo_sobrepeso ~ 'El sobrepeso o la obesidad aumenta el riesgo de contagiarse de TB',
                tto_evita_diseminacion ~ 'El tratamiento contra la TB evita que la enfermedad se disemine',
                tto_evita_recaida ~ 'El tratamiento contra la TB evita recaer',
                tto_evita_resistencia ~ 'El tratamiento contra la TB evita que la TB se vuelva resistente a los medicamentos',
                tto_evita_complicaciones ~ 'El tratamiento contra la TB evita complicaciones futuras',
                tto_evita_muerte ~ 'El tratamiento contra la TB evita que muera por la enfermedad',
                medtrad_ayudan ~ 'Las medicinas tradicionales ayudan a curar la TB',
                medtrad_utilizado ~ 'Ha utilizado medicinas tradicionales',
                medtrad_recomendado ~ 'Quien le recomendo el uso de medicinas tradicionales',
                medtrad_informado ~ 'Ha informado a su medico/enfermera tratante que ha consumido medicinas tradicionales',
                medtrad_interfiere ~ 'Cree que las medicinas tradicionales pueden interferir con el tratamiento contra la TB',
                tto_exp_general ~ 'Como describiria su experiencia en general con el tratamiento contra la TB',
                tto_mejora ~ 'El tratamiento contra la TB esta mejorando mi salud',
                tto_entiendeimportancia ~ 'Entiendo la importancia de tomar todos los dias mi tratamiento contra la TB',
                efectadv_experimenta ~ 'He experimentado efectos adversos debido al tratamiento contra la TB',
                efectadv_afecta ~ 'Que tanto le afectan los efectos adversos debido al tratamiento contra la TB',
                tto_dejarlo ~ 'He considerado dejar mi tratamiento contra la TB',
                cree_curarse ~ 'Yo creo que la posibilidad de que me cure de la TB es...',
                cree_morirse ~ 'Yo creo que la posibilidad de que me muera por la TB es...',
                cree_reinf ~ 'Yo creo que la posibilidad de que me reinfecte de TB es...',
                tb_problemasalud ~ 'Consideras que la TB es un problema de salud importante en el Peru'),
              digits = list( # One decimal for all the table
                all_categorical() ~ 1,
                all_dichotomous() ~ 1),
              value = list(all_of(var_tbkb_dich) ~ 'Si'), # Count only 'Si' in dichotomous variables
              sort = list(all_of(var_tbkb_cat) ~ 'frequency', # Sort non-ordinal categorical rows by frequency
                          all_dichotomous() ~ 'frequency') # Sort dichotomous rows by frequency
  ) %>%
  modify_header(label = '**Conocimientos y creencias**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'Mediana [Q1, Q3]; n(%)') # Modify footnote

# Export of "styled" frequency table:
tab_fr_tbkb_styled_export <- tab_fr_tbkb_styled %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  add_footer_lines('TB = tuberculosis; VIH = virus de inmunodeficiencia humano') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_tbkb_styled_export, path = "06_results/tables/tab_fr_tbkb_styled_export.docx") # Export








