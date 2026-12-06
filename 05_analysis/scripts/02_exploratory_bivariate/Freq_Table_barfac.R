# ==== BARRIERS AND FACILITATORS FREQUENCY TABLE - PLANNING ====

# Library used:
library(tidyr)
library(readr)
library(dplyr)
library(ggplot2)

# I. DISPLAYING DATA:

# Depending on the nature of the variables, we will display them as:
# - Categorical: n (%)
# - Numerical normally distributed: mean +/- SD
# - Numerical non-normally distributed: median [IQR]

# II. TABLE VERSIONS:

# We will create 2 tables:
# 1) "Complete" frequency table (tab_fr_barfac_comp). Serves as "as-survey" data visualization.
# 2) "Styled" frequency table (tab_fr_barfac_styled). Serves for the one used in the manuscript. 

# We will manage dichotomous and ordinal variables as so ONLY in STYLED frequency table!

# Each of these tables will be exported. Exported versions will have the suffix '_export'.

# III. VARIABLE PLANNING:

# - eess_ir_hora (ORD)
# - eess_ir_propuso (CAT)
# - eess_ir_demora_min (NUM)
# - eess_ir_gastadinero (DICH)
# - eess_ir_cuantodinero (NUM)
# - eess_demora_min (NUM)
# - eess_salir_demora_min (NUM)
# - eess_salir_gastadinero (DICH)
# - eess_salir_cuantodinero (NUM)
# - dinero_deja_ganar (NUM)
# - tto_afecta_presente (ORD)
# - tto_afecta_futuro (ORD)
# - soshecha_lohanvisto (DICH)
# - tto_dificultad (ORD)
# - tto_lugar_vdot (DICH)

# IV. PREVIOUS TASKS TO DO:

# 1) Check for distribution of numerical columns using histogram and Shapiro-Wilk test
# 1.1) eess_ir_demora_min
# 1.2) eess_ir_cuantodinero
# 1.3) eess_demora_min
# 1.4) eess_salir_demora_min
# 1.5) eess_salir_cuantodinero
# 1.6) dinero_deja_ganar
# 2) Factorize categorical ordinal columns
# 3) Separate categorical non-ordinal and dichotomous columns
# 4) Check for 'Si' existence in dichotomous columns
# 5) In column dinero_deja_ganar, transform all answers '0' to NA

# ==== BARRIERS AND FACILITATORS FREQUENCY TABLE - PREVIOUS TASKS ====

# 1) Check for distribution of numerical columns using histogram and Shapiro-Wilk test

# 1.1) eess_ir_demora_min
hist_eess_ir_demora_min <- ggplot(data = df_barfac_clean,
                                  aes(x = eess_demora_min)) +
  geom_histogram(na.rm = TRUE, binwidth = 5)

hist_eess_ir_demora_min # Visualization. Looks right skewed.

# Shapiro-Wilk test:
shapiro.test(df_barfac_clean$eess_demora_min) # p-value < 2.2e-16

# In conclusion, eess_demora_min will be handled as a NON-normal continuous variable.

# 1.2) eess_ir_cuantodinero
hist_eess_ir_cuantodinero <- ggplot(data = df_barfac_clean,
                                  aes(x = eess_ir_cuantodinero)) +
  geom_histogram(na.rm = TRUE, binwidth = 20)

hist_eess_ir_cuantodinero # Visualization. Looks right skewed. Even has a outlier of almost S/ 700.

# Shapiro-Wilk test:
shapiro.test(df_barfac_clean$eess_ir_cuantodinero) # p-value < 2.2e-16

## Investigating outlier:
df_barfac_clean %>%
  select(codigo_EESS, codigo_participante, eess_ir_cuantodinero, eess_ir_demora_min, eess_salir_demora_min, eess_salir_cuantodinero) %>%
  filter(eess_ir_cuantodinero > 500)

## Findings: go and return costs are too high. 
## Despite it will not taken in account in the table, for safety, we will convert it to NA.
df_barfac_clean <- df_barfac_clean %>%
  mutate(eess_ir_cuantodinero = ifelse(codigo_EESS == 'N-04' & codigo_participante == "N-021", NA, eess_ir_cuantodinero),
         eess_salir_cuantodinero = ifelse(codigo_EESS == 'N-04' & codigo_participante == "N-021", NA, eess_salir_cuantodinero))

## Re-runing everything:
hist_eess_ir_cuantodinero <- ggplot(data = df_barfac_clean,
                                    aes(x = eess_ir_cuantodinero)) +
  geom_histogram(na.rm = TRUE, binwidth = 20)

hist_eess_ir_cuantodinero # Right skewed without outlier.

shapiro.test(df_barfac_clean$eess_ir_cuantodinero) # p-value < 2.2e-16

# In conclusion, eess_ir_cuantodinero will be handled as a NON-normal continuous variable.

# 1.3) eess_demora_min
hist_eess_demora_min <- ggplot(data = df_barfac_clean,
                                    aes(x = eess_demora_min)) +
  geom_histogram(na.rm = TRUE, binwidth = 5)

hist_eess_demora_min # Visualization. Looks right skewed.

# Shapiro-Wilk test:
shapiro.test(df_barfac_clean$eess_demora_min) # p-value < 2.2e-16

# In conclusion, eess_demora_min will be handled as a NON-normal continuous variable.

# 1.4) eess_salir_demora_min
hist_eess_salir_demora_min <- ggplot(data = df_barfac_clean,
                               aes(x = eess_salir_demora_min)) +
  geom_histogram(na.rm = TRUE, binwidth = 10)

hist_eess_salir_demora_min # Visualization. Looks right skewed.

# Shapiro-Wilk test:
shapiro.test(df_barfac_clean$eess_salir_demora_min) # p-value < 2.2e-16

# In conclusion, eess_salir_demora_min will be handled as a NON-normal continuous variable.

# 1.5) eess_salir_cuantodinero
hist_eess_salir_cuantodinero <- ggplot(data = df_barfac_clean,
                                     aes(x = eess_salir_cuantodinero)) +
  geom_histogram(na.rm = TRUE, binwidth = 50)

hist_eess_salir_cuantodinero # Visualization. Looks right skewed.

# Shapiro-Wilk test:
shapiro.test(df_barfac_clean$eess_salir_cuantodinero) # p-value < 2.2e-16

# In conclusion, eess_salir_cuantodinero will be handled as a NON-normal continuous variable.

# 1.6) dinero_deja_ganar
hist_dinero_deja_ganar <- df_barfac_clean %>%
  filter(dinero_deja_ganar > 0) %>% # Keep only the ones who loose income
  ggplot(aes(x = dinero_deja_ganar)) +
  geom_histogram(na.rm = TRUE, binwidth = 100)

hist_dinero_deja_ganar # Visualization. Looks right skewed.

# Shapiro-Wilk test:
shapiro.test(df_barfac_clean$dinero_deja_ganar) # p-value < 2.2e-16

# In conclusion, eess_salir_cuantodinero will be handled as a NON-normal continuous variable.
# All numerical variables will be hanlded as NON-normally distributed variables.

# 2) Factorize categorical ordinal columns
df_barfac_clean <- df_barfac_clean %>%
  mutate(
    eess_ir_hora = factor(eess_ir_hora,
                          levels = c('Antes de las 7:00 am', 
                                     'Entre las 7:00 am y las 8:00 am', 
                                     'Entre las 8:00 am y las 9:00 am',
                                     'Entre las 9:00 am y las 10:00 am',
                                     'Entre las 11:00 am y las 12:00 del medio dia',
                                     'Despues de las 12:00 del medio dia',
                                     'A cualquier hora')),
    tto_afecta_presente = factor(tto_afecta_presente,
                                 levels = c('No se han visto afectadas',
                                            'Se han visto muy poco afectadas, mantengo muchas de ellas',
                                            'Se han visto moderadamente afectadas, tuve que ajustar mi horario y cambiar de prioridades',
                                            'Se han visto muy afectadas, tuve que suspender algunas',
                                            'Se han visto completamente afectadas, no puedo realizar ninguna',
                                            'No estoy seguro(a)')),
    tto_afecta_futuro = factor(tto_afecta_futuro,
                               levels = c('No se han visto afectadas',
                                          'Se han visto muy poco afectadas, mantendre muchas de ellas',
                                          'Se han visto moderadamente afectadas, tendre que ajustar mi horario y cambiar de prioridades',
                                          'Se han visto muy afectadas, tendre que suspender algunas',
                                          'Se han visto completamente afectadas, no podre realizar ninguna',
                                          'No estoy seguro(a)')),
    tto_dificultad = factor(tto_dificultad,
                            levels = c('Muy dificil',
                                       'Dificil',
                                       'Ni facil ni dificil',
                                       'Facil',
                                       'Muy facil'))
  )

# 3) Separate categorical non-ordinal and dichotomous columns

var_barfac_dich <- c('eess_ir_gastadinero',
                     'eess_salir_gastadinero',
                     'sospecha_lohanvisto',
                     'tto_lugar_vdot')

var_barfac_cat <- c('eess_ir_propuso')

# 4) Check for 'Si' existence in dichotomous columns
for(i in var_barfac_dich) {
  ifelse(any(pull(df_barfac_clean, i) == 'Si'),
         TRUE,
         i) %>%
    print()
} # Every dichotomous column has a 'Si' to reference!

# ==== BARRIERS AND FACILITATORS FREQUENCY TABLE - "COMPLETE" VERSION CREATION ====

# Libraries:
library(gtsummary)
library(flextable)
library(officer)

# Table style:
theme_gtsummary_journal(journal = 'nejm')

# Creation of "complete" frequency table:
tab_fr_barfac_comp <- df_barfac_clean %>%
  select(-c(codigo_EESS, # De-selecting useless columns
            codigo_participante)) %>%
  tbl_summary(missing = 'ifany', # Present an extra row if NA present
              missing_text = 'No se pudo obtener', # Change name of extra row if NA present
              type = list(
                eess_ir_demora_min ~ 'continuous', # Explicitly stating numerical columns
                eess_ir_cuantodinero ~ 'continuous',
                eess_demora_min ~ 'continuous',
                eess_salir_demora_min ~ 'continuous',
                eess_salir_cuantodinero ~ 'continuous',
                dinero_deja_ganar ~ 'continuous'),
              statistic = list(
                all_categorical() ~ '{n} ({p})', # Summary statistic for categorical values 
                all_continuous() ~ '{median} [{p25}, {p75}]'), # Summary statistic for continuous values 
              label = list( # Re-naming columns
                eess_ir_hora ~ 'Hora que va al EESS a recibir su tratamiento contra la TB',
                eess_ir_propuso ~ 'Quien le propuso esa hora',
                eess_ir_demora_min ~ 'Cuanto demora (minutos) en ir al EESS a recibir su tratamiento contra la TB',
                eess_ir_gastadinero ~ 'Gasta dinero en ir al EESS a recibir su tratamiento contra la TB',
                eess_ir_cuantodinero ~ 'Cuanto dinero (S/) gasta en ir al EESS a recibir su tratamiento contra la TB',
                eess_demora_min ~ 'Cuanto demora (minutos) en el EESS cuando va a recibir su tratamiento contra la TB',
                eess_salir_demora_min ~ 'Cuanto demora (minutos) en ir desde el EESS hacia su siguiente destino',
                eess_salir_gastadinero ~ 'Gasta dinero en ir desde el EESS hacia su siguiente destino',
                eess_salir_cuantodinero ~ 'Cuanto dinero (S/) gasta en ir desde el EESS hacia su siguiente destino',
                dinero_deja_ganar ~ 'Cuanto dinero (S/) deja de ganar por tener que ir al EESS todos los dias',
                tto_afecta_presente  ~ 'Por tener que venir al EESS todos los dias, que tanto sus actividades de la actualidad se han visto afectadas',
                tto_afecta_futuro ~ 'Por tener que venir al EESS todos los dias, que tanto sus actividades de la actualidad se han visto afectadas',
                sospecha_lohanvisto ~ 'Sospecha que algun amigo o vecino lo ha visto ir o salir del EESS',
                tto_dificultad ~ 'Que tan dificil es ir al EESS todos los dias, esperar, recibir su tratamiento contra la TB y luego ir a su siguiente destino',
                tto_lugar_vdot ~ 'Tiene un lugar ideal para guardar su medicacion contra la TB en el lugar donde vive'),
              digits = list( # One decimal for all the table
                all_continuous() ~ 1,
                all_categorical() ~ 1),
              sort = list(all_categorical() ~ 'frequency')) %>% # Sort rows by frequency 
  modify_header(label = '**Barreras y facilitadores**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'Mediana [Q1, Q3]; n(%)') # Modify footnote

# Extra calculation!
# Calculate the median, p25 and p75 of only the participants who reported a dinero_deja_ganar > 0
var_deja_ganar_dinero_greaterthan0 <- df_barfac_clean %>%
  select(dinero_deja_ganar) %>%
  filter(dinero_deja_ganar > 0) %>%
  pull()

quantile(var_deja_ganar_dinero_greaterthan0, c(0.25, 0.5, 0.75))
# 25% 50% 75% 
# 100 200 600 

# Export of "complete" frequency table:
tab_fr_barfac_comp_export <- tab_fr_barfac_comp %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  add_footer_lines('TB = tuberculosis; EESS = Establecimiento de salud') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_barfac_comp_export, path = "06_results/tables/tab_fr_barfac_comp_export.docx")

# ==== BARRIERS AND FACILITATORS FREQUENCY TABLE - "STYLED" VERSION CREATION ====

# Creation of "styled" frequency table:
tab_fr_barfac_styled <- df_barfac_clean %>%
  select(-c(codigo_EESS, # De-selecting useless columns
            codigo_participante)) %>%
  tbl_summary(missing = 'no', # Present an extra row if NA present
              type = list(
                eess_ir_demora_min ~ 'continuous', # Explicitly stating numerical columns
                eess_ir_cuantodinero ~ 'continuous',
                eess_demora_min ~ 'continuous',
                eess_salir_demora_min ~ 'continuous',
                eess_salir_cuantodinero ~ 'continuous',
                dinero_deja_ganar ~ 'continuous',
                all_of(var_barfac_dich) ~ 'dichotomous'),
              statistic = list(
                all_categorical() ~ '{n} ({p})', # Summary statistic for categorical values 
                all_continuous() ~ '{median} [{p25}, {p75}]',
                all_dichotomous() ~ '{n} ({p})'), # Summary statistic for dichotomous values 
              label = list( # Re-naming columns
                eess_ir_hora ~ 'Hora que va al EESS a recibir su tratamiento contra la TB',
                eess_ir_propuso ~ 'Quien le propuso esa hora',
                eess_ir_demora_min ~ 'Cuanto demora (minutos) en ir al EESS a recibir su tratamiento contra la TB',
                eess_ir_gastadinero ~ 'Gasta dinero en ir al EESS a recibir su tratamiento contra la TB',
                eess_ir_cuantodinero ~ 'Cuanto dinero (S/) gasta en ir al EESS a recibir su tratamiento contra la TB',
                eess_demora_min ~ 'Cuanto demora (minutos) en el EESS cuando va a recibir su tratamiento contra la TB',
                eess_salir_demora_min ~ 'Cuanto demora (minutos) en ir desde el EESS hacia su siguiente destino',
                eess_salir_gastadinero ~ 'Gasta dinero en ir desde el EESS hacia su siguiente destino',
                eess_salir_cuantodinero ~ 'Cuanto dinero (S/) gasta en ir desde el EESS hacia su siguiente destino',
                dinero_deja_ganar ~ 'Cuanto dinero (S/) deja de ganar por tener que ir al EESS todos los dias',
                tto_afecta_presente  ~ 'Por tener que venir al EESS todos los dias, que tanto sus actividades de la actualidad se han visto afectadas',
                tto_afecta_futuro ~ 'Por tener que venir al EESS todos los dias, que tanto sus actividades de la actualidad se han visto afectadas',
                sospecha_lohanvisto ~ 'Sospecha que algun amigo o vecino lo ha visto ir o salir del EESS',
                tto_dificultad ~ 'Que tan dificil es ir al EESS todos los dias, esperar, recibir su tratamiento contra la TB y luego ir a su siguiente destino',
                tto_lugar_vdot ~ 'Tiene un lugar ideal para guardar su medicacion contra la TB en el lugar donde vive'),
              digits = list( # One decimal for all the table
                all_continuous() ~ 1,
                all_categorical() ~ 1,
                all_dichotomous() ~ 1),
              value = list(all_of(var_barfac_dich) ~ 'Si'), 
              sort = list(
                all_of(var_barfac_cat) ~ 'frequency',
                all_of(var_barfac_dich) ~ 'frequency')) %>% # Sort rows by frequency 
  modify_header(label = '**Barreras y facilitadores**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'Mediana [Q1, Q3]; n(%)') # Modify footnote

# Export of "complete" frequency table:
tab_fr_barfac_styled_export <- tab_fr_barfac_styled %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  add_footer_lines('TB = tuberculosis; EESS = Establecimiento de salud') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_barfac_styled_export, path = "06_results/tables/tab_fr_barfac_styled_export.docx")
