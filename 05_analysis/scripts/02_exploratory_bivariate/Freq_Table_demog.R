# ==== DEMOGRAPHICS FREQUENCY TABLE - PLANNING ====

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
# 1) "Complete" frequency table (tab_fr_demog_comp). Serves as "as-survey" data visualization.
# 2) "Styled" frequency table (tab_fr_demog_styled). Serves for the one used in the manuscript. 

# We will manage dichotomous and ordinal variables as so ONLY in STYLED frequency table!

# Each of these tables will be exported. Exported versions will have the suffix '_export'.

# III. VARIABLE PLANNING:

# - DIRIS (CAT) (MISSING)
# - Edad (NUM)
# - Sexo (CAT)
# - Etnia (CAT)
# - Estado civil (CAT)
# - Nivel educacion (ORD)
# - Ocupacion (CAT)
# - Estudiante (DICH)
# - Ingreso mensual familiar (NUM)
# - Mes de tratamiento (ORD)
# - Irregular con el tratamiento (DICH)
# - Enfermedades (DICH)
# - Consumo de OH frecuencia (ORD)
# - Consumo de OH cantidad (ORD)
# - Fumar frecuencia (ORD)
# - Uso de drogas (DICH)

# IV. PREVIOUS TASKS TO DO:

# 1) Check for distribution of numerical columns using histogram and Shapiro-Wilk test
# 1.1) edad
# 1.2) ingreso_mens_familiar
# 2) Create DIRIS column
# 3) Factorize categorical ordinal columns
# 4) Separate categorical non-ordinal and dichotomous columns
# 5) Check for 'si' existence in dichotomous columns

# ==== DEMOGRAPHICS FREQUENCY TABLE - PREVIOUS TASKS ====

# 1) Check for distribution of numerical columns using histogram and Shapiro-Wilk test

# 1.1) edad
hist_edad <- # Histogram creation
  ggplot(data = df_demog_clean, aes(x = edad)) +
  geom_histogram(binwidth = 5)

hist_edad # Visualization of histogram. It looks right skewed.

shapiro.test(df_demog_clean$edad) # p-value = 1.243e-12 

# In conclusion, variable edad will be handled as a NON-normally distributed numerical variable.

# 1.2) Ingreso mensual familiar
hist_ingresomensfamiliar <-
  ggplot(data = df_demog_clean, aes(x = ingreso_mens_familiar, na.rm = TRUE)) + # Omit NA values. Many participants omit answering this question.
  geom_histogram(binwidth = 1000)

hist_ingresomensfamiliar # Visualization of histogram. It looks right skewed.

shapiro.test(df_demog_clean$ingreso_mens_familiar) # p-value = 1.363e-13

# In conclusion, variable ingreso_mens_familiar will be handled as a NON-normally distributed numerical variable.

# 2) Create DIRIS column
df_demog_clean <- df_demog_clean %>%
  mutate(jurisdiccion = case_when(startsWith(codigo_EESS, 'S') ~ 'Lima Sur', # Based on codigo_EESS, each participant comes from a geographical jurisdiction.
                                  startsWith(codigo_EESS, 'C') ~ 'Lima Centro',
                                  startsWith(codigo_EESS, 'N') ~ 'Lima Norte',
                                  startsWith(codigo_EESS, 'K') ~ 'Callao',
                                  startsWith(codigo_EESS, 'E') ~ 'Lima Este',
                                  TRUE ~ NA_character_))

# 3) Factorize categorical ordinal columns
df_demog_clean <- df_demog_clean %>%
  mutate(
    nivel_educacion = factor(nivel_educacion, 
                             levels = c("No tuve estudios escolares", "Primaria incompleta", "Primaria completa", "Secundaria incompleta", "Secundaria completa", 'Superior tecnica incompleta', 'Superior universitaria incompleta', 'Superior tecnica completa', 'Superior universitaria completa', 'Maestria o Doctorado')),
    oh_fr_consumo = factor(oh_fr_consumo,
                           levels = c("Nunca", "Mensualmente o menos", "2 a 4 veces al mes", "2 a 3 veces por semana", '4 o mas veces por semana')),
    oh_cant_consumo = factor(oh_cant_consumo,
                             levels = c('Ninguna', '1 o 2', '3 o 4', '5 o 6', '7 a 9', '10 o mas')),
    fumar_fr = factor(fumar_fr,
                      levels = c('Nunca', 'Ocasionalmente (menos de una vez al dia)', 'Diariamente (1 a 10 cigarrillos al dia)', 'Diariamente (11 a 20 cigarrillos al dia)')))

# 4) Separate categorical non-ordinal and dichotomous columns
var_demog_cat <- c('sexo', 
                   'etnia', 
                   'estado_civil', 
                   'ocupacion',
                   'jurisdiccion')

var_demog_dich <- c('estudiante',
                    'tto_irregular',
                    'diabetes',
                    'enf_pulmonar',
                    'enf_cardiovascular',
                    'dislipidemia',
                    'enf_hepatica',
                    'enf_renal',
                    'neoplasia',
                    'enf_psiquiatrica',
                    'drogas',
                    'vih',
                    'tto_sensible_conf')

# 5) Check for 'si' existence in dichotomous columns

# Loop inside var_demog_dich to return which column does NOT have 'Si' as an option:
for(i in var_demog_dich) {
  ifelse(any(pull(df_demog_clean, i) == 'Si'),
         TRUE,
         i) %>%
    print()
}

# Findings: column vih has NOT a 'si' option for as dichotomous.

# Changing VIH results for 'si', 'no' (mantain 'Estatus no definido a la fecha'):
df_demog_clean <- df_demog_clean %>%
  mutate(vih = case_when(
    str_starts(vih, 'Pos') ~ 'Si',
    str_starts(vih, 'Neg') ~ 'No',
    TRUE ~ vih
  ))

# ==== DEMOGRAPHICS FREQUENCY TABLE - "COMPLETE" VERSION CREATION ====

# Libraries:
library(gtsummary)
library(flextable)
library(officer)

# Table style:
theme_gtsummary_journal(journal = 'nejm')

# Creation of "complete" frequency table:
tab_fr_demog_comp <- df_demog_clean %>%
  select(-c(codigo_EESS, # De-selecting useless columns
            codigo_participante)) %>%
  tbl_summary(missing = 'ifany', # Present an extra row if NA present
              missing_text = 'No se pudo obtener', # Change name of extra row if NA present
              type = list(
                edad ~ 'continuous', # Explicitly state 2 numerical columns
                ingreso_mens_familiar ~ 'continuous'),
              statistic = list(
                all_categorical() ~ '{n} ({p})', # Summary statistic for categorical values 
                all_continuous() ~ '{median} [{p25}, {p75}]'), # Summary statistic for continuous values 
              label = list( # Re-naming columns
                edad ~ 'Edad (anos)',
                sexo ~ 'Sexo',
                etnia ~ 'Etnia autodescrita',
                estado_civil ~ 'Estado civil',
                nivel_educacion ~ 'Nivel de educacion mas alto alcanzado',
                ocupacion ~ 'Ocupacion',
                estudiante ~ 'Actualmente estudia',
                ingreso_mens_familiar ~ 'Ingreso mensual del participante y su familia (S/)',
                diabetes ~ 'Diagnostico de diabetes',
                enf_pulmonar ~ 'Diagnostico de enfermedad pulmonar',
                enf_cardiovascular ~ 'Diagnostico de enfermedad cardiovascular',
                dislipidemia ~ 'Diagnostico de dislipidemia',
                enf_hepatica ~ 'Diagnostico de enfermedad hepatica',
                enf_renal ~ 'Diagnostico de enfermedad renal',
                neoplasia ~ 'Diagnostico de tumor o neoplasia',
                enf_psiquiatrica ~ 'Diagnostico de enfermedad psiquiatrica',
                oh_fr_consumo ~ 'Frecuencia de consumo de alcohol',
                oh_cant_consumo ~ 'Cantidad de consumo de alcohol',
                fumar_fr ~ 'Frecuencia de habito de fumar',
                drogas ~ 'Uso de drogas o sustancias ilegales en los ultimos 6 meses',
                tto_mes ~ 'Mes de tratamiento anti-TB',
                tto_irregular ~ 'Diagnostico de "paciente irregular al tratamiento"',
                tto_sensible_conf ~ 'Confirmacion microbiologica de TB sensible',
                vih ~ 'Diagnostico de infeccion por VIH',
                jurisdiccion ~ 'Jurisdiccion'),
              digits = list( # One decimal for all the table
                all_continuous() ~ 1,
                all_categorical() ~ 1),
              sort = list(all_categorical() ~ 'frequency')) %>% # Sort rows by frequency 
  modify_header(label = '**Caracteristicas**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'Mediana [Q1, Q3]; n(%)') # Modify footnote

# Export of "complete" frequency table:
tab_fr_demog_comp_export <- tab_fr_demog_comp %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  add_footer_lines('TB = tuberculosis; VIH = virus de inmunodeficiencia humano') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_demog_comp_export, path = "06_results/tables/tab_fr_demog_comp_export.docx") 

# ==== DEMOGRAPHICS FREQUENCY TABLE - "STYLED" VERSION CREATION ====

# Creation of "styled" frequency table:
tab_fr_demog_styled <- df_demog_clean %>%
  select(-c(codigo_EESS, # De-selecting useless columns
            codigo_participante)) %>%
  tbl_summary(missing = 'no', # Do NOT create new row for NA
              type = list(
                edad ~ 'continuous', # Explicitly state 2 numerical columns
                ingreso_mens_familiar ~ 'continuous',
                all_of(var_demog_dich) ~ 'dichotomous'), # Explicitly stating dichotomous columns
              statistic = list(
                all_categorical() ~ '{n} ({p})', # Summary statistic for categorical values 
                all_continuous() ~ '{median} [{p25}, {p75}]',
                all_dichotomous() ~ '{n} ({p})'), # Summary statistic for dichotomous values 
              label = list( # Re-naming columns
                edad ~ 'Edad (anos)',
                sexo ~ 'Sexo',
                etnia ~ 'Etnia autodescrita',
                estado_civil ~ 'Estado civil',
                nivel_educacion ~ 'Nivel de educacion mas alto alcanzado',
                ocupacion ~ 'Ocupacion',
                estudiante ~ 'Actualmente estudia',
                ingreso_mens_familiar ~ 'Ingreso mensual del participante y su familia (S/)',
                jurisdiccion ~ 'Jurisdiccion',
                diabetes ~ 'Diabetes',
                enf_pulmonar ~ 'Enfermedad pulmonar',
                enf_cardiovascular ~ 'Enfermedad cardiovascular',
                dislipidemia ~ 'Dislipidemia',
                enf_hepatica ~ 'Enfermedad hepatica',
                enf_renal ~ 'Enfermedad renal',
                neoplasia ~ 'Tumor o neoplasia',
                enf_psiquiatrica ~ 'Enfermedad psiquiatrica',
                oh_fr_consumo ~ 'Frecuencia de consumo de alcohol',
                oh_cant_consumo ~ 'Cantidad de consumo de alcohol',
                fumar_fr ~ 'Frecuencia de habito de fumar',
                drogas ~ 'Uso de drogas o sustancias ilegales en los ultimos 6 meses',
                tto_mes ~ 'Mes de tratamiento anti-TB',
                tto_irregular ~ 'Diagnostico de "paciente irregular al tratamiento"',
                tto_sensible_conf ~ 'Confirmacion microbiologica de TB sensible',
                vih ~ 'Diagnostico de infeccion por VIH'),
              digits = list( # One decimal for all the table
                all_continuous() ~ 1,
                all_categorical() ~ 1,
                all_dichotomous() ~ 1),
              value = list(all_of(var_demog_dich) ~ 'Si'), # Count only 'Si' in dichotomous variables
              sort = list(all_of(var_demog_cat) ~ 'frequency', # Sort non-ordinal categorical rows by frequency
                          all_dichotomous() ~ 'frequency') # Sort dichotomous rows by frequency
              ) %>%
  modify_header(label = '**Caracteristicas**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'Mediana [Q1, Q3]; n(%)') # Modify footnote

# Export of "styled" frequency table:
tab_fr_demog_styled_export <- tab_fr_demog_styled %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  add_footer_lines('TB = tuberculosis; VIH = virus de inmunodeficiencia humano') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_demog_styled_export, path = "06_results/tables/tab_fr_demog_styled_export.docx") # Export