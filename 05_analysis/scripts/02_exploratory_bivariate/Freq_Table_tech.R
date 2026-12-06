# ==== TECHNOLOGY ACCESS FREQUENCY TABLE - PLANNING ====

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
# 1) "Complete" frequency table (tab_fr_tech_comp). Serves as "as-survey" data visualization.
# 2) "Styled" frequency table (tab_fr_tech_styled). Serves for the one used in the manuscript. 

# We will manage dichotomous and ordinal variables as so ONLY in STYLED frequency table!

# Each of these tables will be exported. Exported versions will have the suffix '_export'.

# III. VARIABLE PLANNING:

# - tlf_acceso (CAT)
# - tlf_internet_acceso (DICH)
# - tlf_plan (CAT)
# - tlf_internet_comoconecta (CAT)
# - tlf_internet_sininter (DICH)
# - tlf_video_acceso (DICH)
# - tlf_video_sabe (DICH)
# - tlf_video_fr (ORD)
# - tlf_app_acceso (DICH)
# - tlf_noacceso (DICH)
# - tlf_acceso_futuro (ORD)

# IV. PREVIOUS TASKS TO DO:

# 1) Factorize categorical ordinal columns
# 2) Separate categorical non-ordinal and dichotomous columns
# 3) Check for 'Si' existence in dichotomous columns

# ==== TECHNOLOGY ACCESS FREQUENCY TABLE - PREVIOUS TASKS ====

# 1) Factorize categorical ordinal columns

df_tech_clean <- df_tech_clean %>%
  mutate(
    tlf_video_fr = factor(tlf_video_fr,
                          level = c('Nunca', 'Pocas veces al año', 'Pocas veces al mes', 'Pocas veces a la semana', 'Diariamente', 'No estoy seguro(a)')),
    tlf_acceso_futuro = factor(tlf_acceso_futuro,
                               level = c('Muy poco probable', 'Poco probable', 'No estoy seguro(a)', 'Probable', 'Muy probable'))
  )

# 2) Separate categorical non-ordinal and dichotomous columns

var_tech_dich <- c('tlf_internet_acceso',
                   'tlf_internet_sininter',
                   'tlf_video_acceso',
                   'tlf_video_sabe',
                   'tlf_app_acceso',
                   'tlf_noacceso')

var_tech_cat <- c('tlf_acceso',
                  'tlf_plan',
                  'tlf_internet_comoconecta')

# 3) Check for 'Si' existence in dichotomous columns

for(i in var_demog_dich) {
  ifelse(any(pull(df_demog_clean, i) == 'Si'),
         TRUE,
         i) %>%
    print()
} # Every dichotomous column has a 'Si'!

# ==== DEMOGRAPHICS FREQUENCY TABLE - "COMPLETE" VERSION CREATION ====

# Libraries:
library(gtsummary)
library(flextable)
library(officer)

# Table style:
theme_gtsummary_journal(journal = 'nejm')

# Creation of "complete" frequency table:
tab_fr_tech_comp <- df_tech_clean %>%
  select(-c(codigo_EESS, # De-selecting useless columns
            codigo_participante)) %>%
  tbl_summary(missing = 'ifany', # Present an extra row if NA present
              missing_text = 'No se pudo obtener', # Change name of extra row if NA present
              statistic = list(all_categorical() ~ '{n} ({p})'), # Summary statistic for categorical values 
              label = list( # Re-naming columns
                tlf_acceso ~ 'Acceso a un telefono celular con servicio activo',
                tlf_internet_acceso ~ 'Telefono celular tiene acceso a internet',
                tlf_plan ~ 'Tipo de plan de acceso a internet',
                tlf_internet_comoconecta ~ 'Metodo de conexion a internet mas frecuente',
                tlf_internet_sininter ~ 'Telefono celular se ha quedado sin acceso a internet en ultimos 6 meses',
                tlf_video_acceso ~ 'Telefono celular tiene la capacidad de grabar y enviar videos',
                tlf_video_sabe ~ 'Sabe grabar y enviar videos con telefono celular',
                tlf_video_fr ~ 'Frecuencia con la que graba y envia videos con telefono celular',
                tlf_app_acceso ~ 'Telefono celular tiene la capacidad de descargar apps',
                tlf_noacceso ~ 'Ha dejado de tener acceso a telefono celular en ultimos 6 meses',
                tlf_acceso_futuro ~ 'Probabilidad de tener un telefono celular capaz de navegar por internet, grabar y enviar videos e instalar apps en los siguientes 6 meses'),
              digits = list(all_categorical() ~ 1),
              sort = list(all_categorical() ~ 'frequency')) %>% # Sort rows by frequency 
  modify_header(label = '**Acceso a tecnologia**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'n (%)') # Modify footnote

# Export of "complete" frequency table:
tab_fr_tech_comp_export <- tab_fr_tech_comp %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_tech_comp_export, path = "06_results/tables/tab_fr_tech_comp_export.docx") 

# ==== DEMOGRAPHICS FREQUENCY TABLE - "STYLED" VERSION CREATION ====

# Creation of "styled" frequency table:
tab_fr_tech_styled <- df_tech_clean %>%
  select(-c(codigo_EESS, # De-selecting useless columns
            codigo_participante)) %>%
  tbl_summary(missing = 'no', # Present an extra row if NA present
              statistic = list(all_categorical() ~ '{n} ({p})',
                               all_dichotomous() ~ '{n} ({p})'),
              type = list(all_of(var_tech_dich) ~ 'dichotomous'),
              label = list( # Re-naming columns
                tlf_acceso ~ 'Acceso a un telefono celular con servicio activo',
                tlf_internet_acceso ~ 'Telefono celular tiene acceso a internet',
                tlf_plan ~ 'Tipo de plan de acceso a internet',
                tlf_internet_comoconecta ~ 'Metodo de conexion a internet mas frecuente',
                tlf_internet_sininter ~ 'Telefono celular se ha quedado sin acceso a internet en ultimos 6 meses',
                tlf_video_acceso ~ 'Telefono celular tiene la capacidad de grabar y enviar videos',
                tlf_video_sabe ~ 'Sabe grabar y enviar videos con telefono celular',
                tlf_video_fr ~ 'Frecuencia con la que graba y envia videos con telefono celular',
                tlf_app_acceso ~ 'Telefono celular tiene la capacidad de descargar apps',
                tlf_noacceso ~ 'Ha dejado de tener acceso a telefono celular en ultimos 6 meses',
                tlf_acceso_futuro ~ 'Probabilidad de tener un telefono celular capaz de navegar por internet, grabar y enviar videos e instalar apps en los siguientes 6 meses'),
              digits = list(
                all_categorical() ~ 1,
                all_dichotomous() ~ 1),
              value = list(all_of(var_tech_dich) ~ 'Si'), # Display only 'Si' for dich variables
              sort = list(
                all_of(var_tech_cat) ~ 'frequency', # Sort rows by frequency 
                all_dichotomous() ~ 'frequency')) %>%
  modify_header(label = '**Acceso a tecnologia**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'n (%)') # Modify footnote

# Export of "complete" frequency table:
tab_fr_tech_styled_export <- tab_fr_tech_styled %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_tech_styled_export, path = "06_results/tables/tab_fr_tech_styled_export.docx")