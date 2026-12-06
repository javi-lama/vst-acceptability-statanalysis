# ==== VDOT ACCEPTABILITY FREQUENCY TABLE - PLANNING ====

# Library used:
library(tidyr)
library(readr)
library(dplyr)
library(ggplot2)

# I. DISPLAYING DATA:

# Depending on the nature of the variables, we will display them as:
# - Categorical: n (%)

# II. TABLE VERSIONS:

# We will create 2 tables:
# 1) "Complete" frequency table (tab_fr_vdot_comp). Serves as "as-survey" data visualization.
# 2) "Styled" frequency table (tab_fr_vdot_styled). Serves for the one used in the manuscript. 

# We will manage dichotomous and ordinal variables as so ONLY in STYLED frequency table!

# Each of these tables will be exported. Exported versions will have the suffix '_export'.

# III. VARIABLE PLANNING:

# All the columns involved are ORDINAL.

# IV. PREVIOUS TASKS TO DO:

# 1) Factorize categorical ordinal columns

# ==== VDOT ACCEPTABILITY FREQUENCY TABLE - PREVIOUS TASKS ====

# 1) Factorize categorical ordinal columns

# Creating a vector with the usefull columns
var_vdot_all <- df_vdot_clean %>%
  select(-c(codigo_EESS, codigo_participante)) %>%
  colnames()

# Looping the same factoring with the same options as all the columns is the same Likert.
df_vdot_clean <- df_vdot_clean %>%
  mutate(across(
    all_of(var_vdot_all),
    ~ factor(.x, 
             levels = c('Muy en desacuerdo', 'En desacuerdo', 'No estoy en desacuerdo ni de acuerdo','De acuerdo', 'Muy de acuerdo'),
             ordered = TRUE)))

# ==== VDOT ACCEPTABILITY FREQUENCY TABLE - "COMPLETE" VERSION CREATION ==== 

# Libraries:
library(gtsummary)
library(flextable)
library(officer)

# Table style:
theme_gtsummary_journal(journal = 'nejm')

# Creation of "complete" frequency table:
tab_fr_vdot_comp <- df_vdot_clean %>%
  select(-c(codigo_EESS, # De-selecting useless columns
            codigo_participante)) %>%
  tbl_summary(missing = 'ifany', # Present an extra row if NA present
              missing_text = 'No se pudo obtener', # Change name of extra row if NA present
              statistic = list(all_categorical() ~ '{n} ({p})'), # Summary statistic for categorical values 
              label = list( # Re-naming columns
                vdot_gustaria ~ 'Me gustaria utilizar la vDOT',
                vdot_facil ~ 'Mi rutina diaria seria mas facil con la vDOT',
                vdot_privacidad ~ 'Confio en que la vDOT no amenazaria mi privacidad',
                vdot_entiendo ~ 'Entiendo como funciona la vDOT y sus beneficios',
                vdot_ahorro ~ 'Ahorraria tiempo y dinero con la vDOT',
                vdot_cura ~ 'La vDOT ayudaria a tomar mi tratamiento todos los dias y curarme de la TB',
                vdot_dispuesto ~ 'Estaria dispuesto a cumplir con la vDOT y solucionar problemas tecnicos lo mas pronto posible'),
              digits = list(all_categorical() ~ 1)) %>%
  modify_header(label = '**Aceptabilidad a la terapia directamente observada por video (vDOT)"**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'n (%)') # Modify footnote

# Export of "complete" frequency table:
tab_fr_vdot_comp_export <- tab_fr_vdot_comp %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  add_footer_lines('vDOT = Terapia directamente observada por video, TB = tuberculosis') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_vdot_comp_export, path = "06_results/tables/tab_fr_vdot_comp_export.docx")

# ==== VDOT ACCEPTABILITY FREQUENCY TABLE - "STYLED" VERSION CREATION ==== 

# Create the 'styled frequency table by first pivoting the dataframe!

# Creating the "dictionary" for future renaming of columns:
labels_vdot <- c('vdot_gustaria' = 'Me gustaria utilizar la vDOT',
                 'vdot_facil' = 'Mi rutina diaria seria mas facil con la vDOT',
                 'vdot_privacidad' = 'Confio en que la vDOT no amenazaria mi privacidad',
                 'vdot_entiendo' = 'Entiendo como funciona la vDOT y sus beneficios',
                 'vdot_ahorro' = 'Ahorraria tiempo y dinero con la vDOT',
                 'vdot_cura' = 'La vDOT ayudaria a tomar mi tratamiento todos los dias y curarme de la TB',
                 'vdot_dispuesto' = 'Estaria dispuesto a cumplir con la vDOT y solucionar problemas tecnicos lo mas pronto posible')

# Pivot longer:
tab_fr_vdot_styled <- df_vdot_clean %>%
  select(-c(codigo_EESS, codigo_participante)) %>% # De-selecting useless columns. Rest are all stigma.
  pivot_longer(
    cols = everything(), # 1. Take all the columns selected
    names_to = 'vdot_questions', # 2. Put the old columns names as rows in a column called 'Stigma_questions'.
    values_to = 'likert_response' # 3. Put the data inside the old cells (answers) in a column called 'Likert_response' as the unique new column.
  ) %>%
  # Changing the names of the new table
  mutate(
    vdot_questions = factor(vdot_questions, # Change the names of the new rows: questions (old columns)
                              levels = names(labels_vdot), # From the dictionay labels_stigma, each name...
                              labels = labels_vdot) # Change it to its "meaning".
  ) %>%
  # Creating the summary table based on the new distribution
  tbl_summary(
    by = 'likert_response', # Construct the table based on the "new" columns (all 4 possible answers)
    include = 'vdot_questions', # Include questions as rows for each of the column
    percent = 'row', # We are counting how many times a questions appeared for each answer option (which is the same count of participants that answered that option in that question!)
    missing = 'no',
    statistic = all_categorical() ~ "{n} ({p})",
    digits = all_categorical() ~ 1) %>%
  modify_header(label = '**Aceptabilidad de la Terapia directamente Observada por Video (vDOT)**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'n (%)') # Modify footnote

# Export of "styled" frequency table:
tab_fr_vdot_styled_export <- tab_fr_vdot_styled %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  add_footer_lines('vDOT = Terapia directamente observada por video, TB = tuberculosis') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_vdot_styled_export, path = "06_results/tables/tab_fr_vdot_styled_export.docx") 