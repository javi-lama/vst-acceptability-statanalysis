# ==== STIGMA FREQUENCY TABLE - PLANNING ====
  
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
# 1) "Complete" frequency table (tab_fr_stigma_comp). Serves as "as-survey" data visualization.
# 2) "Styled" frequency table (tab_fr_stigma_styled). Serves for the one used in the manuscript. 

# We will manage dichotomous and ordinal variables as so ONLY in STYLED frequency table!

# Each of these tables will be exported. Exported versions will have the suffix '_export'.

# III. VARIABLE PLANNING:

# All the columns involved are ORDINAL.

# IV. PREVIOUS TASKS TO DO:

# 1) Factorize categorical ordinal columns

# ==== STIGMA FREQUENCY TABLE - PREVIOUS TASKS ====

# 1) Factorize categorical ordinal columns

# Creating a vector with the usefull columns
var_stigma_all <- df_stigma_clean %>%
  select(-c(codigo_EESS, codigo_participante)) %>%
  colnames()

# Looping the same factoring with the same options as all the columns is the same Likert.
df_stigma_clean <- df_stigma_clean %>%
  mutate(across(
    all_of(var_stigma_all),
    ~ factor(.x, 
             levels = c('Muy en desacuerdo', 'En desacuerdo', 'De acuerdo', 'Muy de acuerdo'),
             ordered = TRUE)))

# ==== STIGMA FREQUENCY TABLE - "COMPLETE" VERSION CREATION ====

# Libraries:
library(gtsummary)
library(flextable)
library(officer)

# Table style:
theme_gtsummary_journal(journal = 'nejm')

# Creation of "complete" frequency table:
tab_fr_stigma_comp <- df_stigma_clean %>%
  select(-c(codigo_EESS, # De-selecting useless columns
            codigo_participante)) %>%
  tbl_summary(missing = 'ifany', # Present an extra row if NA present
              missing_text = 'No se pudo obtener', # Change name of extra row if NA present
              statistic = list(all_categorical() ~ '{n} ({p})'), # Summary statistic for categorical values 
              label = list( # Re-naming columns
                stigma_avergonzado ~ 'Me siento avergonzado de tener TB',
                stigma_nocontar ~ 'Prefiero no contarles a mis amistades y/o vecinos que tengo TB',
                stigma_piensomenos ~ 'Pienso menos en mí mismo ahora que tengo TB',
                stigma_fammirararo ~ 'Siento que mis familiares me miran raro y diferente ahora que tengo TB',
                stigma_amistmirararo ~ 'Siento que mis amistades y/o vecinos me miran raro y diferente ahora que tengo TB',
                stigma_amistmirafam ~ 'Siento que mis amistades y/o vecinos miran raro y diferente a mi familia ahora que tengo TB',
                stigma_amistevitan ~ 'Tengo el presentimiento que mis amistades y/o vecinos me evitan ahora que tengo TB',
                stigma_evitojuntarme ~ 'Ahora que tengo TB, evito juntarme con mis amistades y/o vecinos',
                stigma_evitoeess ~ 'Evito ir a los centros de salud en donde tratan la TB porque familiares, amigos y/o vecinos pueden verme ahí'),
              digits = list(all_categorical() ~ 1),
              sort = list(all_categorical() ~ 'frequency')) %>% # Sort rows by frequency 
  modify_header(label = '**Escala "TB-related social stigma"**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'n (%)') # Modify footnote

# Export of "complete" frequency table:
tab_fr_stigma_comp_export <- tab_fr_stigma_comp %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  add_footer_lines('TB = tuberculosis') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_stigma_comp_export, path = "06_results/tables/tab_fr_stigma_comp_export.docx") 

# ==== STIGMA FREQUENCY TABLE - "STYLED" VERSION CREATION ====

# Create the 'styled frequency table by first pivoting the dataframe!

# Creating the "dictionary" for future renaming of columns:
labels_stigma <- c('stigma_avergonzado' = 'Me siento avergonzado de tener TB',
                   'stigma_nocontar' = 'Prefiero no contarles a mis amistades y/o vecinos que tengo TB',
                   'stigma_piensomenos' = 'Pienso menos en mí mismo ahora que tengo TB',
                   'stigma_fammirararo' = 'Siento que mis familiares me miran raro y diferente ahora que tengo TB',
                   'stigma_amistmirararo' = 'Siento que mis amistades y/o vecinos me miran raro y diferente ahora que tengo TB',
                   'stigma_amistmirafam' = 'Siento que mis amistades y/o vecinos miran raro y diferente a mi familia ahora que tengo TB',
                   'stigma_amistevitan' = 'Tengo el presentimiento que mis amistades y/o vecinos me evitan ahora que tengo TB',
                   'stigma_evitojuntarme' = 'Ahora que tengo TB, evito juntarme con mis amistades y/o vecinos',
                   'stigma_evitoeess' = 'Evito ir a los centros de salud en donde tratan la TB porque familiares, amigos y/o vecinos pueden verme ahí')

# Pivot longer:
tab_fr_stigma_styled <- df_stigma_clean %>%
  select(-c(codigo_EESS, codigo_participante)) %>% # De-selecting useless columns. Rest are all stigma.
  pivot_longer(
    cols = everything(), # 1. Take all the columns selected
    names_to = 'Stigma_questions', # 2. Put the old columns names as rows in a column called 'Stigma_questions'.
    values_to = 'Likert_response' # 3. Put the data inside the old cells (answers) in a column called 'Likert_response' as the unique new column.
  ) %>%
  # Changing the names of the new table
  mutate(
    Stigma_questions = factor(Stigma_questions, # Change the names of the new rows: questions (old columns)
                              levels = names(labels_stigma), # From the dictionay labels_stigma, each name...
                              labels = labels_stigma) # Change it to its "meaning".
  ) %>%
  # Creating the summary table based on the new distribution
  tbl_summary(
    by = 'Likert_response', # Construct the table based on the "new" columns (all 4 possible answers)
    include = 'Stigma_questions', # Include questions as rows for each of the column
    percent = 'row', # We are counting how many times a questions appeared for each answer option (which is the same count of participants that answered that option in that question!)
    missing = 'no',
    statistic = all_categorical() ~ "{n} ({p})",
    digits = all_categorical() ~ 1) %>%
  modify_header(label = '**Escala "TB-related social stigma"**') %>% # Modify header
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'n (%)') # Modify footnote

# Export of "complete" frequency table:
tab_fr_stigma_styled_export <- tab_fr_stigma_styled %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>% # Changing font
  fontsize(size = 10, part = 'all') %>% # Chaning font size
  bg(part = 'header', bg = '#EFEFEF') %>% # Coloring header
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% # Modify footnote
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>% # Modify footnote
  add_footer_lines('TB = tuberculosis') %>% # Modify footnote
  autofit()

save_as_docx(tab_fr_stigma_styled_export, path = "06_results/tables/tab_fr_stigma_styled_export.docx") 