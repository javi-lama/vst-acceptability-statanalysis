# ==== VARIABLE TRANSFORMATION - VDOT - PLANNING ====

# Objective: Select only 3 vdot variables as main dependent variables and transform it to dichotomous.

# Selected vdot variables are: vdot_gustaria, vdot_cura, vdot_dispuesto

# Libraries:
library(tidyr)
library(readr)
library(dplyr)

# Tasks:
# 1. Select only 3 vdot columns
# 2. Transform vdot columns into dichotomous

# ==== 1. Select only 3 vdot columns ====

# De-selecting other vdot columns:
df_stat <- df_stat %>%
  select(-c(vdot_facil, 
            vdot_privacidad,
            vdot_entiendo,
            vdot_ahorro))

# Checking only vdot columns:
df_stat %>%
  select(starts_with('vdot_')) %>%
  ncol()

# Selection successful.

# ==== 2. Transform vdot columns into dichotomous ====

var_stat_vdot <- c('vdot_gustaria',
                   'vdot_cura',
                   'vdot_dispuesto')

# Checking categories using a for-loop:
for(i in var_stat_vdot) {
  df_stat %>%
    select(all_of(i)) %>%
    distinct() %>%
    print()
}

# Transformation:
df_stat <- df_stat %>%
  mutate(across(all_of(var_stat_vdot), ~ case_when(
    .x %in% c('Muy en desacuerdo',
              'En desacuerdo',
              'No estoy en desacuerdo ni de acuerdo') ~ FALSE,
    .x %in% c('De acuerdo',
              'Muy de acuerdo') ~ TRUE
  )))

# Checking new categories using a for-loop:
for(i in var_stat_vdot) {
  df_stat %>%
    select(all_of(i)) %>%
    distinct() %>%
    print()
}

# Transformation successful

