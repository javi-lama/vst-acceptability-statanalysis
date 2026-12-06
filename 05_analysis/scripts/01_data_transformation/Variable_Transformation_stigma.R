# ==== VARIABLE TRANSFORMATION - STIGMA - PLANNING ====

# Objective: Create a stigma_tiene column based on a stigma score and a stigma threeshold.

# For all stigma_ columns, options have points:
# - 'Muy en desacuerdo' = 0 points.
# - 'En desacuerdo' = 1 point.
# - 'De acuerdo' = 2 points.
# - 'Muy de acuerdo' = 3 points.

# stigma_score column = sum of all points of all 9 stigma_ columns.
# stigma_tiene = stigma_score > threeshold.
# Threeshold = mean(stigma_score)

# Libraries:
library(tidyr)
library(readr)
library(dplyr)

# Tasks:
# 1. Create stigma_score column
# 2. Define threeshold
# 3. Create stigma_tiene column -> dichotomous

# ==== 1. Create stigma_score column ====

# Checking for all stigma_ columns:
df_stat %>%
  select(starts_with('stigma_')) %>%
  ncol()

# Transform for puntuation:
df_stat <- df_stat %>%
  mutate(across(starts_with('stigma_'), ~ case_when(
    .x == 'Muy en desacuerdo' ~ 0,
    .x == 'En desacuerdo' ~ 1,
    .x == 'De acuerdo' ~ 2,
    .x == 'Muy de acuerdo' ~ 3
  )))

# Checking data-type:
df_stat %>%
  select(starts_with('stigma_')) %>%
  glimpse()

# Creating stigma_score column:
df_stat <- df_stat %>%
  mutate(
    stigma_score = rowSums(pick(starts_with("stigma_")), na.rm = TRUE)
  )

# ==== 2. Define threeshold ====

mean_stigma_score <- mean(df_stat$stigma_score) # [1] 9.687104

# ==== 3. Create stigma_tiene column -> dichotomous ====

# Creating stigma_tiene column:
df_stat <- df_stat %>%
  mutate(
    stigma_tiene = ifelse(stigma_score > mean_stigma_score,
                          TRUE,
                          FALSE)
    )

# Checking data-type:
df_stat %>%
  select(stigma_tiene) %>%
  glimpse()

