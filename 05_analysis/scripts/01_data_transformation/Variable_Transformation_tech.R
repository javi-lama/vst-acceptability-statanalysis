# ==== VARIABLE TRANSFORMATION - TECHNOLOGY ACCESS - PLANNING ====

# Objective: Change variables (columns) to a certain type / display to facilitate bivariate analysis.

# Libraries:
library(tidyr)
library(readr)
library(dplyr)
library(ggplot2)

# For barfac variables:
# 1. tlf_acceso: Transform to dichotomous -> dich
# 2. tlf_internet_acceso: Transform to dichotomous -> dich
# 3. tlf_plan: Specific grouping -> cat
# 4. tlf_internet_comoconecta: Specific grouping -> cat
# 5. tlf_internet_sininter: Transform to dichotomous -> dich
# 6. tlf_video_acceso: Transform to dichotomous -> dich
# 7. tlf_video_sabe: Transform to dichotomous -> dich
# 8. tlf_video_fr: Specific grouping -> cat + ORDINAL
# 9. tlf_app_acceso: Transform to dichotomous -> dich
# 10. tlf_noacceso: Transform to dichotomous -> dich
# 11. tlf_acceso_futuro: Specific grouping -> cat + ORDINAL

# ==== 1. tlf_acceso: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(tlf_acceso) %>%
  distinct()

# 'No' = FALSE
# 'Si, es un telefono celular propio' and 'Si, es un telefono compartido con alguien mas (familiar, compañero de trabajo, otras personas)' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tlf_acceso = case_when(
      tlf_acceso %in% c('No') ~ FALSE,
      tlf_acceso %in% c('Si, es un telefono celular propio',
                        'Si, es un telefono compartido con alguien mas (familiar, compañero de trabajo, otras personas)') ~ TRUE,
    )
  )

# Checking new categories:
df_stat %>%
  select(tlf_acceso) %>%
  distinct()

# Transformation successful.

# ==== 2. tlf_internet_acceso: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(tlf_internet_acceso) %>%
  distinct()

# 'No' and 'No estoy seguro(a)' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tlf_internet_acceso = case_when(
      tlf_internet_acceso %in% c('No',
                                 'No estoy seguro(a)') ~ FALSE,
      tlf_internet_acceso %in% c('Si') ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(tlf_internet_acceso) %>%
  distinct()

# Transformation successful.

# ==== 3. tlf_plan: Specific grouping -> cat ====

# Checking categories:
df_stat %>%
  select(tlf_plan) %>%
  distinct()

# Grouping as 'Megas limitados' category:
# - 'Plan Prepago, con paquetes de datos moviles ("megas") limitados'
# - 'Plan Postpago, con paquete de datos moviles ("megas") limitados'
# Grouping as 'MEgas ilimitados' category:
# - 'Plan Postpago, con paquete de datos moviles ("megas") ilimitados'
# Keep 'No estoy seguro(a)'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tlf_plan = case_when(
      tlf_plan %in% c('Plan Prepago, con paquetes de datos moviles ("megas") limitados',
                      'Plan Postpago, con paquete de datos moviles ("megas") limitados') ~ 'Megas limitados',
      tlf_plan == 'Plan Postpago, con paquete de datos moviles ("megas") ilimitados' ~ 'Megas ilimitados',
      tlf_plan == 'No estoy seguro(a)' ~ tlf_plan
    )
  )

# Checking new categories:
df_stat %>%
  select(tlf_plan) %>%
  distinct()

# Transformation successful.

# ==== 4. tlf_internet_comoconecta: Specific grouping -> cat ====

# Checking categories:
df_stat %>%
  select(tlf_internet_comoconecta) %>%
  distinct()

# Grouping as 'No se conecta/otros' category:
# - 'Alguien me comparte internet desde otro telefono celular'
# - 'No me conecto a internet'
# - 'No estoy seguro(a)'
# Keep other categories the same

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tlf_internet_comoconecta = case_when(
      tlf_internet_comoconecta %in% c('Alguien me comparte internet desde otro telefono celular',
                                      'No me conecto a internet',
                                      'No estoy seguro(a)') ~ 'No se conecta/otros',
      TRUE ~ tlf_internet_comoconecta)
  )

# Checking new categories:
df_stat %>%
  select(tlf_internet_comoconecta) %>%
  distinct()

# Transformation successful.

# ==== 5. tlf_internet_sininter: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(tlf_internet_sininter) %>%
  distinct()

# 'No' and 'No estoy seguro(a)'= FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tlf_internet_sininter = case_when(
      tlf_internet_sininter %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      tlf_internet_sininter == 'Si' ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(tlf_internet_sininter) %>%
  distinct()

# Transformation successful.

# ==== 6. tlf_video_acceso: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(tlf_video_acceso) %>%
  distinct()

# 'No' and 'No estoy seguro(a)'= FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tlf_video_acceso = case_when(
      tlf_video_acceso %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      tlf_video_acceso == 'Si' ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(tlf_video_acceso) %>%
  distinct()

# Transformation successful.

# ==== 7. tlf_video_sabe: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(tlf_video_sabe) %>%
  distinct()

# 'No' and 'No estoy seguro(a)'= FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tlf_video_sabe = case_when(
      tlf_video_sabe %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      tlf_video_sabe == 'Si' ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(tlf_video_sabe) %>%
  distinct()

# Transformation successful.

# ==== 8. tlf_video_fr: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(tlf_video_fr) %>%
  distinct()

# Grouping as 'Infrecuentemente' category:
# - 'Nunca'
# - 'Pocas veces al año'
# - 'Pocas veces al mes'
# - 'No estoy seguro(a)'
# Grouping as 'Frecuentemente' category:
# - 'Pocas veces a la semana'
# - 'Diariamente'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tlf_video_fr = case_when(
      tlf_video_fr %in% c('Nunca',
                          'Pocas veces al año',
                          'Pocas veces al mes',
                          'No estoy seguro(a)') ~ 'Infrecuentemente',
      tlf_video_fr %in% c('Pocas veces a la semana',
                          'Diariamente') ~ 'Frecuentemente'
    )
  )

# Checking new categories:
df_stat %>%
  select(tlf_video_fr) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    tlf_video_fr = factor(tlf_video_fr,
                          levels = c('Infrecuentemente',
                                     'Frecuentemente'))
  )

# ==== 9. tlf_app_acceso: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(tlf_app_acceso) %>%
  distinct()

# 'No' and 'No estoy seguro(a)'= FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tlf_app_acceso = case_when(
      tlf_app_acceso %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      tlf_app_acceso == 'Si' ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(tlf_app_acceso) %>%
  distinct()

# Transformation successful.

# ==== 10. tlf_noacceso: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(tlf_noacceso) %>%
  distinct()

# 'No' and 'No estoy seguro(a)'= FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tlf_noacceso = case_when(
      tlf_noacceso %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      tlf_noacceso == 'Si' ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(tlf_noacceso) %>%
  distinct()

# Transformation successful.

# ==== 11. tlf_acceso_futuro: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(tlf_acceso_futuro) %>%
  distinct()

# Grouping as 'Improbable' category:
# - 'Muy poco probable'
# - 'Poco probable'
# - 'No estoy seguro(a)'
# Grouping as 'Probable' category:
# - 'Probable'
# - 'Muy probable'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tlf_acceso_futuro = case_when(
      tlf_acceso_futuro %in% c('Muy poco probable',
                               'Poco probable',
                               'No estoy seguro(a)') ~ 'Improbable',
      tlf_acceso_futuro %in% c('Probable',
                          'Muy probable') ~ 'Probable'
    )
  )

# Checking new categories:
df_stat %>%
  select(tlf_acceso_futuro) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    tlf_acceso_futuro = factor(tlf_acceso_futuro,
                          levels = c('Improbable',
                                     'Probable'))
  )