# ==== VARIABLE TRANSFORMATION - BARRIERS AND FACILITATORS - PLANNING ====

# Objective: Change variables (columns) to a certain type / display to facilitate bivariate analysis.

# Libraries:
library(tidyr)
library(readr)
library(dplyr)
library(ggplot2)

# For barfac variables:
# 1. eess_ir_hora: Specific grouping -> cat + ORDINAL
# 2. eess_ir_propuso: Do NOT include
# 3. MUTATE: tiempo_total_invertido: eess_ir_demora_min + eess_demora_min + eess_salir_demora_min -> num
# 4. eess_ir_gastadinero: Transform to dichotomous -> dich
# 5. MUTATE: dinero_total_invertido: eess_ir_cuantodinero + eess_salir_cuantodinero -> num
# 6. eess_salir_gastadinero: Transform to dichotomous -> dich
# 7. dinero_deja_ganar: Transform all '0' to NA -> num
# 8. tto_afecta_presente: Specific grouping -> cat + ORDINAL
# 9. tto_afecta_futuro: Specific grouping -> cat + ORDINAL
# 10. sospecha_lohanvisto: Transform to dichotomous -> dich
# 11. tto_dificultad: Specific grouping -> cat + ORDINAL
# 12. tto_lugar_vdot: Transform to dichotomous -> dich

# ==== 1. eess_ir_hora: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(eess_ir_hora) %>%
  distinct()

# Grouping as '<7-9' category:
# - 'Antes de las 7:00 am'
# - 'Entre las 7:00 am y las 8:00 am'
# - 'Entre las 8:00 am y las 9:00 am'
# Grouping as '9->12' category:
# - 'Entre las 9:00 am y las 10:00 am'
# - 'Entre las 10:00 am y las 11:00 am'
# - 'Entre las 11:00 am y las 12:00 del medio dia'
# - 'Despues de las 12:00 del medio dia'
# Keep 'A cualquier hora'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    eess_ir_hora = case_when(
      eess_ir_hora %in% c('Antes de las 7:00 am',
                          'Entre las 7:00 am y las 8:00 am',
                          'Entre las 8:00 am y las 9:00 am') ~ '<7-9',
      eess_ir_hora %in% c('Entre las 9:00 am y las 10:00 am',
                          'Entre las 10:00 am y las 11:00 am',
                          'Entre las 11:00 am y las 12:00 del medio dia',
                          'Despues de las 12:00 del medio dia') ~ '9->12',
      eess_ir_hora == 'A cualquier hora' ~ eess_ir_hora
    )
  )

# Checking new categories:
df_stat %>%
  select(eess_ir_hora) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    eess_ir_hora = factor(eess_ir_hora,
                          levels = c('<7-9',
                                     '9->12',
                                     'A cualquier hora'))
  )

# ==== 2. eess_ir_propuso: Do NOT include ====

df_stat <- df_stat %>%
  select(-c(eess_ir_propuso))

# ==== 3. MUTATE: tiempo_total_invertido: eess_ir_demora_min + eess_demora_min + eess_salir_demora_min -> num ====

# Creating the new column:
df_stat <- df_stat %>%
  mutate(
    tiempo_total_invertido = rowSums(pick(eess_ir_demora_min,
                                          eess_demora_min,
                                          eess_salir_demora_min), na.rm = TRUE)
  )

# Checking data-type:
df_stat %>%
  select(tiempo_total_invertido) %>%
  glimpse()

# Visualizing distribution of time:
hist_tiempo_total_invertido <- ggplot(data = df_stat,
                                      aes(x = tiempo_total_invertido)) +
  geom_histogram(binwidth = 10)

# Looks right-skewed with an outlier value of 300 (which is plausible)

# Shapiro-Wilk test:
shapiro.test(df_stat$tiempo_total_invertido) # p-value < 2.2e-16. Confirms non-normal distribution.

# ==== 4. eess_ir_gastadinero: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(eess_ir_gastadinero) %>%
  distinct()

# 'No' and 'No estoy seguro(a)' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    eess_ir_gastadinero = case_when(
      eess_ir_gastadinero %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      eess_ir_gastadinero == 'Si' ~ TRUE,
      eess_ir_gastadinero == NA ~ NA)
  )

# Checking new categories:
df_stat %>%
  select(eess_ir_gastadinero) %>%
  distinct()

# Transformation successful.

# ==== 5. MUTATE: dinero_total_invertido: eess_ir_cuantodinero + eess_salir_cuantodinero -> num ====

# Creating the new column:
df_stat <- df_stat %>%
  mutate(
    dinero_total_invertido = rowSums(pick(eess_ir_cuantodinero,
                                          eess_salir_cuantodinero), na.rm = TRUE)
  )

# Checking data-type:
df_stat %>%
  select(dinero_total_invertido) %>%
  glimpse()

# Visualizing distribution of time:
hist_dinero_total_invertido <- ggplot(data = df_stat,
                                      aes(x = dinero_total_invertido)) +
  geom_histogram()

# Looks right-skewed with an outlier value of >1500 (which is not so plausible)

# Shapiro-Wilk test:
shapiro.test(df_stat$dinero_total_invertido) # p-value < 2.2e-16. Confirms non-normal distribution.

# ==== 6. eess_salir_gastadinero: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(eess_salir_gastadinero) %>%
  distinct()

# 'No' and 'No estoy seguro(a)' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    eess_salir_gastadinero = case_when(
      eess_salir_gastadinero %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      eess_salir_gastadinero == 'Si' ~ TRUE,
      eess_salir_gastadinero == NA ~ NA)
  )

# Checking new categories:
df_stat %>%
  select(eess_salir_gastadinero) %>%
  distinct()

# Transformation successful.

# ==== 7. dinero_deja_ganar: Transform all '0' to NA -> num ====

# Transformation of values:
df_stat <- df_stat %>%
  mutate(
    dinero_deja_ganar = case_when(
      dinero_deja_ganar == 0 ~ NA,
      TRUE ~ dinero_deja_ganar
    )
  )

# Transformation successful.

# Check data-type:
df_stat %>%
  select(dinero_deja_ganar) %>%
  glimpse()

# Visualizing distribution:
hist_dinero_deja_ganar_2 <- ggplot(data = df_stat,
                                   aes(x = dinero_deja_ganar)) +
  geom_histogram(binwidth = 100) # Looks right-skewed.

# Shapiro-Wilk test:
shapiro.test(df_stat$dinero_deja_ganar) # p-value < 2.2e-16. Confirms right-skew.

# ==== 8. tto_afecta_presente: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(tto_afecta_presente) %>%
  distinct()

# Grouping as 'Nada-poco' category:
# - 'No estoy seguro(a)'
# - 'No se han visto afectadas'
# - 'Se han visto muy poco afectadas, mantengo muchas de ellas'
# Grouping as 'Moderado-mucho' category:
# - 'Se han visto moderadamente afectadas, tuve que ajustar mi horario y cambiar de prioridades'
# - 'Se han visto muy afectadas, tuve que suspender algunas'
# - 'Se han visto completamente afectadas, no puedo realizar ninguna'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tto_afecta_presente = case_when(
      tto_afecta_presente %in% c('No estoy seguro(a)',
                                 'No se han visto afectadas',
                                 'Se han visto muy poco afectadas, mantengo muchas de ellas') ~ 'Nada-poco',
      tto_afecta_presente %in% c('Se han visto moderadamente afectadas, tuve que ajustar mi horario y cambiar de prioridades',
                                 'Se han visto muy afectadas, tuve que suspender algunas',
                                 'Se han visto completamente afectadas, no puedo realizar ninguna') ~ 'Moderado-mucho')
  )

# Checking new categories:
df_stat %>%
  select(tto_afecta_presente) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    tto_afecta_presente = factor(tto_afecta_presente,
                          levels = c('Nada-poco',
                                     'Moderado-mucho'))
  )

# ==== 9. tto_afecta_futuro: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(tto_afecta_futuro) %>%
  distinct()

# Grouping as 'Nada-poco' category:
# - 'No estoy seguro(a)'
# - 'No se han visto afectadas'
# - 'Se han visto muy poco afectadas, mantendre muchas de ellas'
# Grouping as 'Moderado-mucho' category:
# - 'Se han visto moderadamente afectadas, tendre que ajustar mi horario y cambiar de prioridades'
# - 'Se han visto muy afectadas, tendre que suspender algunas'
# - 'Se han visto completamente afectadas, no podre realizar ninguna'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tto_afecta_futuro = case_when(
      tto_afecta_futuro %in% c('No estoy seguro(a)',
                               'No se han visto afectadas',
                               'Se han visto muy poco afectadas, mantendre muchas de ellas') ~ 'Nada-poco',
      tto_afecta_futuro %in% c('Se han visto moderadamente afectadas, tendre que ajustar mi horario y cambiar de prioridades',
                               'Se han visto muy afectadas, tendre que suspender algunas',
                               'Se han visto completamente afectadas, no podre realizar ninguna') ~ 'Moderado-mucho')
  )

# Checking new categories:
df_stat %>%
  select(tto_afecta_futuro) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    tto_afecta_futuro = factor(tto_afecta_futuro,
                               levels = c('Nada-poco',
                                          'Moderado-mucho'))
  )

# ==== 10. sospecha_lohanvisto: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(sospecha_lohanvisto) %>%
  distinct()

# 'No' and 'No estoy seguro(a)' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    sospecha_lohanvisto = case_when(
      sospecha_lohanvisto %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      sospecha_lohanvisto == 'Si' ~ TRUE,
      sospecha_lohanvisto == NA ~ NA)
  )

# Checking new categories:
df_stat %>%
  select(sospecha_lohanvisto) %>%
  distinct()

# Transformation successful.

# ==== 11. tto_dificultad: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(tto_dificultad) %>%
  distinct()

# Grouping as 'Facil' category:
# - 'Muy facil'
# - 'Facil'
# - 'Ni facil ni dificil'
# Grouping as 'Dificil' category:
# - 'Dificil'
# - 'Muy dificil'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tto_dificultad = case_when(
      tto_dificultad %in% c('Muy facil',
                            'Facil',
                            'Ni facil ni dificil') ~ 'Facil',
      tto_dificultad %in% c('Dificil',
                            'Muy dificil') ~ 'Dificil')
  )

# Checking new categories:
df_stat %>%
  select(tto_dificultad) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    tto_dificultad = factor(tto_dificultad,
                            levels = c('Facil',
                                       'Dificil'))
  )

# ==== 12. tto_lugar_vdot: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(tto_lugar_vdot) %>%
  distinct()

# 'No' and 'No estoy seguro(a)' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tto_lugar_vdot = case_when(
      tto_lugar_vdot %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      tto_lugar_vdot == 'Si' ~ TRUE,
      tto_lugar_vdot == NA ~ NA)
  )

# Checking new categories:
df_stat %>%
  select(tto_lugar_vdot) %>%
  distinct()

# Transformation successful.