# ==== VARIABLE TRANSFORMATION - TB KNOWLEDGE AND BELIEFS - PLANNING ====

# Objective: Change variables (columns) to a certain type / display to facilitate bivariate analysis.

# Libraries:
library(tidyr)
library(readr)
library(dplyr)
library(ggplot2)

# For tbkb variables:
# 1. tb_es_infecciosa: Transform to dichotomous by correct answer = TRUE -> dich
# 2. tb_tiene_cura: Transform to dichotomous by correct answer = TRUE -> dich
# 3. tb_tratamiento_duracion: Transform to dichotomous by grouping months and correct answer -> dich
# 4. ALL tb_contagio_ columns: Transform to dichotomous by correct answer -> dich
# 5. ALL tb_riesgo_ columns: Transform to dichotomous by correct answer -> dich
# 6. ALL tto_evita_ columns: Transform to dichotomous by correct answer -> dich
# 7. medtrad_ayudan: Transform to dichotomous -> dich
# 8. medtrad_utilizado: Transform to dichotomous -> dich
# 9. DE-select medtrad_recomendado, medtrad_informado, medtrad_interfiere
# 10. tto_exp_general: Specific grouping -> cat + ORDINAL
# 11. tto_mejora: Specific grouping -> cat + ORDINAL
# 12. tto_entiendeimportancia: Specific grouping -> cat + ORDINAL
# 13. efectadv_experimenta: Transform to dichotomous -> dich
# 14. efectadv_afecta: Specific grouping -> cat + ORDINAL
# 15. tto_dejarlo: Specific grouping -> cat + ORDINAL
# 16. ALL cree_ columns: Specific grouping -> cat + ORDINAL
# 17. tb_problemasalud: Transform to dichotomous -> dich

# ==== 1. tb_es_infecciosa: Transform to dichotomous by correct answer = TRUE -> dich ====

# Checking categories:
df_stat %>%
  select(tb_es_infecciosa) %>%
  distinct()

# 'No' and 'No estoy seguro(a)' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tb_es_infecciosa = case_when(
      tb_es_infecciosa %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      tb_es_infecciosa == 'Si' ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(tb_es_infecciosa) %>%
  distinct()

# Transformation successful.

# ==== 2. tb_tiene_cura: Transform to dichotomous by correct answer = TRUE -> dich ====

# Checking categories:
df_stat %>%
  select(tb_tiene_cura) %>%
  distinct()

# 'No' and 'No estoy seguro(a)' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tb_tiene_cura = case_when(
      tb_tiene_cura %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      tb_tiene_cura == 'Si' ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(tb_tiene_cura) %>%
  distinct()

# Transformation successful.

# ==== 3. tb_tratamiento_duracion: Transform to dichotomous by grouping months and correct answer -> dich ====

# Checking categories:
df_stat %>%
  select(tb_tratamiento_duracion) %>%
  distinct()

# 1:5 and 7:12 = FALSE
# 6 = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tb_tratamiento_duracion = case_when(
      tb_tratamiento_duracion %in% c(1:5, 7:12) ~ FALSE,
      tb_tratamiento_duracion == 6 ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(tb_tratamiento_duracion) %>%
  distinct()

# Transformation successful.

# ==== 4. ALL tb_contagio_ columns: Transform to dichotomous by correct answer -> dich ====

# Checking number of columns select with starts_with():
df_stat %>%
  select(starts_with('tb_contagio_')) %>%
  ncol() # 7, correct.

# Checking column names select with starts_with():
df_stat %>%
  select(starts_with('tb_contagio_')) %>%
  colnames()

# Columns which 'No' is correct = TRUE:
var_stat_tbkb_contagio_nocorrect <- c('tb_contagio_manos',
                                      'tb_contagio_cubiertosvasosplatos',
                                      'tb_contagio_ropasabanastoallas',
                                      'tb_contagio_beso',
                                      'tb_contagio_contacto',
                                      'tb_contagio_mosquito')

var_stat_tbkb_contagio_sicorrect <- c('tb_contagio_aire')

# Transformation for columns where 'No' is correct:
df_stat <- df_stat %>%
  mutate(
    across(all_of(var_stat_tbkb_contagio_nocorrect), ~ case_when(
      .x %in% c('Si', 'No estoy seguro(a)') ~ FALSE,
      .x == 'No' ~ TRUE
    ))
  )

# Transformation for columns where 'Si' is correct:
df_stat <- df_stat %>%
  mutate(
    across(all_of(var_stat_tbkb_contagio_sicorrect), ~ case_when(
      .x %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      .x == 'Si' ~ TRUE
    ))
  )

# Transformation successful.

# ==== 5. ALL tb_riesgo_ columns: Transform to dichotomous by correct answer -> dich ====

# Checking number of columns select with starts_with():
df_stat %>%
  select(starts_with('tb_riesgo_')) %>%
  ncol() # 11, correct.

# Checking column names select with starts_with():
df_stat %>%
  select(starts_with('tb_riesgo_')) %>%
  colnames()

# Columns which 'No' is correct = TRUE:
var_stat_tbkb_riesgo_nocorrect <- c('tb_riesgo_comerirregular',
                                      'tb_riesgo_alimentovencido',
                                      'tb_riesgo_invierno',
                                      'tb_riesgo_nolavadomanos')

var_stat_tbkb_riesgo_sicorrect <- c('tb_riesgo_pobreza',
                                    'tb_riesgo_desnutricion',
                                    'tb_riesgo_hacinamiento',
                                    'tb_riesgo_transportepublico',
                                    'tb_riesgo_vih',
                                    'tb_riesgo_fumardrogasoh',
                                    'tb_riesgo_sobrepeso')

# Transformation for columns where 'No' is correct:
df_stat <- df_stat %>%
  mutate(
    across(all_of(var_stat_tbkb_riesgo_nocorrect), ~ case_when(
      .x %in% c('Si', 'No estoy seguro(a)') ~ FALSE,
      .x == 'No' ~ TRUE
    ))
  )

# Transformation for columns where 'Si' is correct:
df_stat <- df_stat %>%
  mutate(
    across(all_of(var_stat_tbkb_riesgo_sicorrect), ~ case_when(
      .x %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      .x == 'Si' ~ TRUE
    ))
  )

# Transformation successful.

# ==== 6. ALL tto_evita_ columns: Transform to dichotomous by correct answer -> dich ====

# Checking number of columns select with starts_with():
df_stat %>%
  select(starts_with('tto_evita_')) %>%
  ncol() # 5, correct.

# Transformation for columns where 'No' is correct:
df_stat <- df_stat %>%
  mutate(
    across(all_of(starts_with('tto_evita_')), ~ case_when(
      .x %in% c('No', 'No estoy seguro(a)') ~ FALSE,
      .x == 'Si' ~ TRUE
    ))
  )

# Transformation successful.

# ==== 7. medtrad_ayudan: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(medtrad_ayudan) %>%
  distinct()

# 'No, solo confio en los medicamentos medicos' and 'No estoy seguro(a)' = FALSE
# 'Si, en combinacion con los medicamentos medicos' and 'Si, por si solos pueden ayudar a curar la tuberculosis' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    medtrad_ayudan = case_when(
      medtrad_ayudan %in% c('No, solo confio en los medicamentos medicos',
                            'No estoy seguro(a)') ~ FALSE,
      medtrad_ayudan %in% c('Si, en combinacion con los medicamentos medicos',
                            'Si, por si solos pueden ayudar a curar la tuberculosis') ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(medtrad_ayudan) %>%
  distinct()

# Transformation successful.

# ==== 8. medtrad_utilizado: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(medtrad_utilizado) %>%
  distinct()

# 'No' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    medtrad_utilizado = case_when(
      medtrad_utilizado == 'No' ~ FALSE,
      medtrad_utilizado == 'Si' ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(medtrad_utilizado) %>%
  distinct()

# Transformation successful.

# ==== 9. DE-select medtrad_recomendado, medtrad_informado, medtrad_interfiere ====

# De-selecting:
df_stat <- df_stat %>%
  select(-c(medtrad_recomendado,
            medtrad_informado,
            medtrad_interfiere))

# Checking number of medtrad_ columns:
df_stat %>%
  select(starts_with('medtrad_')) %>%
  ncol() # 2, correct.

# ==== 10. tto_exp_general: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(tto_exp_general) %>%
  distinct()

# Grouping as 'Mala-regular' category:
# - 'Muy mala'
# - 'Mala'
# - 'Regular'
# Grouping as 'Buena' category:
# - 'Buena'
# - 'Muy buena'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tto_exp_general = case_when(
      tto_exp_general %in% c('Muy mala',
                             'Mala',
                             'Regular') ~ 'Mala-regular',
      tto_exp_general %in% c('Buena',
                             'Muy buena') ~ 'Buena'
    )
  )

# Checking new categories:
df_stat %>%
  select(tto_exp_general) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    tto_exp_general = factor(tto_exp_general,
                             levels = c('Mala-regular',
                                        'Buena'))
  )

# ==== 11. tto_mejora: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(tto_mejora) %>%
  distinct()

# Grouping as 'Desacuerdo' category:
# - 'Totalmente en desacuerdo'
# - 'En desacuerdo'
# - 'Ni de acuerdo ni en desacuerdo'
# Grouping as 'De acuerdo' category:
# - 'De acuerdo'
# - 'Totalmente de acuerdo'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tto_mejora = case_when(
      tto_mejora %in% c('Totalmente en desacuerdo',
                        'En desacuerdo',
                        'Ni de acuerdo ni en desacuerdo') ~ 'Desacuerdo',
      tto_mejora %in% c('De acuerdo',
                        'Totalmente de acuerdo') ~ 'De acuerdo'
    )
  )

# Checking new categories:
df_stat %>%
  select(tto_mejora) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    tto_mejora = factor(tto_mejora,
                        levels = c('Desacuerdo',
                                   'De acuerdo'))
  )

# ==== 12. tto_entiendeimportancia: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(tto_entiendeimportancia) %>%
  distinct()

# Grouping as 'Desacuerdo' category:
# - 'Totalmente en desacuerdo'
# - 'En desacuerdo'
# - 'Ni de acuerdo ni en desacuerdo'
# Grouping as 'De acuerdo' category:
# - 'De acuerdo'
# - 'Totalmente de acuerdo'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tto_entiendeimportancia = case_when(
      tto_entiendeimportancia %in% c('Totalmente en desacuerdo',
                                     'En desacuerdo',
                                     'Ni de acuerdo ni en desacuerdo') ~ 'Desacuerdo',
      tto_entiendeimportancia %in% c('De acuerdo',
                                     'Totalmente de acuerdo') ~ 'De acuerdo'
    )
  )

# Checking new categories:
df_stat %>%
  select(tto_entiendeimportancia) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    tto_entiendeimportancia = factor(tto_mejora,
                                     levels = c('Desacuerdo',
                                                'De acuerdo'))
  )

# ==== 13. efectadv_experimenta: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(efectadv_experimenta) %>%
  distinct()

# 'No' and 'No estoy seguro(a)' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    efectadv_experimenta = case_when(
      efectadv_experimenta %in% c('No',
                                  'No estoy seguro(a)') ~ FALSE,
      efectadv_experimenta == 'Si' ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(efectadv_experimenta) %>%
  distinct()

# Transformation successful.

# ==== 14. efectadv_afecta: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(efectadv_afecta) %>%
  distinct()

# Grouping as 'Nada-poco' category:
# - 'No me afectan'
# - 'Me afectan un poco'
# - 'Me afectan moderadamente'
# Grouping as 'Mucho' category:
# - 'Me afectan mucho'
# - 'Me afecta muchisimo'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    efectadv_afecta = case_when(
      efectadv_afecta %in% c('No me afectan',
                             'Me afectan un poco',
                             'Me afectan moderadamente') ~ 'Nada-poco',
      efectadv_afecta %in% c('Me afectan mucho',
                             'Me afecta muchisimo') ~ 'Mucho'
    )
  )

# Checking new categories:
df_stat %>%
  select(efectadv_afecta) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    efectadv_afecta = factor(efectadv_afecta,
                             levels = c('Nada-poco',
                                        'Mucho'))
  )

# ==== 15. tto_dejarlo: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(tto_dejarlo) %>%
  distinct()

# Grouping as 'Desacuerdo' category:
# - 'Totalmente en desacuerdo'
# - 'En desacuerdo'
# - 'Ni de acuerdo ni en desacuerdo'
# Grouping as 'De acuerdo' category:
# - 'De acuerdo'
# - 'Totalmente de acuerdo'

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tto_dejarlo = case_when(
      tto_dejarlo %in% c('Totalmente en desacuerdo',
                         'En desacuerdo',
                         'Ni de acuerdo ni en desacuerdo') ~ 'Desacuerdo',
      tto_dejarlo %in% c('De acuerdo',
                         'Totalmente de acuerdo') ~ 'De acuerdo'
    )
  )

# Checking new categories:
df_stat %>%
  select(tto_dejarlo) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    tto_dejarlo = factor(tto_dejarlo,
                         levels = c('Desacuerdo',
                                    'De acuerdo'))
  )

# ==== 16. ALL cree_ columns: Specific grouping -> cat + ORDINAL ====

# Checking number of columns select with starts_with():
df_stat %>%
  select(starts_with('cree_')) %>%
  ncol() # 3, correct.

# Transformation:
df_stat <- df_stat %>%
  mutate(
    across(starts_with('cree_'), ~ case_when(
      .x %in% c('Muy baja',
                'Baja',
                'Ni baja ni alta') ~ 'Baja',
      .x %in% c('Alta',
                'Muy alta') ~ 'Alta'
    ))
  )

# ==== 17. tb_problemasalud: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(tb_problemasalud) %>%
  distinct()

# 'No' and 'No estoy seguro(a)' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tb_problemasalud = case_when(
      tb_problemasalud %in% c('No',
                              'No estoy seguro(a)') ~ FALSE,
      tb_problemasalud == 'Si' ~ TRUE
    )
  )

# Checking new categories:
df_stat %>%
  select(tb_problemasalud) %>%
  distinct()

# Transformation successful.