# ==== VARIABLE TRANSFORMATION - DEMOGRAPHY - PLANNING ====

# Objective: Change variables (columns) to a certain type / display to facilitate bivariate analysis.

# All transformations will be saved in a new dataframe named 'df_stat'.
df_stat <- df_clean

# Libraries:
library(tidyr)
library(readr)
library(dplyr)
library(ggplot2)

# For demog variables:
# 1. etnia: Group least frequent categories -> cat
# 2. estado_civil: Group least frequency categories -> cat
# 3. nivel_educacion: Specific grouping -> cat + ORDINAL
# 4. ocupacion: Specific grouping -> cat
# 5. estudiante: Transform to dichotomous -> dich
# 6. All of comorbilitades: Transform to dichotomous -> dich
# 7. oh_fr_consumo: Specific grouping -> cat + ORDINAL
# 8. oh_cant_consumo: Specific grouping -> cat + ORDINAL
# 9. fumar_fr: Specific grouping -> cat + ORDINAL
# 10. drogas: Transform to dichotomous -> dich
# 11. tto_mes -> cat + ORDINAL
# 12. tto_irregular: Transform to dichotomous -> dich
# 13. tto_sensible_conf: Transform to dichotomous -> dich
# 14. vih: Transform to dichotomous -> dich
# 15. jurisdiccion column creation

# ==== 1. etnia: Group least frequent categories -> cat ====

# Checking categories:
df_stat %>%
  select(etnia) %>%
  distinct()

# Grouping as 'Otra' category:
# - Aimara
# - Perteneciente a otro pueblo indigena
# - Nativo de la amazonia
# - Asiatico

# Grouping:
df_stat <- df_stat %>%
  mutate(
    etnia = case_when(
      etnia %in% c('Aimara', 
                   'Perteneciente a otro pueblo indigena',
                   'Nativo de la amazonia',
                   'Asiatico') ~ 'Otra',
      TRUE ~ etnia
    )
  )

# Checking new categories:
df_stat %>%
  select(etnia) %>%
  distinct()

# Transformation successful.

# ==== 2. estado_civil: Group least frequency categories -> cat ====

# Checking categories:
df_stat %>%
  select(estado_civil) %>%
  distinct()

# Grouping as 'Otro' category:
# - Divorciado(a)
# - Viudo(a)

# Grouping:
df_stat <- df_stat %>%
  mutate(
    estado_civil = case_when(
      estado_civil %in% c('Divorciado(a)',
                          'Viudo(a)') ~ 'Otro',
      TRUE ~ estado_civil
    )
  )

# Checking new categories:
df_stat %>%
  select(estado_civil) %>%
  distinct()

# Transformation successful.

# ==== 3. nivel_educacion: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(nivel_educacion) %>%
  distinct()

# Grouping as 'Primaria' category:
# - Primaria incompleta
# - Primaria completa
# Grouping as 'Secundaria' category:
# - Secundaria incompleta
# - Secundaria completa
# Grouping as 'Superior tecnica' category:
# - Superior tecnica incompleta
# - Superior tecnica completa
# Grouping as 'Superior universitaria' category:
# - Superior universitaria incompleta
# - Superior universitaria completa
# - Maestria o Doctorado

# Grouping:
df_stat <- df_stat %>%
  mutate(
    nivel_educacion = case_when(
      nivel_educacion %in% c('Primaria incompleta',
                             'Primaria completa') ~ 'Primaria',
      nivel_educacion %in% c('Secundaria incompleta',
                             'Secundaria completa') ~ 'Secundaria',
      nivel_educacion %in% c('Superior tecnica incompleta',
                             'Superior tecnica completa') ~ 'Superior tecnica',
      nivel_educacion %in% c('Superior universitaria incompleta',
                             'Superior universitaria completa',
                             'Maestria o Doctorado') ~ 'Superior universitaria',
      TRUE ~ nivel_educacion
    )
  )

# Checking new categories:
df_stat %>%
  select(nivel_educacion) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    nivel_educacion = factor(nivel_educacion,
                             levels = c('Primaria',
                                        'Secundaria',
                                        'Superior tecnica',
                                        'Superior universitaria'))
  )

# ==== 4. ocupacion: Specific grouping -> cat ====

# Checking categories:
df_stat %>%
  select(ocupacion) %>%
  distinct()

# Grouping as 'Independiente' category:
# - Independiente de tiempo parcial
# - Independiente de tiempo completo
# Grouping as 'Empleado' category:
# - Empleado de tiempo parcial
# - Empleado de tiempo completo
# Grouping as 'Se dedica solo a su casa' category:
# - Me dedico solo a mi casa
# - Voluntario(a) (trabajo sin recibir salario)

# Grouping:
df_stat <- df_stat %>%
  mutate(
    ocupacion = case_when(
      ocupacion %in% c('Independiente de tiempo parcial',
                       'Independiente de tiempo completo') ~ 'Independiente',
      ocupacion %in% c('Empleado de tiempo parcial',
                       'Empleado de tiempo completo') ~ 'Empleado',
      ocupacion %in% c('Me dedico solo a mi casa',
                       'Voluntario(a) (trabajo sin recibir salario)') ~ 'Se dedica solo a su casa',
      TRUE ~ ocupacion
    )
  )

# Checking new categories:
df_stat %>%
  select(ocupacion) %>%
  distinct()

# Transformation successful.

# ==== 5. estudiante: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(estudiante) %>%
  distinct()

# 'No' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    estudiante = case_when(
      estudiante == 'No' ~ FALSE,
      estudiante == 'Si' ~ TRUE,
      estudiante == NA ~ NA)
  )

# Checking new categories:
df_stat %>%
  select(estudiante) %>%
  distinct()

# Transformation successful.

# ==== 6. All of comorbilitades: Transform to dichotomous -> dich ====

# Creating a variable of all comorbilidades columns as string:
var_demog_comorbilidades <- c('diabetes',
                              'enf_pulmonar',
                              'enf_cardiovascular',
                              'dislipidemia',
                              'enf_hepatica',
                              'enf_renal',
                              'neoplasia',
                              'enf_psiquiatrica')

# Checking categories for each column with a for-loop:
for(i in var_demog_comorbilidades) {
  df_stat %>%
    select(all_of(i)) %>%
    distinct() %>%
    print()
}

# 'No' and 'No estoy seguro(a)' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(across(all_of(var_demog_comorbilidades), ~ case_when(
    .x %in% c('No',
              'No estoy seguro(a)') ~ FALSE,
    .x == 'Si' ~ TRUE,
    .x == NA ~ NA
  )))

# Checking new categories:
for(i in var_demog_comorbilidades) {
  df_stat %>%
    select(all_of(i)) %>%
    distinct() %>%
    print()
}

# Transformation successful.

# ==== 7. oh_fr_consumo: Specific grouping -> cat + ORDINAL ====

# Checking categories:
df_stat %>%
  select(oh_fr_consumo) %>%
  distinct()

# Grouping as 'Mas de 2 veces por semana' category:
# - 2 a 3 veces por semana
# - 4 o mas veces por semana

# Grouping:
df_stat <- df_stat %>%
  mutate(
    oh_fr_consumo = case_when(
      oh_fr_consumo %in% c('2 a 3 veces por semana',
                           '4 o mas veces por semana') ~ 'Mas de 2 veces por semana',
      TRUE ~ oh_fr_consumo)
  )

# Checking new categories:
df_stat %>%
  select(oh_fr_consumo) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    oh_fr_consumo = factor(oh_fr_consumo,
                           levels = c('Nunca',
                                      'Mensualmente o menos',
                                      '2 a 4 veces al mes',
                                      'Mas de 2 veces por semana'))
  )

# ==== 8. oh_cant_consumo: Specific grouping -> cat + ORDINAL ==== 

# Checking categories:
df_stat %>%
  select(oh_cant_consumo) %>%
  distinct()

# Grouping as '4 o mas' category:
# - 5 o 6
# - 7 a 9
# - 10 o mas

# Grouping:
df_stat <- df_stat %>%
  mutate(
    oh_cant_consumo = case_when(
      oh_cant_consumo %in% c('5 o 6',
                             '7 a 9',
                             '10 o mas') ~ '4 o mas',
      TRUE ~ oh_cant_consumo)
  )

# Checking new categories:
df_stat %>%
  select(oh_cant_consumo) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    oh_cant_consumo = factor(oh_cant_consumo,
                             levels = c('Ninguna',
                                        '1 o 2',
                                        '3 o 4',
                                        '4 o mas'))
  )

# ==== 9. fumar_fr: Specific grouping -> cat + ORDINAL ==== 

# Checking categories:
df_stat %>%
  select(fumar_fr) %>%
  distinct()

# Grouping as 'Diariamente' category:
# - Diariamente (1 a 10 cigarrillos al dia)
# - Diariamente (11 a 20 cigarrillos al dia)

# Grouping:
df_stat <- df_stat %>%
  mutate(
    fumar_fr = case_when(
      fumar_fr %in% c('Diariamente (1 a 10 cigarrillos al dia)',
                      'Diariamente (11 a 20 cigarrillos al dia)') ~ 'Diariamente',
      TRUE ~ fumar_fr)
  )

# Checking new categories:
df_stat %>%
  select(fumar_fr) %>%
  distinct()

# Transformation successful.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    fumar_fr = factor(fumar_fr,
                      levels = c('Nunca',
                                 'Ocasionalmente (menos de una vez al dia)',
                                 'Diariamente'))
  )

# ==== 10. drogas: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(drogas) %>%
  distinct()

# 'No' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    drogas = case_when(
      drogas == 'No' ~ FALSE,
      drogas == 'Si' ~ TRUE,
      drogas == NA ~ NA)
  )

# Checking new categories:
df_stat %>%
  select(drogas) %>%
  distinct()

# Transformation successful.

# ==== 11. tto_mes -> cat + ORDINAL ==== 

# Checking new categories:
df_stat %>%
  select(tto_mes) %>%
  distinct()

# Checking data-type (only because options are numbers):
df_stat %>%
  select(tto_mes) %>%
  glimpse() # Is numeric-type.

# Factorization because of ordinal:
df_stat <- df_stat %>%
  mutate(
    tto_mes = factor(tto_mes,
                     levels = c(1, 2, 3, 4, 5, 6))
  )

# ==== 12. tto_irregular: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(tto_irregular) %>%
  distinct()

# 'No' and 'No es seguro' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tto_irregular = case_when(
      tto_irregular %in% c('No', 'No es seguro') ~ FALSE,
      tto_irregular == 'Si' ~ TRUE,
      tto_irregular == NA ~ NA)
  )

# Checking new categories:
df_stat %>%
  select(tto_irregular) %>%
  distinct()

# Transformation successful.

# ==== 13. tto_sensible_conf: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(tto_sensible_conf) %>%
  distinct()

# 'No' = FALSE
# 'Si' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    tto_sensible_conf = case_when(
      tto_sensible_conf == 'No' ~ FALSE,
      tto_sensible_conf == 'Si' ~ TRUE,
      tto_sensible_conf == NA ~ NA)
  )

# Checking new categories:
df_stat %>%
  select(tto_sensible_conf) %>%
  distinct()

# Transformation successful.

# ==== 14. vih: Transform to dichotomous -> dich ====

# Checking categories:
df_stat %>%
  select(vih) %>%
  distinct()

# 'Negativo' and 'Estatus no definido a la fecha' = FALSE
# 'Positivo' = TRUE

# Grouping:
df_stat <- df_stat %>%
  mutate(
    vih = case_when(
      vih %in% c('Negativo',
                 'Estatus no definido a la fecha') ~ FALSE,
      vih == 'Positivo' ~ TRUE,
      vih == NA ~ NA)
  )

# Checking new categories:
df_stat %>%
  select(vih) %>%
  distinct()

# Transformation successful.

# ==== 15. jurisdiccion column creation ====

# Checking categories
df_stat %>%
  select(codigo_EESS) %>%
  distinct()

df_stat <- df_stat %>%
  mutate(jurisdiccion = case_when(startsWith(codigo_EESS, 'S') ~ 'Lima Sur',
                                  startsWith(codigo_EESS, 'C') ~ 'Lima Centro',
                                  startsWith(codigo_EESS, 'N') ~ 'Lima Norte',
                                  startsWith(codigo_EESS, 'K') ~ 'Callao',
                                  startsWith(codigo_EESS, 'E') ~ 'Lima Este',
                                  TRUE ~ NA_character_))

# Checking new column:
df_stat %>%
  select(jurisdiccion) %>%
  distinct()

# ==== Extra: ID column fix ====

# Overwrite the 'id' column with a clean sequence from 1 to 473
df_stat <- df_stat %>%
  mutate(id = row_number())

# ==== Creating a Table for Data Visualization after Transformation ====

# Libraries:
library(gtsummary)
library(flextable)
library(officer)

# Listing all dichotomous variables after transformation:
var_stat_demog_dich <- c('estudiante',
                         'diabetes',
                         'enf_pulmonar',
                         'enf_cardiovascular',
                         'dislipidemia',
                         'enf_hepatica',
                         'enf_renal',
                         'neoplasia',
                         'enf_psiquiatrica',
                         'drogas',
                         'tto_irregular',
                         'tto_sensible_conf',
                         'vih')

# Listing all categorical NON-ordinal variables after transformation:
var_stat_demog_cat <- c('sexo',
                        'etnia',
                        'estado_civil',
                        'ocupacion',
                        'jurisdiccion')

# Style:
theme_gtsummary_journal(journal = 'nejm')

# Creation of table 'tab_stat_demog'
tab_stat_demog <- df_stat %>%
  select(edad,
         sexo,
         etnia,
         estado_civil,
         nivel_educacion,
         ocupacion,
         estudiante,
         ingreso_mens_familiar,
         jurisdiccion,
         diabetes,
         enf_pulmonar,
         enf_cardiovascular,
         dislipidemia,
         enf_hepatica,
         enf_renal,
         neoplasia,
         enf_psiquiatrica,
         oh_fr_consumo,
         oh_cant_consumo,
         fumar_fr,
         drogas,
         tto_mes,
         tto_irregular,
         tto_sensible_conf,
         vih) %>%
  tbl_summary(missing = 'no',
              type = list(
                edad ~ 'continuous',
                ingreso_mens_familiar ~ 'continuous',
                all_of(var_stat_demog_dich) ~ 'dichotomous',
                all_of(var_stat_demog_cat) ~ 'categorical'),
              statistic = list(
                all_categorical() ~ '{n} ({p})',
                all_continuous() ~ '{median} [{p25}, {p75}]',
                all_dichotomous() ~ '{n} ({p})'),
              label = list( 
                edad ~ 'Edad (anos)',
                sexo ~ 'Sexo',
                etnia ~ 'Etnia autodescrita',
                estado_civil ~ 'Estado civil',
                nivel_educacion ~ 'Nivel de educacion mas alto alcanzado',
                ocupacion ~ 'Ocupacion',
                estudiante ~ 'Estudia actualmente',
                ingreso_mens_familiar ~ 'Ingreso familiar mensual (Soles)',
                jurisdiccion ~ 'Jurisdiccion',
                diabetes ~ 'Diabetes',
                enf_pulmonar ~ 'Enfermedad pulmonar',
                enf_cardiovascular ~ 'Enfermedad cardiovascular',
                dislipidemia ~ 'Dislipidemia',
                enf_hepatica ~ 'Enfermedad hepatica',
                enf_renal ~ 'Enfermedad renal',
                neoplasia ~ 'Cancer o neoplasia',
                enf_psiquiatrica ~ 'Enfermedad psiquiatrica',
                oh_fr_consumo ~ 'Consumo de alcohol',
                oh_cant_consumo ~ 'Consumo de alcohol en un dia tipico que bebe (numero de "vasos")',
                fumar_fr ~ 'Habito de fumar actualmente',
                drogas ~ 'Uso de drogas o sustancias ilegales en los ultimos 6 meses',
                tto_mes ~ 'Mes de tratamiento anti-tuberculosis',
                tto_irregular ~ 'Paciente "irregular al tratamiento"',
                tto_sensible_conf ~ 'Confirmacion microbiologica de tuberculosis sensible',
                vih ~ 'Diagnostico de infeccion por VIH'),
              digits = list( 
                all_continuous() ~ 1,
                all_categorical() ~ 1,
                all_dichotomous() ~ 1),
              value = list(all_of(var_stat_demog_dich) ~ TRUE),
              sort = list(all_of(var_stat_demog_cat) ~ 'frequency', 
                          all_dichotomous() ~ 'frequency') 
  ) %>%
  modify_header(label = '**Caracteristicas**') %>%
  modify_header(stat_0 = '**Frecuencia (N = {n})**') %>%  
  modify_footnote(all_stat_cols() ~ 'Mediana [Q1, Q3]; n(%)')

# Exporting tab_stat_demog:
tab_stat_demog_export <- tab_stat_demog %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  bg(part = 'header', bg = '#EFEFEF') %>%
  add_footer_lines('Denominador total varia ligeramente por data faltante') %>% 
  add_footer_lines('Para las variables categoricas, el porcentaje se presenta entre parentesis') %>%
  autofit()

save_as_docx(tab_stat_demog_export, path = "06_results/tables/tab_stat_demog_export.docx")