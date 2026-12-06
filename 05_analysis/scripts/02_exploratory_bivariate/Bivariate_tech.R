# ==== BIVARIATE ANALYSIS - Technology access vs. vDOT_gustaria ==== 

# Libraries:
library(dplyr)
library(tidyr)
library(gtsummary)
library(officer)
library(flextable)

# Grouping dichotomous variables:
var_stat_tech_dich <- c('tlf_acceso',
                        'tlf_internet_acceso',
                        'tlf_internet_sininter',
                        'tlf_video_acceso',
                        'tlf_video_sabe',
                        'tlf_app_acceso',
                        'tlf_noacceso')

# Grouping categorical NON-ordinal variables:
var_stat_tech_cat <- c('tlf_plan',
                       'tlf_internet_comoconecta')

# Creating the table:
bv_tech_vdot_gustaria <- df_stat %>%
  select(tlf_acceso,
         tlf_internet_acceso,
         tlf_plan,
         tlf_internet_comoconecta,
         tlf_internet_sininter,
         tlf_video_acceso,
         tlf_video_sabe,
         tlf_video_fr,
         tlf_app_acceso,
         tlf_noacceso,
         tlf_acceso_futuro,
         vdot_gustaria) %>%
  tbl_summary(
    by = vdot_gustaria,
    missing = 'no',
    type = list(
      all_of(var_stat_tech_dich) ~ 'dichotomous'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      tlf_acceso ~ 'Tiene acceso a un telefono celular con servicio activo?',
      tlf_internet_acceso ~ 'Telefono tiene acceso a internet',
      tlf_plan ~ 'Tipo de plan de acceso a internet',
      tlf_internet_comoconecta ~ 'Metodo de conexion a internet mas frecuente',
      tlf_internet_sininter ~ 'Telefono celular se ha quedado sin acceso a internet en ultimos 6 meses',
      tlf_video_acceso ~ 'Telefono celular tiene la capacidad de grabar y enviar videos',
      tlf_video_sabe ~ 'Sabe grabar y enviar videos con telefono celular',
      tlf_video_fr ~ 'Frecuencia con la que graba y envia videos con telefono celular',
      tlf_app_acceso ~ 'Telefono celular tiene la capacidad de descargar apps',
      tlf_noacceso ~ 'Ha dejado de tener acceso a telefono celular en los ultimos 6 meses',
      tlf_acceso_futuro ~ 'Probabilidad de tener un telefono celular capaz de navegar por internet, grabar y enviar videos e instalar apps en los siguientes 6 meses'),
    digits = list( 
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_tech_dich) ~ TRUE),
    sort = list(all_of(var_stat_tech_cat) ~ 'frequency')
                
  ) %>%
  add_p()

# Exporting bv_tech_vdot_gustaria:
bv_tech_vdot_gustaria_export <- bv_tech_vdot_gustaria %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_tech_vdot_gustaria_export, path = "06_results/tables/bv_tech_vdot_gustaria_export.docx")

# ==== BIVARIATE ANALYSIS - Technology access vs. vDOT_cura ==== 

# Creating the table:
bv_tech_vdot_cura <- df_stat %>%
  select(tlf_acceso,
         tlf_internet_acceso,
         tlf_plan,
         tlf_internet_comoconecta,
         tlf_internet_sininter,
         tlf_video_acceso,
         tlf_video_sabe,
         tlf_video_fr,
         tlf_app_acceso,
         tlf_noacceso,
         tlf_acceso_futuro,
         vdot_cura) %>%
  tbl_summary(
    by = vdot_cura,
    missing = 'no',
    type = list(
      all_of(var_stat_tech_dich) ~ 'dichotomous'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      tlf_acceso ~ 'Tiene acceso a un telefono celular con servicio activo?',
      tlf_internet_acceso ~ 'Telefono tiene acceso a internet',
      tlf_plan ~ 'Tipo de plan de acceso a internet',
      tlf_internet_comoconecta ~ 'Metodo de conexion a internet mas frecuente',
      tlf_internet_sininter ~ 'Telefono celular se ha quedado sin acceso a internet en ultimos 6 meses',
      tlf_video_acceso ~ 'Telefono celular tiene la capacidad de grabar y enviar videos',
      tlf_video_sabe ~ 'Sabe grabar y enviar videos con telefono celular',
      tlf_video_fr ~ 'Frecuencia con la que graba y envia videos con telefono celular',
      tlf_app_acceso ~ 'Telefono celular tiene la capacidad de descargar apps',
      tlf_noacceso ~ 'Ha dejado de tener acceso a telefono celular en los ultimos 6 meses',
      tlf_acceso_futuro ~ 'Probabilidad de tener un telefono celular capaz de navegar por internet, grabar y enviar videos e instalar apps en los siguientes 6 meses'),
    digits = list( 
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_tech_dich) ~ TRUE),
    sort = list(all_of(var_stat_tech_cat) ~ 'frequency')
  ) %>%
  add_p()

# Exporting bv_tech_vdot_cura:
bv_tech_vdot_cura_export <- bv_tech_vdot_cura %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_tech_vdot_cura_export, path = "06_results/tables/bv_tech_vdot_cura_export.docx")

# ==== BIVARIATE ANALYSIS - Technology access vs. vDOT_dispuesto ==== 

# Creating the table:
bv_tech_vdot_dispuesto <- df_stat %>%
  select(tlf_acceso,
         tlf_internet_acceso,
         tlf_plan,
         tlf_internet_comoconecta,
         tlf_internet_sininter,
         tlf_video_acceso,
         tlf_video_sabe,
         tlf_video_fr,
         tlf_app_acceso,
         tlf_noacceso,
         tlf_acceso_futuro,
         vdot_dispuesto) %>%
  tbl_summary(
    by = vdot_dispuesto,
    missing = 'no',
    type = list(
      all_of(var_stat_tech_dich) ~ 'dichotomous'),
    statistic = list(
      all_categorical() ~ '{n} ({p})',
      all_dichotomous() ~ '{n} ({p})'),
    label = list( 
      tlf_acceso ~ 'Tiene acceso a un telefono celular con servicio activo',
      tlf_internet_acceso ~ 'Telefono tiene acceso a internet',
      tlf_plan ~ 'Tipo de plan de acceso a internet',
      tlf_internet_comoconecta ~ 'Metodo de conexion a internet mas frecuente',
      tlf_internet_sininter ~ 'Telefono celular se ha quedado sin acceso a internet en ultimos 6 meses',
      tlf_video_acceso ~ 'Telefono celular tiene la capacidad de grabar y enviar videos',
      tlf_video_sabe ~ 'Sabe grabar y enviar videos con telefono celular',
      tlf_video_fr ~ 'Frecuencia con la que graba y envia videos con telefono celular',
      tlf_app_acceso ~ 'Telefono celular tiene la capacidad de descargar apps',
      tlf_noacceso ~ 'Ha dejado de tener acceso a telefono celular en los ultimos 6 meses',
      tlf_acceso_futuro ~ 'Probabilidad de tener un telefono celular capaz de navegar por internet, grabar y enviar videos e instalar apps en los siguientes 6 meses'),
    digits = list( 
      all_categorical() ~ 1,
      all_dichotomous() ~ 1),
    value = list(all_of(var_stat_tech_dich) ~ TRUE),
    sort = list(all_of(var_stat_tech_cat) ~ 'frequency')
  ) %>%
  add_p()

# Exporting bv_tech_vdot_dispuesto:
bv_tech_vdot_dispuesto_export <- bv_tech_vdot_dispuesto %>%
  as_flex_table() %>%
  font(font = 'Times New Roman', part = 'all') %>%
  fontsize(size = 10, part = 'all') %>%
  add_footer_lines('Para las variables categóricas, el porcentaje se presenta entre paréntesis; el denominador total varia ligeramente por data faltante.') %>% 
  autofit()

save_as_docx(bv_tech_vdot_dispuesto_export, path = "06_results/tables/bv_tech_vdot_dispuesto.docx")
