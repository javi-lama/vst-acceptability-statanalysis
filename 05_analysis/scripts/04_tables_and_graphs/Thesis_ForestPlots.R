# ==============================================================================
# FOREST PLOTS — DETERMINANTES DE LA ACEPTABILIDAD DE LA vDOT (TESIS)
# Estudio de aceptabilidad de la vDOT | Lima, Perú | N = 473
# ------------------------------------------------------------------------------
# Dos gráficos tipo forest plot (estilo IDWeek, en español académico) que
# muestran la magnitud (aPR) y dirección de los determinantes SIGNIFICATIVOS
# de los DOS modelos multivariables finales:
#
#   1. vdot_dispuesto  -> "Disposición al cumplimiento de la vDOT"
#                         (objeto: mv_vdot_dispuesto_final)
#   2. vdot_gustaria   -> "Aceptabilidad de uso de la vDOT"
#                         (objeto: mv_vdot_gustaria_final)
#
# Los valores se EXTRAEN DINÁMICAMENTE de los modelos finales con el mismo
# método de error estándar robusto por conglomerados (Liang-Zeger / HC1,
# clúster = codigo_EESS) empleado en los scripts de la Fase 3, por lo que las
# cifras coinciden con las tablas MV_*_FINAL.docx.
#
# Cada modelo se grafica con eje X LINEAL y LOGARÍTMICO (log2) -> 4 figuras.
#
# REQUISITO: ejecutar primero el pipeline de análisis (05_analysis/run_all_master.R) para que
# existan en el entorno: df_bivar, mv_vdot_dispuesto_final, mv_vdot_gustaria_final.
# ==============================================================================

# ==== LIBRERÍAS ===============================================================
library(ggplot2)
library(dplyr)
# Se usan también, vía ::, sandwich, lmtest, broom y stats (cargados por el pipeline).

# ==== (RE)CONSTRUCCIÓN DE LOS MODELOS — EVITAR OBJETOS OBSOLETOS ==============
# Si la sesión de R conserva modelos VIEJOS (de una corrida anterior), las
# figuras saldrían con determinantes/valores incorrectos aunque solo se hayan
# cambiado etiquetas. Para garantizar que las figuras SIEMPRE reflejen los
# modelos finales actuales, este script reconstruye los modelos desde el
# pipeline corregido (Fase 0-3) antes de graficar.
#
#   REBUILD_MODELS <- TRUE   -> reconstruye siempre (recomendado).
#   REBUILD_MODELS <- FALSE  -> usa los modelos ya presentes en la sesión
#                               (iteración rápida solo de etiquetas).
#
# Nota: reconstruir tarda ~1 min y regenera MV_*_FINAL.docx (mismas tablas
# correctas). Requiere ejecutar con el directorio de trabajo en la RAÍZ del
# proyecto (la carpeta que contiene "05_analysis/").
# No se usa 05_analysis/run_all_master.R porque su quit(status=1) cerraría la sesión de RStudio.
REBUILD_MODELS <- TRUE

.pipeline <- c(
  "05_analysis/scripts/01_data_transformation/Dataframe_Cleaning_Organization.R",
  "05_analysis/scripts/01_data_transformation/Variable_Transformation_demog_PATCHED.R",
  "05_analysis/scripts/01_data_transformation/Variable_Transformation_tbkb.R",
  "05_analysis/scripts/01_data_transformation/Variable_Transformation_barfac.R",
  "05_analysis/scripts/01_data_transformation/Variable_Transformation_tech.R",
  "05_analysis/scripts/01_data_transformation/Variable_Transformation_stigma.R",
  "05_analysis/scripts/01_data_transformation/Variable_Transformation_vdot.R",
  "05_analysis/scripts/03_multivariable_analysis/Phase0_N_Forensic_Audit.R",
  "05_analysis/scripts/03_multivariable_analysis/Phase1_df_bivar_Corrected_PATCHED.R",
  "05_analysis/scripts/03_multivariable_analysis/Phase2_EPV_Preflight.R",
  "05_analysis/scripts/03_multivariable_analysis/Phase3_MV_vdot_gustaria_FINAL.R",
  "05_analysis/scripts/03_multivariable_analysis/Phase3_MV_vdot_dispuesto_FINAL.R"
)

.req_objs <- c("df_bivar", "mv_vdot_dispuesto_final", "mv_vdot_gustaria_final")

if (REBUILD_MODELS || !all(vapply(.req_objs, exists, logical(1)))) {
  if (!all(file.exists(.pipeline))) {
    stop("No se encuentran los scripts del pipeline. Ejecute este script con el ",
         "directorio de trabajo en la RAÍZ del proyecto (la carpeta que contiene ",
         "'05_analysis/').", call. = FALSE)
  }
  message("Reconstruyendo los modelos finales desde el pipeline (Fase 0-3)...")
  for (.f in .pipeline) {
    message("  · ", .f)
    invisible(capture.output(
      suppressMessages(suppressWarnings(source(.f, echo = FALSE)))))
  }
  message("✓ Modelos reconstruidos.\n")
}

# Verificación final (cubre el caso REBUILD_MODELS <- FALSE)
.faltan <- .req_objs[!vapply(.req_objs, exists, logical(1))]
if (length(.faltan) > 0) {
  stop(
    "No se encontraron los objetos necesarios: ", paste(.faltan, collapse = ", "),
    ".\n  Ponga REBUILD_MODELS <- TRUE, o ejecute primero el pipeline ",
    "(source(\"05_analysis/run_all_master.R\")) desde la raíz del proyecto.",
    call. = FALSE
  )
}

# ==============================================================================
# I. EXTRACTOR ROBUSTO POR CONGLOMERADOS (autocontenido)
# ==============================================================================
# Replica get_clusterrobust_poisson() de la Fase 3 pero deriva el vector de
# clúster directamente de df_bivar (no depende del objeto global fixed_data).
# df_bivar tiene 473 casos completos, por lo que el modelo se ajusta sobre todas
# sus filas en orden -> el clúster se alinea 1 a 1 con model.frame(model).

tidy_robust <- function(model, conf.level = 0.95) {
  fvars    <- all.vars(stats::formula(model))
  usados   <- stats::complete.cases(df_bivar[, fvars, drop = FALSE])
  clusters <- df_bivar$codigo_EESS[usados]

  if (length(clusters) != stats::nobs(model)) {
    stop("Desalineación clúster/observaciones (", length(clusters),
         " vs ", stats::nobs(model), ") al extraer SE robustos.", call. = FALSE)
  }

  V  <- sandwich::vcovCL(model, cluster = clusters, type = "HC1")
  ct <- lmtest::coeftest(model, vcov. = V)

  broom::tidy(ct, conf.int = TRUE, conf.level = conf.level) %>%
    mutate(
      estimate  = exp(estimate),    # aPR
      conf.low  = exp(conf.low),
      conf.high = exp(conf.high)
    )
}

# ==============================================================================
# II. DICCIONARIO DE ETIQUETAS EN ESPAÑOL (término del modelo -> etiqueta)
# ==============================================================================
# Las claves son los nombres EXACTOS de los términos de glm:
#   binarias  -> <variable>TRUE
#   factores  -> <variable><Nivel>   (ortografía exacta del nivel, sin tildes)
#   continuas -> <variable>
# relabel() recurre a una versión limpia del término si no encuentra etiqueta,
# de modo que el script nunca falla por un término no mapeado.

etiquetas <- c(
  # --- Demográficas / educación ---
  "edad"                                = "Edad (años)",
  "estudianteTRUE"                      = "Estudia actualmente",
  "nivel_educacionSecundaria"           = "Educación secundaria",
  "nivel_educacionSuperior tecnica"     = "Educación superior técnica",
  "nivel_educacionSuperior universitaria" = "Educación superior universitaria",

  # --- Comorbilidades / clínicas ---
  "diabetesTRUE"                        = "Diabetes mellitus",
  "enf_pulmonarTRUE"                    = "Enfermedad pulmonar crónica",
  "enf_cardiovascularTRUE"              = "Enfermedad cardiovascular",
  "dislipidemiaTRUE"                    = "Dislipidemia",
  "enf_renalTRUE"                       = "Enfermedad renal crónica",
  "drogasTRUE"                          = "Consumo de drogas ilícitas (último año)",
  "tto_irregularTRUE"                   = "Tratamiento anti-TB irregular",
  "tto_sensible_confTRUE"               = "Tuberculosis sensible confirmada",

  # --- Conocimientos y creencias sobre la TB ---
  "medtrad_ayudanTRUE"                  = "Cree que la medicina tradicional ayuda",
  "medtrad_utilizadoTRUE"               = "Ha utilizado medicina tradicional",
  "tto_exp_generalBuena"                = "Experiencia general del tratamiento: buena",
  "tto_mejoraDe acuerdo"                = "Cree que el tratamiento mejorará su salud",
  "efectadv_experimentaTRUE"            = "Experimenta efectos adversos del tratamiento",
  "tto_dejarloDe acuerdo"               = "Ha considerado abandonar el tratamiento anti-TB",
  # cree_* se almacenan como texto -> R los factoriza alfabéticamente (ref. "Alta"),
  # por lo que el término del modelo es "...Baja".
  "cree_curarseBaja"                    = "Percibe baja probabilidad de curarse",
  "cree_morirseBaja"                    = "Percibe baja probabilidad de morir por la TB",
  "cree_reinfBaja"                      = "Percibe baja probabilidad de reinfectarse de TB",
  "tb_problemasaludTRUE"                = "Reconoce la TB como problema de salud",

  # --- Barreras y facilitadores del tratamiento ---
  "tiempo_total_invertido"              = "Tiempo total invertido en la atención (por hora)",
  "eess_ir_gastadineroTRUE"             = "Gasta dinero para acudir al establecimiento",
  "eess_salir_gastadineroTRUE"          = "Gasta dinero al salir del establecimiento",
  "tto_afecta_presenteModerado-mucho"   = "El DOT afecta sus actividades actuales",
  "tto_afecta_futuroModerado-mucho"     = "El tratamiento afecta sus planes futuros (moderado-mucho)",
  "tto_dificultadDificil"               = "Percibe el DOT como difícil de cumplir",
  "tto_lugar_vdotTRUE"                  = "Cuenta con un lugar seguro y privado para la vDOT",

  # --- Acceso a tecnología ---
  "tlf_accesoTRUE"                      = "Tiene acceso a teléfono celular",
  "tlf_internet_accesoTRUE"             = "Su teléfono tiene acceso a internet",
  # tlf_internet_comoconecta es texto -> ref. alfabética "No se conecta/otros".
  "tlf_internet_comoconectaPlan de datos"   = "Se conecta a internet por plan de datos",
  "tlf_internet_comoconectaWifi de casa"    = "Se conecta a internet por Wi-Fi del hogar",
  "tlf_internet_comoconectaWifi del trabajo" = "Se conecta a internet por Wi-Fi del trabajo",
  "tlf_internet_sininterTRUE"           = "Pérdida de internet en el celular en últimos 6 meses",
  "tlf_video_accesoTRUE"                = "Tiene acceso a videollamadas",
  "tlf_video_sabeTRUE"                  = "Sabe grabar y enviar videos desde teléfono",
  "tlf_video_frFrecuentemente"          = "Uso frecuente de videollamadas",
  "tlf_app_accesoTRUE"                  = "Puede instalar y usar la aplicación de vDOT",
  "tlf_noaccesoTRUE"                    = "Pérdida de acceso al teléfono (últimos 6 meses)",
  "tlf_acceso_futuroProbable"           = "Acceso futuro a teléfono con tecnología en 6 meses",

  # --- Estigma ---
  "stigma_tieneTRUE"                    = "Presenta estigma asociado a la TB"
)

relabel <- function(terms) {
  lab <- unname(etiquetas[terms])
  faltan <- is.na(lab)
  if (any(faltan)) {
    # Respaldo legible: quita el sufijo TRUE; conserva el resto del término crudo.
    lab[faltan] <- sub("TRUE$", "", terms[faltan])
  }
  lab
}

# ==============================================================================
# III. CONSTRUCCIÓN DEL DATA FRAME DE CADA GRÁFICO
# ==============================================================================
# Filtra: sin intercepto; sin covariables a priori (edad, sexo, jurisdiccion);
# solo determinantes SIGNIFICATIVOS (IC 95 % que excluye 1).

build_plot_df <- function(model) {
  res <- tidy_robust(model) %>%
    filter(term != "(Intercept)") %>%
    filter(!grepl("^(edad|sexo|jurisdiccion)", term)) %>%   # excluir a priori
    filter(conf.low > 1 | conf.high < 1)                    # significativos

  # GUARDA DURA: ningún determinante mostrado puede quedar sin etiqueta en
  # español. Si aparece un término nuevo (p. ej. tras re-correr con otros datos),
  # el script se detiene indicando el término para añadirlo al diccionario.
  sin_etq <- setdiff(res$term, names(etiquetas))
  if (length(sin_etq) > 0) {
    stop("Términos significativos sin etiqueta en 'etiquetas' (añádalos al ",
         "diccionario): ", paste(sin_etq, collapse = ", "), call. = FALSE)
  }

  res %>%
    mutate(
      etiqueta  = relabel(term),
      direccion = if_else(estimate > 1, "Positiva", "Negativa"),
      apr_label = paste0(
        formatC(estimate,  digits = 2, format = "f"),
        " (", formatC(conf.low,  digits = 2, format = "f"),
        "–",  formatC(conf.high, digits = 2, format = "f"), ")"
      )
    ) %>%
    arrange(estimate)
}

# ==============================================================================
# IV. CONSTANTES DE ESTILO (copiadas de IDWeek_Graphs.R)
# ==============================================================================
col_positive  <- "#2E7D52"   # Verde bosque (asociación positiva, aPR > 1)
col_negative  <- "#B03A2E"   # Carmesí       (asociación negativa, aPR < 1)
col_separator <- "#AAAAAA"
col_band      <- "#F0F0F0"   # Banda nula sutil
col_title     <- "#1A1A2E"

base_size <- 13              # Adecuado para PNG de alta resolución

# Escala X logarítmica (log2) compatible con cualquier versión de ggplot2:
# en ggplot2 >= 3.5.0 el argumento 'trans' se renombró a 'transform'.
# Los límites se controlan con coord_cartesian() (zoom sin descartar datos),
# para que las etiquetas situadas en el margen derecho no se censuren.
scale_x_log2 <- function(brks) {
  args <- list(breaks = brks, expand = expansion(mult = c(0.03, 0)))
  if (utils::packageVersion("ggplot2") >= "3.5.0") {
    args$transform <- "log2"
  } else {
    args$trans <- "log2"
  }
  do.call(scale_x_continuous, args)
}

# ==============================================================================
# V. FUNCIÓN DE GRAFICADO (eje lineal o logarítmico)
# ==============================================================================

forest_plot <- function(dat, titulo, etiqueta_pos, etiqueta_neg,
                         escala = c("lineal", "log")) {
  escala <- match.arg(escala)

  n_total <- nrow(dat)
  n_neg   <- sum(dat$direccion == "Negativa")
  n_pos   <- sum(dat$direccion == "Positiva")
  separator_y <- n_neg + 0.5

  # --- Límites del eje X (siempre incluyen la región nula ~1) ---
  lo <- min(min(dat$conf.low), 0.85)
  hi <- max(max(dat$conf.high), 1.15)
  if (escala == "log") {
    lo   <- lo / 1.06
    hi   <- hi * 1.10
    # Marcas densas para rangos estrechos (típico en RP); potencias de 2 si es amplio
    cand <- if ((hi / lo) <= 6) {
      c(0.1, 0.2, 0.25, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9,
        1, 1.1, 1.2, 1.25, 1.5, 1.75, 2, 2.5, 3, 4, 5)
    } else {
      c(0.0625, 0.125, 0.25, 0.5, 1, 2, 4, 8, 16)
    }
    brks <- cand[cand >= lo & cand <= hi]
  } else {
    pad  <- 0.05 * (hi - lo)
    lo   <- max(0, lo - pad)
    hi   <- hi + pad
    brks <- sort(unique(c(1, pretty(c(lo, hi), n = 6))))
    brks <- brks[brks >= lo & brks <= hi]
  }

  # Columna de etiquetas aPR a la derecha (fuera del panel, en el margen) +
  # esquinas de anotación direccional (dentro del panel).
  x_label     <- if (escala == "log") hi * 1.03 else hi + 0.02 * (hi - lo)
  x_pos_annot <- lo
  x_neg_annot <- if (escala == "log") hi / 1.04 else hi - 0.03 * (hi - lo)

  # Posición de la columna de valores como variable de datos (se mapea con aes;
  # más robusta que un parámetro constante al combinarse con escalas log).
  dat$.x_label <- x_label

  p <- ggplot(dat, aes(x = estimate, y = reorder(etiqueta, estimate),
                       color = direccion)) +

    # Banda de la hipótesis nula (al fondo)
    annotate("rect", xmin = 0.90, xmax = 1.10, ymin = -Inf, ymax = Inf,
             fill = col_band, alpha = 0.6) +

    # Línea de referencia en aPR = 1
    geom_vline(xintercept = 1, linetype = "dashed", linewidth = 0.6,
               color = "#444444")

  # Separador entre grupos (solo si hay ambos)
  if (n_neg > 0 && n_pos > 0) {
    p <- p + geom_hline(yintercept = separator_y, linetype = "solid",
                        linewidth = 0.35, color = col_separator)
  }

  p <- p +
    # Intervalos de confianza (barra horizontal; orientation = "y")
    geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
                  orientation = "y", width = 0.25, linewidth = 0.75) +
    # Estimaciones puntuales (diamante = estándar epidemiológico)
    geom_point(size = 3.5, shape = 18) +
    # Etiquetas aPR (IC 95 %) en columna alineada a la derecha
    geom_text(aes(x = .x_label, label = apr_label), hjust = 0,
              size = 3.1, color = "#333333", show.legend = FALSE) +
    # Encabezado de la columna de valores
    annotate("text", x = x_label, y = n_total + 0.75,
             label = "aPR (IC 95 %)", hjust = 0, vjust = 0,
             size = 3.0, fontface = "bold", color = "#333333")

  # Anotaciones direccionales en esquinas vacías
  if (n_pos > 0) {
    p <- p + annotate("text", x = x_pos_annot, y = (n_neg + n_total + 1) / 2,
                      label = "Asociación\npositiva", hjust = 0, vjust = 0.5,
                      size = 3.0, fontface = "bold", color = col_positive)
  }
  if (n_neg > 0) {
    p <- p + annotate("text", x = x_neg_annot, y = (1 + n_neg) / 2,
                      label = "Asociación\nnegativa", hjust = 1, vjust = 0.5,
                      size = 3.0, fontface = "bold", color = col_negative)
  }

  # Escala X (sin 'limits': la ventana visible la fija coord_cartesian)
  if (escala == "log") {
    p <- p + scale_x_log2(brks)
  } else {
    p <- p + scale_x_continuous(breaks = brks,
                                expand = expansion(mult = c(0.03, 0)))
  }

  p <- p +
    scale_color_manual(
      values = c("Positiva" = col_positive, "Negativa" = col_negative),
      labels = c("Positiva" = etiqueta_pos, "Negativa" = etiqueta_neg),
      breaks = c("Positiva", "Negativa")
    ) +
    labs(
      title    = titulo,
      x        = "Razón de prevalencia ajustada (aPR) con IC 95 %",
      y        = NULL,
      color    = NULL
    ) +
    coord_cartesian(xlim = c(lo, hi), clip = "off") +
    theme_minimal(base_size = base_size) +
    theme(
      plot.title      = element_text(face = "bold", size = base_size + 3,
                                     color = col_title, hjust = 0,
                                     margin = margin(b = 12)),
      plot.margin     = margin(t = 14, r = 150, b = 14, l = 8),

      axis.title.x    = element_text(size = base_size - 1, margin = margin(t = 8)),
      axis.text.x     = element_text(size = base_size - 2),
      axis.text.y     = element_text(size = base_size - 1, color = "#222222",
                                     face = "plain"),

      legend.position    = "bottom",
      legend.direction   = "horizontal",
      legend.text        = element_text(size = base_size - 1),
      legend.key.size    = unit(0.9, "lines"),
      legend.margin      = margin(t = 6),
      legend.box.spacing = unit(4, "pt"),

      panel.grid.major.y = element_line(color = "#EBEBEB", linewidth = 0.4),
      panel.grid.major.x = element_line(color = "#DDDDDD", linewidth = 0.3),
      panel.grid.minor   = element_blank(),
      panel.border       = element_rect(color = "#CCCCCC", fill = NA,
                                        linewidth = 0.5)
    )

  p
}

# ==============================================================================
# VI. GENERACIÓN Y EXPORTACIÓN DE LAS FIGURAS
# ==============================================================================

# Carpeta de salida (raíz del proyecto -> "Tables & Graphs"; si no, directorio actual)
out_dir <- "06_results/figures"

modelos <- list(
  list(
    model  = mv_vdot_dispuesto_final,
    titulo = "Determinantes de la disposición al cumplimiento de la vDOT",
    pos    = "Mayor disposición al cumplimiento",
    neg    = "Menor disposición al cumplimiento",
    slug   = "Disposicion"
  ),
  list(
    model  = mv_vdot_gustaria_final,
    titulo = "Determinantes de la aceptabilidad de uso de la vDOT",
    pos    = "Mayor aceptabilidad de uso",
    neg    = "Menor aceptabilidad de uso",
    slug   = "Aceptabilidad"
  )
)

for (m in modelos) {

  dat <- build_plot_df(m$model)

  cat("\n── Determinantes significativos:", m$slug, "──\n")
  print(dat[, c("term", "etiqueta", "estimate", "conf.low", "conf.high")])

  if (nrow(dat) == 0) {
    message("Sin determinantes significativos para ", m$slug, " — se omite la figura.")
    next
  }

  for (esc in c("lineal", "log")) {
    g <- forest_plot(
      dat          = dat,
      titulo       = m$titulo,
      etiqueta_pos = m$pos,
      etiqueta_neg = m$neg,
      escala       = esc
    )

    fname <- file.path(out_dir,
                       paste0("Figura_ForestPlot_", m$slug, "_", esc, ".png"))

    ggsave(filename = fname, plot = g,
           width = 11.5, height = 7, dpi = 300, bg = "white")

    message("Figura exportada: ", fname)
  }
}

message("\n✓ Forest plots de la tesis generados (escala lineal y logarítmica).")
