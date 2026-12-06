# ============================================================================
# LIKERT DISTRIBUTION OF THE vDOT PRIMARY OUTCOMES  (N = 473)
# ----------------------------------------------------------------------------
# Purpose: justify the 1-3 vs 4-5 dichotomization used by the final multivariable
#          models (thesis jury, Major Observation 2). Presents the full five-level
#          ordered Likert distribution for both primary outcomes on the established
#          N = 473 complete-case analytic sample.
#
#   vdot_gustaria  -> Acceptability  ("Me gustaria utilizar la vDOT")
#   vdot_dispuesto -> Willingness    ("Estaria dispuesto a cumplir con la vDOT")
#
# Analytic sample is reconstructed by REUSING the pipeline (no re-implementation):
# we source Dataframe_Cleaning_Organization.R, which yields df_vdot_clean (N = 473).
#
# Verification anchors (GROUND TRUTH -- the script HALTS on any mismatch):
#   * levels 4+5 ('De acuerdo' + 'Muy de acuerdo') = 290  for vdot_gustaria
#   * levels 4+5                                    = 200  for vdot_dispuesto
#   * non-missing N = 473 for each outcome
#
# Outputs:
#   06_results/tables/tab_likert_dist_outcomes_export.docx   (Spanish; 5 levels x 2 outcomes)
#   06_results/figures/fig_likert_dist_outcomes.png          (diverging stacked bar)
#
# Run from the PROJECT ROOT so the relative paths resolve:
#   Rscript scripts/04_tables_and_graphs/Acceptability_Likert_Table.R
# ============================================================================

## ---- 0. Libraries ----------------------------------------------------------
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(forcats)
  library(gtsummary)
  library(flextable)
  library(officer)
  library(ggplot2)
  library(scales)
})

## ---- 1. Reconstruct the N = 473 analytic sample (reuse the pipeline) --------
clean_script <- "05_analysis/scripts/01_data_transformation/Dataframe_Cleaning_Organization.R"
if (!file.exists(clean_script)) {
  stop(sprintf("HALT: required cleaning script not found: %s", clean_script))
}

message(">>> Reconstruyendo la muestra analitica (N = 473) desde el pipeline de limpieza...")
# The cleaning script draws a diagnostic vis_miss() plot at its tail; redirect any
# stray graphics to a null device so no unwanted Rplots.pdf is written to the repo.
grDevices::pdf(NULL)
invisible(capture.output(suppressWarnings(suppressMessages(
  source(clean_script, local = FALSE)
))))
if (!is.null(grDevices::dev.list())) grDevices::dev.off()

if (!exists("df_vdot_clean")) {
  stop("HALT: df_vdot_clean was not created by the cleaning script.")
}

# Ordered five-level Likert factor -- identical levels/order to Freq_Table_vdot.R.
likert_levels <- c("Muy en desacuerdo",
                   "En desacuerdo",
                   "No estoy en desacuerdo ni de acuerdo",
                   "De acuerdo",
                   "Muy de acuerdo")
pos_levels <- c("De acuerdo", "Muy de acuerdo")  # the model-positive category (4-5)

# Isolate the two primary outcomes as ordered 5-level factors.
d <- df_vdot_clean %>%
  select(vdot_gustaria, vdot_dispuesto) %>%
  mutate(across(everything(),
                ~ factor(.x, levels = likert_levels, ordered = TRUE)))

## ---- 2. Per-level counts and within-outcome COLUMN percentage --------------
dist <- d %>%
  pivot_longer(everything(), names_to = "outcome", values_to = "respuesta") %>%
  filter(!is.na(respuesta)) %>%                      # NA excluded from the denominator
  count(outcome, respuesta, .drop = FALSE) %>%
  group_by(outcome) %>%
  mutate(pct = 100 * n / sum(n)) %>%                 # column % within each outcome
  ungroup() %>%
  mutate(respuesta = factor(respuesta, levels = likert_levels, ordered = TRUE)) %>%
  arrange(outcome, respuesta)

# Per-outcome NA count (reported separately; expected 0 / 0).
na_counts <- d %>%
  summarise(across(everything(), ~ sum(is.na(.x)))) %>%
  as.list()

## ---- 3. VERIFICATION BATTERY (halt before rendering on any mismatch) -------
obs <- list(
  pos_gustaria = sum(d$vdot_gustaria %in% pos_levels),   # NA %in% x -> FALSE
  pos_dispuesto = sum(d$vdot_dispuesto %in% pos_levels),
  n_gustaria   = sum(!is.na(d$vdot_gustaria)),
  n_dispuesto  = sum(!is.na(d$vdot_dispuesto))
)
pct_sums <- dist %>% group_by(outcome) %>% summarise(s = sum(pct), .groups = "drop")

battery <- data.frame(
  Verificacion = c("vdot_gustaria  positivos (niveles 4+5)",
                   "vdot_dispuesto positivos (niveles 4+5)",
                   "vdot_gustaria  N no-faltante",
                   "vdot_dispuesto N no-faltante",
                   "vdot_gustaria  % suma",
                   "vdot_dispuesto % suma"),
  Observado = c(obs$pos_gustaria, obs$pos_dispuesto, obs$n_gustaria, obs$n_dispuesto,
                round(pct_sums$s[pct_sums$outcome == "vdot_gustaria"], 1),
                round(pct_sums$s[pct_sums$outcome == "vdot_dispuesto"], 1)),
  Esperado  = c(290, 200, 473, 473, 100.0, 100.0),
  stringsAsFactors = FALSE
)
battery$Estado <- ifelse(
  abs(battery$Observado - battery$Esperado) <= c(0, 0, 0, 0, 0.1, 0.1),
  "PASS", "FAIL"
)

message("\n================ BATERIA DE VERIFICACION ================")
print(battery, row.names = FALSE)
message(sprintf("NA por desenlace  ->  vdot_gustaria: %d   |   vdot_dispuesto: %d",
                na_counts$vdot_gustaria, na_counts$vdot_dispuesto))
message("=========================================================\n")

stopifnot(
  "HALT: vdot_gustaria positivos (4+5) != 290"       = obs$pos_gustaria == 290,
  "HALT: vdot_dispuesto positivos (4+5) != 200"      = obs$pos_dispuesto == 200,
  "HALT: vdot_gustaria N no-faltante != 473"         = obs$n_gustaria == 473,
  "HALT: vdot_dispuesto N no-faltante != 473"        = obs$n_dispuesto == 473,
  "HALT: los porcentajes por columna no suman 100"   = all(abs(pct_sums$s - 100) < 0.1)
)
message(">>> Bateria de verificacion superada. Procediendo a renderizar.\n")

## ---- 4. Spanish distribution table (gtsummary -> flextable -> .docx) --------
# Layout: five Likert levels as rows, two outcomes as columns, cells n (%),
# percentages computed BY COLUMN (within each outcome).
theme_gtsummary_journal(journal = "nejm")

d_long <- d %>%
  pivot_longer(everything(), names_to = "outcome", values_to = "respuesta") %>%
  mutate(
    respuesta = factor(respuesta, levels = likert_levels, ordered = TRUE),
    outcome   = factor(outcome,
                       levels = c("vdot_gustaria", "vdot_dispuesto"),
                       labels = c("Aceptabilidad", "Disposicion"))
  )

tab_likert_dist <- d_long %>%
  tbl_summary(
    by         = outcome,
    include    = respuesta,
    percent    = "column",
    statistic  = all_categorical() ~ "{n} ({p})",
    digits     = all_categorical() ~ c(0, 1),   # n integer, % 1 decimal
    label      = list(respuesta ~ "Nivel de acuerdo (escala de Likert)"),
    missing    = "no"
  ) %>%
  modify_header(label = "**Nivel de acuerdo (escala de Likert)**") %>%
  modify_header(all_stat_cols() ~ "**{level}**  \nN = {n}") %>%
  modify_spanning_header(all_stat_cols() ~ "**Desenlace primario**") %>%
  modify_footnote(all_stat_cols() ~ "n (%)")

# Aesthetic contract reproduced verbatim from Freq_Table_vdot.R.
tab_likert_dist_outcomes_export <- tab_likert_dist %>%
  as_flex_table() %>%
  font(font = "Arial", part = "all") %>%
  fontsize(size = 11, part = "all") %>%
  bg(part = "header", bg = "#EFEFEF") %>%
  add_footer_lines("El porcentaje se calcula por columna (dentro de cada desenlace); cada columna suma 100 %.") %>%
  add_footer_lines("N = 473 (muestra analitica de casos completos); no hubo respuestas faltantes en ningun desenlace.") %>%
  add_footer_lines(paste0("Dicotomizacion de los modelos: «positivo» = De acuerdo + Muy de acuerdo (niveles 4-5) = ",
                          "290/473 (61.3 %) en Aceptabilidad y 200/473 (42.3 %) en Disposicion; ",
                          "los tres niveles inferiores (1-3) conforman la categoria de referencia.")) %>%
  add_footer_lines("Aceptabilidad: «Me gustaria utilizar la vDOT». Disposicion: «Estaria dispuesto a cumplir con la vDOT».") %>%
  add_footer_lines("vDOT = Terapia directamente observada por video, TB = tuberculosis.") %>%
  autofit()

docx_path <- "06_results/tables/tab_likert_dist_outcomes_export.docx"
save_as_docx(tab_likert_dist_outcomes_export, path = docx_path)
message(sprintf(">>> Tabla escrita: %s", normalizePath(docx_path)))

## ---- 5. Diverging stacked bar figure ---------------------------------------
# Design: two horizontal bars (one per outcome). Divergence is anchored at the
# 3|4 analytic cut, so segments 1-3 extend LEFT and 4-5 extend RIGHT -- the
# right-hand extent equals the model-positive proportion (61.3 % / 42.3 %),
# making the dichotomization visible. Palette fades from pink (Muy en
# desacuerdo) to light blue (Muy de acuerdo), matching the other thesis figures.
pal <- setNames(
  grDevices::colorRampPalette(c("#ca92a8", "#78cdd0"))(5),  # pink -> light blue
  likert_levels
)
# All five fills are light pastels -> dark labels stay legible on every segment
# (WCAG contrast 6.8-9.5 vs #1a1a1a; white would fail at 1.8-2.6).
txt_col <- setNames(rep("#1a1a1a", length(likert_levels)), likert_levels)

y_of <- c("vdot_gustaria" = 2, "vdot_dispuesto" = 1)   # Aceptabilidad on top
bar_h <- 0.34

fig_base <- dist %>%
  mutate(lvl  = as.integer(factor(respuesta, levels = likert_levels)),
         side = if_else(lvl <= 3, "neg", "pos"),
         yc   = y_of[outcome])

# Positive arm (levels 4,5): stack rightward from 0, level 4 innermost.
pos_rect <- fig_base %>%
  filter(side == "pos") %>%
  arrange(outcome, lvl) %>%
  group_by(outcome) %>%
  mutate(xmax = cumsum(pct), xmin = xmax - pct) %>%
  ungroup()

# Negative arm (levels 1,2,3): stack leftward from 0, level 3 innermost.
neg_rect <- fig_base %>%
  filter(side == "neg") %>%
  arrange(outcome, desc(lvl)) %>%
  group_by(outcome) %>%
  mutate(cum = cumsum(pct), xmax = -(cum - pct), xmin = -cum) %>%
  ungroup() %>%
  select(-cum)

fig_rect <- bind_rows(pos_rect, neg_rect) %>%
  mutate(ymin = yc - bar_h, ymax = yc + bar_h, xmid = (xmin + xmax) / 2)

# Class totals per outcome (for the end-of-bar annotations = the anchors).
cls_tot <- fig_base %>%
  mutate(cls = if_else(lvl <= 3, "neg", "pos")) %>%
  group_by(outcome, cls) %>%
  summarise(n = sum(n), pct = sum(pct), yc = first(yc), .groups = "drop")

ann_pos <- cls_tot %>% filter(cls == "pos") %>%
  mutate(x = pct + 1.5,
         lab = sprintf("%d (%.1f %%)", n, pct))
ann_neg <- cls_tot %>% filter(cls == "neg") %>%
  mutate(x = -pct - 1.5,
         lab = sprintf("%d (%.1f %%)", n, pct))

lab_min <- 6.0  # only label segments wide enough to hold the text (pct points)

p_likert <- ggplot(fig_rect) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = respuesta),
            colour = "white", linewidth = 0.7) +
  annotate("segment", x = 0, xend = 0, y = 0.5, yend = 2.5,
           linetype = "22", colour = "#0b0b0b", linewidth = 0.5) +
  geom_text(data = subset(fig_rect, pct >= lab_min),
            aes(x = xmid, y = yc, label = sprintf("%.1f %%", pct), colour = respuesta),
            size = 3.0, family = "arial", show.legend = FALSE) +
  geom_text(data = ann_pos, aes(x = x, y = yc, label = lab),
            hjust = 0, family = "arial", fontface = "bold", size = 3.3, colour = "#0b0b0b") +
  geom_text(data = ann_neg, aes(x = x, y = yc, label = lab),
            hjust = 1, family = "arial", size = 3.0, colour = "#52514e") +
  scale_fill_manual(values = pal, breaks = likert_levels, name = NULL) +
  scale_colour_manual(values = txt_col, guide = "none") +
  scale_x_continuous(breaks = seq(-60, 60, 20), labels = abs(seq(-60, 60, 20))) +
  scale_y_continuous(breaks = c(1, 2), labels = c("Disposición de Cumplimiento", "Aceptabilidad de uso")) +
  coord_cartesian(xlim = c(-74, 80), ylim = c(0.45, 2.75), clip = "off") +
  labs(
    title    = "Distribución de desenlaces primarios en escala Likert",
    subtitle = "La linea vertical marca el punto de dicotomización (1-3: No vs 4-5: Sí).",
    x = "Porcentaje de participantes (%)", y = NULL) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  theme_minimal(base_family = "arial", base_size = 12) +
  theme(
    plot.title      = element_text(face = "bold", size = 12.5),
    plot.subtitle   = element_text(size = 9.5, colour = "#52514e"),
    plot.caption    = element_text(size = 8, colour = "#898781", hjust = 0),
    axis.text.y     = element_text(face = "bold", size = 11, colour = "#0b0b0b"),
    axis.text.x     = element_text(size = 9.5, colour = "#52514e"),
    axis.title.x    = element_text(size = 10, colour = "#52514e"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(colour = "#e1e0d9", linewidth = 0.3),
    legend.position = "bottom",
    legend.text     = element_text(size = 8.7),
    legend.key.size = unit(0.5, "cm"),
    plot.margin     = margin(10, 16, 10, 16)
  )

png_path <- "06_results/figures/fig_likert_dist_outcomes.png"
ggsave(png_path, plot = p_likert, width = 10, height = 5.2, dpi = 300, bg = "white")
message(sprintf(">>> Figura escrita: %s", normalizePath(png_path)))

message("\n>>> Listo. Todos los entregables generados y verificados.")
