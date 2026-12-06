# ==============================================================================
# LIKERT DISTRIBUTION: vDOT Acceptability (vdot_gustaria)
# The Union World Conference 2026 Slides — Figure (Spanish version)
# Diverging stacked bar anchored at the model cut-point (1-3 = No | 4-5 = Yes)
# N = 473 | Lima, Peru
# ------------------------------------------------------------------------------
# Same design as the IDWeek self-efficacy figure (IDWeek_Graphs.R, Figure 2),
# applied to the acceptability outcome.
#
# Data provenance (no hard-coded numbers):
#   * Analytic sample = df_vdot_clean from the official cleaning script
#     (same source as scripts/04_tables_and_graphs/Acceptability_Likert_Table.R).
#   * Halts unless levels 4+5 = 290 and N = 473 (pipeline ground truth), and
#     cross-checks the proportion against the M1 (HC1 cluster-robust) row of
#     04_data/processed/Prevalence_ClusterRobust_CI_export.csv.
#
# Typography: Aptos, 18 pt for all text. The figure is exported at 13.33 in
# wide (full 16:9 slide width), so inserted at 100% scale in PowerPoint the
# text renders at a true 18 pt. Aptos is registered for this R session only,
# from the font files bundled with Microsoft PowerPoint.
#
# This script holds two figures (Spanish, The Union 2026):
#   Figure A (above) - Likert distribution, vdot_gustaria
#   Figure B - forest plot of its determinants, vdot_gustaria
#   Figure C (end of file) - pre-vDOT screening algorithm built on that forest plot
#
# Run from the PROJECT ROOT.
# ==============================================================================

library(ggplot2)
library(dplyr)
library(patchwork)

# ---- 0. FONT -----------------------------------------------------------------

ac_font_dir <- "/Applications/Microsoft PowerPoint.app/Contents/Resources/DFonts"
ac_font_files <- file.path(ac_font_dir, c("Aptos.ttf", "Aptos-Bold.ttf",
                                          "Aptos-Italic.ttf", "Aptos-Bold-Italic.ttf"))
if (!all(file.exists(ac_font_files))) {
  stop("HALT: Aptos font files not found in ", ac_font_dir,
       ". Install Aptos or update ac_font_dir.", call. = FALSE)
}
systemfonts::register_font(
  name       = "Aptos",
  plain      = ac_font_files[1],
  bold       = ac_font_files[2],
  italic     = ac_font_files[3],
  bolditalic = ac_font_files[4]
)

# ---- I. DATA -----------------------------------------------------------------

# Source the cleaning script in its own environment; silence its vis_miss() plot.
ac_env <- new.env()
grDevices::pdf(NULL)
invisible(capture.output(suppressWarnings(suppressMessages(
  source("05_analysis/scripts/01_data_transformation/Dataframe_Cleaning_Organization.R",
         local = ac_env)
))))
grDevices::dev.off()

ac_levels_es <- c("Muy en desacuerdo",
                  "En desacuerdo",
                  "No estoy en desacuerdo ni de acuerdo",
                  "De acuerdo",
                  "Muy de acuerdo")
# Display labels: the questionnaire wording (Spanish figure for The Union 2026)
ac_levels_lbl <- ac_levels_es

ac_dist <- ac_env$df_vdot_clean %>%
  transmute(resp = factor(vdot_gustaria, levels = ac_levels_es,
                          labels = ac_levels_lbl)) %>%
  filter(!is.na(resp)) %>%
  count(resp, .drop = FALSE) %>%
  mutate(lvl = as.integer(resp),
         pct = 100 * n / sum(n))

ac_N     <- sum(ac_dist$n)
ac_n_yes <- sum(ac_dist$n[ac_dist$lvl >= 4])

stopifnot(
  "HALT: vdot_gustaria N != 473"            = ac_N == 473,
  "HALT: vdot_gustaria levels 4+5 != 290"   = ac_n_yes == 290,
  "HALT: vdot_gustaria has missing values"  = sum(is.na(ac_env$df_vdot_clean$vdot_gustaria)) == 0
)

# Cross-check against the official cluster-robust prevalence export (M1: HC1 Wald)
ac_ci <- read.csv("04_data/processed/Prevalence_ClusterRobust_CI_export.csv") %>%
  filter(outcome == "vdot_gustaria", grepl("^M1", method_label))
stopifnot("HALT: prevalence file estimate does not match 290/473" =
            nrow(ac_ci) == 1 && abs(ac_ci$estimate - ac_n_yes / ac_N) < 1e-9)

# Segment geometry: levels 1-3 stack leftward from 0 (level 3 innermost),
# levels 4-5 stack rightward from 0 (level 4 innermost).
ac_rect <- bind_rows(
  ac_dist %>% filter(lvl <= 3) %>% arrange(desc(lvl)) %>%
    mutate(xmax = -(cumsum(pct) - pct), xmin = -cumsum(pct)),
  ac_dist %>% filter(lvl >= 4) %>% arrange(lvl) %>%
    mutate(xmin = cumsum(pct) - pct, xmax = cumsum(pct))
) %>%
  mutate(xmid = (xmin + xmax) / 2)

# Class totals for the brackets above the bar
ac_tot <- ac_dist %>%
  mutate(side = if_else(lvl <= 3, "no", "yes")) %>%
  group_by(side) %>%
  summarise(n = sum(n), pct = sum(pct), .groups = "drop") %>%
  mutate(
    x0  = if_else(side == "no", -pct, 0.6),
    x1  = if_else(side == "no", -0.6, pct),
    lab = if_else(
      side == "no",
      sprintf("En desacuerdo o neutral:  %.1f%%  (n = %d)", pct, n),
      sprintf("De acuerdo:  %.1f%%  (n = %d)", pct, n)
    )
  )

# ---- II. CONSTANTS -----------------------------------------------------------

ac_font <- "Aptos"
ac_pt   <- 18              # PowerPoint point size for every text element
ac_txt  <- ac_pt / .pt     # the same size in geom_text units (mm)

# Diverging palette: muted red -> neutral grey -> blue (identical to the IDWeek
# figures). Validated with the dataviz palette checker: every adjacent pair
# passes CVD separation (worst dE 16.8, deutan) and the normal-vision floor
# (worst dE 19.5); end segments dark enough for white text (WCAG > 4.5).
ac_pal <- setNames(c("#A63D40", "#D8877B", "#D6D5D0", "#6FA2CD", "#1F5F8B"),
                   ac_levels_lbl)
ac_txt_col <- setNames(c("white", "#1A1A1A", "#1A1A1A", "#1A1A1A", "white"),
                       ac_levels_lbl)

ac_ink   <- "#1A1A2E"
ac_grey  <- "#5F5F5F"
ac_yes   <- "#1F5F8B"

ac_bar_y <- 1        # bar centre
ac_bar_h <- 0.24     # half-height
ac_brk_y <- 1.38     # bracket line
ac_tick  <- 0.045    # bracket end-tick length

# Axis spans the data (38.7% left, 61.3% right) in 20-point steps
ac_x_lim <- c(-40, 62)

# Segments narrower than this (percentage points) cannot hold an 18 pt label;
# their label goes just below the bar, joined by a short leader line.
ac_lab_min <- 7
ac_out_y   <- ac_bar_y - ac_bar_h - 0.15   # outside-label centre (same line as cut-point label)

# ---- III. PLOT ---------------------------------------------------------------

graph_acceptability_likert <- ggplot() +

  # --- Stacked segments ---
  geom_rect(data = ac_rect,
            aes(xmin = xmin, xmax = xmax,
                ymin = ac_bar_y - ac_bar_h, ymax = ac_bar_y + ac_bar_h,
                fill = resp),
            colour = "white", linewidth = 0.9) +

  # --- Segment labels: percentage, centred (wide segments) ---
  geom_text(data = filter(ac_rect, pct >= ac_lab_min),
            aes(x = xmid, y = ac_bar_y,
                label = sprintf("%.1f%%", pct), colour = resp),
            family = ac_font, fontface = "bold", size = ac_txt) +

  # --- Segment labels below the bar (narrow segments) ---
  geom_segment(data = filter(ac_rect, pct < ac_lab_min),
               aes(x = xmid, xend = xmid,
                   y = ac_bar_y - ac_bar_h, yend = ac_out_y + 0.075),
               colour = ac_grey, linewidth = 0.5) +
  geom_text(data = filter(ac_rect, pct < ac_lab_min),
            aes(x = xmid, y = ac_out_y, label = sprintf("%.1f%%", pct)),
            family = ac_font, fontface = "bold", size = ac_txt,
            colour = ac_ink) +

  # --- Dichotomization cut-point ---
  annotate("segment", x = 0, xend = 0,
           y = ac_bar_y - ac_bar_h - 0.07, yend = ac_brk_y + 0.02,
           colour = ac_ink, linewidth = 0.7, linetype = "42") +
  annotate("text", x = 0, y = ac_out_y,
           label = "Punto de dicotomización",
           family = ac_font, fontface = "italic", size = ac_txt,
           colour = ac_ink) +

  # --- Brackets summarising the dichotomized outcome ---
  geom_segment(data = ac_tot,
               aes(x = x0, xend = x1, y = ac_brk_y, yend = ac_brk_y,
                   colour = side),
               linewidth = 0.6) +
  geom_segment(data = ac_tot,
               aes(x = x0, xend = x0, y = ac_brk_y, yend = ac_brk_y - ac_tick,
                   colour = side),
               linewidth = 0.6) +
  geom_segment(data = ac_tot,
               aes(x = x1, xend = x1, y = ac_brk_y, yend = ac_brk_y - ac_tick,
                   colour = side),
               linewidth = 0.6) +
  geom_text(data = ac_tot,
            aes(x = (x0 + x1) / 2, y = ac_brk_y + 0.11, label = lab,
                colour = side, fontface = if_else(side == "yes", "bold", "plain")),
            family = ac_font, size = ac_txt) +

  # --- Scales ---
  scale_fill_manual(values = ac_pal, breaks = ac_levels_lbl, name = NULL) +
  scale_colour_manual(values = c(ac_txt_col, "no" = ac_grey, "yes" = ac_yes),
                      guide = "none") +
  scale_x_continuous(breaks = seq(-40, 60, 20),
                     labels = function(x) paste0(abs(x), "%"),
                     expand = expansion(add = 1.5)) +
  scale_y_continuous(breaks = NULL) +
  coord_cartesian(xlim = ac_x_lim, ylim = c(0.58, 1.54), clip = "off") +

  # --- Labels ---
  labs(x = "Participantes (%)", y = NULL) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE,
                             override.aes = list(colour = NA))) +

  # --- Theme ---
  theme_minimal(base_family = ac_font, base_size = ac_pt) +
  theme(
    axis.text.y   = element_blank(),
    axis.text.x   = element_text(size = ac_pt, colour = ac_grey,
                                 margin = margin(t = 6)),
    axis.title.x  = element_text(size = ac_pt, colour = ac_grey,
                                 margin = margin(t = 10)),
    axis.ticks.x  = element_line(colour = "#BDBDBD", linewidth = 0.4),
    axis.ticks.length.x = unit(5, "pt"),
    axis.line.x   = element_line(colour = "#BDBDBD", linewidth = 0.4),

    panel.grid.major.x = element_line(colour = "#ECECEC", linewidth = 0.4),
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),

    legend.position  = "bottom",
    legend.justification = "center",
    legend.text      = element_text(size = ac_pt, colour = "#333333",
                                    margin = margin(l = 6, r = 18)),
    legend.key.size  = unit(0.65, "cm"),
    legend.margin    = margin(t = 18),

    plot.margin = margin(t = 16, r = 24, b = 12, l = 24)
  )

# ---- IV. EXPORT --------------------------------------------------------------

ggsave(
  filename = "06_results/figures/THEUNION_vDOT_Acceptability_Likert_ES.png",
  plot     = graph_acceptability_likert,
  device   = ragg::agg_png,
  width    = 13.33,   # inches — 16:9 slide width (insert at 100% for true 18 pt)
  height   = 5.4,   # two-row legend (long Spanish category labels)
  dpi      = 300,
  bg       = "white"
)

message("Figure exported: 06_results/figures/THEUNION_vDOT_Acceptability_Likert_ES.png")


# ==============================================================================
# FOREST PLOT: Determinants of vDOT Acceptability (vdot_gustaria)
# The Union World Conference 2026 Slides — Figure B (Spanish version)
# Adjusted Prevalence Ratios (RPa) with 95% CI (Liang-Zeger / HC1 cluster-robust SE)
# N = 473 | 19 healthcare establishments | Lima Metropolitan Area, Peru
# ------------------------------------------------------------------------------
# Same design as the IDWeek self-efficacy forest plot (IDWeek_Graphs.R, Figure 1),
# applied to the first outcome (vdot_gustaria, "Aceptabilidad de uso").
#
# Data provenance (no hard-coded estimates):
#   * RPa and 95% CI = cluster-robust (CL) columns of
#     04_data/processed/SENS_vdot_gustaria.csv, written by
#     Phase4_Sensitivity_Analysis_Cluster.R from the final model
#     mv_vdot_gustaria_final (Phase3_MV_vdot_gustaria_FINAL.R).
#   * Cross-checked against 06_results/tables/MV_vdot_gustaria_FINAL.docx (final
#     table): every plotted RPa and CI must appear there, or the script halts.
#   * The a-priori protected covariates (age, sex, health jurisdiction) are
#     adjustment variables and are not plotted.
#
# Size: exported at exactly the slide space, 18.69 cm wide x 18.55 cm tall, so
# it is inserted at 100% and all text renders at a true 14 pt (Aptos).
# Design: no group headings, seven evenly spaced rows; label above each interval (full-width plot), bars from RPa = 1 to each
# estimate with the 95% CI on top; layout computed in inches.
# ==============================================================================

# ---- I. DATA -----------------------------------------------------------------

# Model term -> Spanish label (thesis wording, as in Thesis_ForestPlots.R)
fa_labels <- c(
  "nivel_educacionSuperior tecnica"       = "Educación superior técnica",
  "nivel_educacionSuperior universitaria" = "Educación superior universitaria",
  "tlf_video_sabeTRUE"                    = "Sabe grabar y enviar videos desde un celular",
  "nivel_educacionSecundaria"             = "Educación secundaria",
  "tto_lugar_vdotTRUE"                    = "Cuenta con un lugar seguro y privado para la vDOT",
  "tto_afecta_presenteModerado-mucho"     = "Las visitas diarias al DOT alteran sus actividades habituales",
  "tto_dejarloDe acuerdo"                 = "Ha considerado abandonar el tratamiento anti-TB"
)
fa_protected <- "^(edad|sexo|jurisdiccion)"

fa_raw <- read.csv("04_data/processed/SENS_vdot_gustaria.csv", check.names = FALSE)

fa_df <- fa_raw %>%
  filter(!grepl(fa_protected, term)) %>%
  transmute(term,
            apr     = aPR,
            ci_low  = CI_low_CL,
            ci_high = CI_high_CL)

# Every plotted term must have a label, and every label must match a model term
stopifnot(
  "HALT: model terms without a Spanish label" = all(fa_df$term %in% names(fa_labels)),
  "HALT: labels without a model term"         = all(names(fa_labels) %in% fa_df$term)
)

fa_df <- fa_df %>%
  mutate(
    label   = unname(fa_labels[term]),
    group   = if_else(apr > 1, "Higher", "Lower"),
    est_lab = sprintf("%.2f (%.2f–%.2f)", apr, ci_low, ci_high)
  ) %>%
  arrange(desc(group == "Higher"), desc(apr))

# Cross-check against the final table (.docx): aPR and CI of every plotted row
fa_docx_txt <- paste(
  officer::docx_summary(
    officer::read_docx("06_results/tables/MV_vdot_gustaria_FINAL.docx")
  )$text,
  collapse = " | "
)
for (i in seq_len(nrow(fa_df))) {
  stopifnot(
    "HALT: plotted estimate not found in MV_vdot_gustaria_FINAL.docx" =
      grepl(sprintf("%.2f", fa_df$apr[i]), fa_docx_txt, fixed = TRUE) &&
      grepl(sprintf("%.2f to +%.2f", fa_df$ci_low[i], fa_df$ci_high[i]),
            fa_docx_txt)
  )
}

# ---- II. CONSTANTS -----------------------------------------------------------

fa_font <- "Aptos"
fa_pt   <- 14                       # PowerPoint point size for every text element
fa_txt  <- fa_pt / .pt              # same size in geom_text units (mm)

fa_ink   <- "#1A1A2E"
fa_grey  <- "#5F5F5F"
fa_rulec <- "#9E9E9E"
fa_cols  <- c("Higher" = "#1F5F8B", "Lower" = "#A63D40")  # same poles as the other figures

fa_x_breaks <- c(0.5, 1, 1.5, 2, 3)
fa_x_lim    <- c(0.38, 3.4)

# Slide space and margins (inches)
fa_W  <- 18.69 / 2.54
fa_H  <- 18.55 / 2.54
fa_mt <- 0.12; fa_mr <- 0.10; fa_mb <- 0.12; fa_ml <- 0.10
fa_Ha <- fa_H - fa_mt - fa_mb       # drawable height

fa_y_hdr  <- fa_Ha - 0.17           # column-header text
fa_y_rule <- fa_Ha - 0.36           # rule under the header
fa_y_top  <- fa_Ha - 0.50           # top of the first block
fa_y_ax   <- 0.80                   # axis line
fa_y_bot  <- fa_y_ax + 0.10         # bottom of the last block

fa_h_row  <- 0.50                   # label line + interval band
fa_bar_h  <- 0.115                  # half-height of the bar from 1

# ---- III. LAYOUT (inches) -------------------------------------------------------

# Seven rows (fa_df order: higher group first, then lower), evenly spaced:
# the spare vertical space is split equally between rows so they fill the square
fa_n_row <- nrow(fa_df)
fa_u     <- ((fa_y_top - fa_y_bot) - fa_n_row * fa_h_row) / (fa_n_row - 1)
stopifnot("HALT: content does not fit the slide space" = fa_u >= 0.06)

fa_row_df <- fa_df %>%
  mutate(
    y_top = fa_y_top - (row_number() - 1) * (fa_h_row + fa_u),
    y_lab = y_top - 0.12,
    y_ci  = y_top - 0.37
  ) %>%
  mutate(bar_lo = pmin(1, apr), bar_hi = pmax(1, apr))

# A label and its estimate must never collide on the same line
ragg::agg_png(tempfile(fileext = ".png"), width = 8, height = 8, units = "in", res = 100)
fa_width <- function(s, face = "plain") {
  grid::convertWidth(
    grid::grobWidth(grid::textGrob(
      s, gp = grid::gpar(fontfamily = fa_font, fontsize = fa_pt, fontface = face)
    )),
    "in", valueOnly = TRUE
  )
}
fa_clear <- (fa_W - fa_ml - fa_mr) -
  max(vapply(fa_row_df$label, fa_width, numeric(1))) -
  max(vapply(fa_row_df$est_lab, fa_width, numeric(1)))
dev.off()
stopifnot("HALT: a label overlaps its estimate" = fa_clear > 0.3)

# ---- IV. PLOT -------------------------------------------------------------------

# White backing behind text so gridlines never run through it
fa_label_layer <- function(data, x, label, hjust, face = "plain") {
  geom_label(data = data, aes(x = x, y = y, label = {{ label }}),
             hjust = hjust, family = fa_font, fontface = face, size = fa_txt,
             colour = fa_ink, fill = "white", linewidth = 0,
             label.padding = unit(1.5, "pt"), label.r = unit(0, "pt"))
}

graph_acceptability_forest <- ggplot() +
  # Gridlines span the data rows only (not the header)
  annotate("segment", x = fa_x_breaks, xend = fa_x_breaks,
           y = fa_y_ax, yend = fa_y_top, colour = "#EDEDED", linewidth = 0.4) +

  # Column header and rule
  annotate("text", x = fa_x_lim[2], y = fa_y_hdr, label = "RPa (IC 95 %)",
           hjust = 1, family = fa_font, fontface = "bold", size = fa_txt,
           colour = fa_grey) +
  annotate("segment", x = fa_x_lim[1], xend = fa_x_lim[2],
           y = fa_y_rule, yend = fa_y_rule, colour = fa_rulec, linewidth = 0.5) +

  # Bars anchored at RPa = 1, then the interval and the point estimate on top
  geom_rect(data = fa_row_df,
            aes(xmin = bar_lo, xmax = bar_hi,
                ymin = y_ci - fa_bar_h, ymax = y_ci + fa_bar_h, fill = group),
            alpha = 0.30) +
  geom_segment(data = fa_row_df,
               aes(x = ci_low, xend = ci_high, y = y_ci, yend = y_ci, colour = group),
               linewidth = 0.7, lineend = "round") +
  geom_segment(data = fa_row_df,
               aes(x = apr, xend = apr,
                   y = y_ci - fa_bar_h - 0.03, yend = y_ci + fa_bar_h + 0.03,
                   colour = group),
               linewidth = 1.5) +

  # Null line (RPa = 1)
  annotate("segment", x = 1, xend = 1, y = fa_y_ax, yend = fa_y_top,
           colour = "#3A3A3A", linewidth = 0.55) +

  # Labels and estimates (white backing)
  fa_label_layer(transmute(fa_row_df, x = fa_x_lim[1], y = y_lab, label),
                 x, label, hjust = 0) +
  fa_label_layer(transmute(fa_row_df, x = fa_x_lim[2], y = y_lab, est_lab),
                 x, est_lab, hjust = 1) +

  # Axis: line, ticks, tick labels, title
  annotate("segment", x = fa_x_lim[1], xend = fa_x_lim[2], y = fa_y_ax, yend = fa_y_ax,
           colour = "#BDBDBD", linewidth = 0.4) +
  annotate("segment", x = fa_x_breaks, xend = fa_x_breaks,
           y = fa_y_ax, yend = fa_y_ax - 0.06, colour = "#BDBDBD", linewidth = 0.4) +
  annotate("text", x = fa_x_breaks, y = fa_y_ax - 0.19,
           label = formatC(fa_x_breaks, format = "g"),
           family = fa_font, size = fa_txt, colour = fa_grey, vjust = 1) +
  annotate("text", x = sqrt(prod(fa_x_lim)), y = 0.04,
           label = "Razón de prevalencia ajustada (RPa, escala logarítmica)",
           family = fa_font, size = fa_txt, colour = fa_grey, vjust = 0) +

  scale_colour_manual(values = fa_cols, guide = "none") +
  scale_fill_manual(values = fa_cols, guide = "none") +
  scale_x_log10(limits = fa_x_lim, expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, fa_Ha), expand = c(0, 0)) +
  coord_cartesian(ylim = c(0, fa_Ha), expand = FALSE, clip = "off") +
  theme_void(base_family = fa_font) +
  theme(plot.margin = margin(fa_mt, fa_mr, fa_mb, fa_ml, "in"))

# ---- V. EXPORT ----------------------------------------------------------------

ggsave(
  filename = "06_results/figures/THEUNION_vDOT_Acceptability_Forest_ES.png",
  plot     = graph_acceptability_forest,
  device   = ragg::agg_png,
  width    = 18.69,   # cm — slide space
  height   = 18.55,   # cm — slide space
  units    = "cm",
  dpi      = 300,
  bg       = "white"
)

message("Figure exported: 06_results/figures/THEUNION_vDOT_Acceptability_Forest_ES.png")


# ==============================================================================
# SCREENING ALGORITHM: vDOT acceptability (vdot_gustaria)
# The Union World Conference 2026 Slides — Figure C (Spanish version)
# Three pre-vDOT checks (motivation, digital skill, education); a flag triggers
# a preparatory intervention and re-assessment instead of exclusion.
# ------------------------------------------------------------------------------
# Same layout and spacing as vDOT_Decision_Algorithm.R (self-efficacy algorithm),
# applied to the first outcome with a blue / green / yellow palette.
#
# Data provenance (no hard-coded estimates):
#   * RPa and 95% CI = cluster-robust (CL) columns of
#     04_data/processed/SENS_vdot_gustaria.csv (final model mv_vdot_gustaria_final).
#     The education step shows the range over its three levels: RPa min-max and
#     the lowest lower / highest upper CI bound.
#   * Every value shown is cross-checked against
#     06_results/tables/MV_vdot_gustaria_FINAL.docx, or the script halts.
# ==============================================================================

library(grid)

# ---- I. DATA -----------------------------------------------------------------

fl_raw <- read.csv("04_data/processed/SENS_vdot_gustaria.csv", check.names = FALSE)

# Rows of the model output behind one step; halts if any term is missing
fl_get <- function(terms) {
  r <- filter(fl_raw, term %in% terms)
  stopifnot("HALT: term missing in SENS_vdot_gustaria.csv" = nrow(r) == length(terms))
  # Every displayed number must exist in the final table (.docx)
  for (i in seq_len(nrow(r))) {
    stopifnot(
      "HALT: estimate not found in MV_vdot_gustaria_FINAL.docx" =
        grepl(sprintf("%.2f", r$aPR[i]), fa_docx_txt, fixed = TRUE) &&
        grepl(sprintf("%.2f to +%.2f", r$CI_low_CL[i], r$CI_high_CL[i]), fa_docx_txt)
    )
  }
  rng <- function(v) if (length(v) == 1) sprintf("%.2f", v) else sprintf("%.2f–%.2f", min(v), max(v))
  list(
    apr = rng(r$aPR),
    ci  = sprintf("%.2f–%.2f", min(r$CI_low_CL), max(r$CI_high_CL))
  )
}

lst_fl <- list(
  list(
    step    = "1  Motivación",
    q       = "¿Ha considerado abandonar el tratamiento anti-TB?",
    res     = fl_get("tto_dejarloDe acuerdo"),
    iv_head = "Entrevista motivacional",
    iv_body = "explorar motivos; el DOT continúa"
  ),
  list(
    step    = "2  Habilidad digital",
    q       = "¿Sabe grabar y enviar un video desde un celular?",
    res     = fl_get("tlf_video_sabeTRUE"),
    iv_head = "Práctica de habilidades",
    iv_body = "grabar, enviar y repetir con retroalimentación; dispositivo si no tiene"
  ),
  list(
    step    = "3  Educación",
    q       = "¿Educación más allá de primaria?",
    res     = fl_get(c("nivel_educacionSecundaria",
                       "nivel_educacionSuperior tecnica",
                       "nivel_educacionSuperior universitaria")),
    iv_head = "Introducción adaptada",
    iv_body = "pasos visuales, palabras simples, teach-back y práctica adicional"
  )
)

fl_store <- fl_get("tto_lugar_vdotTRUE")

# ---- II. CONSTANTS -----------------------------------------------------------

fl_family <- "Aptos"

fl_col <- c(
  dark   = "#1F4E79",   # start / end nodes (blue)
  card   = "#E6F4EC",   # check steps (green)
  card_b = "#A9D3BC",
  g_ink  = "#14532D",
  iv     = "#FFF6D6",   # preparatory interventions (yellow)
  iv_b   = "#D9B63B",
  iv_ink = "#4A3B00",
  amber  = "#A16207",   # flag path
  ink    = "#1A1A2E",
  muted  = "#5F5F5F"
)

fl_W   <- 33 / 2.54               # maximum width: 33 cm
fl_H_max <- 10.5 / 2.54           # maximum height: 10.5 cm
fl_mx  <- 0.15
fl_gap <- 0.42                  # between columns (holds the OK labels)
fl_w_start <- 1.85
fl_w_final <- 1.85
fl_w_stage <- (fl_W - 2 * fl_mx - fl_w_start - fl_w_final - 4 * fl_gap) / 3
fl_pad     <- 0.12
fl_radius  <- 0.12
fl_ct      <- 0.10              # top margin
fl_vgap    <- 0.55              # card -> intervention gap

fl_k_pitch <- 0.0166            # line pitch (in) per point of font size
fl_s_max   <- 18                # PowerPoint reference size (pt)
fl_bf      <- 11                # end-box body text (kept as is)

fl_x_left <- fl_mx + c(
  0,
  fl_w_start + fl_gap,
  fl_w_start + fl_w_stage + 2 * fl_gap,
  fl_w_start + 2 * fl_w_stage + 3 * fl_gap,
  fl_w_start + 3 * fl_w_stage + 4 * fl_gap
)
fl_x_w <- c(fl_w_start, rep(fl_w_stage, 3), fl_w_final)

fl_in_stage <- fl_w_stage - 2 * fl_pad
fl_in_start <- fl_w_start - 2 * fl_pad
fl_in_final <- fl_w_final - 2 * fl_pad

fl_start_head <- "Personas con TB pulmonar sensible"
fl_start_body <- "en DOT en el establecimiento de salud, a quienes se ofrece vDOT"
fl_final_head <- "Incorporar a vDOT con plan de monitoreo individual"
fl_final_note <- "Confirmar además: lugar seguro y privado"

# ---- III. LAYOUT (inches, from measured text) ----------------------------------

fl_gp <- function(size, face = "plain", col = fl_col[["ink"]]) {
  gpar(fontfamily = fl_family, fontsize = size, fontface = face, col = col)
}

# Aptos is registered with systemfonts; measuring needs an open ragg device
ragg::agg_png(tempfile(fileext = ".png"), width = fl_W, height = 5, units = "in", res = 100)

fl_width <- function(s, gp) {
  convertWidth(grobWidth(textGrob(s, gp = gp)), "in", valueOnly = TRUE)
}

# Greedy word wrap to a width in inches; errors if a single word cannot fit
fl_wrap <- function(s, width, gp) {
  words <- strsplit(s, " ", fixed = TRUE)[[1]]
  lines <- character(0)
  cur   <- ""
  for (w in words) {
    trial <- if (nzchar(cur)) paste(cur, w) else w
    if (fl_width(trial, gp) <= width || !nzchar(cur)) {
      cur <- trial
    } else {
      lines <- c(lines, cur)
      cur   <- w
    }
  }
  lines <- c(lines, cur)
  stopifnot("a word exceeds the wrap width" =
              all(vapply(lines, fl_width, numeric(1), gp = gp) <= width + 1e-6))
  lines
}

# Largest size <= size at which every string fits on one line
fl_fit_size <- function(strings, width, size, face) {
  while (size > 8 &&
         max(vapply(strings, fl_width, numeric(1), gp = fl_gp(size, face))) > width) {
    size <- size - 0.5
  }
  size
}

# Largest size <= size at which the longest word of the text still fits the width
fl_fit_word <- function(text, width, size, face) {
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  while (size > 8 &&
         max(vapply(words, fl_width, numeric(1), gp = fl_gp(size, face))) > width) {
    size <- size - 0.5
  }
  size
}

# Full layout for a key size k (step titles and RPa values), a body size b (start
# box and yellow boxes; their headings are b + 1) and a green-card text size g
# (question; CI is g - 1); errors if it cannot fit
fl_build <- function(k, b, g) {
  p <- function(size) fl_k_pitch * size

  val_txt <- vapply(lst_fl, function(st) paste("RPa", st$res$apr), character(1))
  ci_txt  <- vapply(lst_fl, function(st) paste0("IC 95 %: ", st$res$ci), character(1))
  sz <- list(
    step = fl_fit_size(vapply(lst_fl, function(st) st$step, character(1)),
                       fl_in_stage, k, "bold"),
    q    = g,
    val  = fl_fit_size(val_txt, fl_in_stage, k, "bold"),
    ci   = g - 1,
    ivh  = fl_fit_word(paste(vapply(lst_fl, function(st) st$iv_head, character(1)), collapse = " "),
                       fl_in_stage, b + 1, "bold"),
    ivb  = fl_fit_word(paste(vapply(lst_fl, function(st) st$iv_body, character(1)), collapse = " "),
                       fl_in_stage, b, "plain"),
    sh   = fl_fit_word(fl_start_head, fl_in_start, b + 1, "bold"),
    sb   = fl_fit_word(fl_start_body, fl_in_start, b, "plain"),
    fh   = fl_fit_word(fl_final_head, fl_in_final, fl_bf + 1, "bold"),
    fn   = fl_fit_word(fl_final_note, fl_in_final, fl_bf, "plain"),
    fv   = fl_fit_size(paste("RPa", fl_store$apr), fl_in_final, k, "bold"),
    fc   = fl_bf,
    lab  = 12, rev = 11
  )

  st_l <- lapply(seq_along(lst_fl), function(i) {
    st <- lst_fl[[i]]
    st$q_lines   <- fl_wrap(st$q, fl_in_stage, fl_gp(sz$q))
    st$val_txt   <- val_txt[i]
    st$ci_txt    <- ci_txt[i]
    st$ivh_lines <- fl_wrap(st$iv_head, fl_in_stage, fl_gp(sz$ivh, "bold"))
    st$ivb_lines <- fl_wrap(st$iv_body, fl_in_stage, fl_gp(sz$ivb))
    st
  })

  # Card geometry (offsets from the card top)
  nq      <- max(vapply(st_l, function(st) length(st$q_lines), integer(1)))
  q_top   <- 0.50
  rule_o  <- q_top + nq * p(sz$q) + 0.10
  val_o   <- rule_o + 0.12 + p(sz$val) / 2
  ci_o    <- val_o + p(sz$val) / 2 + p(sz$ci) / 2 + 0.02
  ch      <- ci_o + p(sz$ci) / 2 + 0.14

  ih <- max(vapply(st_l, function(st) {
    length(st$ivh_lines) * p(sz$ivh) + length(st$ivb_lines) * p(sz$ivb) + 0.08 + 0.28
  }, numeric(1)))

  start <- list(
    list(lines = fl_wrap(fl_start_head, fl_in_start, fl_gp(sz$sh, "bold", "white")),
         gp = fl_gp(sz$sh, "bold", "white"), pitch = p(sz$sh)),
    list(lines = fl_wrap(fl_start_body,
                         fl_in_start, fl_gp(sz$sb, "plain", "white")),
         gp = fl_gp(sz$sb, "plain", "white"), pitch = p(sz$sb))
  )
  final <- list(
    list(lines = fl_wrap(fl_final_head,
                         fl_in_final, fl_gp(sz$fh, "bold", "white")),
         gp = fl_gp(sz$fh, "bold", "white"), pitch = p(sz$fh)),
    list(lines = fl_wrap(fl_final_note,
                         fl_in_final, fl_gp(sz$fn, "plain", "#DCE8F5")),
         gp = fl_gp(sz$fn, "plain", "#DCE8F5"), pitch = p(sz$fn)),
    list(lines = paste("RPa", fl_store$apr),
         gp = fl_gp(sz$fv, "bold", "white"), pitch = p(sz$fv)),
    list(lines = paste0("IC 95 %: ", fl_store$ci),
         gp = fl_gp(sz$fc, "plain", "white"), pitch = p(sz$fc))
  )
  stack_h <- function(blocks, gap) {
    sum(vapply(blocks, function(b) length(b$lines) * b$pitch, numeric(1))) +
      gap * (length(blocks) - 1)
  }
  # The cards grow (extra room goes to the question block) to hold the taller
  # start / end nodes, so text never has to shrink for lack of height
  node_h <- max(stack_h(start, 0.12), stack_h(final, 0.08)) + 0.28
  q_reg  <- nq * p(sz$q) + max(0, node_h - ch)
  rule_o <- q_top + q_reg + 0.10
  val_o  <- rule_o + 0.12 + p(sz$val) / 2
  ci_o   <- val_o + p(sz$val) / 2 + p(sz$ci) / 2 + 0.02
  ch     <- ci_o + p(sz$ci) / 2 + 0.14

  list(k = k, b = b, g = g, sz = sz, p = p, st = st_l, start = start, final = final,
       q_top = q_top, q_reg = q_reg, rule_o = rule_o, val_o = val_o, ci_o = ci_o,
       ch = ch, ih = ih, H = fl_ct + ch + fl_vgap + ih + 0.10)
}

# Key items at the PowerPoint reference size. Then the largest body size b (start
# and yellow boxes) that fits the slide height, and for that b the largest
# green-card text size g (the green cards have spare room, so g >= b).
fl_L <- NULL
for (b in seq(16, 9, by = -0.5)) {
  for (g in seq(17, b, by = -0.5)) {
    cand <- tryCatch(fl_build(fl_s_max, b, g), error = function(e) NULL)
    if (!is.null(cand) && cand$H <= fl_H_max) {
      fl_L <- cand
      break
    }
  }
  if (!is.null(fl_L)) break
}
dev.off()
stopifnot("HALT: no text size fits the slide" = !is.null(fl_L))

fl_ch <- fl_L$ch
fl_ih <- fl_L$ih
fl_cb <- fl_ct + fl_ch
fl_it <- fl_cb + fl_vgap
fl_ib <- fl_it + fl_ih
fl_H  <- fl_L$H

# ---- IV. DRAWING -----------------------------------------------------------------

fl_ux <- function(x) unit(x, "in")
fl_uy <- function(y) unit(fl_H - y, "in")

fl_box <- function(x, y, w, h, fill, border, lwd = 1.3) {
  grid.roundrect(
    x = fl_ux(x), y = fl_uy(y), width = fl_ux(w), height = fl_ux(h),
    just = c("left", "top"), r = unit(fl_radius, "in"),
    gp = gpar(fill = fill, col = border, lwd = lwd)
  )
}

fl_text <- function(s, x, y, gp, hjust = 0) {
  grid.text(s, x = fl_ux(x), y = fl_uy(y), hjust = hjust, vjust = 0.5, gp = gp)
}

fl_arrow <- function(x, y, col, lty = "solid", lwd = 1.9) {
  grid.lines(
    x = fl_ux(x), y = fl_uy(y),
    arrow = arrow(angle = 24, length = unit(0.12, "in"), type = "closed", ends = "last"),
    gp = gpar(col = col, fill = col, lwd = lwd, lty = lty, linejoin = "mitre", lineend = "butt")
  )
}

# Horizontally centred stack of text blocks (list of lines, gp, pitch) inside a
# box; vertically centred, or from top_pad when given
fl_stack <- function(blocks, x_c, y_top, h, gap = 0.10, top_pad = NULL) {
  total <- sum(vapply(blocks, function(b) length(b$lines) * b$pitch, numeric(1))) +
    gap * (length(blocks) - 1)
  y <- if (is.null(top_pad)) y_top + h / 2 - total / 2 else y_top + top_pad
  for (b in blocks) {
    for (i in seq_along(b$lines)) {
      fl_text(b$lines[i], x_c, y + (i - 0.5) * b$pitch, b$gp, hjust = 0.5)
    }
    y <- y + length(b$lines) * b$pitch + gap
  }
}

ragg::agg_png(
  "06_results/figures/THEUNION_vDOT_Acceptability_Algorithm_ES.png",
  width = fl_W, height = fl_H, units = "in", res = 300, background = "white"
)
grid.newpage()

## ---- IV.1. Start and end nodes ----

fl_box(fl_x_left[1], fl_ct, fl_x_w[1], fl_ch, fl_col[["dark"]], fl_col[["dark"]])
fl_stack(fl_L$start, fl_x_left[1] + fl_x_w[1] / 2, fl_ct, fl_ch, gap = 0.12)

fl_box(fl_x_left[5], fl_ct, fl_x_w[5], fl_ch, fl_col[["dark"]], fl_col[["dark"]])
fl_stack(fl_L$final, fl_x_left[5] + fl_x_w[5] / 2, fl_ct, fl_ch, gap = 0.10)

## ---- IV.2. Check cards and interventions ----

for (k in seq_along(fl_L$st)) {
  st <- fl_L$st[[k]]
  xl <- fl_x_left[k + 1]
  xr <- xl + fl_w_stage
  xc <- xl + fl_w_stage / 2

  fl_box(xl, fl_ct, fl_w_stage, fl_ch, fl_col[["card"]], fl_col[["card_b"]])
  fl_text(st$step, xc, fl_ct + 0.26, fl_gp(fl_L$sz$step, "bold", fl_col[["g_ink"]]), hjust = 0.5)

  # Question block centred in the space between the title and the rule
  y_q <- fl_ct + fl_L$q_top + (fl_L$q_reg - length(st$q_lines) * fl_L$p(fl_L$sz$q)) / 2
  for (i in seq_along(st$q_lines)) {
    fl_text(st$q_lines[i], xc, y_q + (i - 0.5) * fl_L$p(fl_L$sz$q),
            fl_gp(fl_L$sz$q), hjust = 0.5)
  }
  grid.lines(
    x = fl_ux(c(xl + fl_pad, xr - fl_pad)), y = fl_uy(rep(fl_ct + fl_L$rule_o, 2)),
    gp = gpar(col = fl_col[["card_b"]], lwd = 1.2)
  )
  fl_text(st$val_txt, xc, fl_ct + fl_L$val_o,
          fl_gp(fl_L$sz$val, "bold", fl_col[["g_ink"]]), hjust = 0.5)
  fl_text(st$ci_txt, xc, fl_ct + fl_L$ci_o,
          fl_gp(fl_L$sz$ci, "plain", fl_col[["g_ink"]]), hjust = 0.5)

  fl_box(xl, fl_it, fl_w_stage, fl_ih, fl_col[["iv"]], fl_col[["iv_b"]])
  fl_stack(
    list(list(lines = st$ivh_lines, gp = fl_gp(fl_L$sz$ivh, "bold", fl_col[["iv_ink"]]),
              pitch = fl_L$p(fl_L$sz$ivh)),
         list(lines = st$ivb_lines, gp = fl_gp(fl_L$sz$ivb, "plain", fl_col[["iv_ink"]]),
              pitch = fl_L$p(fl_L$sz$ivb))),
    xc, fl_it, fl_ih, gap = 0.10   # vertically centred in the box
  )
}

## ---- IV.3. Connectors ----

fl_ymid <- fl_ct + fl_ch / 2

fl_arrow(c(fl_x_left[1] + fl_x_w[1] + 0.07, fl_x_left[2] - 0.07), rep(fl_ymid, 2), fl_col[["dark"]])

for (k in seq_along(fl_L$st)) {
  xl <- fl_x_left[k + 1]
  xr <- xl + fl_w_stage
  xc <- xl + fl_w_stage / 2

  # Check passed -> next step
  fl_arrow(c(xr + 0.07, fl_x_left[k + 2] - 0.07), rep(fl_ymid, 2), fl_col[["dark"]])
  fl_text("OK", xr + fl_gap / 2, fl_ymid - 0.22,
          fl_gp(fl_L$sz$lab, "bold", fl_col[["dark"]]), hjust = 0.5)

  # Flag -> preparatory intervention
  fl_arrow(rep(xc, 2), c(fl_cb + 0.03, fl_it - 0.04), fl_col[["amber"]])
  fl_text("Alerta", xc - 0.1, fl_cb + fl_vgap / 2,
          fl_gp(fl_L$sz$lab, "bold", fl_col[["amber"]]), hjust = 1)

  # After the intervention: re-assess at the next step
  sx <- xc + 0.60
  ex <- fl_x_left[k + 2] + 0.30   # clear of the next "Alerta" label
  ys <- fl_cb + fl_vgap * 0.66
  fl_arrow(c(sx, sx, ex, ex), c(fl_it, ys, ys, fl_cb + 0.04),
           fl_col[["amber"]], lty = "dashed", lwd = 1.6)
  fl_text("Reevaluar", (sx + ex) / 2, fl_cb + fl_vgap * 0.36,
          fl_gp(fl_L$sz$rev, "plain", fl_col[["amber"]]), hjust = 0.5)
}

dev.off()

# ---- V. CHECKPOINT ---------------------------------------------------------------

stopifnot("HALT: algorithm figure not written" =
            file.exists("06_results/figures/THEUNION_vDOT_Acceptability_Algorithm_ES.png"))
message(sprintf("Figure exported: 06_results/figures/THEUNION_vDOT_Acceptability_Algorithm_ES.png (key %.1f pt, start+yellow body %.1f pt, green cards %.1f pt, %.2f x %.2f in)",
                fl_L$k, fl_L$b, fl_L$g, fl_W, fl_H))
