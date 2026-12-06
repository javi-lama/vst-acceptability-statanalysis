# ==============================================================================
# FOREST PLOT: Determinants of vDOT Self-Efficacy (vdot_dispuesto)
# IDWeek 2026 Slides — Figure 1
# Adjusted Prevalence Ratios with 95% CI (Liang-Zeger / HC1 cluster-robust SE)
# N = 473 | Lima Metropolitan Area, Peru | August–December 2025
# ------------------------------------------------------------------------------
# Data provenance (no hard-coded estimates):
#   * aPR and 95% CI = cluster-robust (CL) columns of
#     04_data/processed/SENS_vdot_dispuesto.csv, written by
#     Phase4_Sensitivity_Analysis_Cluster.R from the final model
#     mv_vdot_dispuesto_final (Phase3_MV_vdot_dispuesto_FINAL.R). Values are
#     identical to 06_results/tables/MV_vdot_dispuesto_FINAL.docx.
#   * The a-priori protected covariates (age, sex, health jurisdiction) are
#     adjustment variables and are not plotted.
# Run from the PROJECT ROOT.
# ==============================================================================

library(ggplot2)
library(dplyr)
library(patchwork)

# ==============================================================================
# I. DATA
# ==============================================================================

# Model term -> English label (academic wording, faithful to the survey items)
fp_labels <- c(
  "nivel_educacionSuperior tecnica"       = "Technical higher education",
  "nivel_educacionSuperior universitaria" = "College education",
  "tto_lugar_vdotTRUE"                    = "Safe and private place for vDOT",
  "nivel_educacionSecundaria"             = "Secondary education",
  "tlf_acceso_futuroProbable"             = "Likely smartphone access in the next 6 months",
  "tto_afecta_presenteModerado-mucho"     = "Daily DOT visits disrupt usual activities",
  "tlf_internet_sininterTRUE"             = "Disrupted internet access in the last 6 months",
  "tto_dificultadDificil"                 = "Daily in-person DOT perceived as difficult",
  "tto_dejarloDe acuerdo"                 = "Considered discontinuing TB treatment",
  "drogasTRUE"                            = "Illicit drug use in the last year",
  "diabetesTRUE"                          = "Diabetes mellitus"
)
fp_protected <- "^(edad|sexo|jurisdiccion)"

fp_raw <- read.csv("04_data/processed/SENS_vdot_dispuesto.csv", check.names = FALSE)

fp_df <- fp_raw %>%
  filter(!grepl(fp_protected, term)) %>%
  transmute(term,
            apr     = aPR,
            ci_low  = CI_low_CL,
            ci_high = CI_high_CL)

# Every plotted term must have a label, and every label must match a model term
stopifnot(
  "HALT: model terms without an English label" = all(fp_df$term %in% names(fp_labels)),
  "HALT: labels without a model term"          = all(names(fp_labels) %in% fp_df$term)
)

# Row layout (top to bottom): group header, its predictors sorted by aPR,
# then a half-row gap before the next group.
fp_df <- fp_df %>%
  mutate(
    label     = unname(fp_labels[term]),
    direction = if_else(apr > 1, "Higher", "Lower"),
    est_lab   = sprintf("%.2f (%.2f–%.2f)", apr, ci_low, ci_high)
  ) %>%
  arrange(desc(direction == "Higher"), desc(apr))

fp_n_hi <- sum(fp_df$direction == "Higher")
fp_n_lo <- sum(fp_df$direction == "Lower")
fp_gap  <- 0.6                                    # extra space between groups

fp_df$y <- c(
  seq(from = fp_n_lo + fp_n_hi + 1 + fp_gap, by = -1, length.out = fp_n_hi),
  seq(from = fp_n_lo, by = -1, length.out = fp_n_lo)
)

fp_head <- data.frame(
  y     = c(max(fp_df$y) + 1, fp_n_lo + 1),
  label = c("Associated with higher self-efficacy",
            "Associated with lower self-efficacy")
)

fp_col_y <- max(fp_head$y) + 1.15                 # column-header row
fp_rule  <- max(fp_head$y) + 0.6                  # rule under the aPR header
fp_grid_top <- max(fp_head$y) + 0.45           # gridlines stop just above group 1
fp_ylim  <- c(0.3, fp_col_y + 0.5)

# ==============================================================================
# II. CONSTANTS
# ==============================================================================

fp_font  <- "Arial"
fp_ink   <- "#1A1A2E"
fp_grey  <- "#5F5F5F"
fp_rulec <- "#9E9E9E"
fp_cols  <- c("Higher" = "#1F5F8B", "Lower" = "#A63D40")  # same poles as Figure 2

fp_pt       <- 15                 # body text, pt
fp_txt      <- fp_pt / .pt        # geom_text size (mm)
fp_x_breaks <- c(0.5, 0.75, 1, 1.5, 2, 3, 4)
fp_x_lim    <- c(0.36, 4.3)

# Shared theme for the text columns: identical y-range, no y-axis,
# zero horizontal margins so patchwork can butt the columns together.
fp_theme <- theme_void(base_family = fp_font) +
  theme(plot.margin = margin(0, 0, 0, 0))

# ==============================================================================
# III. PANELS
# ==============================================================================

# --- (a) Predictor labels ---
fp_p_lab <- ggplot() +
  geom_text(data = fp_head, aes(x = 0, y = y, label = label),
            hjust = 0, family = fp_font, fontface = "bold",
            size = fp_txt, colour = fp_ink) +
  geom_text(data = fp_df, aes(x = 0.04, y = y, label = label),
            hjust = 0, family = fp_font, size = fp_txt, colour = fp_ink) +
  scale_x_continuous(limits = c(0, 1.05), expand = c(0, 0)) +
  coord_cartesian(ylim = fp_ylim, expand = FALSE, clip = "off") +
  fp_theme

# --- (b) Forest ---
fp_p_forest <- ggplot(fp_df, aes(y = y)) +
  # Gridlines and null line span the data rows only (not the header row)
  annotate("segment", x = fp_x_breaks, xend = fp_x_breaks,
           y = fp_ylim[1], yend = fp_grid_top,
           colour = "#EDEDED", linewidth = 0.4) +
  annotate("segment", x = 1, xend = 1, y = fp_ylim[1], yend = fp_grid_top,
           colour = "#3A3A3A", linewidth = 0.55) +
  geom_segment(aes(x = ci_low, xend = ci_high, yend = y, colour = direction),
               linewidth = 0.9, lineend = "round") +
  geom_point(aes(x = apr, colour = direction),
             shape = 15, size = 3.6) +
  scale_colour_manual(values = fp_cols, guide = "none") +
  scale_x_log10(breaks = fp_x_breaks,
                labels = function(x) formatC(x, format = "g"),
                expand = c(0, 0)) +
  coord_cartesian(xlim = fp_x_lim, ylim = fp_ylim, expand = FALSE, clip = "off") +
  labs(x = "Adjusted prevalence ratio (log scale)") +
  theme_minimal(base_family = fp_font, base_size = fp_pt) +
  theme(
    axis.title.y       = element_blank(),
    axis.text.y        = element_blank(),
    axis.text.x        = element_text(size = fp_pt - 1.5, colour = fp_grey,
                                      margin = margin(t = 5)),
    axis.title.x       = element_text(size = fp_pt - 1, colour = fp_grey,
                                      margin = margin(t = 10)),
    axis.line.x        = element_line(colour = "#BDBDBD", linewidth = 0.4),
    axis.ticks.x       = element_line(colour = "#BDBDBD", linewidth = 0.4),
    axis.ticks.length.x = unit(4, "pt"),
    panel.grid         = element_blank(),
    plot.margin        = margin(0, 0, 0, 0)
  )

# --- (c) aPR (95% CI) values ---
fp_p_est <- ggplot() +
  geom_text(data = fp_df, aes(x = 0.1, y = y, label = est_lab),
            hjust = 0, family = fp_font, size = fp_txt, colour = fp_ink) +
  annotate("text", x = 0.1, y = fp_col_y, label = "aPR (95% CI)", hjust = 0,
           family = fp_font, fontface = "bold", size = fp_txt, colour = fp_grey) +
  annotate("segment", x = 0.1, xend = 1, y = fp_rule, yend = fp_rule,
           colour = fp_rulec, linewidth = 0.5) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  coord_cartesian(ylim = fp_ylim, expand = FALSE, clip = "off") +
  fp_theme

graph_determinants_direction <-
  (fp_p_lab | fp_p_forest | fp_p_est) +
  plot_layout(widths = c(4.6, 5.4, 1.75)) +
  plot_annotation(
    theme = theme(plot.margin = margin(t = 18, r = 30, b = 14, l = 30))
  )

# ==============================================================================
# IV. EXPORT
# ==============================================================================

ggsave(
  filename = "06_results/figures/Figure1_vDOT_SelfEfficacy_Determinants.png",
  plot     = graph_determinants_direction,
  device   = ragg::agg_png,
  width    = 13.33,   # inches — 16:9 slide width
  height   = 6.8,
  dpi      = 300,
  bg       = "white"
)

message("Figure exported: 06_results/figures/Figure1_vDOT_SelfEfficacy_Determinants.png")


# ==============================================================================
# LIKERT DISTRIBUTION: vDOT Self-Efficacy (vdot_dispuesto)
# IDWeek 2026 Slides — Figure 2
# Diverging stacked bar anchored at the model cut-point (1-3 = No | 4-5 = Yes)
# N = 473 | 19 healthcare establishments | Lima, Peru
# ------------------------------------------------------------------------------
# Data provenance (no hard-coded numbers):
#   * Analytic sample = df_vdot_clean from the official cleaning script
#     (same source as scripts/04_tables_and_graphs/Acceptability_Likert_Table.R).
#   * Prevalence 95% CI = M1 (HC1 cluster-robust Wald) row of
#     04_data/processed/Prevalence_ClusterRobust_CI_export.csv.
#   * Halts unless levels 4+5 = 200 and N = 473 (pipeline ground truth).
# Run from the PROJECT ROOT.
# ==============================================================================

# ---- I. DATA -----------------------------------------------------------------

# Source the cleaning script in its own environment so none of its objects
# overwrite the forest-plot objects above; silence its vis_miss() plot.
se_env <- new.env()
grDevices::pdf(NULL)
invisible(capture.output(suppressWarnings(suppressMessages(
  source("05_analysis/scripts/01_data_transformation/Dataframe_Cleaning_Organization.R",
         local = se_env)
))))
grDevices::dev.off()

se_levels_es <- c("Muy en desacuerdo",
                  "En desacuerdo",
                  "No estoy en desacuerdo ni de acuerdo",
                  "De acuerdo",
                  "Muy de acuerdo")
se_levels_en <- c("Strongly disagree",
                  "Disagree",
                  "Neither agree nor disagree",
                  "Agree",
                  "Strongly agree")

se_dist <- se_env$df_vdot_clean %>%
  transmute(resp = factor(vdot_dispuesto, levels = se_levels_es,
                          labels = se_levels_en)) %>%
  filter(!is.na(resp)) %>%
  count(resp, .drop = FALSE) %>%
  mutate(lvl = as.integer(resp),
         pct = 100 * n / sum(n))

se_N     <- sum(se_dist$n)
se_n_yes <- sum(se_dist$n[se_dist$lvl >= 4])

stopifnot(
  "HALT: vdot_dispuesto N != 473"            = se_N == 473,
  "HALT: vdot_dispuesto levels 4+5 != 200"   = se_n_yes == 200,
  "HALT: vdot_dispuesto has missing values"  = sum(is.na(se_env$df_vdot_clean$vdot_dispuesto)) == 0
)

# Official cluster-robust prevalence CI (M1: HC1 Wald)
se_ci <- read.csv("04_data/processed/Prevalence_ClusterRobust_CI_export.csv") %>%
  filter(outcome == "vdot_dispuesto", grepl("^M1", method_label))
stopifnot("HALT: CI file estimate does not match 200/473" =
            nrow(se_ci) == 1 && abs(se_ci$estimate - se_n_yes / se_N) < 1e-9)

# Segment geometry: levels 1-3 stack leftward from 0 (level 3 innermost),
# levels 4-5 stack rightward from 0 (level 4 innermost).
se_rect <- bind_rows(
  se_dist %>% filter(lvl <= 3) %>% arrange(desc(lvl)) %>%
    mutate(xmax = -(cumsum(pct) - pct), xmin = -cumsum(pct)),
  se_dist %>% filter(lvl >= 4) %>% arrange(lvl) %>%
    mutate(xmin = cumsum(pct) - pct, xmax = cumsum(pct))
) %>%
  mutate(xmid = (xmin + xmax) / 2)

# Class totals for the brackets above the bar
se_tot <- se_dist %>%
  mutate(side = if_else(lvl <= 3, "no", "yes")) %>%
  group_by(side) %>%
  summarise(n = sum(n), pct = sum(pct), .groups = "drop") %>%
  mutate(
    x0  = if_else(side == "no", -pct, 0.6),
    x1  = if_else(side == "no", -0.6, pct),
    lab = if_else(
      side == "no",
      sprintf("Disagree or neutral:  %.1f%%  (n = %d)", pct, n),
      sprintf("Agree:  %.1f%%  (n = %d)", pct, n)
    )
  )

# ---- II. CONSTANTS -----------------------------------------------------------

se_font <- "Arial"

# Diverging palette: muted red -> neutral grey -> blue. Validated with the
# dataviz palette checker: every adjacent pair passes CVD separation
# (worst dE 16.8, deutan) and the normal-vision floor (worst dE 19.5);
# end segments dark enough for white text (WCAG contrast > 4.5).
se_pal <- setNames(c("#A63D40", "#D8877B", "#D6D5D0", "#6FA2CD", "#1F5F8B"),
                   se_levels_en)
se_txt <- setNames(c("white", "#1A1A1A", "#1A1A1A", "#1A1A1A", "white"),
                   se_levels_en)

se_ink   <- "#1A1A2E"
se_grey  <- "#5F5F5F"
se_yes   <- "#1F5F8B"

se_bar_y <- 1        # bar centre
se_bar_h <- 0.24     # half-height
se_brk_y <- 1.36     # bracket line
se_tick  <- 0.045    # bracket end-tick length

se_x_lim <- c(-60, 60)

# ---- III. PLOT ---------------------------------------------------------------

graph_selfefficacy_likert <- ggplot() +

  # --- Stacked segments ---
  geom_rect(data = se_rect,
            aes(xmin = xmin, xmax = xmax,
                ymin = se_bar_y - se_bar_h, ymax = se_bar_y + se_bar_h,
                fill = resp),
            colour = "white", linewidth = 0.9) +

  # --- Segment labels: percentage, centred ---
  geom_text(data = se_rect,
            aes(x = xmid, y = se_bar_y,
                label = sprintf("%.1f%%", pct), colour = resp),
            family = se_font, fontface = "bold", size = 5.6) +

  # --- Dichotomization cut-point ---
  annotate("segment", x = 0, xend = 0,
           y = se_bar_y - se_bar_h - 0.07, yend = se_brk_y + 0.02,
           colour = se_ink, linewidth = 0.7, linetype = "42") +
  annotate("text", x = 0, y = se_bar_y - se_bar_h - 0.13,
           label = "Dichotomization cut-point",
           family = se_font, fontface = "italic", size = 4.2,
           colour = se_ink) +

  # --- Brackets summarising the dichotomized outcome ---
  geom_segment(data = se_tot,
               aes(x = x0, xend = x1, y = se_brk_y, yend = se_brk_y,
                   colour = side),
               linewidth = 0.6) +
  geom_segment(data = se_tot,
               aes(x = x0, xend = x0, y = se_brk_y, yend = se_brk_y - se_tick,
                   colour = side),
               linewidth = 0.6) +
  geom_segment(data = se_tot,
               aes(x = x1, xend = x1, y = se_brk_y, yend = se_brk_y - se_tick,
                   colour = side),
               linewidth = 0.6) +
  geom_text(data = se_tot,
            aes(x = (x0 + x1) / 2, y = se_brk_y + 0.09, label = lab,
                colour = side, fontface = if_else(side == "yes", "bold", "plain")),
            family = se_font, size = 5.0) +

  # --- Scales ---
  scale_fill_manual(values = se_pal, breaks = se_levels_en, name = NULL) +
  scale_colour_manual(values = c(se_txt, "no" = se_grey, "yes" = se_yes),
                      guide = "none") +
  scale_x_continuous(breaks = seq(-60, 60, 20),
                     labels = function(x) paste0(abs(x), "%"),
                     expand = expansion(add = 1.5)) +
  scale_y_continuous(breaks = NULL) +
  coord_cartesian(xlim = se_x_lim, ylim = c(0.60, 1.50), clip = "off") +

  # --- Labels ---
  labs(x = "Participants (%)", y = NULL) +
  guides(fill = guide_legend(nrow = 1,
                             override.aes = list(colour = NA))) +

  # --- Theme ---
  theme_minimal(base_family = se_font, base_size = 14) +
  theme(
    axis.text.y   = element_blank(),
    axis.text.x   = element_text(size = 13, colour = se_grey,
                                 margin = margin(t = 5)),
    axis.title.x  = element_text(size = 13.5, colour = se_grey,
                                 margin = margin(t = 10)),
    axis.ticks.x  = element_line(colour = "#BDBDBD", linewidth = 0.4),
    axis.ticks.length.x = unit(4, "pt"),
    axis.line.x   = element_line(colour = "#BDBDBD", linewidth = 0.4),

    panel.grid.major.x = element_line(colour = "#ECECEC", linewidth = 0.4),
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),

    legend.position  = "bottom",
    legend.justification = "center",
    legend.text      = element_text(size = 13.5, colour = "#333333",
                                    margin = margin(l = 6, r = 20)),
    legend.key.size  = unit(0.6, "cm"),
    legend.margin    = margin(t = 16),

    plot.margin = margin(t = 16, r = 24, b = 12, l = 24)
  )

# ---- IV. EXPORT --------------------------------------------------------------

ggsave(
  filename = "06_results/figures/Figure2_vDOT_SelfEfficacy_Likert.png",
  plot     = graph_selfefficacy_likert,
  device   = ragg::agg_png,
  width    = 13.33,   # inches — 16:9 slide width
  height   = 4.4,
  dpi      = 300,
  bg       = "white"
)

message("Figure exported: 06_results/figures/Figure2_vDOT_SelfEfficacy_Likert.png")
