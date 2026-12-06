# ==== vDOT DECISION ALGORITHM (FLOWCHART) ====
# Goals:
# - Redraw the staged vDOT eligibility / intervention algorithm as a slide figure
# - Pull every aPR from the final cluster-robust model output (no typed estimates)
# Input:  04_data/processed/SENS_vdot_dispuesto.csv (cluster-robust CL columns of
#         mv_vdot_dispuesto_final, Phase3_MV_vdot_dispuesto_FINAL.R)
# Output: 06_results/figures/vDOT_Decision_Algorithm.png
# Run from the PROJECT ROOT.

library(dplyr)
library(grid)

# ==== 0. Constants ====

cfg_font_dir <- "/Applications/Microsoft PowerPoint.app/Contents/Resources/DFonts"
cfg_font_files <- file.path(
  cfg_font_dir,
  c("Aptos.ttf", "Aptos-Bold.ttf", "Aptos-Italic.ttf", "Aptos-Bold-Italic.ttf")
)

stopifnot("Aptos font files not found" = all(file.exists(cfg_font_files)))

systemfonts::register_font(
  name       = "Aptos",
  plain      = cfg_font_files[1],
  bold       = cfg_font_files[2],
  italic     = cfg_font_files[3],
  bolditalic = cfg_font_files[4]
)

cfg_family <- "Aptos"

cfg_col <- c(
  dark   = "#3F2B73",   # start / end nodes
  accent = "#4B2E83",   # forward path, aPR values
  card   = "#E4EEF8",
  card_b = "#BCD3EA",
  ink    = "#14213D",
  head   = "#2B6291",   # table headers
  quest  = "#4A6A8A",
  rule   = "#9DBBD8",
  iv     = "#FBEDF0",   # intervention boxes
  iv_b   = "#A23B58",
  iv_ink = "#2A1720",
  muted  = "#5F5F5F"
)

cfg_W      <- 13.33     # slide width, in
cfg_mx     <- 0.20
cfg_w_start <- 1.85
cfg_w_stage <- 2.40
cfg_w_final <- 1.75
cfg_lh     <- 0.235     # body line height, in
cfg_radius <- 0.14

# ==== 1. Data ====

df_apr <- read.csv(
  "04_data/processed/SENS_vdot_dispuesto.csv",
  check.names = FALSE
) %>%
  select(term, apr = aPR)

lst_stage <- list(
  list(
    title    = c("Clinical", "risk factors"),
    question = "Any risk factor present?",
    fwd      = "No",
    down     = "Yes",
    items    = tibble::tribble(
      ~term,                        ~label,
      "diabetesTRUE",               "Diabetes mellitus",
      "drogasTRUE",                 "Illicit drug use in the last year",
      "tto_dejarloDe acuerdo",      "Considered discontinuing TB treatment"
    ),
    action   = "Psychosocial preparatory intervention (e.g., motivational interviewing)",
    loop     = c("Re-assess and", "continue monitoring")
  ),
  list(
    title    = c("Digital literacy", "and access"),
    question = "Adequate digital access?",
    fwd      = "Yes",
    down     = "No",
    items    = tibble::tribble(
      ~term,                        ~label,
      "tlf_acceso_futuroProbable",  "Smartphone access in the next 6 months",
      "tlf_internet_sininterTRUE",  "Disrupted internet access in the last 6 months"
    ),
    action   = "Digital skills training and technology access facilitation",
    loop     = c("Re-assess and", "continue education")
  ),
  list(
    title    = c("Structural and", "adherence factors"),
    question = "Enablers in place?",
    fwd      = "Yes",
    down     = "No",
    items    = tibble::tribble(
      ~term,                        ~label,
      "tto_lugar_vdotTRUE",         "Safe and private space for vDOT",
      "tto_dificultadDificil",      "Daily in-person DOT perceived as difficult"
    ),
    action   = "Address structural barriers and counsel on storage options",
    loop     = c("Re-assess and", "continue monitoring")
  )
)

lst_stage <- lapply(lst_stage, function(st) {
  st$items <- st$items %>%
    left_join(df_apr, by = "term") %>%
    mutate(
      apr_lab = sprintf("%.2f", apr),
      up      = apr > 1
    )
  st
})

# Oracle: the three stages list 3 + 2 + 2 factors; every term must be found in the model output
testthat::expect_equal(
  sum(vapply(lst_stage, function(st) nrow(st$items), integer(1))),
  3 + 2 + 2
)
testthat::expect_false(any(is.na(unlist(lapply(lst_stage, function(st) st$items$apr)))))

# ==== 2. Drawing helpers ====

fn_gp <- function(size, face = "plain", col = cfg_col[["ink"]]) {
  gpar(fontfamily = cfg_family, fontsize = size, fontface = face, col = col)
}

fn_width <- function(s, gp) {
  convertWidth(grobWidth(textGrob(s, gp = gp)), "in", valueOnly = TRUE)
}

# Greedy word wrap to a width in inches; errors if a single word cannot fit
fn_wrap <- function(s, width, gp) {
  words <- strsplit(s, " ", fixed = TRUE)[[1]]
  lines <- character(0)
  cur   <- ""
  for (w in words) {
    trial <- if (nzchar(cur)) paste(cur, w) else w
    if (fn_width(trial, gp) <= width || !nzchar(cur)) {
      cur <- trial
    } else {
      lines <- c(lines, cur)
      cur   <- w
    }
  }
  lines <- c(lines, cur)
  stopifnot("a single word exceeds the wrap width" = all(vapply(lines, fn_width, numeric(1), gp = gp) <= width + 1e-6))
  lines
}

fn_fit <- function(lines, width, gp) {
  stopifnot("manual line exceeds box width" = all(vapply(lines, fn_width, numeric(1), gp = gp) <= width))
  lines
}

# Layout pass needs a device with the registered font loaded
ragg::agg_png(tempfile(fileext = ".png"), width = cfg_W, height = 5, units = "in", res = 100)
gp_row    <- fn_gp(13)
gp_iv     <- fn_gp(13.5, col = cfg_col[["iv_ink"]])
cfg_pad   <- 0.14
cfg_apr_w <- 0.60
cfg_wlab  <- cfg_w_stage - 2 * cfg_pad - cfg_apr_w - 0.12

lst_stage <- lapply(lst_stage, function(st) {
  st$rows <- lapply(st$items$label, fn_wrap, width = cfg_wlab, gp = gp_row)
  st$iv_lines <- fn_wrap(st$action, cfg_w_stage - 2 * cfg_pad, gp_iv)
  st
})

lst_start <- list(
  bold = fn_fit(c("Patient with", "drug-susceptible", "pulmonary TB"),
                cfg_w_start - 2 * cfg_pad, fn_gp(14, "bold", "white")),
  reg  = fn_fit(c("on institutional", "DOT with", "willingness to", "use vDOT"),
                cfg_w_start - 2 * cfg_pad, fn_gp(13.5, "plain", "white"))
)
lst_final <- c("Enroll in", "vDOT with", "individualized", "monitoring", "plan")
invisible(fn_fit(lst_final, cfg_w_final - 2 * cfg_pad, fn_gp(15, "bold", "white")))
dev.off()

# ==== 3. Geometry ====

cfg_gap <- (cfg_W - 2 * cfg_mx - cfg_w_start - 3 * cfg_w_stage - cfg_w_final) / 4

x_left <- cfg_mx + c(
  0,
  cfg_w_start + cfg_gap,
  cfg_w_start + cfg_w_stage + 2 * cfg_gap,
  cfg_w_start + 2 * cfg_w_stage + 3 * cfg_gap,
  cfg_w_start + 3 * cfg_w_stage + 4 * cfg_gap
)
x_w <- c(cfg_w_start, rep(cfg_w_stage, 3), cfg_w_final)

off_title  <- 0.30
off_title_lh <- 0.27
off_quest  <- 0.88
off_head   <- 1.22
off_rule   <- 1.36
off_rows   <- 1.53
cfg_row_gap <- 0.15

card_h <- vapply(lst_stage, function(st) {
  lines <- vapply(st$rows, length, integer(1))
  off_rows + sum(lines) * cfg_lh + (length(lines) - 1) * cfg_row_gap + 0.2
}, numeric(1))
cfg_ch <- max(card_h)

iv_h <- vapply(lst_stage, function(st) length(st$iv_lines) * cfg_lh + 0.34, numeric(1))
cfg_ih <- max(iv_h)

cfg_ct  <- 0.20
cfg_cb  <- cfg_ct + cfg_ch
cfg_vgap <- 1.05
cfg_it  <- cfg_cb + cfg_vgap
cfg_ib  <- cfg_it + cfg_ih
cfg_H   <- cfg_ib + 0.78 + 0.25

# ==== 4. Drawing ====

fn_ux <- function(x) unit(x, "in")
fn_uy <- function(y) unit(cfg_H - y, "in")

fn_box <- function(x, y, w, h, fill, border, lwd = 1.3) {
  grid.roundrect(
    x = fn_ux(x), y = fn_uy(y), width = fn_ux(w), height = fn_ux(h),
    just = c("left", "top"), r = unit(cfg_radius, "in"),
    gp = gpar(fill = fill, col = border, lwd = lwd)
  )
}

fn_text <- function(s, x, y, gp, hjust = 0) {
  grid.text(s, x = fn_ux(x), y = fn_uy(y), hjust = hjust, vjust = 0.5, gp = gp)
}

fn_tri <- function(x, y, up, size = 0.085, col = cfg_col[["accent"]]) {
  xs <- c(x - size, x + size, x)
  ys <- if (up) c(y + size * 0.8, y + size * 0.8, y - size) else c(y - size * 0.8, y - size * 0.8, y + size)
  grid.polygon(x = fn_ux(xs), y = fn_uy(ys), gp = gpar(fill = col, col = NA))
}

fn_arrow <- function(x, y, col, lty = "solid", lwd = 1.9) {
  grid.lines(
    x = fn_ux(x), y = fn_uy(y),
    arrow = arrow(angle = 24, length = unit(0.12, "in"), type = "closed", ends = "last"),
    gp = gpar(col = col, fill = col, lwd = lwd, lty = lty, linejoin = "mitre", lineend = "butt")
  )
}

ragg::agg_png(
  "06_results/figures/vDOT_Decision_Algorithm.png",
  width = cfg_W, height = cfg_H, units = "in", res = 300, background = "white"
)
grid.newpage()

## ---- 4.1. Nodes ----

fn_box(x_left[1], cfg_ct, x_w[1], cfg_ch, cfg_col[["dark"]], cfg_col[["dark"]])
n_start <- length(lst_start$bold) + length(lst_start$reg)
y0 <- cfg_ct + cfg_ch / 2 - (n_start * cfg_lh + 0.1) / 2
for (i in seq_along(lst_start$bold)) {
  fn_text(lst_start$bold[i], x_left[1] + x_w[1] / 2, y0 + (i - 0.5) * cfg_lh,
          fn_gp(14, "bold", "white"), hjust = 0.5)
}
y1 <- y0 + length(lst_start$bold) * cfg_lh + 0.1
for (i in seq_along(lst_start$reg)) {
  fn_text(lst_start$reg[i], x_left[1] + x_w[1] / 2, y1 + (i - 0.5) * cfg_lh,
          fn_gp(13.5, "plain", "white"), hjust = 0.5)
}

fn_box(x_left[5], cfg_ct, x_w[5], cfg_ch, cfg_col[["dark"]], cfg_col[["dark"]])
y2 <- cfg_ct + cfg_ch / 2 - length(lst_final) * 0.27 / 2
for (i in seq_along(lst_final)) {
  fn_text(lst_final[i], x_left[5] + x_w[5] / 2, y2 + (i - 0.5) * 0.27,
          fn_gp(15, "bold", "white"), hjust = 0.5)
}

## ---- 4.2. Stage cards and interventions ----

for (k in seq_along(lst_stage)) {
  st <- lst_stage[[k]]
  xl <- x_left[k + 1]
  xr <- xl + cfg_w_stage

  fn_box(xl, cfg_ct, cfg_w_stage, cfg_ch, cfg_col[["card"]], cfg_col[["card_b"]])

  for (j in seq_along(st$title)) {
    fn_text(st$title[j], xl + cfg_pad, cfg_ct + off_title + (j - 1) * off_title_lh,
            fn_gp(16, "bold"))
  }
  fn_text(st$question, xl + cfg_pad, cfg_ct + off_quest,
          fn_gp(12, "italic", cfg_col[["quest"]]))

  fn_text("Factor", xl + cfg_pad, cfg_ct + off_head, fn_gp(12, "bold", cfg_col[["head"]]))
  fn_text("aPR", xr - cfg_pad, cfg_ct + off_head, fn_gp(12, "bold", cfg_col[["head"]]), hjust = 1)
  grid.lines(
    x = fn_ux(c(xl + cfg_pad, xr - cfg_pad)), y = fn_uy(rep(cfg_ct + off_rule, 2)),
    gp = gpar(col = cfg_col[["rule"]], lwd = 1.2)
  )

  y_row <- cfg_ct + off_rows
  for (j in seq_along(st$rows)) {
    lines <- st$rows[[j]]
    for (i in seq_along(lines)) {
      fn_text(lines[i], xl + cfg_pad, y_row + (i - 0.5) * cfg_lh, gp_row)
    }
    y_first <- y_row + 0.5 * cfg_lh
    fn_tri(xr - cfg_pad - cfg_apr_w + 0.09, y_first, up = st$items$up[j])
    fn_text(st$items$apr_lab[j], xr - cfg_pad, y_first,
            fn_gp(14, "bold", cfg_col[["accent"]]), hjust = 1)
    y_row <- y_row + length(lines) * cfg_lh + cfg_row_gap
  }

  fn_box(xl, cfg_it, cfg_w_stage, cfg_ih, cfg_col[["iv"]], cfg_col[["iv_b"]])
  y_iv <- cfg_it + cfg_ih / 2 - length(st$iv_lines) * cfg_lh / 2
  for (i in seq_along(st$iv_lines)) {
    fn_text(st$iv_lines[i], xl + cfg_w_stage / 2, y_iv + (i - 0.5) * cfg_lh, gp_iv, hjust = 0.5)
  }
}

## ---- 4.3. Connectors ----

y_mid <- cfg_ct + cfg_ch / 2

fn_arrow(c(x_left[1] + x_w[1] + 0.07, x_left[2] - 0.07), rep(y_mid, 2), cfg_col[["accent"]])

for (k in seq_along(lst_stage)) {
  st <- lst_stage[[k]]
  xl <- x_left[k + 1]
  xr <- xl + cfg_w_stage
  xc <- xl + cfg_w_stage / 2

  # Forward path (criterion met -> next stage)
  fn_arrow(c(xr + 0.07, x_left[k + 2] - 0.07), rep(y_mid, 2), cfg_col[["accent"]])
  fn_text(st$fwd, xr + cfg_gap / 2, y_mid - 0.2, fn_gp(12.5, "bold", cfg_col[["accent"]]), hjust = 0.5)

  # Intervention path
  fn_arrow(rep(xc, 2), c(cfg_cb + 0.03, cfg_it - 0.04), cfg_col[["iv_b"]])
  fn_text(st$down, xc - 0.1, cfg_cb + cfg_vgap / 2, fn_gp(12.5, "bold", cfg_col[["iv_b"]]), hjust = 1)

  # After intervention: re-assess at the next stage
  sx <- xc + 0.5
  ex <- x_left[k + 2] + 0.55
  ys <- cfg_cb + 0.68
  fn_arrow(c(sx, sx, ex, ex), c(cfg_it, ys, ys, cfg_cb + 0.04),
           cfg_col[["iv_b"]], lty = "dashed", lwd = 1.6)
  fn_text(st$loop[1], (sx + ex) / 2, cfg_cb + 0.27, fn_gp(11.5, "plain", cfg_col[["iv_b"]]), hjust = 0.5)
  fn_text(st$loop[2], (sx + ex) / 2, cfg_cb + 0.27 + 0.2, fn_gp(11.5, "plain", cfg_col[["iv_b"]]), hjust = 0.5)
}

## ---- 4.4. Footer ----

y_leg <- cfg_ib + 0.40
x_leg <- cfg_mx + 0.05
gp_foot <- fn_gp(10.5, "plain", cfg_col[["muted"]])

fn_tri(x_leg + 0.08, y_leg, up = TRUE)
t_up <- "aPR > 1: higher anticipated self-efficacy for vDOT"
fn_text(t_up, x_leg + 0.24, y_leg, gp_foot)
x_dn <- x_leg + 0.24 + fn_width(t_up, gp_foot) + 0.35
fn_tri(x_dn + 0.08, y_leg, up = FALSE)
fn_text("aPR < 1: lower anticipated self-efficacy for vDOT", x_dn + 0.24, y_leg, gp_foot)

fn_text(
  "aPR, adjusted prevalence ratio (robust Poisson regression, cluster-robust SE); DOT, directly observed therapy; vDOT, video-observed DOT; TB, tuberculosis.",
  x_leg, y_leg + 0.30, gp_foot
)

dev.off()

# ==== 5. Checkpoint ====

# Oracle: figure exported at slide width (13.33 in) and 300 dpi
testthat::expect_true(file.exists("06_results/figures/vDOT_Decision_Algorithm.png"))
con_png <- file("06_results/figures/vDOT_Decision_Algorithm.png", "rb")
hdr_png <- readBin(con_png, "raw", 24)
close(con_png)
testthat::expect_equal(
  sum(as.integer(hdr_png[17:20]) * 256^(3:0)),
  round(cfg_W * 300)
)
