# ==== GRAPH: KNOWLEDGE SCORE ====

# Libraries:
library(tidyverse)
library(ggpubr)

# We will use df_stat as the base cause TRUE option is the correct answer.

# Step A: Create a counter for the amount of correct answers for each participant, separated by question category and in total

df_graph <- df_stat %>%
  mutate(
    know_score_naturaleza = ((rowSums(select(
      .,
      tb_es_infecciosa,
      tb_tiene_cura,
      tb_tratamiento_duracion
    ), na.rm = TRUE) / 3) * 100),
    know_score_contagio = ((rowSums(select(
      .,
      all_of(starts_with("tb_contagio_"))
    ), na.rm = TRUE) / 7) * 100),
    know_score_riesgo = ((rowSums(select(
      .,
      all_of(starts_with("tb_riesgo_"))
    ), na.rm = TRUE) / 11) * 100),
    know_score_tto = ((rowSums(select(
      .,
      all_of(starts_with("tto_evita_"))
    ), na.rm = TRUE) / 5) * 100),
    know_score_total = ((rowSums(
      select(
        .,
        tb_es_infecciosa,
        tb_tiene_cura,
        tb_tratamiento_duracion,
        all_of(starts_with("tb_contagio_")),
        all_of(starts_with("tb_riesgo_")),
        all_of(starts_with("tto_evita_"))
      ),
      na.rm = TRUE
    ) / 26) * 100)
  )

# Visualizing distribution:
hist(df_graph$know_score_naturaleza)
hist(df_graph$know_score_contagio)
hist(df_graph$know_score_riesgo)
hist(df_graph$know_score_tto)
hist(df_graph$know_score_total)

# Step B: Create a boxplot comparing the counters of correct answer by vdot_gustaria TRUE and FALSE

graph_knowledge_vdot_gustaria <- ggplot(
  data = df_graph,
  aes(x = know_score_total, y = vdot_gustaria, fill = vdot_gustaria)
) +
  geom_boxplot(width = 0.7) +
  scale_fill_manual(
    values = c("FALSE" = "#ca92a8", "TRUE" = "#78cdd0"),
    labels = c("No", "Sí")
  ) +
  labs(
    title = NULL,
    x = "Porcentaje de respuestas correctas (%)",
    y = NULL,
    fill = "Aceptabilidad de Uso"
  ) +
  theme_classic() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    legend.position = "top",
    text = element_text(size = 12)
  )

graph_knowledge_vdot_gustaria

# Step C: Create a boxplot comparing the counters of correct answer by vdot_dispuesto TRUE and FALSE

graph_knowledge_vdot_dispuesto <- ggplot(
  data = df_graph,
  aes(x = know_score_total, y = vdot_dispuesto, fill = vdot_dispuesto)
) +
  geom_boxplot(width = 0.7) +
  scale_fill_manual(
    values = c("FALSE" = "#ca92a8", "TRUE" = "#78cdd0"),
    labels = c("No", "Sí")
  ) +
  labs(
    title = NULL,
    x = "Porcentaje de respuestas correctas (%)",
    y = NULL,
    fill = "Disposición al Cumplimiento"
  ) +
  theme_classic() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    legend.position = "top",
    text = element_text(size = 12)
  )

graph_knowledge_vdot_dispuesto

# Step D: Create a grid for the boxplots

library(patchwork)

graph_knowledge_complete <-
  graph_knowledge_vdot_gustaria +
    graph_knowledge_vdot_dispuesto +
    plot_annotation(
      tag_levels = list(c("3A", "3B")),
      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))
    ) +
    plot_layout(heights = c(1, 1)) &
    theme(plot.tag = element_text(face = "bold", size = 16))

graph_knowledge_complete

ggsave("06_results/figures/graph_knowledge_complete_tesis_final.png", graph_knowledge_complete, width = 8, height = 8, dpi = 300, bg = "white")

# ==== GRAPH - TOTAL TIME AND MONEY INVESTED ====

# A. Dinero total invertido by vdot_gustaria

graph_dinero_vdot_gustaria <- df_graph %>%
  filter(dinero_total_invertido > 0) %>%
  ggplot(aes(x = dinero_total_invertido, y = vdot_gustaria, fill = vdot_gustaria)) +
  geom_boxplot(width = 0.7) +
  scale_fill_manual(
    values = c("FALSE" = "#ca92a8", "TRUE" = "#78cdd0"),
    labels = c("No", "Sí")
  ) +
  labs(
    title = NULL,
    x = "Dinero (S/) total invertido mensualmente",
    y = NULL,
    fill = "Aceptabilidad vDOT por Actitud affectiva"
  ) +
  theme_classic() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    legend.position = "top",
    text = element_text(size = 12)
  ) +
  coord_cartesian(xlim = c(0, 300))

graph_dinero_vdot_gustaria

# B. Dinero total invertido by vdot_dispuesto

graph_dinero_vdot_dispuesto <- df_graph %>%
  filter(dinero_total_invertido > 0) %>%
  ggplot(aes(x = dinero_total_invertido, y = vdot_dispuesto, fill = vdot_dispuesto)) +
  geom_boxplot(width = 0.7) +
  scale_fill_manual(
    values = c("FALSE" = "#ca92a8", "TRUE" = "#78cdd0"),
    labels = c("No", "Sí")
  ) +
  labs(
    title = NULL,
    x = "Dinero (S/) total invertido mensualmente",
    y = NULL,
    fill = "Aceptabilidad vDOT por Autoeficacia"
  ) +
  theme_classic() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    legend.position = "top",
    text = element_text(size = 12)
  ) +
  coord_cartesian(xlim = c(0, 300))

graph_dinero_vdot_dispuesto

# C. Tiempo total invertido by vdot_gustaria

graph_tiempo_vdot_gustaria <- df_graph %>%
  ggplot(aes(x = tiempo_total_invertido, y = vdot_gustaria, fill = vdot_gustaria)) +
  geom_boxplot(width = 0.7) +
  scale_fill_manual(
    values = c("FALSE" = "#ca92a8", "TRUE" = "#78cdd0"),
    labels = c("No", "Sí")
  ) +
  labs(
    title = NULL,
    x = "Tiempo (minutos) total invertido diarios",
    y = NULL,
    fill = "Aceptabilidad vDOT por Actitud affectiva"
  ) +
  theme_classic() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    legend.position = "top",
    text = element_text(size = 12)
  ) +
  coord_cartesian(xlim = c(0, 150))

graph_tiempo_vdot_gustaria

# D. Tiempo total invertido by vdot_dispuesto

graph_tiempo_vdot_dispuesto <- df_graph %>%
  ggplot(aes(x = tiempo_total_invertido, y = vdot_dispuesto, fill = vdot_dispuesto)) +
  geom_boxplot(width = 0.7) +
  scale_fill_manual(
    values = c("FALSE" = "#ca92a8", "TRUE" = "#78cdd0"),
    labels = c("No", "Sí")
  ) +
  labs(
    title = NULL,
    x = "Tiempo (minutos) total invertido diarios",
    y = NULL,
    fill = "Aceptabilidad vDOT por Autoeficacia"
  ) +
  theme_classic() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    legend.position = "top",
    text = element_text(size = 12)
  ) +
  coord_cartesian(xlim = c(0, 150))

graph_tiempo_vdot_dispuesto

# E. Create a grid for the boxplots

library(patchwork)

graph_inversion_complete <-
  graph_dinero_vdot_gustaria +
    graph_tiempo_vdot_gustaria +
    graph_dinero_vdot_dispuesto +
    graph_tiempo_vdot_dispuesto +
    plot_annotation(
      tag_levels = list(c("2A", "2B")),
      title = "Inversión de Tiempo y Dinero según Aceptabilidad a vDOT",
      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))
    ) +
    plot_layout(heights = c(1, 1)) &
    theme(plot.tag = element_text(face = "bold", size = 16))

graph_inversion_complete

ggsave("06_results/figures/graph_inversion_complete.png", graph_inversion_complete, width = 10, height = 8, dpi = 300, bg = "white")

# ==== GRAPH - ACCEPTABILITY BY NIVEL EDUCATIVO ====

# A. Nivel education in vdot_gustaria
graph_niveleducativo_vdot_gustaria <- df_graph %>%
  filter(!is.na(nivel_educacion)) %>%
  mutate(nivel_educacion = factor(case_when(
    nivel_educacion == "Superior universitaria" ~ "Superior universitaria",
    nivel_educacion == "Superior tecnica" ~ "Superior técnica",
    nivel_educacion == "Secundaria" ~ "Secundaria",
    nivel_educacion == "Primaria" ~ "Primaria",
    TRUE ~ as.character(nivel_educacion)
  ), levels = c("Primaria", "Secundaria", "Superior técnica", "Superior universitaria"))) %>%
  ggplot(aes(y = nivel_educacion)) +
  geom_bar(
    width = 0.7,
    aes(fill = vdot_gustaria),
    position = "fill"
  ) +
  scale_fill_manual(
    values = c("FALSE" = "#ca92a8", "TRUE" = "#78cdd0"),
    labels = c("No", "Sí")
  ) +
  labs(
    title = NULL,
    x = "Porcentaje de participantes (%)",
    y = "Nivel Educativo más alto alcanzado",
    fill = "Acceptabilidad de Uso"
  ) +
  theme_classic() +
  theme(
    axis.ticks.y = element_blank(),
    legend.position = "top",
    text = element_text(size = 12)
  )

graph_niveleducativo_vdot_gustaria

# B. Nivel education in vdot_dispuesto
graph_niveleducativo_vdot_dispuesto <- df_graph %>%
  filter(!is.na(nivel_educacion)) %>%
  mutate(nivel_educacion = factor(case_when(
    nivel_educacion == "Superior universitaria" ~ "Superior universitaria",
    nivel_educacion == "Superior tecnica" ~ "Superior técnica",
    nivel_educacion == "Secundaria" ~ "Secundaria",
    nivel_educacion == "Primaria" ~ "Primaria",
    TRUE ~ as.character(nivel_educacion)
  ), levels = c("Primaria", "Secundaria", "Superior técnica", "Superior universitaria"))) %>%
  ggplot(aes(y = nivel_educacion)) +
  geom_bar(
    width = 0.7,
    aes(fill = vdot_dispuesto),
    position = "fill"
  ) +
  scale_fill_manual(
    values = c("FALSE" = "#ca92a8", "TRUE" = "#78cdd0"),
    labels = c("No", "Sí")
  ) +
  labs(
    title = NULL,
    x = "Porcentaje de participantes (%)",
    y = "Nivel Educativo más alto alcanzado",
    fill = "Disposición al Cumplimiento"
  ) +
  theme_classic() +
  theme(
    axis.ticks.y = element_blank(),
    legend.position = "top",
    text = element_text(size = 12)
  )

graph_niveleducativo_vdot_dispuesto

# C. Grid Plot
library(patchwork)

graph_niveleducativo_complete <-
  graph_niveleducativo_vdot_gustaria +
    graph_niveleducativo_vdot_dispuesto +
    plot_annotation(
      tag_levels = list(c("2A", "2B")),
      theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))
    ) +
    plot_layout(heights = c(1, 1)) &
    theme(plot.tag = element_text(face = "bold", size = 16))

graph_niveleducativo_complete

ggsave("06_results/figures/graph_niveleducativo_complete_tesis_final.png", graph_niveleducativo_complete, width = 8, height = 10, dpi = 300, bg = "white")

# ==== 4-GRAPH FUSION ====

graph_4panel_complete <- 
  graph_niveleducativo_vdot_gustaria +
  graph_niveleducativo_vdot_dispuesto +
  graph_knowledge_vdot_gustaria +
  graph_knowledge_vdot_dispuesto +
  plot_annotation(
    tag_levels = list(c("2A", "2B", "2C", "2D")),
    theme = theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))
  ) +
  plot_layout(ncol = 2, nrow = 2, heights = c(1, 1), widths = c(1, 1)) & 
  theme(plot.tag = element_text(face = "bold", size = 16))

graph_4panel_complete

ggsave("06_results/figures/graph_4panel_complete.png", graph_4panel_complete, width = 14, height = 10, dpi = 300, bg = "white")
