library(readr)
library(stringr)
library(ggplot2)
library(dplyr)
library(tidyr)
# Se importa el TP1 (donde se calculó TTR por persona)
source("Tp1.r")

# Lectura de la base principal
personas <- read_csv("Bdd.csv")

# Unión de bases: se agregan variables sociodemográficas
base_unida <- ttr_por_persona %>%
  left_join(personas, by = "Identificación") %>%
  mutate(
    tipo_rango_edad = str_extract(Edad, "^[^\\.]+")
  ) %>%
  filter(TTR_promedio >= 0)

# ---- Cálculos de TTR promedio por distintos grupos ----
# Por nivel de zona donde vive
ttr_por_nivel_zona <- base_unida %>%
  group_by(`Nivel de zona dónde vive`) %>%
  summarise(
    TTR_promedio = mean(TTR_promedio, na.rm = TRUE),
    Cant_observaciones = n(),
    .groups = "drop"
  )

# Por nivel socioeconómico
ttr_por_nivel_socioeconomico <- base_unida %>%
  group_by(`Nivel socioeconómico según ingresos`) %>%
  summarise(
    TTR_promedio = mean(TTR_promedio, na.rm = TRUE),
    Cant_observaciones = n(),
    .groups = "drop"
  )
# Por género
ttr_por_genero <- base_unida %>%
  group_by(Género) %>%
  summarise(
    TTR_promedio = mean(TTR_promedio, na.rm = TRUE),
    Cant_observaciones = n(),
    .groups = "drop"
  )
# Por rango de edad
ttr_por_edad <- base_unida %>%
  group_by(tipo_rango_edad) %>%
  summarise(
    TTR_promedio = mean(TTR_promedio, na.rm = TRUE),
    Cant_observaciones = n(),
    .groups = "drop"
  )
# Guarda resultados en CSV
write_csv(ttr_por_nivel_zona, "resultados/resultados_tp2_ttr_por_nivel_zona.csv")
write_csv(ttr_por_nivel_socioeconomico, "resultados/resultados_tp2_ttr_por_nivel_socioeconomico.csv")
write_csv(ttr_por_genero, "resultados/resultados_tp2_ttr_por_genero.csv")
write_csv(ttr_por_edad, "resultados/resultados_tp2_ttr_por_edad.csv")

# TTR por nivel socioeconómico
plot_socioeconomico <- ggplot(ttr_por_nivel_socioeconomico, aes(x = `Nivel socioeconómico según ingresos`, y = TTR_promedio)) +
  geom_col(fill = "#005a9c") +
  labs(
    title = "TTR Promedio por Nivel Socioeconómico",
    x = "Nivel Socioeconómico",
    y = "TTR Promedio"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("resultados/plot_ttr_socioeconomico.png", plot = plot_socioeconomico, width = 8, height = 6)

# TTR por nivel de zona donde vive
plot_zona <- ggplot(ttr_por_nivel_zona, aes(x = `Nivel de zona dónde vive`, y = TTR_promedio)) +
  geom_col(fill = "#4a7c59") +
  labs(
    title = "TTR Promedio por Nivel de Zona Residencial",
    x = "Nivel de Zona",
    y = "TTR Promedio"
  ) +
  theme_minimal()

ggsave("resultados/plot_ttr_zona.png", plot = plot_zona, width = 8, height = 6)

# TTR por género
plot_genero <- ggplot(ttr_por_genero, aes(x = Género, y = TTR_promedio)) +
  geom_col(fill = "#c95d63") +
  labs(
    title = "TTR Promedio por Género",
    x = "Género",
    y = "TTR Promedio"
  ) +
  theme_minimal()

ggsave("resultados/plot_ttr_genero.png", plot = plot_genero, width = 8, height = 6)

# TTR por rango de edad
plot_edad <- ggplot(ttr_por_edad, aes(x = factor(tipo_rango_edad, levels = c("A", "B", "C", "D", "E")), y = TTR_promedio)) +
  geom_col(fill = "#7b5e7b") +
  labs(
    title = "TTR Promedio por Grupo de Edad",
    x = "Grupo de Edad",
    y = "TTR Promedio"
  ) +
  theme_minimal()

ggsave("resultados/plot_ttr_edad.png", plot = plot_edad, width = 8, height = 6)

# TTR por nivel de educación
ttr_por_educacion <- base_unida %>%
  group_by(Educación) %>%
  summarise(
    TTR_promedio = mean(TTR_promedio, na.rm = TRUE),
    Cant_observaciones = n(),
    .groups = "drop"
  )
write_csv(ttr_por_educacion, "resultados/resultados_tp2_ttr_por_educacion.csv")

# TTR por ocupación
ttr_por_ocupacion <- base_unida %>%
  group_by(Ocupación) %>%
  summarise(
    TTR_promedio = mean(TTR_promedio, na.rm = TRUE),
    Cant_observaciones = n(),
    .groups = "drop"
  )
write_csv(ttr_por_ocupacion, "resultados/resultados_tp2_ttr_por_ocupacion.csv")

# TTR por día de la semana
ttr_por_dia <- read_csv("resultados/resultados_tp1_ttr_por_dia.csv")

# ---- Gráficos adicionales ----
plot_dia <- ggplot(ttr_por_dia, aes(x = factor(Día, levels = c("Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo")), y = TTR_promedio)) +
  geom_col(fill = "#f28c28") +
  labs(
    title = "TTR Promedio por Día de la Semana",
    x = "Día de la Semana",
    y = "TTR Promedio"
  ) +
  theme_minimal()
ggsave("resultados/plot_ttr_dia.png", plot = plot_dia, width = 8, height = 6)

plot_educacion <- ggplot(ttr_por_educacion, aes(x = Educación, y = TTR_promedio)) +
  geom_col(fill = "#5f9ea0") +
  labs(
    title = "TTR Promedio por Nivel de Educación",
    x = "Nivel de Educación",
    y = "TTR Promedio"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("resultados/plot_ttr_educacion.png", plot = plot_educacion, width = 10, height = 7)

plot_ocupacion <- ggplot(ttr_por_ocupacion, aes(x = Ocupación, y = TTR_promedio)) +
  geom_col(fill = "#e377c2") +
  labs(
    title = "TTR Promedio por Ocupación",
    x = "Ocupación",
    y = "TTR Promedio"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("resultados/plot_ttr_ocupacion.png", plot = plot_ocupacion, width = 10, height = 7)

plot_boxplot_socioeconomico <- ggplot(base_unida, aes(x = `Nivel socioeconómico según ingresos`, y = TTR_promedio, fill = `Nivel socioeconómico según ingresos`)) +
  geom_boxplot(alpha = 0.8) +
  labs(
    title = "Distribución del TTR Promedio por Nivel Socioeconómico",
    subtitle = "Mostrando mediana, cuartiles y valores atípicos",
    x = "Nivel Socioeconómico",
    y = "TTR Promedio (por persona)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")

ggsave("resultados/plot_boxplot_socioeconomico.png", plot = plot_boxplot_socioeconomico, width = 10, height = 7)

plot_lollipop_ocupacion <- ggplot(ttr_por_ocupacion, aes(x = reorder(Ocupación, TTR_promedio), y = TTR_promedio)) +
  geom_segment(aes(xend = reorder(Ocupación, TTR_promedio), yend = 0), color = "grey50") +
  geom_point(color = "#e377c2", size = 4) +
  coord_flip() +
  labs(
    title = "TTR Promedio por Ocupación",
    subtitle = "Alternativa a gráfico de barras",
    x = "",
    y = "TTR Promedio"
  ) +
  theme_minimal()

ggsave("resultados/plot_lollipop_ocupacion.png", plot = plot_lollipop_ocupacion, width = 10, height = 8)

plot_dumbbell_genero <- ggplot(data = ttr_por_genero, aes(y = "TTR Promedio", x = TTR_promedio, color = Género)) +
    geom_line(aes(group = "TTR Promedio"), color = "grey", linewidth = 2, alpha = 0.5) +
    geom_point(size = 5) +
    scale_color_manual(values = c("Femenino" = "#c95d63", "Masculino" = "#005a9c")) +
    labs(
        title = "Diferencia en TTR Promedio por Género",
        subtitle = "Visualizando la brecha entre categorías",
        x = "TTR Promedio",
        y = ""
    ) +
    theme_minimal() +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), panel.grid.major.y = element_blank())

ggsave("resultados/plot_dumbbell_genero.png", plot = plot_dumbbell_genero, width = 8, height = 4)

datos_piramide <- base_unida %>%
  group_by(Género, `Nivel socioeconómico según ingresos`) %>%
  summarise(
    TTR_promedio = mean(TTR_promedio, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    TTR_promedio_piramide = ifelse(Género == "Masculino", -TTR_promedio, TTR_promedio)
  )

orden_niveles_socioeconomicos <- c(
  "D2/E - Clase Baja",
  "D1 - Clase Baja Superior",
  "C3 - Clase Media Típica",
  "C2 - Clase Media Alta",
  "ABC1 - Clase Top"
)

datos_piramide$`Nivel socioeconómico según ingresos` <- factor(
  datos_piramide$`Nivel socioeconómico según ingresos`,
  levels = orden_niveles_socioeconomicos
)

plot_piramide_ttr <- ggplot(datos_piramide, aes(y = `Nivel socioeconómico según ingresos`, x = TTR_promedio_piramide, fill = Género)) +
  geom_col() +
  scale_fill_manual(values = c("Femenino" = "#c95d63", "Masculino" = "#005a9c")) +
  labs(
    title = "TTR Promedio por Nivel Socioeconómico y Género",
    x = "TTR Promedio",
    y = "Nivel Socioeconómico",
    fill = "Género"
  ) +
  scale_x_continuous(
    breaks = seq(-0.5, 0.5, 0.1),
    labels = abs(seq(-0.5, 0.5, 0.1))
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5),
    axis.text.y = element_text(size = 10),
    axis.title.x = element_text(size = 10),
    axis.title.y = element_text(size = 10)
  )

ggsave("resultados/plot_piramide_ttr_socioeconomico_genero.png", plot = plot_piramide_ttr, width = 10, height = 7)

datos_piramide_edad <- base_unida %>%
  group_by(Género, Edad, tipo_rango_edad) %>%
  summarise(
    TTR_promedio = mean(TTR_promedio, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    TTR_promedio_piramide = ifelse(Género == "Masculino", -TTR_promedio, TTR_promedio)
  ) %>%
  arrange(tipo_rango_edad) %>%
  mutate(Edad = factor(Edad, levels = unique(Edad)))

plot_piramide_edad <- ggplot(datos_piramide_edad, aes(y = Edad, x = TTR_promedio_piramide, fill = Género)) +
  geom_col() +
  scale_fill_manual(values = c("Femenino" = "#c95d63", "Masculino" = "#005a9c")) +
  labs(
    title = "TTR Promedio por Rango de Edad y Género",
    x = "TTR Promedio",
    y = "Rango de Edad",
    fill = "Género"
  ) +
  scale_x_continuous(
    breaks = seq(-0.5, 0.5, 0.1),
    labels = abs(seq(-0.5, 0.5, 0.1))
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5)
  )

ggsave("resultados/plot_piramide_ttr_edad_genero.png", plot = plot_piramide_edad, width = 10, height = 7)
