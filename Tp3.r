# Practico 3 Analisis de emociones  
#--------------------------------------------------------------
#------------------ Análisis de emociones por escenario ------------------
#--------------------------------------------------------------

library(lubridate)
library(tidyverse)
library(readxl)
library(ggplot2)
# --- 2. Leer archivo ---
nombre_archivo3 <- "Tercer Práctico Escenarios.xlsx"
datos <- read_excel(nombre_archivo3)

# --- 3. Clasificación de escenarios ---
datos_clasificados <- datos %>%
  mutate(
    Escenario = case_when(
      # Deber: trabajo, estudio, trámites, salud, tareas domésticas
      `Etiqueta Actividad Resumida` %in% c("Trabajó", "Estudio", "Trámites o Salud", "Tareas domésticas (comida, cuida a los hijos, mascotas)") ~ "Deber",
      
      # Ocio en el hogar
      `Lugar de actividad` == "Casa donde vive" & `Etiqueta Actividad Resumida` %in% c("Entretenimiento (radio, televisión, computadora, juego en casa)",
                                                                           "Dedicación personal (comió, bañó, descansó)") ~ "Ocio_Hogar",

      # Socialización
      `Etiqueta Interacción` %in% c("Con familia", "Con amigos") ~ "Socialización",
      
      # Relaciones laborales
      `Etiqueta Interacción` == "Con compañeros de trabajo / escuela / club" ~ "Relaciones_Laborales",
      
      TRUE ~ "Otro"
    )
  )

# --- 4. Emociones a ponderar ---
emociones <- c("Preocupación", "Prisa", "Irritación", "Depresión", "Tensión", "Calma", "Disfrute")

# Agrego A_gusto solo para socialización y relaciones laborales
datos_ponderados <- datos_clasificados %>%
  mutate(
    across(all_of(emociones), ~ .x * `Total en minutos de la actividad`, .names = "pond_{col}")
  )

# Paso 2: Calcular A_gusto sólo para socialización y relaciones laborales
datos_ponderados <- datos_ponderados %>%
  mutate(
    A_gusto_pond = if_else(Escenario %in% c("Socialización", "Relaciones_Laborales"),
                           A_gusto * `Total en minutos de la actividad`, NA_real_)
  )

# Paso 3: Agrupar y calcular promedios ponderados
resultados_sencillo <- datos_ponderados %>%
  group_by(identificacion, Escenario) %>%
  summarise(
    Preocupación = sum(pond_Preocupación, na.rm = TRUE) / sum(`Total en minutos de la actividad`, na.rm = TRUE),
    Prisa         = sum(pond_Prisa, na.rm = TRUE) / sum(`Total en minutos de la actividad`, na.rm = TRUE),
    Irritación    = sum(pond_Irritación, na.rm = TRUE) / sum(`Total en minutos de la actividad`, na.rm = TRUE),
    Depresión     = sum(pond_Depresión, na.rm = TRUE) / sum(`Total en minutos de la actividad`, na.rm = TRUE),
    Tensión       = sum(pond_Tensión, na.rm = TRUE) / sum(`Total en minutos de la actividad`, na.rm = TRUE),
    Calma         = sum(pond_Calma, na.rm = TRUE) / sum(`Total en minutos de la actividad`, na.rm = TRUE),
    Disfrute      = sum(pond_Disfrute, na.rm = TRUE) / sum(`Total en minutos de la actividad`, na.rm = TRUE),
    A_gusto       = sum(A_gusto_pond, na.rm = TRUE) /
                    sum(`Total en minutos de la actividad`[Escenario %in% c("Socialización", "Relaciones_Laborales")], na.rm = TRUE),
    .groups = "drop"
  )
personas <- unique(resultados_sencillo$identificacion)

for (p in personas) {
  cat("\n\n==============================\n")
  cat(" Persona:", p, "\n")
  cat("==============================\n")
  print(resultados_sencillo %>% filter(identificacion == p))
}

resultados_largo <- resultados_sencillo %>%
  pivot_longer(
    cols = c(Preocupación, Prisa, Irritación, Depresión, Tensión, Calma, Disfrute, A_gusto),
    names_to = "Emocion",
    values_to = "Valor"
  )

# Gráfico: Heatmap por escenario (promedios ponderados)
ggplot(resultados_largo, aes(x = Escenario, y = Emocion, fill = Valor)) +
  geom_tile(color = "#ffffff") +
  scale_fill_gradient(low = "lightyellow", high = "red") +
  labs(
    title = "Mapa de calor de emociones ponderadas por Escenario",
    x = "Escenario",
    y = "Emoción",
    fill = "Valor\nponderado"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 25, hjust = 1),
    plot.title = element_text(face = "bold")
  )