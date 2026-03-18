install.packages("tidyverse")
install.packages("lubridate")
install.packages("readxl", repos = "https://cran.r-project.org")
library(lubridate)
library(tidyverse)
library(readxl)
library(ggplot2)
nombre_archivo <- "Viajes.xlsx" # Asegúrate que este sea el nombre correcto
datos_generales <- read_excel(nombre_archivo, sheet = "Base de datos general")

# ---  Preparar Datos ---
datos_preparados <- datos_generales %>% 
  mutate(
    HoraInicio = as.POSIXct(HoraInicio, origin = "1900-01-01"),
    HoraFin = as.POSIXct(HoraFin, origin = "1900-01-01")
  ) %>%
# Creamos columnas que nos dicen el tipo de lugar de origen y destino
   mutate(
    Tipo_Lugar_Origen = case_when(
      `Lugar semántico de Origen` == "Casa donde vive" ~ "Casa",
      `Lugar semántico de Origen` == "Lugar de trabajo" ~ "Trabajo",
      TRUE ~ "Visita"
    ),
    Tipo_Lugar_Destino = case_when(
      `Lugar semántico de Destino` == "Casa donde vive" ~ "Casa",
      `Lugar semántico de Destino` == "Lugar de trabajo" ~ "Trabajo",
      `Motivo del Viaje` == "Por estudio" ~ "Estudio",  # Motivo define base "Estudio"
      TRUE ~ "Visita"
    )
  ) %>%
  # --- Ordenar los datos ---
  group_by(Identificación, Día) %>%
  arrange(HoraInicio, .by_group = TRUE) %>%
  mutate(
    HoraInicio_Siguiente_Viaje = lead(HoraInicio),
    Tiempo_Estancia_min = as.numeric(difftime(HoraInicio_Siguiente_Viaje, HoraFin, units = "mins")),
    Tiempo_Estancia_min = if_else(Tiempo_Estancia_min < 0, NA_real_, Tiempo_Estancia_min)
  ) %>%
  ungroup()


# --- Análisis de Journeys ---

# 2️ Definir bases y detectar Journeys (Casa, Trabajo o Estudio)
bases <- c("Casa", "Trabajo", "Estudio")

datos_journeys <- datos_preparados %>%
  group_by(Identificación, Día) %>%
  mutate(
    Inicio_Journey = Tipo_Lugar_Origen %in% bases,
    Fin_Journey = Tipo_Lugar_Destino %in% bases,
    Grupo_Journey = cumsum(Inicio_Journey)
  ) %>%
  filter(Grupo_Journey != 0) %>%
  group_by(Identificación, Día, Grupo_Journey) %>%
  mutate(Es_Journey_Completo = any(Fin_Journey)) %>%
  filter(Es_Journey_Completo) %>%
  ungroup()

# 3️ Cálculo del TTR por Journey
ttr_journeys <- datos_journeys %>%
  group_by(Identificación, Día, Grupo_Journey) %>%
  summarise(
    Tiempo_Total_Viaje = sum(`Tiempo de duración del viaje en minutos`, na.rm = TRUE),
    Tiempo_Total_Estancia = sum(Tiempo_Estancia_min, na.rm = TRUE),
    Tiempo_Total_Journey = Tiempo_Total_Viaje + Tiempo_Total_Estancia,
    TTR = if_else(Tiempo_Total_Journey > 0, Tiempo_Total_Viaje / Tiempo_Total_Journey, NA_real_),
    .groups = "drop"
  )


#4️ Clasificación de Journeys por tipo
datos_journeys_tipo <- datos_journeys %>%
  group_by(Identificación, Día, Grupo_Journey) %>%
  summarise(
    Bases_Visitadas = n_distinct(na.omit(unlist(list(Tipo_Lugar_Origen, Tipo_Lugar_Destino))[unlist(list(Tipo_Lugar_Origen, Tipo_Lugar_Destino)) %in% bases])),
    Cant_Visitas = sum(Tipo_Lugar_Destino == "Visita"),
    .groups = "drop"
  ) %>%
  mutate(
    Tipo_Journey = case_when(
      Bases_Visitadas == 1 & Cant_Visitas == 1 ~ 1,  # 1 base, 1 visita
      Bases_Visitadas == 1 & Cant_Visitas > 1 ~ 2,   # 1 base, varias visitas
      Bases_Visitadas == 2 & Cant_Visitas == 0 ~ 3,  # 2 bases, sin visita
      Bases_Visitadas == 2 & Cant_Visitas == 1 ~ 4,  # 2 bases, 1 visita
      Bases_Visitadas == 2 & Cant_Visitas > 1 ~ 5,   # 2 bases, varias visitas
      TRUE ~ NA_real_
    )
  )


# 5️⃣ Análisis estadístico del TTR por tipo de Journey
ttr_por_tipo <- ttr_journeys %>%
  left_join(
    datos_journeys_tipo,
    by = c("Identificación", "Día", "Grupo_Journey")
  ) %>%
  group_by(Tipo_Journey) %>%
  summarise(
    Cant_Journeys = n(),
    Promedio_TTR = mean(TTR, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Tipo_Journey)

# ------------------ practico 2 ------------------
personas <- read_csv("Base de datos Personas Exactas (2).csv")

# Unir por Identificación (clave común)
# Preparar la base a trabajar unidas por identificacion
base_completa <- ttr_journeys  %>%
left_join(`personas`, by = "Identificación" )
view(base_completa)

ttr_resumen <- base_completa %>%
  group_by(`Identificación`,`Género`, `Edad`, `Nivel socioeconómico según ingresos`) %>%
  summarise(
    Promedio_TTR = mean(TTR, na.rm = TRUE),
    Cant_Journeys = n(),
    .groups = "drop"
  )

# 3️⃣ Ver el resultado

grafico1 <- ggplot(ttr_resumen, aes(x = `Nivel socioeconómico según ingresos`, 
                         y = Promedio_TTR, 
                         fill = Género)) +  
  geom_col(position = "dodge") +          
  labs(
    title = "Promedio del Travel Time Ratio (TTR) por Nivel Socioeconómico y Género",
    x = "Nivel Socioeconómico",
    y = "Promedio TTR",
    fill = "Género"
  ) +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))
ggsave("mi_grafico_TTR.png", plot = grafico1, width = 10, height = 7)


grafico2 <- ggplot(ttr_resumen, aes(x = Edad, 
                         y = Promedio_TTR, 
                         fill = Género)) +  
  geom_col(position = "dodge") +
  labs(
    title = "Promedio del Travel Time Ratio (TTR) por Edad y Género",
    x = "Edad",
    y = "Promedio TTR",
    color = "Género"
  ) +
  theme_minimal(base_size = 13)
ggsave("mi_grafico2_TTR.png", plot = grafico2, width = 10, height = 7)  

grafico3 <- ggplot(ttr_resumen, aes(x = Edad, 
                         y = Promedio_TTR, 
                         fill = Género)) +  
  geom_col(position = "dodge") +
  labs(
    title = "Promedio del Travel Time Ratio (TTR) por Edad y Género",
    x = "Edad",
    y = "Promedio TTR",
    color = "Género"
  ) +
  theme_minimal(base_size = 13)
ggsave("mi_grafico2_TTR.png", plot = grafico2, width = 10, height = 7)  


grafico4 <- ggplot(ttr_resumen, aes(x = `Nivel socioeconómico según ingresos`, 
                        y = Promedio_TTR, 
                        fill = Género)) +
  geom_col(position = "dodge") +
  facet_wrap(~ Edad) +
  labs(
    title = "Promedio del TTR por Edad, Género y Nivel Socioeconómico",
    x = "Nivel Socioeconómico",
    y = "Promedio TTR"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggsave("mi_grafico4_TTR.png", plot = grafico4, width = 12, height = 8)


grafico_lineas <- ggplot(ttr_resumen, aes(x = `Nivel socioeconómico según ingresos`, 
                                         y = Promedio_TTR, 
                                         color = Género,  # Usamos 'color' para líneas y puntos
                                         group = Género)) + # ¡CLAVE! Le dice a R cómo conectar las líneas
  geom_line(linewidth = 1) +  # Dibuja las líneas
  geom_point(size = 3) +      # Marca los puntos exactos
  facet_wrap(~ Edad) +
  labs(
    title = "Promedio del TTR por Edad, Género y Nivel Socioeconómico",
    x = "Nivel Socioeconómico",
    y = "Promedio TTR",
    color = "Género"  # Actualizamos la leyenda
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

# Para guardarlo:
ggsave("mi_grafico_lineas_TTR.png", plot = grafico_lineas, width = 12, height = 8)

# Para mostrarlo en VS Code (recuerda usar print):
print(grafico_lineas)


