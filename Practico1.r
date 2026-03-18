install.packages("tidyverse")
install.packages("lubridate")
install.packages("readxl", repos = "https://cran.r-project.org")
library(tidyverse)
library(lubridate)
library(readxl)
#Para este trabajo, no necesitas aprender todo R. Solo necesitas un par de herramientas súper poderosas. Usaremos una colección de paquetes llamada tidyverse, que hace que la manipulación de datos sea lógica e intuitiva.
#El Data Frame (o tibble): Piensa que es tu hoja de cálculo de Excel, pero dentro de R. Es una tabla con filas y columnas.
#La Tubería Mágica (%>%): Este es el operador más importante de tidyverse. Se lee como "y luego". Te permite encadenar acciones de una manera súper legible. Por ejemplo: toma_los_datos %>% y_luego_filtra_esto %>% y_luego_calcula_aquello.
#Los 5 Verbos de dplyr (un paquete dentro de tidyverse):
#mutate(): Crea nuevas columnas o modifica existentes (por ejemplo, para calcular la duración de un viaje).
#filter(): Filtra filas que cumplen una condición (por ejemplo, quédate solo con los viajes "Al Trabajo").
#group_by(): Agrupa los datos por una o más columnas (por ejemplo, agrupa todos los viajes de una misma persona).
#summarise(): Resume los datos agrupados en una sola fila (por ejemplo, calcula el promedio de tiempo después de agrupar).
#arrange(): Ordena las filas (por ejemplo, por persona y luego por hora de inicio para ver la secuencia de viajes).




# Tr: tiempo total de viaje (travel time)
# 𝑇𝑎:Tiempo total de actividad (activity time)
# TTR: Travel Time Ratio = Tr / (Tr + Ta)

nombre_archivo <- "Viajes.xlsx"
datos_viajes <- read_excel(nombre_archivo, sheet = "Base de datos general")

colnames(datos_viajes)

base_hogar <- c("Volver a Casa")
base_trabajo <- c("Al Trabajo")  
base_estudio <- c("Por estudio")

head(datos_viajes, 10)
#------------------------------------------
#  Journey tipo 1 — Base → Actividad → Base
#------------------------------------------
datos_journeys <- datos_viajes %>%
  arrange(`Identificación`, `Día`, `HoraInicio`) %>%   # asegurar orden temporal
  mutate(
    Estado = case_when(
      `Motivo del Viaje` %in% c("Volver a Casa", "Al Trabajo", "Por estudio") ~ "Base",
      TRUE ~ "Actividad"
    ),
    cambio_base = Estado == "Base" & lag(Estado) != "Base"
  ) %>%
  group_by(`Identificación`, `Día`) %>%
  mutate(
    id_journey = cumsum(cambio_base)   # marca cada secuencia base→base
  )
view(datos_journeys)
journey_tipo_1 <- datos_viajes %>%
  mutate(
    Estado = case_when(
      `Motivo del Viaje` %in% c(base_hogar, base_estudio, base_trabajo) ~ "Base",
      TRUE ~ "Actividad"
    )
  ) %>%
  group_by(`Identificación`, `Día`) %>%
  mutate(Siguiente_Estado = lead(Estado)) %>%
  filter(Estado == "Actividad" & Siguiente_Estado == "Base") %>%
  summarise(
    T_r = sum(`Tiempo de duración del viaje en minutos`, na.rm = TRUE),
    T_a = T_r,  # Se asume simetría ida-vuelta
    TTR = T_r / (T_r + T_a),
    Cantidad_Journeys = n(),
    .groups = "drop"
  )

#------------------------------------------
# . Journey tipo 2 — Varias actividades seguidas antes de volver a la base
#------------------------------------------
journey_tipo_2 <- datos_viajes %>%
  mutate(
    Estado = case_when(
      `Motivo del Viaje` %in% c(base_hogar, base_estudio, base_trabajo) ~ "Base",
      TRUE ~ "Actividad"
    )
  ) %>%
  group_by(`Identificación`, `Día`) %>%
  mutate(Siguiente_Estado = lead(Estado)) %>%
  filter(Estado == "Actividad" & lag(Estado) == "Actividad") %>%
  summarise(
    T_total = sum(`Tiempo de duración del viaje en minutos`, na.rm = TRUE),
    T_r = T_total / n(), # promedio de traslado
    T_a = T_total - T_r,
    TTR = T_r / (T_r + T_a),
    Cantidad_Paradas = n(),
    Cantidad_Journeys = n(),
    .groups = "drop"
  )

#------------------------------------------
#  Journey tipo 3 — Solo base (sin actividades)
#------------------------------------------
journey_tipo_3 <- datos_viajes %>%
mutate(
    Estado = case_when(
      `Motivo del Viaje` %in% c(base_hogar, base_estudio, base_trabajo) ~ "Base",
      TRUE ~ "Actividad"
    )
  ) %>%
  group_by(`Identificación`, `Día`) %>%
  filter(sum(Estado == "Actividad", na.rm = TRUE) == 0) %>%   # Solo bases
  summarise(
    T_r = sum(`Tiempo de duración del viaje en minutos`, na.rm = TRUE), # Tiempo total de viaje
    T_a = T_r,  # Se asume simetría entre ida y vuelta
    TTR = T_r / (T_r + T_a),  # Travel Time Ratio
    Cantidad_Journeys = n(),
    .groups = "drop"
  )
#------------------------------------------
# Journey tipo 4 — Actividades con base intermedia
#------------------------------------------
tiempo_base_promedio <- mean(datos_viajes$`Tiempo de duración del viaje en minutos`, na.rm = TRUE)

journey_tipo_4 <- datos_viajes %>%
  mutate(
    Estado = case_when(
      `Motivo del Viaje` %in% c(base_hogar, base_estudio, base_trabajo) ~ "Base",
      TRUE ~ "Actividad"
    )
  ) %>%
  group_by(`Identificación`, `Día`) %>%
  filter(Estado == "Actividad") %>%
  summarise(
    T_r_real = sum(`Tiempo de duración del viaje en minutos`, na.rm = TRUE),
    T_r = pmax(T_r_real - tiempo_base_promedio, 0),  # evitar negativos
    T_a = T_r_real,
    TTR = ifelse((T_r + T_a) > 0, T_r / (T_r + T_a), NA_real_),
    Cantidad_Journeys = n(),
    .groups = "drop"
  )

#------------------------------------------
# Journey tipo 5 — Secuencia larga de actividades sin retorno inmediato
#------------------------------------------
journey_tipo_5 <- datos_viajes %>%
  mutate(
    Estado = case_when(
      `Motivo del Viaje` %in% c(base_hogar, base_estudio, base_trabajo) ~ "Base",
      TRUE ~ "Actividad"
    )
  ) %>%
  group_by(`Identificación`, `Día`) %>%
  mutate(Siguiente_Estado = lead(Estado)) %>%
  filter(Estado == "Actividad" & lag(Estado) == "Actividad") %>%
  summarise(
    T_total = sum(`Tiempo de duración del viaje en minutos`, na.rm = TRUE),
    T_r_real = T_total,
    T_r = pmax(T_r_real - tiempo_base_promedio, 0),
    T_a = T_total - T_r,
    TTR = ifelse((T_r + T_a) > 0, T_r / (T_r + T_a), NA_real_),
    Cantidad_Journeys = n(),
    .groups = "drop"
  )

#------------------------------------------
#. Consolidar todos los journeys y calcular resumenA
#------------------------------------------
journeys_todos <- bind_rows(
  journey_tipo_1 %>% mutate(Tipo = "1"),
  journey_tipo_2 %>% mutate(Tipo = "2"),
  journey_tipo_3 %>% mutate(Tipo = "3"),
  journey_tipo_4 %>% mutate(Tipo = "4"),
  journey_tipo_5 %>% mutate(Tipo = "5")
)

# Resumen final por tipo
resumen_TTR <- journeys_todos %>%
  group_by(Tipo) %>%
  summarise(
    Promedio_TTR = mean(TTR, na.rm = TRUE),
    Total_Journeys = sum(Cantidad_Journeys, na.rm = TRUE),
    .groups = "drop"
  )

View(resumen_TTR)

#_----------------------------
 