# Este script procesa datos de viajes para calcular el "Time-to-Return" (TTR)
# y analizar patrones de movilidad.

# Carga de librerías necesarias para la manipulación de datos.
library(lubridate) # Para trabajar con fechas y horas.
library(dplyr)     # Para manipulación de datos (filtrar, agrupar, mutar).
library(readxl)    # Para leer archivos Excel.
library(data.table) # Para la función rleid, útil en la creación de grupos.
library(readr) # Para la función write_csv.

datos <- read_excel("viajes.xlsx")
datos_limpios <- datos

bases <- c("Casa", "Trabajo")

# Carga de datos desde el archivo Excel "viajes.xlsx".
datos <- read_excel("viajes.xlsx")
# Crea una copia de los datos originales para su manipulación, manteniendo los datos brutos intactos.
datos_limpios <- datos

# Define las bases principales (hogar y trabajo) para clasificar los lugares.
bases <- c("Casa", "Trabajo")

# Inicia el proceso de limpieza y transformación de los datos.
datos_limpios <- datos_limpios %>%
  # Crea nuevas columnas para clasificar el lugar de origen y destino.
  mutate(
    # Normaliza los nombres de los días de la semana para consistencia.
    Día = case_when(
      Día %in% c("lun", "Lunes") ~ "Lunes",
      Día %in% c("mar", "Martes") ~ "Martes",
      Día %in% c("mié", "Miercoles", "Miércoles", "mie") ~ "Miércoles",
      Día %in% c("jue", "Jueves") ~ "Jueves",
      Día %in% c("vie", "Viernes") ~ "Viernes",
      Día %in% c("sáb", "Sabado", "Sábado", "sab") ~ "Sábado",
      Día %in% c("dom", "Domingo") ~ "Domingo",
      TRUE ~ Día
    ),
    Lugar_origen = case_when(
      `Lugar semántico de Origen` == "Casa donde vive" ~ "Casa",
      `Lugar semántico de Origen` == "Lugar de trabajo" ~ "Trabajo",
      TRUE ~ "Actividad" # Cualquier otro lugar se clasifica como "Actividad".
    ),
    Lugar_destino = case_when(
      `Lugar semántico de Destino` == "Casa donde vive" ~ "Casa",
      `Lugar semántico de Destino` == "Lugar de trabajo" ~ "Trabajo",
      TRUE ~ "Actividad" # Cualquier otro lugar se clasifica como "Actividad".
    ),
    # Convierte la duración del viaje a formato numérico.
    `Tiempo de duración del viaje en minutos` = as.numeric(`Tiempo de duración del viaje en minutos`),
    # Recalcula la duración del viaje si falta o es cero, usando la diferencia entre HoraFin y HoraInicio.
    `Tiempo de duración del viaje en minutos` = case_when(
      !is.na(HoraInicio) & !is.na(HoraFin) & (is.na(`Tiempo de duración del viaje en minutos`) | `Tiempo de duración del viaje en minutos` == 0) ~
        as.numeric(difftime(HoraFin, HoraInicio, units = "mins")),
      TRUE ~ `Tiempo de duración del viaje en minutos`
    ),
    # Estima HoraInicio si falta, usando HoraFin y la duración del viaje.
    HoraInicio = case_when(
      is.na(HoraInicio) & !is.na(HoraFin) & !is.na(`Tiempo de duración del viaje en minutos`) ~
        HoraFin - dseconds(`Tiempo de duración del viaje en minutos` * 60),
      TRUE ~ HoraInicio
    ),
    # Estima HoraFin si falta, usando HoraInicio y la duración del viaje.
    HoraFin = case_when(
      !is.na(HoraInicio) & is.na(HoraFin) & !is.na(`Tiempo de duración del viaje en minutos`) ~
        HoraInicio + dseconds(`Tiempo de duración del viaje en minutos` * 60),
      TRUE ~ HoraFin
    )
  ) %>%
  # Filtra los registros que no tienen información de tiempo relevante.
  filter(!(is.na(HoraInicio) & is.na(HoraFin) & (is.na(`Tiempo de duración del viaje en minutos`) | `Tiempo de duración del viaje en minutos` == 0))) %>%
  # Agrupa los datos por persona y día para analizar los viajes individuales.
  group_by(Identificación, Día) %>%
  # Ordena los viajes por la hora de inicio dentro de cada grupo.
  arrange(HoraInicio, .by_group = TRUE) %>%
  # Identifica el primer origen y el último destino del día para cada persona.
  mutate(
    inicio_dia = Lugar_origen[which.min(HoraInicio)],
    fin_dia = Lugar_destino[which.max(HoraFin)]
  ) %>%
  # Filtra los días en que el inicio y el fin del día son en una de las bases definidas.
  filter(inicio_dia %in% bases & fin_dia %in% bases) %>%
  ungroup() %>%
  # Marca si el origen o destino de un viaje es una de las bases.
  mutate(
    Es_base_origen = Lugar_origen %in% bases,
    Es_base_destino = Lugar_destino %in% bases
  ) %>%
  # Reordena los datos para asegurar la secuencia correcta de los viajes.
  arrange(Identificación, Día, HoraInicio) %>%
  # Vuelve a agrupar para identificar "journeys" o secuencias de viajes.
  group_by(Identificación, Día) %>%
  # Crea un identificador único para cada "journey" basado en los cambios de origen/destino.
  mutate(
    Grupo_journey = rleid(cumsum(Es_base_origen & !lag(Es_base_origen, default = FALSE)))
  ) %>%
  # Agrupa por persona, día y journey para analizar cada secuencia de viajes.
  group_by(Identificación, Día, Grupo_journey) %>%
  # Calcula características de cada journey.
  mutate(
    Es_journey_completo = any(Es_base_destino), # Verifica si el journey termina en una base.
    Cant_bases = n_distinct(c(Lugar_origen, Lugar_destino)[c(Lugar_origen, Lugar_destino) %in% bases]), # Cuenta bases visitadas.
    Cant_actividades = sum(Lugar_destino == "Actividad"), # Cuenta actividades realizadas.
    # Clasifica el tipo de journey según la cantidad de bases y actividades.
    Tipo_journey = case_when(
      Cant_bases == 1 & Cant_actividades == 1 ~ 1,
      Cant_bases == 1 & Cant_actividades > 1 ~ 2,
      Cant_bases == 2 & Cant_actividades == 0 ~ 3,
      Cant_bases == 2 & Cant_actividades == 1 ~ 4,
      Cant_bases == 2 & Cant_actividades > 1 ~ 5
    )
  ) %>%
  # Filtra para mantener solo los journeys que son considerados completos (terminan en una base).
  filter(Es_journey_completo) %>%
  ungroup() %>%
  # Elimina columnas temporales o no necesarias para el análisis final.
  select(-inicio_dia, -fin_dia, -Es_base_origen, -Es_base_destino, -Es_journey_completo)

datos_limpios <- datos_limpios %>%
  # Ordena los datos para asegurar el cálculo correcto de la estadía entre viajes.
  arrange(Identificación, Día, HoraInicio) %>%
  # Agrupa por persona, día y journey para calcular el tiempo de estadía.
  group_by(Identificación, Día, Grupo_journey) %>%
  mutate(
    # Calcula el tiempo de estadía en minutos entre el fin de un viaje y el inicio del siguiente.
    Tiempo_estadia_min = as.numeric(difftime(lead(HoraInicio), HoraFin, units = "mins")),
    # Si el tiempo de estadía es NA o negativo (lo que indicaría un error o solapamiento), se establece en 0.
    Tiempo_estadia_min = ifelse(is.na(Tiempo_estadia_min) | Tiempo_estadia_min < 0, 0, Tiempo_estadia_min)
  ) %>%
  ungroup()

# Calcula el tiempo promedio de viaje entre pares de bases para journeys de Tipo 3 (base a base sin actividades).
tiempo_base_bases <- datos_limpios %>%
  filter(Tipo_journey == 3) %>% # Filtra solo los journeys de tipo 3.
  group_by(Lugar_origen, Lugar_destino) %>% # Agrupa por origen y destino de la base.
  summarise(
    Tiempo_viaje_base_base = mean(`Tiempo de duración del viaje en minutos`, na.rm = TRUE), # Calcula el promedio.
    .groups = "drop"
  )

# Une los tiempos promedio de viaje entre bases a los datos limpios.
datos_limpios <- datos_limpios %>%
  left_join(tiempo_base_bases, by = c("Lugar_origen", "Lugar_destino")) %>%
  mutate(
    # Si no hay un tiempo promedio de viaje entre bases, se establece en 0.
    Tiempo_viaje_base_base = ifelse(is.na(Tiempo_viaje_base_base), 0, Tiempo_viaje_base_base),
    # Para journeys de tipo 1, 2 y 3, el tiempo de viaje base a base se considera 0.
    Tiempo_viaje_base_base = case_when(
      Tipo_journey %in% c(1, 2, 3) ~ 0,
      TRUE ~ Tiempo_viaje_base_base
    )
  )

datos_limpios <- datos_limpios %>%
  group_by(Identificación, Día, Grupo_journey) %>%
  mutate(
    # Calcula el tiempo ajustado para journeys de Tipo 5.
    # Este ajuste distribuye el tiempo de viaje total (menos el tiempo base-base)
    # proporcionalmente al tiempo de estadía en cada segmento del journey.
    Tiempo_ajustado_tipo5 = case_when(
      Tipo_journey == 5 ~
        (`Tiempo_estadia_min` / sum(`Tiempo_estadia_min`, na.rm = TRUE)) *
        ((sum(`Tiempo de duración del viaje en minutos`, na.rm = TRUE) - mean(unique(Tiempo_viaje_base_base), na.rm = TRUE))),
      TRUE ~ NA_real_
    )
  ) %>%
  ungroup()
datos_limpios <- datos_limpios %>%
  mutate(
    # Calcula el "Time-to-Return" (TTR) según el tipo de journey.
    # El TTR mide la proporción del tiempo de viaje respecto al tiempo total (viaje + estadía).
    TTR = case_when(
      # Tipo 1, 2, 3: TTR = Tiempo de viaje / (Tiempo de viaje + Tiempo de estadía)
      Tipo_journey %in% c(1, 2, 3) ~ (`Tiempo de duración del viaje en minutos`) /
                                    ((`Tiempo de duración del viaje en minutos`) + `Tiempo_estadia_min`),
      # Tipo 4: TTR = (Tiempo de viaje - Tiempo de viaje base-base) / ((Tiempo de viaje - Tiempo de viaje base-base) + Tiempo de estadía)
      Tipo_journey == 4 ~ (`Tiempo de duración del viaje en minutos` - `Tiempo_viaje_base_base`) /
                          ((`Tiempo de duración del viaje en minutos` - `Tiempo_viaje_base_base`) + `Tiempo_estadia_min`),
      # Tipo 5: TTR = Tiempo ajustado / (Tiempo ajustado + Tiempo de estadía)
      Tipo_journey == 5 ~ (`Tiempo_ajustado_tipo5`) /
                          ((`Tiempo_ajustado_tipo5`) + `Tiempo_estadia_min`),
      TRUE ~ NA_real_ # Para otros tipos de journey, TTR es NA.
    )
  )

# Calcula el TTR promedio y la cantidad de viajes por cada persona.
ttr_por_persona <- datos_limpios %>%
  group_by(Identificación) %>%
  summarise(
    TTR_promedio = mean(TTR, na.rm = TRUE), # TTR promedio para cada individuo.
    Cant_viajes = n(), # Cantidad total de viajes por individuo.
    .groups = "drop"
  )

# Calcula el TTR promedio general y la cantidad de personas.
ttr_general <- ttr_por_persona %>%
  summarise(
    TTR_promedio_general = mean(TTR_promedio, na.rm = TRUE), # TTR promedio de todas las personas.
    Cant_personas = n() # Cantidad total de personas analizadas.
  )

# Calcula el TTR promedio y la cantidad de viajes por zona de residencia.
ttr_por_zona <- datos_limpios %>%
  group_by(Zona_residencia) %>%
  summarise(
    TTR_promedio = mean(TTR, na.rm = TRUE), # TTR promedio por zona.
    Cant_viajes = n(), # Cantidad de viajes por zona.
    .groups = "drop"
  )

# Calcula el TTR promedio y la cantidad de viajes por día.
ttr_por_dia <- datos_limpios %>%
  group_by(Día) %>%
  summarise(
    TTR_promedio = mean(TTR, na.rm = TRUE), # TTR promedio por día.
    Cant_viajes = n(), # Cantidad de viajes por día.
    .groups = "drop"
  )

# Visualiza los resultados en el visor de datos de RStudio.
# Cada Sys.sleep permite que carguen de forma correcta sin problemas.
View(ttr_general) # Muestra el TTR promedio general.
Sys.sleep(1)
View(ttr_por_zona) # Muestra el TTR promedio por zona de residencia.
Sys.sleep(1)
View(ttr_por_dia) # Muestra el TTR promedio por día.
Sys.sleep(1)
View(ttr_por_persona) # Muestra el TTR promedio por cada persona.
Sys.sleep(1)
View(datos_limpios) # Muestra los datos limpios y procesados con todas las nuevas columnas.
Sys.sleep(1)

# --- Exportar resultados a CSV para el informe ---
write_csv(ttr_por_persona, "resultados/resultados_tp1_ttr_por_persona.csv")
write_csv(ttr_general, "resultados/resultados_tp1_ttr_general.csv")
write_csv(ttr_por_zona, "resultados/resultados_tp1_ttr_por_zona.csv")
write_csv(ttr_por_dia, "resultados/resultados_tp1_ttr_por_dia.csv")