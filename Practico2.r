install.packages("tidyverse")
install.packages("lubridate")
install.packages("readxl", repos = "https://cran.r-project.org")

library(lubridate)
library(tidyverse)
library(readxl)
library(ggplot2)
nombre_archivo <- "Viajes.xlsx" # Asegúrate que este sea el nombre correcto
viajes <- read_excel(nombre_archivo, sheet = "Base de datos general")
personas <- read.csv("Base de datos Personas Exactas (2).csv")

# Preparar la base a trabajar unidas por identificacion
base_completa <- viajes %>%
  left_join(`personas`, by = c("Identificación" ))

view(base_completa)

ttr_resumen <- base_completa %>%
  group_by(Motivo_del_Viaje, Genero, Grupo_Edad, Nivel_Socioeconomico) %>%
  summarise(
    Promedio_TTR = mean(TTR, na.rm = TRUE),
    Cant_Journeys = n(),
    .groups = "drop"
  )

ttr_resumen