install.packages(c("tidyverse", "ez"))
install.packages("afex")
install.packages("readxl")
install.packages("emmeans")
install.packages("extrafont")
install.packages("multcompView")


library(readxl)
library(tidyverse)
library(afex)
library(dplyr)
library("emmeans")
library(extrafont)
library(multcompView)
library(nlme)
library(ggplot2)


# Cargando los datos
incidencia_trips <- read_excel("C:/Analisis de datos Adys/Dt M. usitatus final.xlsx", sheet = "incidencia")


# Si tienes problemas con la codificación, prueba fileEncoding = "latin1"
attach(incidencia_trips)
names(var_crecimiento)


# Asegúrate de que las variables sean factores
incidencia_trips$fecha <- as.factor(incidencia_trips$fecha)
incidencia_trips$eta_fen <- as.factor(incidencia_trips$eta_fen)
incidencia_trips$tratamiento <- as.factor(incidencia_trips$tratamiento)


incidencia_promedio <- incidencia_trips %>%
        group_by(eta_fen, fecha, tratamiento) %>%
        summarise(promedio = mean(porcentaje), .groups = "drop")


# Crear gráfico con escala de grises

grad_incid <- ggplot(incidencia_promedio, aes(x = tratamiento, y = promedio)) +
        geom_bar(stat = "identity", position = "dodge") +
        facet_wrap(~ eta_fen) +
        scale_fill_grey(start = 0.3, end = 0.8) +
        labs(title = NULL,
             x = "Tratamiento",
             y = "Porcentaje (%)") +
        theme_minimal(base_family = "Times New Roman") +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("grafico de incidencia.png", plot = grad_incid, dpi = 200, width = 10, height = 6, units = "in")
