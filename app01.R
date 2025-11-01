library(haven)
library(dplyr)

data_ena_2023 <- read_sav("21_CAP1200B_ME2023.sav")
data_ena_2024 <- read_sav("21_CAP1200B_ME2024.sav")

ena_2023 <- data_ena_2023 %>%
  select(ANIO, P142_1, P142_2, P142_3) %>%
  mutate(
    ACTIVIDAD = case_when(
      P142_1 == 1 ~ "Agrícola",
      P142_2 == 1 ~ "Pecuaria",
      P142_3 == 1 ~ "Ninguna",
      TRUE ~ NA_character_
    )
  )

ena_2024 <- data_ena_2024 %>%
  select(ANIO, P142_1, P142_2, P142_3) %>%
  mutate(
    ACTIVIDAD = case_when(
      P142_1 == 1 ~ "Agrícola",
      P142_2 == 1 ~ "Pecuaria",
      P142_3 == 1 ~ "Ninguna",
      TRUE ~ NA_character_
    )
  )

ena_combinado <- bind_rows(ena_2023, ena_2024)

head(ena_combinado)

table(ena_combinado$ANIO, ena_combinado$ACTIVIDAD)


library(ggplot2)
ggplot(ena_combinado, aes(x = factor(ANIO), fill = ACTIVIDAD)) +
  geom_bar(position = "dodge") +
  labs(title = "Comparación de actividades 2023 vs 2024",
       x = "Año",
       y = "Número de personas",
       fill = "Actividad") +
  theme_minimal()

ggplot(ena_combinado, aes(x = factor(ANIO), fill = ACTIVIDAD)) +
  geom_bar(position = "fill") +
  labs(title = "Proporción de actividades 2023 vs 2024",
       x = "Año",
       y = "Proporción",
       fill = "Actividad") +
  scale_y_continuous(labels = scales::percent_format()) +
  theme_minimal()

ggplot(ena_combinado, aes(x = factor(ANIO), fill = ACTIVIDAD)) +
  geom_bar(position = "fill") +
  geom_text(stat='count', aes(label=..count..), position=position_fill(vjust=0.5)) +
  labs(title = "Proporción de actividades 2023 vs 2024 con conteos",
       x = "Año",
       y = "Proporción",
       fill = "Actividad") +
  scale_y_continuous(labels = scales::percent_format()) +
  theme_minimal()

# Contar por actividad y año
resumen <- ena_combinado %>%
  group_by(ANIO, ACTIVIDAD) %>%
  summarise(Total = n(), .groups="drop")

ggplot(resumen, aes(x = ANIO, y = Total, color = ACTIVIDAD)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  labs(title = "Tendencia de actividades 2023 vs 2024",
       x = "Año", y = "Número de personas") +
  theme_minimal()


library(reshape2)

tabla <- table(ena_combinado$ANIO, ena_combinado$ACTIVIDAD)
tabla_m <- melt(tabla)

ggplot(tabla_m, aes(x = Var2, y = Var1, fill = value)) +
  geom_tile() +
  geom_text(aes(label = value), color = "white") +
  labs(title = "Mapa de calor: actividades por año",
       x = "Actividad", y = "Año") +
  scale_fill_gradient(low = "blue", high = "red") +
  theme_minimal()


