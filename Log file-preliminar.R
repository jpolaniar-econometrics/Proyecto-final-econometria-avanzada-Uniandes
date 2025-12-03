pacman::p_load(dplyr, tidyr, ggplot2,readr, readxl, haven,  #Manipulación y upload de bases de datos
               lubridate, rddensity, lpdensity,      #Paquetes para RD
               stargazer, gridExtra, 
               stats, coefplot, broom, writexl, zoo, writexl)


Datos_aspirantes <- Datos_aspirantes %>%
  mutate(PDET = ifelse(Codigo_Municipio %in% Municipios_PDET$Codigo_Municipio, 1, 0))

getwd()
setwd("C:/Users/WIN10/Desktop")
write_xlsx(Datos_aspirantes, "Datos_aspirantes.xlsx")


df_promedioDatos_aspirantesdf_promedios <- Datos_aspirantes %>%
  group_by(Fecha) %>%
  summarise(
    promedio_PDET = mean(Total[PDET == 1], na.rm = TRUE),
    promedio_CONTROL = mean(Total[PDET == 0], na.rm = TRUE)
  ) %>%
  ungroup()


ggplot(df_promedios) +
  geom_line(aes(x = Fecha, y = promedio_PDET, color = "Municipios PDET"), linewidth = 1) +
  geom_line(aes(x = Fecha, y = promedio_CONTROL, color = "Municipios CONTROL"), linewidth = 1) +
  labs(
    title = "Evolución de aspirantes promedio por Tipo de Municipio",
    x = "Fecha",
    y = "Total aspirantes",
    color = "Grupo"
  ) +
  theme_minimal()


df_anual <- Datos_aspirantes %>%
  mutate(Año = year(Fecha)) %>%
  group_by(Año, PDET) %>%
  summarise(
    promedio_anual = mean(Total, na.rm = TRUE),
    n_observaciones = n(),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = PDET,
    values_from = c(promedio_anual, n_observaciones),
    names_sep = "_"
  )


ggplot(df_anual) +
  geom_line(aes(x = Año, y = promedio_anual_1, color = "Municipios PDET"), linewidth = 1) +
  geom_line(aes(x = Año, y = promedio_anual_0, color = "Municipios CONTROL"), linewidth = 1) +
  labs(
    title = "Evolución de aspirantes promedio anualmente por Tipo de Municipio",
    x = "Año",
    y = "Total aspirantes",
    color = "Grupo"
  ) + geom_vline(
    xintercept = 2016 + 12/12,  # Septiembre 2016 (8/12 del año)
    linetype = "dashed", 
    color = "red", 
    linewidth = 0.8,
    alpha = 0.7
  ) +
  theme_minimal()


