#---Código impacto de la paz total sobre aspirantes UN---#
#Juan Daniel Polania Roa#

install.packages("pacman")
library("pacman")

pacman::p_load(tidyverse, dplyr, ggplot2,readr, readxl, haven,zoo,
               stargazer, fixest, plm, fixest,broom,stringr,tidyr,kableExtra,
               didimputation, did, lubridate, knitr, patchwork, scales, modelsummary)
#=============================================
#Preparacion general de datos-TWFE y EE
#=============================================

Data_Munic <- read_xlsx(file.choose())

Data_Munic <- Data_Munic %>%
  mutate(Post = if_else(Fecha >= as.Date("2017-01-01"), 1, 0))
Data_Munic <- Data_Munic %>%
  mutate(Post_anticip = if_else(Fecha >= as.Date("2014-01-01"), 1, 0))

# Reclasificar municipios con nombre duplicado
duplicados <- Data_Munic %>%
  group_by(Municipio) %>%
  summarise(num_deptos = n_distinct(Departamento)) %>%
  filter(num_deptos > 1)

municip_duplicados <- unique(duplicados$Municipio)

Data_Municipios <- Data_Munic %>%
  mutate(Municipio = if_else(Municipio %in% municip_duplicados,
                               paste0(Municipio, " (", Departamento, ")"),
                               Municipio))

#Combinación DF con controles
#Subir controles aspectos generales de municipios CEDE
Data_Controles_Generales <- read_xlsx(file.choose())


Data_Controles_Generales_1 <- Data_Controles_Generales %>%
  select(Codigo_Municipio, Año, gandina, gcaribe, gorinoquia, gamazonia, 
         gpacifica, areaoficialkm2, disbogota, pobl_tot) 


Data_Municipios_CG <- left_join(Data_Municipios, Data_Controles_Generales_1, by = c("Codigo_Municipio", "Año"))


#Subir controles violencia y conflicto CEDE
Data_Controles_Violencia <- read_xlsx(file.choose())


Data_Controles_Violencia_1 <- Data_Controles_Violencia %>%
  select(Codigo_Municipio, Año, terrorismot,
         o_desplaza, homicidios) 
Data_Controles_Violencia_1$Año <- as.character(Data_Controles_Violencia_1$Año)
Data_Municipios_CG$Año <- as.character(Data_Municipios_CG$Año)

Data_Municipios_CG_CV <- left_join(Data_Municipios_CG, Data_Controles_Violencia_1, by = c("Codigo_Municipio", "Año"))

#Datos anualizados para verificar robustez del efecto



Data_anual <- Data_Municipios %>%
  mutate(
    Año = year(Fecha)  # Extraer el año de la fecha
  ) %>%
  group_by(Codigo_Municipio, Año) %>%  # Agrupar por ID municipio y año (ajusta si no tienes ID, e.g., solo por year si no es panel)
  summarise(
    Total = sum(Total, na.rm = TRUE),  # Suma de Total por año
    PDET = max(PDET, na.rm = TRUE),    # Mantiene binaria: 1 si al menos un semestre es 1; ajusta nombres de dummies
    # Agrega más dummies aquí, e.g., otra_dummy = max(otra_dummy, na.rm = TRUE),
    # Para otras variables no dummies (e.g., controles numéricos), usa mean() o sum() según necesites
    Fecha_anual = ymd(paste(Año[1], "01", "01", sep = "-")),  # Nueva fecha anual (01-01 del año)
    .groups = 'drop'
  ) %>%
  arrange(Codigo_Municipio, Año)

Data_anual <- Data_anual %>%
  mutate(Post = if_else(Año >= 2017, 1, 0))

Data_plot_TP <-Data_anual

Data_anual <- Data_anual %>%
  filter(Año <= 2020)


Data_anual_CG <- left_join(Data_anual, Data_Controles_Generales_1, by = c("Codigo_Municipio", "Año"))


Data_Controles_Violencia_1$Año <- as.character(Data_Controles_Violencia_1$Año)
Data_anual_CG$Año <- as.character(Data_anual_CG$Año)

Data_anual_CG_CV <- left_join(Data_anual_CG, Data_Controles_Violencia_1, by = c("Codigo_Municipio", "Año"))

#======================================
#Estadísticas descriptivas
#======================================

df_desc <- Data_CON_CONTROLES_1          # tu base anual final
tratamiento <- "PDET"             # nombre de tu dummy (0/1)
id_municipio <- "Codigo_Municipio"

# Lista de covariables que quieres incluir en la tabla de balance
covariables <- c("pobl_tot", "terrorismot", "o_desplaza", "homicidios", 
                 "Total", "areaoficialkm2", "disbogota")  # agrega o quita las que tengas


nombres <- c(
  "Población total"               = "pobl_tot",
  "Actos terroristas"             = "terrorismot",
  "Víctimas de desplazamiento forzado" = "o_desplaza",
  "Homicidios"                    = "homicidios",
  "Total de aplicantes UNAL"      = "Total"
)

# Invertimos para usar como lookup
lookup_nombres <- setNames(names(nombres), nombres)

tabla_balance <- df_desc %>%
  select(all_of(tratamiento), all_of(covariables)) %>%
  pivot_longer(cols = all_of(covariables), names_to = "variable") %>%
  group_by(variable) %>%
  summarise(
    media_control   = mean(value[!!sym(tratamiento) == 0], na.rm = TRUE),
    sd_control      = sd(value[!!sym(tratamiento) == 0],   na.rm = TRUE),
    media_tratado   = mean(value[!!sym(tratamiento) == 1], na.rm = TRUE),
    sd_tratado      = sd(value[!!sym(tratamiento) == 1],   na.rm = TRUE),
    diferencia      = media_tratado - media_control,
    t_test          = t.test(value ~ !!sym(tratamiento))$p.value,
    n_control       = sum(!!sym(tratamiento) == 0, na.rm = TRUE),
    n_tratado       = sum(!!sym(tratamiento) == 1, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(
    Variable = recode(variable, !!!nombres),  
    media_control = round(media_control, 3),
    media_tratado = round(media_tratado, 3),
    diferencia    = round(diferencia, 3),
    sd_control    = paste0("(", round(sd_control, 3), ")"),
    sd_tratado    = paste0("(", round(sd_tratado, 3), ")"),
    p_valor = case_when(
      t_test < 0.01 ~ "***",
      t_test < 0.05 ~ "**",
      t_test < 0.10 ~ "*",
      TRUE           ~ ""
    )
  ) %>%
  mutate(
    Variable = case_when(
      Variable == "pobl_tot"     ~ "Población total",
      Variable == "terrorismot"  ~ "Actos terroristas (promedio anual)",
      Variable == "o_desplaza"   ~ "Víctimas de desplazamiento forzado",
      Variable == "homicidios"   ~ "Homicidios",
      Variable == "Total"        ~ "Aplicantes a la UNAL (total)",
      TRUE                       ~ Variable   # deja el resto igual
    )
  ) %>%
  select(variable, 
         media_control, sd_control,
         media_tratado, sd_tratado,
         diferencia, t_test, p_valor,
         n_control, n_tratado)



tabla_balance %>%
  kable(col.names = c("Variable",
                      "Control", "", 
                      "Tratado (PDET)", "",
                      "Diferencia",
                      "p-valor", "",
                      "N Control", "N Tratado"),
        caption = "Tabla de Balance de Covariables (Datos anuales)") %>%
  kable_styling(bootstrap_options = c("striped", "hover", "condensed")) %>%
  add_header_above(c(" " = 1, "Control (0)" = 2, "Tratado (1)" = 2, " " = 3, " " = 2)) %>%
  footnote(general = "*** p<0.01, ** p<0.05, * p<0.1", general_title = "")



plot_data_2 <- Data_anual_CG_CV %>%
  filter(!is.na(Total)) %>%
  group_by(Codigo_Municipio, PDET) %>%
  summarise(mean_o_desplaza = mean(Total, na.rm = TRUE), .groups = 'drop') %>%
  mutate(Grupo = ifelse(PDET == 1, "Tratado (PDET=1)", "Control (PDET=0)"),
         # Transformación pseudo-log: mantiene los ceros y comprime los grandes
         y_trans = ifelse(mean_o_desplaza == 0, 0, log10(mean_o_desplaza)))

ggplot(plot_data_2, aes(x = Grupo, y = mean_o_desplaza, fill = Grupo)) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0) +
  # Puntos solo para valores > 0, en escala original (se ven bien comprimidos)
  geom_jitter(data = filter(plot_data, mean_o_desplaza > 0),
              aes(color = Grupo), width = 0.25, alpha = 0.7, size = 1.8) +
  stat_summary(fun = median, geom = "point", shape = 23, size = 5,
               fill = "white", stroke = 1.5) +
  # Escala logarítmica + manejo especial de ceros
  scale_y_log10(
    breaks = c(0, 1, 5, 10, 50, 100, 500, 1000),
    labels = comma,
    oob = scales::oob_keep  # mantiene los ceros aunque estén fuera de log
  ) +
  annotation_logticks(sides = "l", size = 0.3) +
  labs(title = "Balance: Promedio anual de actos de desplazamiento forzado por municipio",
       subtitle = "Escala logarítmica (los ceros se mantienen visibles en la base)",
       x = "", y = "Promedio anual de actos de desplazamiento forzado",
       caption = "Fuente: elaboración propia") +
  scale_fill_manual(values = c("Tratado (PDET=1)" = "#2C7BB6", 
                               "Control (PDET=0)" = "#D7191C")) +
  scale_color_manual(values = c("Tratado (PDET=1)" = "#2C7BB6", 
                                "Control (PDET=0)" = "#D7191C")) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank())


#=============================================
#Tendencias paralelas anuales
#=============================================


anual_grp <- Data_plot_TP %>%
  group_by(Año, PDET) %>%
  summarise(Total = mean(Total, na.rm = TRUE), .groups = "drop")
shock_q_anual <- Data_plot_TP %>% filter(Post == 1) %>% summarise(q = min(Año, na.rm = TRUE)) %>% pull(q)


ggplot(anual_grp,
       aes(x = Año, y = Total,
           color = factor(PDET),
           shape = factor(PDET), group = PDET)) +
  geom_line() +
  geom_point(size = 1.4) +
  geom_vline(xintercept = shock_q_anual, linetype = "dashed") +
  geom_vline(xintercept = 2020, linetype = "dashed")+
  geom_vline(xintercept = 2014, linetype = "dashed")+
  scale_color_manual(values = c("0"="black","1"="grey50"),
                     labels = c("0"="No PDET",
                                "1"="PDET"),
                     name = NULL) +
  scale_shape_manual(values = c(17,19), name = NULL,
                     labels = c("No PDET",
                                "PDET")) +
  labs(x = "Año", y = "Nº de Aspirantes por municipio",
       title = "Evolución por grupo y tiempo") +
  theme_classic(base_size = 11) +
  theme(legend.position = "bottom")




#Generación de DF por regiones

Data_Regiones <- Data_Controles_Generales %>%
  select(Codigo_Municipio, Año, gandina, gcaribe, gorinoquia, gamazonia, 
         gpacifica) 


Data_Regiones_SIN_Controles <- left_join(Data_Municipios, Data_Regiones, by = c("Codigo_Municipio", "Año"))
Data_Andina_SIN_C <-Data_Regiones_SIN_Controles %>%
  filter(gandina == 1)

Data_Caribe_SIN_C <-Data_Regiones_SIN_Controles %>%
  filter(gcaribe == 1)

Data_Orinoq_SIN_C <-Data_Regiones_SIN_Controles %>%
  filter(gorinoquia == 1)

Data_Amaz_SIN_C <-Data_Regiones_SIN_Controles %>%
  filter(gamazonia == 1)

Data_Pacif_SIN_C <-Data_Regiones_SIN_Controles %>%
  filter(gpacifica == 1)


#Para generar robustez en el resultado causal se emplearán 3 metodologías

#--------------1
#DID

#Se asume que todos los municipios son un control adecuado para los PDET,
#lo que puede generar problemas por construcción (Sobreestimación)

#DID SIN CONTROLES-Limitación metodológica
#En este caso el modelo SIN controles generará un análisis de la causalidad de
#2008 hasta 2025, no tiene justificación de la bajada en admisiones post 2020, 
#mantiene problemas por construcción.

Data_SIN_CONTROLES <- Data_Municipios
Data_SIN_CONTROLES <- Data_SIN_CONTROLES %>%
  filter(Codigo_Municipio != 27086)

Data_SIN_CONTROLES_2020 <- Data_SIN_CONTROLES %>%
  filter(Año <= 2020-01-01)

tab_q_post  <- Data_SIN_CONTROLES %>% count(Fecha, Post, .drop = FALSE)
tab_q_treat <- Data_SIN_CONTROLES %>% count(Fecha, PDET, .drop = FALSE)

print(tab_q_post)
print(tab_q_treat)

by_time_grp <- Data_CON_CONTROLES_1 %>%
  group_by(Fecha, PDET) %>%
  summarise(Total = mean(Total, na.rm = TRUE), .groups = "drop")
shock_q <- Data_CON_CONTROLES_1 %>% filter(Post == 1) %>% summarise(q = min(Fecha, na.rm = TRUE)) %>% pull(q)

        #Tendencias paralelas
 ggplot(by_time_grp,
                 aes(x = Fecha, y = Total,
                     color = factor(PDET),
                     shape = factor(PDET), group = PDET)) +
  geom_line() +
  geom_point(size = 1.4) +
  geom_vline(xintercept = shock_q, linetype = "dashed") +
  scale_color_manual(values = c("0"="black","1"="grey50"),
                     labels = c("0"="No PDET",
                                "1"="PDET"),
                     name = NULL) +
  scale_shape_manual(values = c(17,19), name = NULL,
                     labels = c("No PDET",
                                "PDET")) +
  labs(x = "Semestre", y = "Nº de Aspirantes por municipio",
       title = "Evolución por grupo y tiempo") +
  theme_classic(base_size = 11) +
  theme(legend.position = "bottom")
 
      #Modelo sin controles
 DID_PDET <- feols(Total ~ PDET:Post | Codigo_Municipio + Fecha,
                  cluster = ~ Codigo_Municipio, data = Data_SIN_CONTROLES)
 summary(DID_PDET)
 
 DID_PDET_2020 <- feols(Total ~ PDET:Post | Codigo_Municipio + Fecha,
                   cluster = ~ Codigo_Municipio, data = Data_SIN_CONTROLES_2020)
 summary(DID_PDET_2020)

 #Promedios entre controles y tratados
 means_SIN_CONTROLES <- Data_SIN_CONTROLES %>%
   group_by(Fecha, PDET) %>%
   summarise(mean_total = mean(Total, na.rm = TRUE), .groups = 'drop')
 
 means_SIN_CONTROLES_2020 <- Data_SIN_CONTROLES_2020 %>%
   group_by(Fecha, PDET) %>%
   summarise(mean_total = mean(Total, na.rm = TRUE), .groups = 'drop')
 
 means_SIN_CONTROLES_anual <- Data_SIN_CONTROLES %>%
   mutate(Año = year(Fecha)) %>% 
   group_by(Año, PDET) %>%
   summarise(mean_total = mean(Total, na.rm = TRUE), .groups = 'drop')

 
 #Incluir promedio de interés de los 3 de arriba
 diff_data <- means_SIN_CONTROLES %>%
   pivot_wider(names_from = PDET, values_from = mean_total) %>%
   rename(control = "0", tratado = "1") %>%
   mutate(diferencia = tratado - control)
 
 diff_data_anual <- means_SIN_CONTROLES_anual %>%
   pivot_wider(names_from = PDET, values_from = mean_total) %>%
   rename(control = "0", tratado = "1") %>%
   mutate(diferencia = tratado - control)
 
 # Gráfico de las diferencias
 ggplot(diff_data, aes(x = Fecha, y = diferencia)) +
   geom_line(color = "blue", size = 1) +  
   geom_point(color = "blue", size = 2) + 
   geom_vline(xintercept = as.Date("2017-01-01"), linetype = "dashed", color = "red") + 
   geom_vline(xintercept = as.Date("2014-01-01"), linetype = "dashed", color = "red")+
   geom_vline(xintercept = as.Date("2020-01-01"), linetype = "dashed", color = "red")+
   labs(title = "Diferencias en Promedios: Tratado (PDET) vs. Control",
        x = "Fecha", y = "Diferencia (Promedio Tratado - Promedio Control)") +
   theme_minimal()
 
 ggplot(diff_data_anual, aes(x = Año, y = diferencia)) +
   geom_line(color = "blue", size = 1) +  
   geom_point(color = "blue", size = 2) + 
   geom_vline(xintercept = as.Date(2017), linetype = "dashed", color = "red") + 
   geom_vline(xintercept = as.Date(2014), linetype = "dashed", color = "red")+
   geom_vline(xintercept = as.Date(2020), linetype = "dashed", color = "red")+
   labs(title = "Diferencias en Promedios: Tratado (PDET) vs. Control",
        x = "Fecha", y = "Diferencia (Promedio Tratado - Promedio Control)") +
   theme_minimal()
 
 #Modelos por regiones SIN CONTROLES
 DID_PDET_Andina <- feols(Total ~ PDET:Post | Codigo_Municipio + Fecha,
                   cluster = ~ Codigo_Municipio, data = Data_Andina_SIN_C)
 summary(DID_PDET_Andina)
 
 
 DID_PDET_Caribe <- feols(Total ~ PDET:Post | Codigo_Municipio + Fecha,
                          cluster = ~ Codigo_Municipio, data = Data_Caribe_SIN_C)
 summary(DID_PDET_Caribe)
 
 
 DID_PDET_Orinoq <- feols(Total ~ PDET:Post | Codigo_Municipio + Fecha,
                          cluster = ~ Codigo_Municipio, data = Data_Orinoq_SIN_C)
 summary(DID_PDET_Orinoq)
 
 
 DID_PDET_Pacif <- feols(Total ~ PDET:Post | Codigo_Municipio + Fecha,
                          cluster = ~ Codigo_Municipio, data = Data_Pacif_SIN_C)
 summary(DID_PDET_Pacif)
 
 
 DID_PDET_Amaz <- feols(Total ~ PDET:Post | Codigo_Municipio + Fecha,
                          cluster = ~ Codigo_Municipio, data = Data_Amaz_SIN_C)
 summary(DID_PDET_Amaz)

 
 
 
#DID CON CONTROLES-Características invariables, violencia y generalidades
  #Los controles solo se encuentran hasta el año 2020 en la especificación 2, 
  #entonces el análisis post tratamiento solo cuenta con estas 4 observ, los controles 
  #ayudan a garantizar el cumplimiento insesgado de tendencias paralelas

Data_CON_CONTROLES_1 <- Data_Municipios_CG_CV %>%
  filter(Año <= 2020)

Data_CON_CONTROLES_1[is.na(Data_CON_CONTROLES_1)] <- 0

Data_CON_CONTROLES_1 <- Data_CON_CONTROLES_1 %>%
  filter(Codigo_Municipio != 27086)
names(Data_CON_CONTROLES_1)


            #Balance en variables control
plot_data <- Data_CON_CONTROLES_1 %>%
  filter(!is.na(Total)) %>%
  group_by(Codigo_Municipio, PDET) %>%
  summarise(mean_o_desplaza = mean(Total, na.rm = TRUE), .groups = 'drop') %>%
  mutate(Grupo = ifelse(PDET == 1, "Tratado (PDET=1)", "Control (PDET=0)"),
         # Transformación pseudo-log: mantiene los ceros y comprime los grandes
         y_trans = ifelse(mean_o_desplaza == 0, 0, log10(mean_o_desplaza)))

ggplot(plot_data, aes(x = Grupo, y = mean_o_desplaza, fill = Grupo)) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0) +
  # Puntos solo para valores > 0, en escala original (se ven bien comprimidos)
  geom_jitter(data = filter(plot_data, mean_o_desplaza > 0),
              aes(color = Grupo), width = 0.25, alpha = 0.7, size = 1.8) +
  stat_summary(fun = median, geom = "point", shape = 23, size = 5,
               fill = "white", stroke = 1.5) +
  # Escala logarítmica + manejo especial de ceros
  scale_y_log10(
    breaks = c(0, 1, 5, 10, 50, 100, 500, 1000),
    labels = comma,
    oob = scales::oob_keep  # mantiene los ceros aunque estén fuera de log
  ) +
  annotation_logticks(sides = "l", size = 0.3) +
  labs(title = "Balance: Promedio anual de actos de desplazamiento forzado por municipio",
       subtitle = "Escala logarítmica (los ceros se mantienen visibles en la base)",
       x = "", y = "Promedio anual de actos de desplazamiento forzado",
       caption = "Fuente: elaboración propia") +
  scale_fill_manual(values = c("Tratado (PDET=1)" = "#2C7BB6", 
                               "Control (PDET=0)" = "#D7191C")) +
  scale_color_manual(values = c("Tratado (PDET=1)" = "#2C7BB6", 
                                "Control (PDET=0)" = "#D7191C")) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom",
        panel.grid.minor = element_blank())



            #Modelo DID
DID_PDET_Controles_1 <- feols(Total ~ PDET:Post  
                             +pobl_tot+terrorismot+o_desplaza+homicidios
                            |   Codigo_Municipio + Fecha,cluster = ~ Codigo_Municipio,
                            data = Data_CON_CONTROLES_1)
summary(DID_PDET_Controles_1)

modelsummary(
  list("DID con controles" = DID_PDET_Controles_1),   # lista para poder poner título de columna
  
  # Nombres bonitos (OBLIGATORIO usar coef_map o coef_rename)
  coef_map = c(
    "PDET:Post"      = "Efecto PDET × Post-tratamiento",   # ← este es el que te interesa
    "pobl_tot"       = "Población total (log)",
    "terrorismot"    = "Actos terroristas",
    "o_desplaza"     = "Víctimas de desplazamiento forzado",
    "homicidios"     = "Homicidios"
  ),
  
  # Errores estándar clusterizados
  vcov = ~Codigo_Municipio,
  
  # Estrellas
  stars = c('*' = .1, '**' = .05, '***' = .01),
  
  # Qué estadísticas mostrar
  gof_map = c("nobs", "r.squared"),
  
  # Título y notas
  title = "Efecto de los PDET sobre el número de aplicantes a la Universidad Nacional",
  notes = c("Errores estándar clusterizados a nivel municipio.",
            "Efectos fijos de municipio y semestre incluidos pero no reportados."),
  
  # ¡¡ESTO ES LO IMPORTANTE!!
  output = "gt"        # aparece en pestaña Plots
)




#--------------2
#Estudio de eventos, heterogeneidades temporales, especificación 1 SIN CONTROLES
#Se estima usando Callaway Sant'Ana

Data_event <- Data_SIN_CONTROLES_2020 %>%
  mutate(
    # 1. Crear período semestral secuencial
    year_sem = paste(year(Fecha), ifelse(month(Fecha) <= 6, "S1", "S2"), sep = "-"),
    period = as.integer(factor(year_sem, levels = sort(unique(year_sem)))),
    
    # 2. Identificar el período de tratamiento (2017-S1)
    # Buscar el período correspondiente a enero 2017
    treat_period = unique(period[year(Fecha) == 2014 & month(Fecha) == 1]),
    
    # 3. Para una sola cohorte: treat_period para PDET=1, 0 para controles
    cohort = if_else(PDET == 1, treat_period, 0L),
    
    # 4. Tiempo relativo al tratamiento
    rel_time = period - cohort
  )

EE_SIN_CONTROLES <- att_gt(
  yname = "Total",
  tname = "period",
  idname = "Codigo_Municipio",
  gname = "cohort",                 # la misma que creamos arriba
  xformla = ~ 1,                    # ~1 = sin covariables (solo intercepto)
  data = Data_event,
  control_group = "nevertreated",
  base_period = "universal",
  clustervar = "Codigo_Municipio",
  allow_unbalanced_panel = TRUE
)

summary(EE_SIN_CONTROLES)

ggdid(EE_SIN_CONTROLES,
      title = "Event Study PDET – SIN controles (Callaway & Sant’Anna)",
      xlab = "Años respecto a 2017",
      ylab = "Efecto ATT")



#Análisis anual


Data_event_anual <- Data_anual_CG_CV %>%
  mutate(
    # 1. Período anual secuencial: usar directamente el año como period (numérico)
    period = Año,  # Ej. 2015, 2016, 2017... (ya es integer)
    
    # 2. Período de tratamiento: directamente 2017 (ya que es anual)
    treat_period = 2017,
    
    # 3. Para una sola cohorte: treat_period para PDET=1, 0 para controles
    cohort = if_else(PDET == 1, treat_period, 0L),
   
  )

Data_event_anual$period<-as.numeric(Data_event_anual$period)
Data_event_anual$treat_period<-as.numeric(Data_event_anual$treat_period)
Data_event_anual$rel_time <- Data_event_anual$period - Data_event_anual$treat_period



EE_ANUAL_SIN_CONTROLES <- att_gt(
  yname = "Total",
  tname = "period",
  idname = "Codigo_Municipio",
  gname = "cohort",                 # la misma que creamos arriba
  xformla = ~ 1,                    # ~1 = sin covariables (solo intercepto)
  data = Data_event_anual,
  control_group = "nevertreated",
  base_period = "universal",
  clustervar = "Codigo_Municipio",
  allow_unbalanced_panel = TRUE
)

summary(EE_ANUAL_SIN_CONTROLES)

ggdid(EE_ANUAL_SIN_CONTROLES,
      title = "Event Study PDET – SIN controles (Callaway & Sant’Anna)",
      xlab = "Años respecto a 2017",
      ylab = "Efecto ATT")


#Estudio de eventos, heterogeneidades temporales, especificación 2 CON CONTROLES
#Se estima usando Callaway Sant'Ana


Data_event_c <- Data_CON_CONTROLES_1 %>%
  mutate(
    # 1. Crear período semestral secuencial
    year_sem = paste(year(Fecha), ifelse(month(Fecha) <= 6, "S1", "S2"), sep = "-"),
    period = as.integer(factor(year_sem, levels = sort(unique(year_sem)))),
    
    # 2. Identificar el período de tratamiento (2017-S1)
    # Buscar el período correspondiente a enero 2017
    treat_period = unique(period[year(Fecha) == 2016 & month(Fecha) == 7]),
    
    # 3. Para una sola cohorte: treat_period para PDET=1, 0 para controles
    cohort = if_else(PDET == 1, treat_period, 0L),
    
    # 4. Tiempo relativo al tratamiento
    rel_time = period - cohort
  )

EE_CON_CONTROLES <- att_gt(
  yname = "Total",
  tname = "period",
  idname = "Codigo_Municipio",
  gname = "cohort",           # la variable que creamos arriba (2017 o NA)
  xformla = ~ pobl_tot ,
  data = Data_event_c,
  control_group = "nevertreated",  # más robusto que "nevertreated"
  base_period = "universal",
  allow_unbalanced_panel = TRUE
)

# Resumen agregado
summary(EE_CON_CONTROLES)

# Gráfico del event study
ggdid(EE_CON_CONTROLES,
      title = "Event Study PDET – Callaway & Sant'Anna",
      xlab = "Años respecto al tratamiento",
      ylab = "Efecto promedio (ATT)")



#Analisis anual CON CONTROLES

EE_ANUAL_CON_CONTROLES <- att_gt(
  yname = "Total",
  tname = "period",
  idname = "Codigo_Municipio",
  gname = "cohort",                
  xformla = ~ pobl_tot,                   
  data = Data_event_anual,
  control_group = "nevertreated",
  base_period = "universal",
  clustervar = "Codigo_Municipio",
  allow_unbalanced_panel = TRUE
)

summary(EE_ANUAL_CON_CONTROLES)

ggdid(EE_ANUAL_CON_CONTROLES,
      title = "Event Study PDET – CON controles (Callaway & Sant’Anna)",
      xlab = "Años respecto a 2017",
      ylab = "Efecto ATT")
