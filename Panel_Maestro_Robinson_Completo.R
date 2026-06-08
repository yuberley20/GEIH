# ============================================================================== #
#           EL EMPALME MAESTRO: COSTOS LABORALES (GEIH) + PRODUCCIÓN (PIB)       #
#           Adaptado a la hoja PIB Interpolado con doble encabezado            #
#           Adaptado a la hoja PIB Interpolado con doble encabezado              #
# ============================================================================== #

library(dplyr)
library(tidyr)
library(readxl)
library(stringr)

cat("\n--- CARGANDO SEUDOPANEL LABORAL CLEAN ---\n")
panel_laboral <- readRDS("Seudopanel_Kaleckiano_LIMPIO_2021_2026.rds")

cat("Cargando y estructurando hoja 'PIB Interpolado'...\n")

#  Leer la hoja completa desactivando los nombres automáticos para controlar el doble encabezado
pib_raw <- read_excel(
  "Produccion_Nacional.xlsx", 
  sheet = "PIB Interpolado", 
  col_names = FALSE
)

#  Extraer la segunda fila, que contiene los códigos de las 61 agrupaciones exactas
headers_sectores <- as.character(pib_raw[2, ])

# Asignar nombres manuales a las primeras 4 columnas temporales de control
headers_sectores[1:4] <- c("fecha", "anio", "mes_num", "mes_nombre")

#  Aislar los datos puros (de la fila 3 en adelante) y asignar la fila de encabezados limpia
pib_datos <- pib_raw %>% 
  slice(3:n())

names(pib_datos) <- headers_sectores


cat("Estandarizando variables temporales y sectoriales del PIB...\n")

# Transformar de formato ancho a largo y corregir tipos de datos
pib_largo <- pib_datos %>%
  # FILTRO DE SEGURIDAD: Mantener SOLO las filas donde 'anio' sea un número válido
  # Esto elimina automáticamente las notas de la fuente, subtítulos y filas en blanco al final del Excel
  filter(grepl("^[0-9]{4}$", anio)) %>%
  
  # Removemos variables redundantes para el merge
  select(-fecha, -mes_num) %>%
  
  # Pivotamos todas las columnas de las agrupaciones
  pivot_longer(
    cols = -c(anio, mes_nombre),
    names_to = "divisiones_ciiu_rev_4_a_c_61_agrupaciones",
    values_to = "PIB_real"
  ) %>%
  
  # Homologación estricta de tipos y traducción de meses de inglés a español
  mutate(
    anio = as.numeric(anio),
    
    # LIMPIEZA NUMÉRICA DEL PIB: Reemplaza comas por puntos y elimina espacios antes de convertir
    PIB_real = as.numeric(gsub(",", ".", str_trim(as.character(PIB_real)))),
    
    divisiones_ciiu_rev_4_a_c_61_agrupaciones = str_trim(as.character(divisiones_ciiu_rev_4_a_c_61_agrupaciones)),
    
    mes = case_when(
      mes_nombre %in% c("January", "Enero") ~ "Enero",
      mes_nombre %in% c("February", "Febrero") ~ "Febrero",
      mes_nombre %in% c("March", "Marzo") ~ "Marzo",
      mes_nombre %in% c("April", "Abril") ~ "Abril",
      mes_nombre %in% c("May", "Mayo") ~ "Mayo",
      mes_nombre %in% c("June", "Junio") ~ "Junio",
      mes_nombre %in% c("July", "Julio") ~ "Julio",
      mes_nombre %in% c("August", "Agosto") ~ "Agosto",
      mes_nombre %in% c("September", "Septiembre") ~ "Septiembre",
      mes_nombre %in% c("October", "Octubre") ~ "Octubre",
      mes_nombre %in% c("November", "Noviembre") ~ "Noviembre",
      mes_nombre %in% c("December", "Diciembre") ~ "Diciembre",
      TRUE ~ mes_nombre
    )
  ) %>%
  select(-mes_nombre) %>%
  #  Eliminar posibles filas residuales donde el PIB sea estrictamente nulo tras la limpieza
  filter(!is.na(PIB_real))

cat("Transformación completada con éxito. Listo para el empalme.\n")

# Asegurar que la llave en el panel laboral no tenga espacios marginales invisibles
panel_laboral <- panel_laboral %>%
  mutate(divisiones_ciiu_rev_4_a_c_61_agrupaciones = str_trim(as.character(divisiones_ciiu_rev_4_a_c_61_agrupaciones)))

cat("Ejecutando la fusión macro-meso definitiva...\n")

cat("Ejecutando la fusión macro-meso definitiva y escalando unidades...\n")

# Fusión por las tres llaves de cohorte: Agrupación, Año y Mes
panel_maestro_robinson <- panel_laboral %>%
  left_join(
    pib_largo, 
    by = c("divisiones_ciiu_rev_4_a_c_61_agrupaciones", "anio", "mes")
  ) %>%
  
  # CÁLCULO DE INDICADORES DISTRIBUTIVOS POSTKEYNESIANOS (CORREGIDO)
  mutate(
    # A. Escalar el PIB a pesos colombianos reales (x 1,000,000,000)
    PIB_real_pesos = PIB_real * 1000000000,
    
    # B. Productividad Media por Hora de Trabajo (a = Y / H) en PESOS POR HORA
    productividad_hora = PIB_real_pesos / H,
    
    # C. Costo Laboral Unitario (CLU = W / Y) 
    # Interpretación: Cuántos pesos de nómina cuesta producir 1 peso de PIB en ese sector
    clu = W / PIB_real_pesos
  )

cat("\n¡PROCESO FINALIZADO CON ÉXITO Y ESCALAS CORREGIDAS!\n")

# Inspección visual de consistencia de las nuevas métricas
panel_maestro_robinson %>%
  select(divisiones_ciiu_rev_4_a_c_61_agrupaciones, anio, mes, w_hora, productividad_hora, clu) %>%
  head(10)

# Guardar la base de datos definitiva
#aveRDS(panel_maestro_robinson, "Panel_Maestro_Robinson_Completo.rds")
#write.csv2(panel_maestro_robinson, "Panel_Maestro_Robinson_Completo.csv", row.names = FALSE, fileEncoding = "UTF-8")

cat("\n¡PROCESO FINALIZADO CON ÉXITO!\n")
cat("Filas totales del panel fusionado:", nrow(panel_maestro_robinson), "\n")
cat("Registros con PIB cruzado correctamente:", sum(!is.na(panel_maestro_robinson$PIB_real)), "de", nrow(panel_maestro_robinson), "\n")

# Guardar la base de datos definitiva lista para las regresiones
saveRDS(panel_maestro_robinson, "Panel_Maestro_Robinson_Completo.rds")
write.xlsx(panel_maestro_robinson, "Panel_Maestro_Robinson_Completo.xlsx")


cat("-> ✅ Base maestra guardada en 'Panel_Maestro_Robinson_Completo.rds'.\n")

# Inspección visual de consistencia de las nuevas métricas
panel_maestro_robinson %>%
  select(divisiones_ciiu_rev_4_a_c_61_agrupaciones, anio, mes, w_hora, productividad_hora, clu) %>%
  head(10)
