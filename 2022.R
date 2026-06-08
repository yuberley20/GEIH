#Proyecto: Pegado de la GEIH desde el maño 2021 hasta el año 2026 (lo que llevamos)
#Autor: Yuberley Cruz Caycedo
#Finalidad: Curiosidad y poner en practica la teoria de Joan Robinson sobre la distribuciòn del ingreso

# Cargar las librerías necesarias
library(tidyverse)
library(janitor)
library(data.table)

ruta_2022 <- "2022"

# Ruta de guardado
ruta_rds <- "C:/Users/yuber/Desktop/2026/Trabajos en Rstudio/Joan Robinson/GEIH/2021/GEIH/base_anual_2022.rds"

carpetas_meses <- list.dirs(path = ruta_2022, full.names = TRUE, recursive = FALSE)

archivos_por_mes <- list()

for (carpeta in carpetas_meses) {
  nombre_mes <- basename(carpeta)
  archivos <- list.files(path = carpeta, pattern = "\\.[Cc][Ss][Vv]$", full.names = FALSE)
  archivos_por_mes[[nombre_mes]] <- archivos
}

mes_referencia <- archivos_por_mes[[1]]

meses_con_diferencias <- list()

for (mes in names(archivos_por_mes)) {
  if (!setequal(mes_referencia, archivos_por_mes[[mes]])) {
    meses_con_diferencias[[mes]] <- setdiff(
      union(mes_referencia, archivos_por_mes[[mes]]),
      intersect(mes_referencia, archivos_por_mes[[mes]])
    )
  }
}

if (length(meses_con_diferencias) == 0) {
  cat("¡Excelente! Todos los meses tienen exactamente los mismos archivos y nombres.\n")
} else {
  cat("Atención: Hay diferencias en los nombres de los archivos en los siguientes meses:\n")
  print(meses_con_diferencias)
}

archivos_originales <- list.files(path = ruta_2022, 
                                  pattern = "\\.[Cc][Ss][Vv]$", 
                                  full.names = TRUE, 
                                  recursive = TRUE)

limpiar_nombres <- function(nombres) {
  n <- tolower(nombres) # Convertir todo a minúsculas
  n <- chartr("áéíóú", "aeiou", n) # Quitar tildes
  n <- gsub("\\(personas?\\)", "", n) # Eliminar la palabra (personas) o (persona)
  n <- gsub("\\.\\.", "\\.", n) # Corregir el error de doble punto (..csv)
  
  # Extraer el nombre del archivo (sin la ruta de la carpeta para no alterar las carpetas)
  nombres_base <- basename(n)
  rutas_base <- dirname(n)
  
  # Limpiar solo el nombre del archivo
  nombres_limpios <- gsub("[^a-z0-9.]", "_", nombres_base) # Cambiar lo que no sea letra o número por guion bajo
  nombres_limpios <- gsub("_+", "_", nombres_limpios) # Eliminar guiones bajos repetidos
  nombres_limpios <- gsub("_\\.", "\\.", nombres_limpios) # Quitar guion bajo justo antes de la extensión .csv
  nombres_limpios <- sub("^_", "", nombres_limpios) # Quitar guion bajo si quedó al inicio
  
  # Reconstruir la ruta completa
  file.path(rutas_base, nombres_limpios)
}

archivos_nuevos <- limpiar_nombres(archivos_originales)

# Ejecutar el renombrado masivo
renombrados_exitosamente <- file.rename(from = archivos_originales, to = archivos_nuevos)

# Resumen de la operación
cat("Se procesaron", length(renombrados_exitosamente), "archivos.\n")
cat("¿Todos fueron renombrados con éxito?:", all(renombrados_exitosamente), "\n")

carpeta_enero <- "2022/Enero.csv" 

archivos_enero <- list.files(carpeta_enero, full.names = TRUE)

nombres_base <- basename(archivos_enero)

modulos <- unique(sub("^(area|cabecera|resto)_", "", nombres_base))

cat("\n--- INICIANDO CONSOLIDACIÓN ANUAL 2022 (NUEVA ESTRUCTURA DANE) ---\n")

# 1. El escáner automático de separadores
leer_geih_automatica <- function(archivo) {
  primera_linea <- readLines(archivo, n = 1, warn = FALSE)
  num_comas <- nchar(gsub("[^,]", "", primera_linea))
  num_puntos_comas <- nchar(gsub("[^;]", "", primera_linea))
  
  if (num_puntos_comas > 10) {
    datos <- read_csv2(archivo, col_types = cols(.default = "c"), show_col_types = FALSE)
  } else if (num_comas > 10) {
    datos <- read_csv(archivo, col_types = cols(.default = "c"), show_col_types = FALSE)
  } else {
    datos <- read_delim(archivo, delim = " ", col_types = cols(.default = "c"), show_col_types = FALSE)
  }
  return(clean_names(datos))
}

# 2. Lista para guardar las bases consolidadas de cada mes
historial_2022 <- list()

# Nombre de la tabla base para 2022
tabla_base_nombre <- "caracteristicas_generales_seguridad_social_en_salud_y_educacion"

# 3. Bucle maestro adaptado a 2022
for (carpeta in carpetas_meses) {
  nombre_mes <- sub("\\.csv$", "", basename(carpeta), ignore.case = TRUE)
  cat("\n========================================\n")
  cat("Procesando mes:", toupper(nombre_mes), "...\n")
  
  # EL FIX ESTÁ AQUÍ: Forzamos a que solo lea archivos .csv
  archivos_mes <- list.files(carpeta, pattern = "\\.[Cc][Ss][Vv]$", full.names = TRUE)
  
  # --- PASO A: Leer los 9 módulos ---
  tablas_temporales <- list()
  for (archivo in archivos_mes) {
    nombre_tabla <- sub("\\.csv$", "", basename(archivo))
    tablas_temporales[[nombre_tabla]] <- leer_geih_automatica(archivo)
  }
  
  # --- PASO B: Merge Inteligente con detección de llaves ---
  mes_consolidado <- tablas_temporales[[tabla_base_nombre]]
  modulos_restantes <- names(tablas_temporales)[names(tablas_temporales) != tabla_base_nombre]
  
  for (modulo in modulos_restantes) {
    columnas_modulo_actual <- names(tablas_temporales[[modulo]])
    
    if ("orden" %in% columnas_modulo_actual) {
      llaves_union <- c("directorio", "secuencia_p", "orden")
    } else {
      llaves_union <- c("directorio", "secuencia_p")
    }
    
    # Identificar redundancias y limpiar antes de pegar
    columnas_base <- names(mes_consolidado)
    columnas_modulo <- names(tablas_temporales[[modulo]])
    
    columnas_a_mantener <- c(llaves_union, setdiff(columnas_modulo, columnas_base))
    
    tabla_limpia <- tablas_temporales[[modulo]] %>%
      select(all_of(columnas_a_mantener))
    
    # Pegamos la tabla purificada
    mes_consolidado <- mes_consolidado %>%
      left_join(tabla_limpia, by = llaves_union)
  }
  
  # --- PASO C: Agregar la columna del mes ---
  mes_consolidado <- mes_consolidado %>%
    mutate(mes_encuesta = nombre_mes, .before = 1)
  
  historial_2022[[nombre_mes]] <- mes_consolidado
  cat("-> ¡Éxito! Consolidado con", nrow(mes_consolidado), "filas.\n")
}

# --- PASO D: Unir los 12 meses ---
cat("\n--- UNIENDO TODO EL AÑO 2022 ---\n")
base_anual_2022 <- bind_rows(historial_2022)

cat("¡PROCESO COMPLETADO Y VARIABLES LIMPIAS PARA 2022!\n")
cat("Dimensiones finales de la GEIH 2022 (Filas x Columnas):\n")
print(dim(base_anual_2022))

cat("\n--- INICIANDO AUDITORÍA ESTADÍSTICA 2022 ---\n")

# Preparación: Convertir las variables clave de texto a número
# Usamos el nuevo factor de expansión fex_c18

base_anual_2022 <- base_anual_2022 %>%
  mutate(
    fex_c18 = as.numeric(gsub(",", ".", fex_c18)), 
    p6040 = as.numeric(p6040),     # Edad
    oci = as.numeric(oci),         # Ocupados (1 = Sí)
    dsi = as.numeric(dsi),         # Desocupados (1 = Sí)
    #ini = as.numeric(ini),         # Inactivos (1 = Sí)
    inglabo = as.numeric(inglabo)  # Ingreso laboral mensual
  )

# Prueba de Duplicados (Llaves Primarias)
auditoria_duplicados_2022 <- base_anual_2022 %>%
  group_by(mes_encuesta) %>%
  summarise(
    total_filas = n(),
    filas_unicas = n_distinct(directorio, secuencia_p, orden)
  ) %>%
  mutate(
    registros_duplicados = total_filas - filas_unicas,
    estado = ifelse(registros_duplicados == 0, "✅ Impecable", "❌ ALERTA DUPLICADOS")
  ) %>%
  arrange(match(mes_encuesta, c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", 
                                "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")))

cat("\n[1] AUDITORÍA DE DUPLICADOS POR MES:\n")
print(auditoria_duplicados_2022)

#  Prueba de Valores Faltantes en Variables Críticas
auditoria_nas_2022 <- base_anual_2022 %>%
  group_by(mes_encuesta) %>%
  summarise(
    total_observaciones = n(),
    nas_directorio = sum(is.na(directorio)),
    nas_fex = sum(is.na(fex_c18)),
    nas_edad = sum(is.na(p6040)),
    nas_ocupados = sum(is.na(oci)),
    pct_sin_modulo_laboral = round((nas_ocupados / total_observaciones) * 100, 1)
  ) %>%
  arrange(match(mes_encuesta, c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", 
                                "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")))

cat("\n[2] AUDITORÍA DE VALORES FALTANTES (NAs) POR MES:\n")
print(auditoria_nas_2022 %>% select(mes_encuesta, nas_directorio, nas_fex, nas_edad, pct_sin_modulo_laboral))

# Auditoría Demográfica: Población total mes a mes
poblacion_mensual_2022 <- base_anual_2022 %>%
  group_by(mes_encuesta) %>%
  summarise(poblacion_total = sum(fex_c18, na.rm = TRUE)) %>%
  arrange(match(mes_encuesta, c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", 
                                "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")))

cat("\n[3] POBLACIÓN TOTAL POR MES (Debe rondar los 51 millones):\n")
print(poblacion_mensual_2022)

# Auditoría Macroeconómica: Tasas del Mercado Laboral (Promedio 2022)
mercado_laboral_2022 <- base_anual_2022 %>%
  filter(p6040 >= 15) %>% 
  summarise(
    PET = sum(fex_c18, na.rm = TRUE),
    Ocupados = sum(fex_c18[oci == 1], na.rm = TRUE),
    Desocupados = sum(fex_c18[dsi == 1], na.rm = TRUE)
    #Inactivos = sum(fex_c18[ini == 1], na.rm = TRUE)
  ) %>%
  mutate(
    Fuerza_Trabajo = Ocupados + Desocupados, 
    TGP = (Fuerza_Trabajo / PET) * 100,      
    TO = (Ocupados / PET) * 100,             
    TD = (Desocupados / Fuerza_Trabajo) * 100 
  )

cat("\n[4] INDICADORES DEL MERCADO LABORAL (Nacional 2022):\n")
print(mercado_laboral_2022 %>% select(TGP, TO, TD))

cat("\n--- CONSTRUYENDO LAS CLASES SOCIALES 2022 (MODELO DE JOAN ROBINSON) ---\n")

# Recodificar la posición ocupacional (p6430) y aislar ocupados con ingresos válidos
base_distribucion_2022 <- base_anual_2022 %>%
  filter(oci == 1, !is.na(inglabo), inglabo > 0) %>%
  mutate(
    p6430 = as.numeric(p6430),
    clase_robinson = case_when(
      p6430 %in% c(1, 2, 3, 8) ~ "1. Trabajadores (Salarios)", 
      p6430 == 5 ~ "2. Empleadores (Ganancias)",               
      p6430 == 4 ~ "3. Cuenta Propia (Mixto)",                 
      TRUE ~ "4. Otros / No Clasificados"
    )
  )

# Calcular la distribución de la Masa de Ingresos
distribucion_ingreso_2022 <- base_distribucion_2022 %>%
  group_by(clase_robinson) %>%
  summarise(
    poblacion_ocupada = sum(fex_c18, na.rm = TRUE),
    ingreso_promedio_mensual = weighted.mean(inglabo, w = fex_c18, na.rm = TRUE),
    masa_total_ingresos = sum(inglabo * fex_c18, na.rm = TRUE) 
  ) %>%
  mutate(
    participacion_poblacional_pct = (poblacion_ocupada / sum(poblacion_ocupada)) * 100,
    participacion_ingreso_pct = (masa_total_ingresos / sum(masa_total_ingresos)) * 100
  ) %>%
  arrange(clase_robinson)

cat("\n[1] DISTRIBUCIÓN DEL INGRESO Y CLASES SOCIALES (2022):\n")
print(distribucion_ingreso_2022 %>% 
        select(clase_robinson, participacion_poblacional_pct, participacion_ingreso_pct, ingreso_promedio_mensual))

# Gaurdar comoo archivo RDS
saveRDS(base_anual_2022, file = ruta_rds)
