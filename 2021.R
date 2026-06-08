#Proyecto: Pegado de la GEIH desde el maño 2021 hasta el año 2026 (lo que llevamos)
#Autor: Yuberley Cruz Caycedo
#Finalidad: Curiosidad y poner en practica la teoria de Joan Robinson sobre la distribuciòn del ingreso

#Vamos a comenzar con el año 2021. Este tiene 24 archivos por cada mes y se divide entre area 
#urbana, rural (cabecera) y resto. Por el momento vamos a pegar los 16 elementos de area urbana y rural. 

# Cargar las librerías necesarias
library(tidyverse)
library(janitor)
library(data.table)
library(openxlsx)
library(writexl)

# Definir la ruta relativa al repositorio (Working Directory: GEIH)
ruta_2021 <- "2021"
# Ruta de guardado
ruta_rds <- "C:/Users/yuber/Desktop/2026/Trabajos en Rstudio/Joan Robinson/GEIH/2021/GEIH/base_anual_2021.rds"

# Listar todas las carpetas dentro del año 2021: tenemos que hacer que todods los nombres de los archivos sean iguales
# recursive = FALSE evita que R busque dentro de las subcarpetas de los meses todavía. Se van a crear dos listas.
# una de esta es para contar las carpetas de los meses correspondientes y la otra para contar los archivos dentro de los meses
carpetas_meses <- list.dirs(path = ruta_2021, full.names = TRUE, recursive = FALSE)

# Crear una lista vacía para almacenar los nombres de los archivos de cada mes
archivos_por_mes <- list()

# Bucle para extraer los nombres de los archivos de cada carpeta
for (carpeta in carpetas_meses) {
  # Extraemos el nombre de la carpeta (ej. "Abril.csv") para organizar la lista
  nombre_mes <- basename(carpeta)
  
  # Listamos los archivos dentro de esa carpeta. 
  # pattern = "\\.CSV$" o "\\.csv$" asegura que solo lea esos archivos.
  archivos <- list.files(path = carpeta, pattern = "\\.[Cc][Ss][Vv]$", full.names = FALSE)
  
  archivos_por_mes[[nombre_mes]] <- archivos
}

# Verificar si todos los meses tienen los mismos nombres de archivos
# Tomamos el primer mes que R haya leído como nuestra plantilla base
mes_referencia <- archivos_por_mes[[1]]

meses_con_diferencias <- list()

for (mes in names(archivos_por_mes)) {
  # setequal() comprueba si dos vectores tienen exactamente los mismos elementos
  if (!setequal(mes_referencia, archivos_por_mes[[mes]])) {
    # Si no son iguales, guardamos cuáles son los archivos problemáticos
    meses_con_diferencias[[mes]] <- setdiff(
      union(mes_referencia, archivos_por_mes[[mes]]),
      intersect(mes_referencia, archivos_por_mes[[mes]])
    )
  }
}

# Imprimir el diagnóstico
if (length(meses_con_diferencias) == 0) {
  cat("¡Excelente! Todos los meses tienen exactamente los mismos archivos y nombres.\n")
} else {
  cat("Atención: Hay diferencias en los nombres de los archivos en los siguientes meses:\n")
  print(meses_con_diferencias)
}

#vamos a editar los nombres de los archivos para que dentro de cada mes estos nombres sean iguales.

# Definir la ruta de 2021
# ruta_2021 <- "2021"

# Listar absolutamente todos los archivos CSV dentro de las subcarpetas de 2021
archivos_originales <- list.files(path = ruta_2021, 
                                  pattern = "\\.[Cc][Ss][Vv]$", 
                                  full.names = TRUE, 
                                  recursive = TRUE)

# Crear una función experta para limpiar texto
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

# Aplicar la limpieza para generar las nuevas rutas
archivos_nuevos <- limpiar_nombres(archivos_originales)

# Ejecutar el renombrado masivo
renombrados_exitosamente <- file.rename(from = archivos_originales, to = archivos_nuevos)

# Resumen de la operación
cat("Se procesaron", length(renombrados_exitosamente), "archivos.\n")
cat("¿Todos fueron renombrados con éxito?:", all(renombrados_exitosamente), "\n")

# La estrategia a seguir es la siguiente: 
# Vamos a consolidar primero las bases de datos dentro de los meses, ya que esta vienes divididad
# entre datos urbanos y rurales

# Definir la carpeta del primer mes (se ajusta el nombre exacto de la carpeta de enero)
carpeta_enero <- "2021/Enero.csv" 

# Listar los 24 archivos completos de ese mes
archivos_enero <- list.files(carpeta_enero, full.names = TRUE)

# Identificar los módulos únicos (quitando el prefijo de la zona)
nombres_base <- basename(archivos_enero)
# Extraemos todo lo que está después del primer guion bajo
modulos <- unique(sub("^(area|cabecera|resto)_", "", nombres_base))

# Crear una lista vacía donde guardaremos nuestras 8 tablas nacionales
# Volvemos a vaciar la lista
# ==========================================
# REHACER PASO A: Apilar sin duplicados
# ==========================================
cat("--- INICIANDO CONSOLIDACIÓN NACIONAL ---\n")

tablas_nacionales <- list()

for (modulo in modulos) {
  # Encontrar los archivos del módulo
  archivos_modulo <- archivos_enero[grepl(modulo, archivos_enero)]
  
  #Elimino los archivos de área para evitar doble conteo (Solo dejamos Cabecera y Resto)
  archivos_modulo <- archivos_modulo[!grepl("^area_", basename(archivos_modulo))]
  
  tabla_unida <- map_dfr(archivos_modulo, ~ {
    read_csv(.x, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
      clean_names() 
  })
  
  nombre_tabla <- sub("\\.csv$", "", modulo)
  tablas_nacionales[[nombre_tabla]] <- tabla_unida
}

cat("Filas reales de Características Generales (Nacional):", nrow(tablas_nacionales[["caracteristicas_generales"]]), "\n")


# Paso B: Merge Inteligente

cat("\n--- INICIANDO UNIÓN HORIZONTAL (Merge) ---\n")

# Base poblacional
enero_consolidado <- tablas_nacionales[["caracteristicas_generales"]]

# Identificar módulos a pegar
modulos_restantes <- names(tablas_nacionales)[names(tablas_nacionales) != "caracteristicas_generales"]

# Bucle inteligente
for (modulo in modulos_restantes) {
  cat("Acoplando módulo:", modulo, "...\n")
  
  # LÓGICA CONDICIONAL: Si es vivienda, la llave es hogar. Si es otro, es persona.
  if (modulo == "vivienda_y_hogares") {
    llaves_union <- c("directorio", "secuencia_p")
  } else {
    llaves_union <- c("directorio", "secuencia_p", "orden")
  }
  
  # Realizamos el pegado
  enero_consolidado <- enero_consolidado %>%
    left_join(tablas_nacionales[[modulo]], by = llaves_union)
}

cat("\n¡Unión completada con éxito!\n")
cat("Dimensiones finales de Enero Consolidado (Filas x Columnas):\n")
print(dim(enero_consolidado))

cat("--- INICIANDO CONSOLIDACIÓN ANUAL 2021---\n")

#  El escáner automático de separadores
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

# Lista para guardar las bases consolidadas de cada mes
historial_2021 <- list()

for (carpeta in carpetas_meses) {
  nombre_mes <- sub("\\.csv$", "", basename(carpeta), ignore.case = TRUE)
  cat("\n========================================\n")
  cat("Procesando mes:", toupper(nombre_mes), "...\n")
  
  archivos_mes <- list.files(carpeta, full.names = TRUE)
  
  # Apilar módulos
  tablas_temporales <- list()
  for (modulo in modulos) {
    archivos_modulo <- archivos_mes[grepl(modulo, archivos_mes)]
    # Evitamos duplicar áreas metropolitanas
    archivos_modulo <- archivos_modulo[!grepl("^area_", basename(archivos_modulo))]
    
    tabla_unida <- map_dfr(archivos_modulo, ~ leer_geih_automatica(.x))
    nombre_tabla <- sub("\\.csv$", "", modulo)
    tablas_temporales[[nombre_tabla]] <- tabla_unida
  }
  
  # Merge Inteligente sin duplicar columnas 
  mes_consolidado <- tablas_temporales[["caracteristicas_generales"]]
  modulos_restantes <- names(tablas_temporales)[names(tablas_temporales) != "caracteristicas_generales"]
  
  for (modulo in modulos_restantes) {
    if (modulo == "vivienda_y_hogares") {
      llaves_union <- c("directorio", "secuencia_p")
    } else {
      llaves_union <- c("directorio", "secuencia_p", "orden")
    }
    
    # Identificar redundancias y limpiar antes de pegar
    columnas_base <- names(mes_consolidado)
    columnas_modulo <- names(tablas_temporales[[modulo]])
    
    # Nos quedamos con las llaves obligatorias + las variables que sean estrictamente NUEVAS
    columnas_a_mantener <- c(llaves_union, setdiff(columnas_modulo, columnas_base))
    
    tabla_limpia <- tablas_temporales[[modulo]] %>%
      select(all_of(columnas_a_mantener))
    
    # Pegamos la tabla ya purificada
    mes_consolidado <- mes_consolidado %>%
      left_join(tabla_limpia, by = llaves_union)
  }
  
  # Agregar la columna del mes
  mes_consolidado <- mes_consolidado %>%
    mutate(mes_encuesta = nombre_mes, .before = 1)
  
  historial_2021[[nombre_mes]] <- mes_consolidado
  cat("-> ¡Éxito! Consolidado con", nrow(mes_consolidado), "filas.\n")
}

# Unir los 12 meses
cat("\n--- UNIENDO TODO EL AÑO 2021 ---\n")
base_anual_2021 <- bind_rows(historial_2021)

cat("¡PROCESO COMPLETADO Y VARIABLES LIMPIAS!\n")
cat("Dimensiones finales de la GEIH 2021 (Filas x Columnas):\n")
print(dim(base_anual_2021))

cat("\n--- INICIANDO AUDITORÍA ESTADÍSTICA 2021 ---\n")

# Preparación: Convertir las variables clave de texto a número
# Usamos gsub por si el DANE guardó los decimales del factor de expansión con coma
base_anual_2021 <- base_anual_2021 %>%
  mutate(
    fex_c_2011 = as.numeric(gsub(",", ".", fex_c_2011)), 
    p6040 = as.numeric(p6040),     # Edad
    oci = as.numeric(oci),         # Ocupados (1 = Sí)
    dsi = as.numeric(dsi),         # Desocupados (1 = Sí)
    ini = as.numeric(ini),         # Inactivos (1 = Sí)
    inglabo = as.numeric(inglabo)  # Ingreso laboral mensual
  )

# Auditoría Demográfica: Población total mes a mes
# La suma del factor de expansión debe ser igual a la población de Colombia (~50 a 51 millones)
poblacion_mensual <- base_anual_2021 %>%
  group_by(mes_encuesta) %>%
  summarise(poblacion_total = sum(fex_c_2011, na.rm = TRUE)) %>%
  arrange(poblacion_total)

cat("\n[1] POBLACIÓN TOTAL POR MES (Debe ser estable y rondar los 50-51 millones):\n")
print(poblacion_mensual)

# Auditoría Macroeconómica: Tasas del Mercado Laboral (Promedio 2021)
# Calcularemos la Tasa de Desempleo (TD), Tasa de Ocupación (TO) y Tasa Global de Participación (TGP)
# Nota: El DANE define la Población en Edad de Trabajar (PET) a partir de los 15 años
mercado_laboral <- base_anual_2021 %>%
  filter(p6040 >= 15) %>% 
  summarise(
    PET = sum(fex_c_2011, na.rm = TRUE),
    Ocupados = sum(fex_c_2011[oci == 1], na.rm = TRUE),
    Desocupados = sum(fex_c_2011[dsi == 1], na.rm = TRUE),
    Inactivos = sum(fex_c_2011[ini == 1], na.rm = TRUE)
  ) %>%
  mutate(
    Fuerza_Trabajo = Ocupados + Desocupados, 
    TGP = (Fuerza_Trabajo / PET) * 100,      
    TO = (Ocupados / PET) * 100,             
    TD = (Desocupados / Fuerza_Trabajo) * 100 
  )

cat("\n[2] INDICADORES DEL MERCADO LABORAL (Nacional 2021):\n")
print(mercado_laboral %>% select(TGP, TO, TD))

# 4. Auditoría de Ingresos (Fundamental para Joan Robinson)
# Verificamos los ingresos laborales de los ocupados
auditoria_ingresos <- base_anual_2021 %>%
  filter(oci == 1) %>% # Solo analizamos a los ocupados
  summarise(
    total_ocupados_encuestados = n(),
    ocupados_con_ingreso_valido = sum(!is.na(inglabo) & inglabo > 0),
    porcentaje_respuesta_ingreso = (ocupados_con_ingreso_valido / total_ocupados_encuestados) * 100,
    ingreso_laboral_promedio = weighted.mean(inglabo, w = fex_c_2011, na.rm = TRUE)
  )

cat("\n[3] AUDITORÍA DE INGRESOS LABORALES (Ocupados):\n")
print(auditoria_ingresos)

cat("\n--- INICIANDO AUDITORÍA DE CONSISTENCIA Y VALORES FALTANTES ---\n")

# Prueba de Duplicados (Llaves Primarias)
# La combinación de directorio + secuencia_p + orden debe ser única por cada mes.
auditoria_duplicados <- base_anual_2021 %>%
  group_by(mes_encuesta) %>%
  summarise(
    total_filas = n(),
    filas_unicas = n_distinct(directorio, secuencia_p, orden)
  ) %>%
  mutate(
    registros_duplicados = total_filas - filas_unicas,
    estado = ifelse(registros_duplicados == 0, "✅ Impecable", "❌ ALERTA DUPLICADOS")
  ) %>%
  # Ordenar cronológicamente para que sea fácil de leer
  arrange(match(mes_encuesta, c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", 
                                "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")))

cat("\n[1] AUDITORÍA DE DUPLICADOS POR MES:\n")
print(auditoria_duplicados)

# Prueba de Valores Faltantes en Variables Críticas
# Evaluaremos si variables estructurales se perdieron (se volvieron NA) durante los pegados.
auditoria_nas <- base_anual_2021 %>%
  group_by(mes_encuesta) %>%
  summarise(
    total_observaciones = n(),
    
    # Variables que DEBEN tener 0% de NAs (Toda persona tiene identificador, factor de expansión y edad)
    nas_directorio = sum(is.na(directorio)),
    nas_fex = sum(is.na(fex_c_2011)),
    nas_edad = sum(is.na(p6040)),
    
    # Variables de mercado laboral
    # Nota: Es normal que 'oci' (Ocupado) o 'inglabo' tengan NAs porque los niños < 10-12 años 
    # no responden el módulo laboral, y no todos los ocupados declaran ingresos.
    nas_ocupados = sum(is.na(oci)),
    nas_ingresos = sum(is.na(inglabo)),
    
    # Porcentaje de población que NO tiene datos laborales (Debería rondar el 15-20% por los menores de edad)
    pct_sin_modulo_laboral = round((nas_ocupados / total_observaciones) * 100, 1)
  ) %>%
  arrange(match(mes_encuesta, c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", 
                                "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")))

cat("\n[2] AUDITORÍA DE VALORES FALTANTES (NAs) POR MES:\n")
print(auditoria_nas %>% select(mes_encuesta, nas_directorio, nas_fex, nas_edad, pct_sin_modulo_laboral))

cat("\n--- CONSTRUYENDO LAS CLASES SOCIALES (MODELO DE JOAN ROBINSON) ---\n")

# Recodificar la posición ocupacional (p6430) y aislar ocupados con ingresos
base_distribucion <- base_anual_2021 %>%
  filter(oci == 1, !is.na(inglabo), inglabo > 0) %>%
  mutate(
    p6430 = as.numeric(p6430),
    # Agrupación basada en la teoría de clases:
    clase_robinson = case_when(
      p6430 %in% c(1, 2, 3, 8) ~ "1. Trabajadores (Salarios)", # Obreros, empleados (públicos/privados), domésticos, jornaleros
      p6430 == 5 ~ "2. Empleadores (Ganancias)",               # Patrones / Capitalistas
      p6430 == 4 ~ "3. Cuenta Propia (Mixto)",                 # Independientes (Categoría compleja en Colombia)
      TRUE ~ "4. Otros / No Clasificados"
    )
  )

# Calcular la distribución de la Masa de Ingresos
distribucion_ingreso <- base_distribucion %>%
  group_by(clase_robinson) %>%
  summarise(
    # Población expandida
    poblacion_ocupada = sum(fex_c_2011, na.rm = TRUE),
    
    # Salario / Ganancia promedio mensual
    ingreso_promedio_mensual = weighted.mean(inglabo, w = fex_c_2011, na.rm = TRUE),
    
    # MASA TOTAL DE INGRESOS (El "pastel" de la economía)
    masa_total_ingresos = sum(inglabo * fex_c_2011, na.rm = TRUE) 
  ) %>%
  mutate(
    # Porcentajes de participación
    participacion_poblacional_pct = (poblacion_ocupada / sum(poblacion_ocupada)) * 100,
    participacion_ingreso_pct = (masa_total_ingresos / sum(masa_total_ingresos)) * 100
  ) %>%
  arrange(clase_robinson)

cat("\n[1] DISTRIBUCIÓN DEL INGRESO Y CLASES SOCIALES (2021):\n")
print(distribucion_ingreso %>% 
        select(clase_robinson, participacion_poblacional_pct, participacion_ingreso_pct, ingreso_promedio_mensual))

# Gaurdar comoo archivo RDS
saveRDS(base_anual_2021, file = ruta_rds)

names(base_anual_2021)


# Verificamos el solapamiento real: ¿Cuántos ocupados tienen datos en cada variable sectorial?
cat("Total de ocupados reales (con horas):", sum(!is.na(base_anual_2021$p6800)), "\n")
cat("Ocupados que además tienen rama2d_r4:", sum(!is.na(base_anual_2021$p6800) & !is.na(base_anual_2021$rama2d_r4)), "\n")
cat("Ocupados que además tienen rama4d_r4:", sum(!is.na(base_anual_2021$p6800) & !is.na(base_anual_2021$rama4d_r4)), "\n")
cat("Ocupados que además tienen rama4d_d_r4:", sum(!is.na(base_anual_2021$p6800) & !is.na(base_anual_2021$rama4d_d_r4)), "\n")

# Prueba de Descuadre: Buscamos el registro completo de una persona específica
# Tomamos el identificador (directorio) de la primera persona ocupada de la base
id_prueba <- base_anual_2021$directorio[!is.na(base_anual_2021$p6800)][1]

print("Registros de esta persona en la base completa:")
base_anual_2021 %>%
  filter(directorio == id_prueba) %>%
  select(directorio, secuencia_p, orden, mes, p6800, rama2d_r4, rama4d_r4, rama4d_d_r4) %>%
  head(20)

