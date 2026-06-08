#______________________________________________________________________________#
#                   CONSOLIDAR LA BASE DE DATOS A TRABAJAR 
# AUTOR: Yuberley Cruz Caycedo
#______________________________________________________________________________#

# Nos centraremos en la dicotomía entre salarios (trabajadores) y ganancias (capitalistas/empleadores).

library(tidyverse)
library(tidyverse)
library(writexl) # Paquete ultrarrápido para exportar a Excel sin dependencias de Java
library(tibble)
library(dplyr)
library(tidyr)

cat("--- PREPARANDO BASES PARA MODELO DE JOAN ROBINSON ---\n")

# Cargar las bases de datos anuales en formato RDS

base_2021_cruda <- read_rds("base_anual_2021.rds")
base_2022_cruda <- read_rds("base_anual_2022.rds")
base_2023_cruda <- read_rds("base_anual_2023.rds")
base_2024_cruda <- read_rds("base_anual_2024.rds")
base_2025_cruda <- read_rds("base_anual_2025.rds")
base_2026_cruda <- read_rds("base_anual_2026.rds")

# Selección, limpieza y estandarización manual para 2021

names(base_2021_cruda)
str(base_2021_cruda)

geih_2021_robinson <- base_2021_cruda %>%
  select(
    directorio,
    secuencia_p,
    orden,
    mes = mes_encuesta,
    dpto,
    fex = fex_c_2011,      # Factor de expansión censo 2005
    edad = p6040,
    sexo = p6020,
    oci,
    dsi,
    ini, 
    posicion_ocup = p6430, 
    inglabo,
    
    nivel_educativo = p6210,     # Nombre de la variable de educación en 2021
    horas_trabajadas = p6800,    # Horas normales trabajadas a la semana
    rama_actividad_2 = rama2d_r4,  # Sector económico (CIIU 2 dígitos)
    cotiza_pension = p6920,       # Cotiza a pensiones (1 = Sí)
    rama_actividad_4 = rama4d_r4, # Sector económico (CIIU 4 dígitos)
    CIIU = rama4dp8_r4,
    oficio = oficio,
    #Divipola_dpto = p388,
    dscy
    
  ) %>%
  mutate(
    anio = 2021, 
    
    # Conversión estricta a numérico
    fex = as.numeric(gsub(",", ".", fex)),
    edad = as.numeric(edad),
    sexo = as.numeric(sexo),
    dpto = as.numeric(dpto),
    oci = as.numeric(oci),
    dsi = as.numeric(dsi),
    ini = as.numeric(ini),
    dscy = as.numeric(dscy),
    rama_actividad_4 = as.numeric(rama_actividad_4),
    CIIU = as.numeric(CIIU),
    oficio = as.numeric(oficio),
    posicion_ocup = as.numeric(posicion_ocup),
    inglabo = as.numeric(inglabo),
    nivel_educativo = as.numeric(nivel_educativo),
    horas_trabajadas = as.numeric(horas_trabajadas),
    rama_actividad_2 = as.numeric(rama_actividad_2),
    cotiza_pension = as.numeric(cotiza_pension)
  )

#  Generar la tabla de frecuencias en formato largo
tabla_frecuencias_mes <- geih_2021_robinson %>%
  pivot_longer(
    # Excluimos explícitamente las 4 variables de tipo texto (chr)
    cols = -c(mes, directorio, secuencia_p, orden), 
    names_to = "variable", 
    values_to = "valor"
  ) %>%
  # Agrupamos por el mes y por cada variable numérica
  group_by(mes, variable) %>%
  summarize(
    total_registros = n(),
    datos_validos = sum(!is.na(valor)),
    datos_faltantes_na = sum(is.na(valor)),
    .groups = "drop"
  )

# Convertirla a una matriz ancha para que sea fácil de inspeccionar
tabla_matriz_final_2021 <- tabla_frecuencias_mes %>%
  select(mes, variable, datos_validos) %>%
  pivot_wider(names_from = variable, values_from = datos_validos)

#  Ver el resultado en una pestaña de RStudio
View(tabla_matriz_final_2021)

names(base_2022_cruda)

cat("--- PREPARANDO BASE 2022 ---\n")

geih_2022_robinson <- base_2022_cruda %>%
  select(
    directorio,
    secuencia_p,
    orden,
    mes = mes_encuesta,
    dpto,
    fex = fex_c18,               # Factor de expansión censo 2018
    edad = p6040,
    sexo = p3271,
    oci,
    dsi,
    ini = fft,                   # Cambio metodológico: Fueron de la Fuerza de Trabajo
    posicion_ocup = p6430, 
    inglabo,
    
    nivel_educativo = p3042,     # Cambio de nombre en variable de educación
    horas_trabajadas = p6800,    
    rama_actividad_2 = rama2d_r4,  
    cotiza_pension = p6920,       
    rama_actividad_4 = rama4d_r4, 
    CIIU = rama4d_r4,            # Cambio de nombre en CIIU
    oficio = oficio_c8,          # Cambio a clasificación c8
    #Divipola_dpto = dpto,        # Usamos directamente dpto como Divipola para igualar columnas
    dscy
    
  ) %>%
  mutate(
    anio = 2022, 
    
    # Conversión estricta a numérico
    fex = as.numeric(gsub(",", ".", fex)),
    edad = as.numeric(edad),
    sexo = as.numeric(sexo),
    oci = as.numeric(oci),
    dsi = as.numeric(dsi),
    ini = as.numeric(ini),
    dscy = as.numeric(dscy),
    rama_actividad_4 = as.numeric(rama_actividad_4),
    CIIU = as.numeric(CIIU),
    oficio = as.numeric(oficio),
    posicion_ocup = as.numeric(posicion_ocup),
    inglabo = as.numeric(inglabo),
    dpto = as.numeric(dpto),
    nivel_educativo = as.numeric(nivel_educativo),
    horas_trabajadas = as.numeric(horas_trabajadas),
    rama_actividad_2 = as.numeric(rama_actividad_2),
    cotiza_pension = as.numeric(cotiza_pension)
  )

# Verificar dimensiones y nombres para asegurar que crucen perfecto
cat("Dimensiones 2021:", dim(geih_2021_robinson), "\n")
cat("Dimensiones 2022:", dim(geih_2022_robinson), "\n")
cat("¿Son idénticas las columnas?:", identical(names(geih_2021_robinson), names(geih_2022_robinson)), "\n")


str(geih_2022_robinson)

#  Generar la tabla de frecuencias en formato largo
tabla_frecuencias_mes <- geih_2022_robinson %>%
  pivot_longer(
    # Excluimos explícitamente las 4 variables de tipo texto (chr)
    cols = -c(mes, directorio, secuencia_p, orden), 
    names_to = "variable", 
    values_to = "valor"
  ) %>%
  # Agrupamos por el mes y por cada variable numérica
  group_by(mes, variable) %>%
  summarize(
    total_registros = n(),
    datos_validos = sum(!is.na(valor)),
    datos_faltantes_na = sum(is.na(valor)),
    .groups = "drop"
  )

# Convertirla a una matriz ancha para que sea fácil de inspeccionar
tabla_matriz_final_2022 <- tabla_frecuencias_mes %>%
  select(mes, variable, datos_validos) %>%
  pivot_wider(names_from = variable, values_from = datos_validos)

#  Ver el resultado en una pestaña de RStudio
View(tabla_matriz_final_2022)

names(base_2023_cruda)
names(geih_2022_robinson)
names(geih_2021_robinson)

cat("\n--- PREPARANDO BASE 2023 ---\n")

geih_2023_robinson <- base_2023_cruda %>%
  select(
    directorio,
    secuencia_p,
    orden,
    mes = mes_encuesta,
    dpto,
    #Divipola_dpto = dpto,        # Duplicamos dpto temporalmente para que cruce con 2021
    fex = fex_c18,               # Factor de expansión censo 2018
    edad = p6040,
    sexo = p3271,                # Sexo al nacer
    oci,
    dsi,
    ini = fft,                   # Fuera de la Fuerza de Trabajo
    dscy,
    posicion_ocup = p6430, 
    inglabo,
    nivel_educativo = p3042,     
    horas_trabajadas = p6800,    
    rama_actividad_2 = rama2d_r4,  
    cotiza_pension = p6920,       
    rama_actividad_4 = rama4d_r4, 
    CIIU = rama4d_r4,            
    oficio = oficio_c8           
  ) %>%
  mutate(
    anio = 2023, 
    
    # Conversión estricta a numérico
    fex = as.numeric(gsub(",", ".", fex)),
    edad = as.numeric(edad),
    dpto = as.numeric(dpto),
    sexo = as.numeric(sexo),
    oci = as.numeric(oci),
    dsi = as.numeric(dsi),
    ini = as.numeric(ini),
    dscy = as.numeric(dscy),
    rama_actividad_4 = as.numeric(rama_actividad_4),
    CIIU = as.numeric(CIIU),
    oficio = as.numeric(oficio),
    posicion_ocup = as.numeric(posicion_ocup),
    inglabo = as.numeric(inglabo),
    nivel_educativo = as.numeric(nivel_educativo),
    horas_trabajadas = as.numeric(horas_trabajadas),
    rama_actividad_2 = as.numeric(rama_actividad_2),
    cotiza_pension = as.numeric(cotiza_pension)
  )

# Verificar dimensiones
cat("Dimensiones 2023:", dim(geih_2023_robinson), "\n")

str(geih_2023_robinson)

tabla_frecuencias_mes <- geih_2023_robinson %>%
  pivot_longer(
    # Excluimos explícitamente las 4 variables de tipo texto (chr)
    cols = -c(mes, directorio, secuencia_p, orden), 
    names_to = "variable", 
    values_to = "valor"
  ) %>%
  # Agrupamos por el mes y por cada variable numérica
  group_by(mes, variable) %>%
  summarize(
    total_registros = n(),
    datos_validos = sum(!is.na(valor)),
    datos_faltantes_na = sum(is.na(valor)),
    .groups = "drop"
  )

# Convertirla a una matriz ancha para que sea fácil de inspeccionar
tabla_matriz_final_2023 <- tabla_frecuencias_mes %>%
  select(mes, variable, datos_validos) %>%
  pivot_wider(names_from = variable, values_from = datos_validos)

names(base_2024_cruda)
names(geih_2023_robinson)


cat("\n--- PREPARANDO BASE 2024 ---\n")

geih_2024_robinson <- base_2024_cruda %>%
  select(
    directorio,
    secuencia_p,
    orden,
    mes = mes_encuesta,
    dpto,
    #Divipola_dpto = dpto,        # Mantenemos el duplicado para alinear con 2021
    fex = fex_c18,               
    edad = p6040,
    sexo = p3271,                
    oci,
    dsi,
    ini = fft,                   
    dscy,
    posicion_ocup = p6430, 
    inglabo,
    
    nivel_educativo = p3042,     
    horas_trabajadas = p6800,    
    rama_actividad_2 = rama2d_r4,  
    cotiza_pension = p6920,       
    rama_actividad_4 = rama4d_r4, 
    CIIU = rama4d_r4,            
    oficio = oficio_c8           
  ) %>%
  mutate(
    anio = 2024, 
    
    # Conversión estricta a numérico
    fex = as.numeric(gsub(",", ".", fex)),
    edad = as.numeric(edad),
    sexo = as.numeric(sexo),
    dpto = as.numeric(dpto),
    oci = as.numeric(oci),
    dsi = as.numeric(dsi),
    ini = as.numeric(ini),
    dscy = as.numeric(dscy),
    rama_actividad_4 = as.numeric(rama_actividad_4),
    CIIU = as.numeric(CIIU),
    oficio = as.numeric(oficio),
    posicion_ocup = as.numeric(posicion_ocup),
    inglabo = as.numeric(inglabo),
    nivel_educativo = as.numeric(nivel_educativo),
    horas_trabajadas = as.numeric(horas_trabajadas),
    rama_actividad_2 = as.numeric(rama_actividad_2),
    cotiza_pension = as.numeric(cotiza_pension)
  )

# Verificar dimensiones y coincidencia
cat("Dimensiones 2023:", dim(geih_2023_robinson), "\n")
cat("Dimensiones 2024:", dim(geih_2024_robinson), "\n")
cat("¿Son idénticas las columnas entre 2023 y 2024?:", identical(names(geih_2023_robinson), names(geih_2024_robinson)), "\n")

str(geih_2024_robinson)

#  Generar la tabla de frecuencias en formato largo
tabla_frecuencias_mes <- geih_2024_robinson %>%
  pivot_longer(
    # Excluimos explícitamente las 4 variables de tipo texto (chr)
    cols = -c(mes, directorio, secuencia_p, orden), 
    names_to = "variable", 
    values_to = "valor"
  ) %>%
  # Agrupamos por el mes y por cada variable numérica
  group_by(mes, variable) %>%
  summarize(
    total_registros = n(),
    datos_validos = sum(!is.na(valor)),
    datos_faltantes_na = sum(is.na(valor)),
    .groups = "drop"
  )

# Convertirla a una matriz ancha para que sea fácil de inspeccionar
tabla_matriz_final_2024 <- tabla_frecuencias_mes %>%
  select(mes, variable, datos_validos) %>%
  pivot_wider(names_from = variable, values_from = datos_validos)

names(base_2025_cruda)
names(geih_2024_robinson)

grep("inglabo", names(base_2025_cruda), value = TRUE, ignore.case = TRUE)

cat("\n--- PREPARANDO BASE 2025 ---\n")

geih_2025_robinson <- base_2025_cruda %>%
  select(
    directorio,
    secuencia_p,
    orden,
    mes = mes_encuesta,
    dpto,
    fex = fex_c18,               
    edad = p6040,
    sexo = p3271,                
    oci,
    dsi,
    #dscy,
    ini = fft,                   
    posicion_ocup = p6430, 
    inglabo,
    
    nivel_educativo = p3042,     
    horas_trabajadas = p6800,    
    rama_actividad_2 = rama2d_r4,  
    cotiza_pension = p6920,       
    rama_actividad_4 = rama4d_r4, 
    CIIU = rama4d_r4,            
    oficio = oficio_c8           
  ) %>%
  mutate(
    anio = 2025, 
    #Divipola_dpto = dpto,        # Creamos la variable geográfica
    dscy = NA_real_,             # ¡Magia! Inyectamos la columna faltante como vacía (NA)
    
    # Conversión estricta a numérico
    fex = as.numeric(gsub(",", ".", fex)),
    edad = as.numeric(edad),
    sexo = as.numeric(sexo),
    oci = as.numeric(oci),
    dsi = as.numeric(dsi),
    ini = as.numeric(ini),
    dpto = as.numeric(dpto),
    #dscy = as.numeric(dscy),
    rama_actividad_4 = as.numeric(rama_actividad_4),
    CIIU = as.numeric(CIIU),
    oficio = as.numeric(oficio),
    posicion_ocup = as.numeric(posicion_ocup),
    inglabo = as.numeric(inglabo),
    nivel_educativo = as.numeric(nivel_educativo),
    horas_trabajadas = as.numeric(horas_trabajadas),
    rama_actividad_2 = as.numeric(rama_actividad_2),
    cotiza_pension = as.numeric(cotiza_pension)
  ) %>%
  # Le decimos a R que ordene estas columnas exactamente 
  # en el mismo orden que tienen en la base de 2024
  select(all_of(names(geih_2024_robinson)))

# Verificar dimensiones y coincidencia
cat("Dimensiones 2024:", dim(geih_2024_robinson), "\n")
cat("Dimensiones 2025:", dim(geih_2025_robinson), "\n")
cat("¿Son idénticas las columnas entre 2024 y 2025?:", identical(names(geih_2024_robinson), names(geih_2025_robinson)), "\n")

str(geih_2025_robinson)


tabla_frecuencias_mes <- geih_2025_robinson %>%
  pivot_longer(
    # Excluimos explícitamente las 4 variables de tipo texto (chr)
    cols = -c(mes, directorio, secuencia_p, orden), 
    names_to = "variable", 
    values_to = "valor"
  ) %>%
  # Agrupamos por el mes y por cada variable numérica
  group_by(mes, variable) %>%
  summarize(
    total_registros = n(),
    datos_validos = sum(!is.na(valor)),
    datos_faltantes_na = sum(is.na(valor)),
    .groups = "drop"
  )

# Convertirla a una matriz ancha para que sea fácil de inspeccionar
tabla_matriz_final_2025 <- tabla_frecuencias_mes %>%
  select(mes, variable, datos_validos) %>%
  pivot_wider(names_from = variable, values_from = datos_validos)

print(tabla_matriz_final_2025)

# Aqui, ya desaparece DSCY. Veremos si mas adelante la quitamos. 

names(geih_2025_robinson)
names(base_2026_cruda)

cat("\n--- PREPARANDO BASE 2026 ---\n")

geih_2026_robinson <- base_2026_cruda %>%
  select(
    directorio,
    secuencia_p,
    orden,
    mes = mes_encuesta,
    dpto,
    fex = fex_c18,               
    edad = p6040,
    sexo = p3271,                
    oci,
    dsi,
    ini = fft,                   
    posicion_ocup = p6430, 
    inglabo,
    nivel_educativo = p3042,     
    horas_trabajadas = p6800,    
    rama_actividad_2 = rama2d_r4,  
    cotiza_pension = p6920,       
    rama_actividad_4 = rama4d_r4, 
    CIIU = rama4d_r4,            
    oficio = oficio_c8           
  ) %>%
  mutate(
    anio = 2026, 
    #Divipola_dpto = dpto,        
    dscy = NA_real_,             # Inyectamos la columna faltante como en 2025
    
    # Conversión estricta a numérico
    fex = as.numeric(gsub(",", ".", fex)),
    edad = as.numeric(edad),
    sexo = as.numeric(sexo),
    oci = as.numeric(oci),
    dsi = as.numeric(dsi),
    ini = as.numeric(ini),
    dpto = as.numeric(dpto),
    rama_actividad_4 = as.numeric(rama_actividad_4),
    CIIU = as.numeric(CIIU),
    oficio = as.numeric(oficio),
    posicion_ocup = as.numeric(posicion_ocup),
    inglabo = as.numeric(inglabo),
    nivel_educativo = as.numeric(nivel_educativo),
    horas_trabajadas = as.numeric(horas_trabajadas),
    rama_actividad_2 = as.numeric(rama_actividad_2),
    cotiza_pension = as.numeric(cotiza_pension)
  ) %>%
  # Forzamos a que adopte exactamente la misma estructura de columnas
  select(all_of(names(geih_2025_robinson)))

cat("Dimensiones 2026:", dim(geih_2026_robinson), "\n")

str(geih_2026_robinson)

tabla_frecuencias_mes <- geih_2026_robinson %>%
  pivot_longer(
    # Excluimos explícitamente las 4 variables de tipo texto (chr)
    cols = -c(mes, directorio, secuencia_p, orden), 
    names_to = "variable", 
    values_to = "valor"
  ) %>%
  # Agrupamos por el mes y por cada variable numérica
  group_by(mes, variable) %>%
  summarize(
    total_registros = n(),
    datos_validos = sum(!is.na(valor)),
    datos_faltantes_na = sum(is.na(valor)),
    .groups = "drop"
  )

# Convertirla a una matriz ancha para que sea fácil de inspeccionar
tabla_matriz_final_2026 <- tabla_frecuencias_mes %>%
  select(mes, variable, datos_validos) %>%
  pivot_wider(names_from = variable, values_from = datos_validos)

view(tabla_matriz_final_2026)

# ----------------------------------------------------------------------------- #
#                        EL GRAN ENSAMBLAJE DE LA BASE DE DATOS                          #
# ----------------------------------------------------------------------------- #

cat("\n--- CONSOLIDANDO PANEL MAESTRO (2021 - 2026) ---\n")

panel_robinson_final <- bind_rows(
  geih_2021_robinson,
  geih_2022_robinson,
  geih_2023_robinson,
  geih_2024_robinson,
  geih_2025_robinson,
  geih_2026_robinson
)

cat("¡PROCESO COMPLETADO! Dimensiones de la base final:\n")
print(dim(panel_robinson_final))

# Una pequeña validación para confirmar que todos los años están presentes
cat("\nConteo de observaciones por año:\n")
table(panel_robinson_final$anio)

str(panel_robinson_final)

tabla_frecuencias_mes <- panel_robinson_final %>%
  pivot_longer(
    # Excluimos explícitamente las 4 variables de tipo texto (chr)
    cols = -c(mes, directorio, secuencia_p, orden), 
    names_to = "variable", 
    values_to = "valor"
  ) %>%
  # Agrupamos por el mes y por cada variable numérica
  group_by(mes, variable) %>%
  summarize(
    total_registros = n(),
    datos_validos = sum(!is.na(valor)),
    datos_faltantes_na = sum(is.na(valor)),
    .groups = "drop"
  )

# Convertirla a una matriz ancha para que sea fácil de inspeccionar
tabla_matriz_panel_final <- tabla_frecuencias_mes %>%
  select(mes, variable, datos_validos) %>%
  pivot_wider(names_from = variable, values_from = datos_validos)

view(tabla_matriz_panel_final)

tabla_frecuencias_año <- panel_robinson_final %>%
  pivot_longer(
    # Excluimos explícitamente las 4 variables de tipo texto (chr)
    cols = -c(mes, directorio, secuencia_p, orden, anio), 
    names_to = "variable", 
    values_to = "valor"
  ) %>%
  # Agrupamos por el mes y por cada variable numérica
  group_by(anio, variable) %>%
  summarize(
    total_registros = n(),
    datos_validos = sum(!is.na(valor)),
    datos_faltantes_na = sum(is.na(valor)),
    .groups = "drop"
  )

# Convertirla a una matriz ancha para que sea fácil de inspeccionar
tabla_matriz_panel_final_año <- tabla_frecuencias_año %>%
  select(anio, variable, datos_validos) %>%
  pivot_wider(names_from = variable, values_from = datos_validos)

view(tabla_matriz_panel_final_año)

cat("\n--- INICIANDO DIAGNÓSTICO DE VALORES FALTANTES (NAs) ---\n")

# Calcular el porcentaje de NAs para cada variable del panel maestro
diagnostico_nas <- panel_robinson_final %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "total_nas") %>%
  mutate(
    porcentaje_nas = round((total_nas / nrow(panel_robinson_final)) * 100, 2)
  ) %>%
  arrange(desc(porcentaje_nas))

cat("\n[1] REPORTE DE LAS 10 COLUMNAS CON MAYOR PORCENTAJE DE NAs:\n")
print(head(diagnostico_nas, 10))

# Identificar y aislar las columnas "fantasma" (Ej: 100% NAs o umbral muy alto)
# Aquí usamos 100% para eliminar variables que no cruzaron en absoluto en ningún año,
# pero podrías bajar el umbral a 90% si hay variables con demasiada pérdida de información.
columnas_basura <- diagnostico_nas %>%
  filter(porcentaje_nas == 100) %>%
  pull(variable)

cat("\n[2] COLUMNAS IDENTIFICADAS PARA ELIMINACIÓN TOTAL:\n")
if(length(columnas_basura) > 0) {
  print(columnas_basura)
} else {
  cat("Ninguna. ¡Todas las columnas tienen al menos un dato válido!\n")
}

# Purificar el panel maestro eliminando las columnas defectuosas
panel_robinson_limpio <- panel_robinson_final %>%
  select(-any_of(columnas_basura))

cat("\n¡PANEL PURIFICADO! Dimensiones finales:\n")
print(dim(panel_robinson_limpio))


# ----------------------------------------------------------------------------- #
#                        EXPORTACIÓN SEGURA DE RESULTADOS                       #
# ----------------------------------------------------------------------------- #

cat("\n--- EXPORTANDO DATOS ---\n")

#  Exportar el Diagnóstico a Excel (Ideal para revisar en detalle)
# write_xlsx(diagnostico_nas, "Auditoria_NAs_GEIH_2021_2026.xlsx")
# write_xlsx(tabla_matriz_panel_final_año, "tabla_matriz_panel_final_año.xlsx")
# write_xlsx(tabla_matriz_panel_final, "tabla_matriz_panel_final.xlsx")

#  Creamos una lista con los dataframes y definimos el nombre de cada hoja
hojas_excel <- list(
  "Auditoria NAs"   = diagnostico_nas,
  "Matriz Panel Año" = tabla_matriz_panel_final_año,
  "Matriz Panel"     = tabla_matriz_panel_final
)

# Guardamos la lista completa en un único archivo
write_xlsx(hojas_excel, "Auditoria_Y_Matrices_GEIH_2021_2026.xlsx")


cat("-> ✅ Reporte de diagnóstico exportado a 'Auditoria_NAs_GEIH_2021_2026.xlsx'\n")

# Guardar el Panel Maestro Purificado (Usamos RDS para evadir el límite de Excel)
write_rds(panel_robinson_limpio, "Panel_Robinson_Limpio_2021_2026.rds")
cat("-> ✅ Microdatos limpios guardados en 'Panel_Robinson_Limpio_2021_2026.rds'\n")

cat("\n--- EXPORTANDO EL PANEL MAESTRO A CSV ---\n")

# Usaremos write.csv2 (que usa punto y coma como separador y coma para decimales), 
# lo cual es el estándar para abrir datos del DANE directamente en Excel en español.

write.csv2(
  panel_robinson_limpio, 
  "GEIH_2021_2026.csv", 
  row.names = FALSE, 
  fileEncoding = "UTF-8"
)

cat("-> ✅ Panel consolidado guardado exitosamente como 'PaGEIH_2021_2026.csv\n")
cat("-> Tamaño estimado del archivo:", round(file.size("PGEIH_2021_2026.csv") / 1024^2, 2), "MB\n")



# ----------------------------------------------------------------------------- #
#               CREACIÓN DE SERIES DE TIEMPO MACROECONÓMICAS (2021-2026)        #
# ----------------------------------------------------------------------------- #

cat("\n--- CONSTRUYENDO SERIES DE TIEMPO MACROECONÓMICAS (TEORÍA DE LA DISTRIBUCIÓN) ---\n")

# Orden cronológico estándar para los meses
meses_orden <- c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", 
                 "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")

series_tiempo_macro <- panel_robinson_limpio %>%
  
  # 1. Filtro Poblacional: Restringimos todo el análisis a la Población en Edad de Trabajar (PET >= 15 años)
  # Nota: El DANE usa 15 años como estándar internacional
  filter(edad >= 15) %>%
  
  # 2. Agrupación temporal: Cada fila de nuestra nueva base será un Mes/Año
  group_by(anio, mes) %>%
  
  # 3. Sumatorias Expandidas (Ponderación por el factor de expansión 'fex')
  summarise(
    
    # ========================================================
    # BLOQUE 1: CICLO ECONÓMICO Y MERCADO LABORAL (DANE)
    # ========================================================
    PET_total = sum(fex, na.rm = TRUE),
    Ocupados  = sum(fex * (oci == 1), na.rm = TRUE),
    Desocupados = sum(fex * (dsi == 1), na.rm = TRUE),
    Inactivos = sum(fex * (ini == 1), na.rm = TRUE),
    
    # ========================================================
    # BLOQUE 2: NÚCLEO DE COSTOS POSKEYNESIANO (W, H)
    # ========================================================
    # Sumamos ingresos y horas SOLO para los ocupados reales
    W_nominal_total = sum(inglabo * fex * (oci == 1), na.rm = TRUE),
    H_total = sum(horas_trabajadas * fex * (oci == 1), na.rm = TRUE),
    
    # Cálculo de la mediana del ingreso salarial (Ignorando NAs y ceros)
    w_mediano_mensual = median(inglabo[oci == 1 & inglabo > 0], na.rm = TRUE),
    
    # ========================================================
    # BLOQUE 3: ESTRUCTURA DE CLASES DE ROBINSON (Masas de Ingreso)
    # ========================================================
    # 1,2,3,8: Obreros, empleados de empresa particular, jornaleros, gobierno y servicio doméstico
    W_trabajadores = sum(inglabo * fex * (oci == 1 & posicion_ocup %in% c(1,2,3,8)), na.rm = TRUE),
    
    # 5: Patrones / Empleadores (El excedente P de los capitalistas)
    W_capitalistas = sum(inglabo * fex * (oci == 1 & posicion_ocup == 5), na.rm = TRUE),
    
    # 4: Cuenta propia (Sector refugio / mixto)
    W_cuentapropia = sum(inglabo * fex * (oci == 1 & posicion_ocup == 4), na.rm = TRUE),
    
    # ========================================================
    # BLOQUE 4: PODER DE NEGOCIACIÓN E INSTITUCIONAL (Z)
    # ========================================================
    L_salariados = sum(fex * (oci == 1 & posicion_ocup %in% c(1,2,3,8)), na.rm = TRUE),
    
    L_formal_pension = sum(fex * (oci == 1 & formal_pension == 1), na.rm = TRUE),
    L_formal_salud   = sum(fex * (oci == 1 & formal_salud == 1), na.rm = TRUE),
    L_formal_integral = sum(fex * (oci == 1 & formal_integral == 1), na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  
  # 4. Cálculo de Tasas y Variables Relativas
  mutate(
    
    # --- TASAS DANE ---
    Fuerza_Trabajo = Ocupados + Desocupados,
    TGP = (Fuerza_Trabajo / PET_total) * 100,
    TO = (Ocupados / PET_total) * 100,
    TD = (Desocupados / Fuerza_Trabajo) * 100,
    
    # --- ESTRUCTURA DE COSTOS Y SALARIOS ---
    w_medio_mensual = W_nominal_total / Ocupados,
    w_hora_medio = W_nominal_total / H_total,
    
    # --- PARTICIPACIÓN DEL INGRESO (LAS 3 CLASES) ---
    Total_Ingresos_Clases = W_trabajadores + W_capitalistas + W_cuentapropia,
    Part_Trabajadores_pct = (W_trabajadores / Total_Ingresos_Clases) * 100,
    Part_Capitalistas_pct = (W_capitalistas / Total_Ingresos_Clases) * 100,
    Part_Cuentapropia_pct = (W_cuentapropia / Total_Ingresos_Clases) * 100,
    
    # --- EL PODER INSTITUCIONAL (Z) ---
    Tasa_Asalarizacion = (L_salariados / Ocupados) * 100,
    Tasa_Formalidad_Pension = (L_formal_pension / Ocupados) * 100,
    Tasa_Formalidad_Salud = (L_formal_salud / Ocupados) * 100,
    Tasa_Formalidad_Integral = (L_formal_integral / Ocupados) * 100
  ) %>%
  
  # 5. Ordenamiento cronológico de la serie de tiempo (Fundamental para econometría)
  arrange(anio, match(mes, meses_orden))

cat("\n¡PROCESO COMPLETADO! Dimensiones de la Serie de Tiempo Macroeconómica:\n")
print(dim(series_tiempo_macro))

# Guardamos esta base independiente
write_rds(series_tiempo_macro, "Series_Tiempo_Macro_2021_2026.rds")
write.csv2(series_tiempo_macro, "Series_Tiempo_Macro_2021_2026.csv", row.names = FALSE, fileEncoding = "UTF-8")

cat("-> ✅ Base macroeconómica exportada exitosamente.\n")

