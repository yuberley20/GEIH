#···············································································#
#               CREACIÓN DE SEUDOPANEL DE ACTIVIDADES COMERCIALES               #
# CREADOR: YUBERLEY CRUZ CAYCEDO                                               #
# PROPOSITO: VAMOS A COMPROBAR LA TEORIA DE LAA DISTRIBUCCIÓN DE LA RIQUEZA     #
# ..............................................................................#

# Instalar y cargar las librerías necesarias

library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(janitor)
library(writexl)
library(openxlsx)

# Importamos la base de datos, en donde el diccionario es la base maestra.  
# Asegúrate de que el directorio de trabajo (setwd) esté donde guardaste el archivo
diccionario <- read_excel("Diccionario Actividades Economicas CIIU.xlsx", sheet = "Hoja1")
# Tenemos 653 observaciones y 5 variables. 

# Limpieza de nombres de variables
# La función clean_names() elimina espacios, saltos de línea y mayúsculas. 
# Esto evita errores de sintaxis en R. Limpiamos los nombres de la variables.
diccionario <- diccionario %>% 
  clean_names()

# Imputación hacia abajo (Forward Fill)
# Rellenamos las celdas vacías de las agrupaciones macroeconómicas hacia abajo 
# para que cada código micro herede su sector macro correspondiente.
diccionario_limpio <- diccionario %>%
  fill(secciones_y_divisiones_ciiu_rev_4_a_c_25_agrupaciones, .direction = "down") %>%
  fill(divisiones_ciiu_rev_4_a_c_61_agrupaciones, .direction = "down") %>%
  fill(concepto, .direction = "down")

# Filtrado de ruido y subtítulos
# Nos quedamos estrictamente con las filas donde 'codigo_ciiu_4v' tiene un valor numérico.
# Esto elimina las filas que dicen "Cultivos agrícolas permanentes", etc.
diccionario_limpio <- diccionario_limpio %>%
  filter(!is.na(codigo_ciiu_4v)) %>% 
  filter(str_detect(codigo_ciiu_4v, "^[0-9]+$")) # Expresión regular: solo números

# Nos queda una base de datos de 494 observaciones y 5 variables (columnas). Decidimos 
# trabajar con la hoja 1 del diccionario, puesto que no creaba NA´S en el proceso

sum(is.na(diccionario_limpio)) # [1] 0

# Estandarización de la llave de cruce (Padding)
# Convertimos el código a texto (character) y forzamos que tenga exactamente 4 dígitos,
# agregando un "0" a la izquierda en los sectores primarios (ej. "111" pasa a "0111").

str(diccionario_limpio$codigo_ciiu_4v)
str(diccionario_limpio$divisiones_ciiu_rev_4_a_c_61_agrupaciones)


diccionario_limpio <- diccionario_limpio %>%
  mutate(codigo_ciiu_4v = str_pad(as.character(codigo_ciiu_4v), width = 4, side = "left", pad = "0"))

diccionario_limpio <- diccionario_limpio %>%
  mutate(divisiones_ciiu_rev_4_a_c_61_agrupaciones = str_pad(as.character(divisiones_ciiu_rev_4_a_c_61_agrupaciones), width = 3, side = "left", pad = "0"))

# Visualizar el resultado para confirmar la estructura
head(diccionario_limpio)

# El anterior paso no se necesita, pero se aplico y quedo bien 

# Importamos la Base de datos de la GEIH consolidada 

base_geih <- readRDS("C:/Users/yuber/Desktop/2026/Trabajos en Rstudio/Joan Robinson/GEIH/2021/GEIH/Panel_Robinson_Limpio_2021_2026.rds")
# Es una base de datos de 4.340.126 observaciopnes y 22 variables

# Creamos una nueva columna limpia en la GEIH para no sobrescribir la original
base_geih <- base_geih %>%
  mutate(
    rama_actividad_4_clean = str_pad(
      str_trim(as.character(rama_actividad_4)), 
      width = 4, 
      side = "left", 
      pad = "0"
    )
  )

head(base_geih$rama_actividad_4_clean)

# Aislamos los códigos únicos de la GEIH que no sean NA
codigos_geih_unicos <- base_geih %>%
  filter(!is.na(rama_actividad_4_clean)) %>%
  select(rama_actividad_4_clean) %>%
  distinct()

# Nos da 509 códigos unicos 

# Buscamos los huérfanos (los que están en la GEIH pero NO en el diccionario)
codigos_huerfanos <- codigos_geih_unicos %>%
  anti_join(diccionario_limpio, by = c("rama_actividad_4_clean" = "codigo_ciiu_4v"))

# Vemos cuántos códigos fallaron el emparejamiento
print(paste("Cantidad de códigos huérfanos:", nrow(codigos_huerfanos)))


# Nos queda 18 códigos huerfanos ("Cantidad de códigos huérfanos: 18"). Tenemos que corregir este problema ya que hay códigos que necesitamos.

# Imprimimos los primeros 20 para inspeccionarlos manualmente
head(codigos_huerfanos, 20)

# Cuenta cuántas veces aparece los códigos faltantes 
sum(base_geih$rama_actividad_4_clean == "8899", na.rm = TRUE) #2143
sum(base_geih$rama_actividad_4_clean == "7112", na.rm = TRUE) #5737
sum(base_geih$rama_actividad_4_clean == "8891", na.rm = TRUE) #8881
sum(base_geih$rama_actividad_4_clean == "7111", na.rm = TRUE) #2429
sum(base_geih$rama_actividad_4_clean == "6515", na.rm = TRUE) #478
sum(base_geih$rama_actividad_4_clean == "3700", na.rm = TRUE) #160
sum(base_geih$rama_actividad_4_clean == "0000", na.rm = TRUE) #170
sum(base_geih$rama_actividad_4_clean == "6523", na.rm = TRUE) #2593
sum(base_geih$rama_actividad_4_clean == "0006", na.rm = TRUE) #2
sum(base_geih$rama_actividad_4_clean == "5251", na.rm = TRUE) #1 
sum(base_geih$rama_actividad_4_clean == "4747", na.rm = TRUE) #1
sum(base_geih$rama_actividad_4_clean == "9710", na.rm = TRUE) #1
sum(base_geih$rama_actividad_4_clean == "6496", na.rm = TRUE) #5
sum(base_geih$rama_actividad_4_clean == "3211", na.rm = TRUE) #250
sum(base_geih$rama_actividad_4_clean == "3212", na.rm = TRUE) #420 
sum(base_geih$rama_actividad_4_clean == "1031", na.rm = TRUE) #98
sum(base_geih$rama_actividad_4_clean == "1032", na.rm = TRUE) #128
sum(base_geih$rama_actividad_4_clean == "1033", na.rm = TRUE) #17

# Recodificación de huérfanos antes del cruce
base_geih <- base_geih %>%
  mutate(
    rama_actividad_4_clean = case_when(
      # Convertimos el código vacío en un verdadero NA de R
      rama_actividad_4_clean == "0000" ~ NA_character_,
      
      # Mapeo de industria alimentaria (forzamos al agregado de la división 10, 
      # debes revisar en tu diccionario_limpio cuál es el código que agrupa el '103')
      # Asumamos que el general es "1030" o lo pasas a un genérico válido de esa rama:
      rama_actividad_4_clean %in% c("1031", "1032", "1033") ~ "1030", 
      
      # Mapeo textil y de confecciones (Asumiendo que el general es "3210")
      rama_actividad_4_clean %in% c("3211", "3212") ~ "3210",
      
      # Mapeo de Arquitectura e Ingeniería (El estándar internacional CIIU es "7110")
      rama_actividad_4_clean %in% c("7111", "7112") ~ "7110",
      
      # Mapeo de servicios sociales/salud (Asumiendo que el general es "8890")
      rama_actividad_4_clean %in% c("8891", "8899") ~ "8890",
      
      # Intermediación financiera (Asumiendo "6520" y "6490" o "6510")
      rama_actividad_4_clean == "6523" ~ "6520",
      rama_actividad_4_clean == "6515" ~ "6510",
      rama_actividad_4_clean == "6496" ~ "6490",
      
      # Pesca general
      rama_actividad_4_clean == "0310" ~ "0311", # O el código que tengas para pesca
      
      # Correo/Mensajería
      rama_actividad_4_clean == "5319" ~ "5310",
      
      # Si el código es 3700 y está en la GEIH pero no en el diccionario, 
      # puedes mapearlo a la división macro si existe, o dejarlo intacto 
      # y añadir manualmente la fila al diccionario.
      # rama_actividad_4_clean == "3700" ~ "3700", 
      
      # Para todos los demás miles de códigos, mantenemos su valor original
      TRUE ~ rama_actividad_4_clean
    )
  )

# Nota: Antes de correr el left_join, verificamos con View(diccionario_limpio) 
# que los reemplazos (como "1030", "7110", etc.) sí estan 
# en la columna 'codigo_ciiu_4v' del diccionario. 

# Ahora sí, el cruce definitivo seguro
base_geih_merchada <- base_geih %>%
  left_join(
    diccionario_limpio, 
    by = c("rama_actividad_4_clean" = "codigo_ciiu_4v")
  )

# Nos queda una bse de datos de 4.340.126 obervaciones y 27 variables
# El merge tranjo las siguiente variables: 
# secciones_y_divisiones_ciiu_rev_4_a_c_25_agrupaciones
# divisiones_ciiu_rev_4_a_c_61_agrupaciones
# concepto
# descripcion

# Verificamos que las filas de la base original y la cruzada sean exactamente iguales
print(paste("Dimensión antes del merge:", nrow(base_geih)))
print(paste("Dimensión después del merge:", nrow(base_geih_merchada)))

#  Vamos  a hacer un diagnóstico de vestores 

# Eliminamos las filas perteneciente al código CIIU 0006

#base_geih_merchada <- base_geih_merchada %>% 
#  filter(base_geih_merchada$rama_actividad_4_clean != "0006")

# Verificar la clase (tipo de dato) que R le asignó a las variables
cat("Clase de inglabo:", class(base_geih_merchada$inglabo), "\n")
cat("Clase de horas_trabajadas:", class(base_geih_merchada$horas_trabajadas), "\n")
cat("Clase de rama_actividad_4_clean:", class(base_geih_merchada$rama_actividad_4_clean), "\n")
cat("Clase de divisiones_ciiu_rev_4_a_c_61_agrupaciones:", class(base_geih_merchada$divisiones_ciiu_rev_4_a_c_61_agrupaciones), "\n")

# Contar exactamente cuántos valores NA (vacíos absolutos) reconoce R
cat("NAs en rama_actividad_4_clean:", sum(is.na(base_geih_merchada$rama_actividad_4_clean)), "\n")
cat("NAs en horas_trabajadas:", sum(is.na(base_geih_merchada$horas_trabajadas)), "\n")
cat("NAs en inglabo:", sum(is.na(base_geih_merchada$inglabo)), "\n")
cat("NAs en divisiones_ciiu_rev_4_a_c_61_agrupaciones:", sum(is.na(base_geih_merchada$divisiones_ciiu_rev_4_a_c_61_agrupaciones)), "\n")


# Intersección lógica: ¿Cuántas filas tienen datos en ambas variables al mismo tiempo?
filas_validas <- sum(!is.na(base_geih_merchada$divisiones_ciiu_rev_4_a_c_61_agrupaciones) & !is.na(base_geih_merchada$horas_trabajadas))
cat("Filas donde coexisten sector y horas:", filas_validas, "\n")
# Filas donde coexisten grupo y horas: 1.840.459 

# Imprimir los primeros 10 registros crudos donde SÍ hay un sector definido

base_geih_merchada %>% 
  select(divisiones_ciiu_rev_4_a_c_61_agrupaciones, horas_trabajadas, inglabo, fex) %>% 
  filter(!is.na(divisiones_ciiu_rev_4_a_c_61_agrupaciones)) %>% 
  head(10)


# IDENTIFICAR LA LLAVE CORRECTA DE LOS OCUPADOS

base_geih_merchada %>%
  # Filtramos solo a los que SÍ trabajaron (los ocupados)
  filter(!is.na(horas_trabajadas)) %>%
  # Seleccionamos las horas, el salario y las posibles variables de sector
  select(horas_trabajadas, inglabo, rama_actividad_2, CIIU, rama_actividad_4, divisiones_ciiu_rev_4_a_c_61_agrupaciones) %>%
  # Vemos los primeros 15 casos
  head(15)

# Podemos dejar la variable CIIU atras ya que en esta no hay coincidencia. La dejamos atrás

base_geih_merchada <- base_geih_merchada %>% 
  select(-CIIU)

# EL DIAGNÓSTICO ESTRUCTURAL DEFINITIVO

# Verificamos el solapamiento real: ¿Cuántos ocupados tienen datos en cada variable sectorial?
cat("Total de ocupados reales (con horas):", sum(!is.na(base_geih_merchada$horas_trabajadas)), "\n")
cat("Ocupados que además tienen rama_actividad_2:", sum(!is.na(base_geih_merchada$horas_trabajadas) & !is.na(base_geih_merchada$rama_actividad_2)), "\n")
# cat("Ocupados que además tienen CIIU:", sum(!is.na(base_geih_merchada$horas_trabajadas) & !is.na(base_geih_merchada$CIIU)), "\n")
cat("Ocupados que además tienen divisiones_ciiu_rev_4_a_c_61_agrupaciones:", sum(!is.na(base_geih_merchada$horas_trabajadas) & !is.na(base_geih_merchada$divisiones_ciiu_rev_4_a_c_61_agrupaciones)), "\n")

# Prueba de Descuadre: Buscamos el registro completo de una persona específica
# Tomamos el identificador (directorio) de la primera persona ocupada de la base
id_prueba <- base_geih_merchada$directorio[!is.na(base_geih_merchada$horas_trabajadas)][1]

print("Registros de esta persona en la base completa:")
base_geih_merchada %>%
  filter(directorio == id_prueba) %>%
  select(directorio, secuencia_p, orden, mes, anio, horas_trabajadas, rama_actividad_2, rama_actividad_4, divisiones_ciiu_rev_4_a_c_61_agrupaciones) %>%
  head(5)


# ============================================================================== #
#            CREACIÓN DEL SEUDOPANEL (ALINEADO CON CUENTAS NACIONALES - PIB)     #
# ============================================================================== #

cat("Iniciando filtrado, limpieza matemática e imputación a nivel de Cuentas Nacionales...\n")

panel_preparado <- base_geih_merchada %>%
  # 1. Nos quedamos con ocupados válidos
  filter(!is.na(rama_actividad_4_clean) & !is.na(horas_trabajadas)) %>%
  
  # 2. FILTRO VITAL: Eliminamos cualquier registro que no haya cruzado con una Agrupación DANE
  # Esto garantiza que todos los trabajadores que sobrevivan van a tener su equivalente en el PIB
  filter(!is.na(divisiones_ciiu_rev_4_a_c_61_agrupaciones)) %>%
  
  mutate(
    # Aseguramos el formato numérico
    ingreso = as.numeric(inglabo),
    horas = as.numeric(horas_trabajadas),
    fex = as.numeric(fex),
    
    # Variable Institucional Z: Formalidad
    es_formal = ifelse(as.character(cotiza_pension) == "1", 1, 0)
  ) %>%
  
  # 3. Imputación de salarios faltantes (Ahora se hace por la Agrupación Macro, no por 4 dígitos)
  group_by(divisiones_ciiu_rev_4_a_c_61_agrupaciones, anio, mes) %>%
  mutate(
    ingreso_imp = ifelse(is.na(ingreso), median(ingreso, na.rm = TRUE), ingreso),
    # Failsafe: si la mediana es NA porque nadie en ese gran sector reportó, asignamos 0
    ingreso_imp = ifelse(is.na(ingreso_imp), 0, ingreso_imp) 
  ) %>%
  ungroup()

cat("Colapsando los microdatos hacia las 61 Agrupaciones del DANE (PIB)...\n")

seudopanel_kaleckiano <- panel_preparado %>%
  
  # 4. Agrupación Macroeconómica Definitiva (La Llave de Cruce con el PIB)
  group_by(
    divisiones_ciiu_rev_4_a_c_61_agrupaciones, 
    anio, 
    mes
  ) %>%
  summarise(
    # L: Fuerza de trabajo total del sector macro
    L = sum(fex, na.rm = TRUE),
    
    # W: Masa Salarial Nominal Total
    W = sum(ingreso_imp * fex, na.rm = TRUE),
    
    # H: Horas Totales Trabajadas
    H = sum(horas * fex, na.rm = TRUE),
    
    # Trabajadores formales 
    L_formal = sum(es_formal * fex, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  
  # 5. Cálculo de Variables Relativas
  mutate(
    w_medio = W / L,                   
    w_hora = W / H,                    
    tasa_formalidad = L_formal / L     
  ) %>%
  
  # 6. Ordenamiento cronológico para panel
  arrange(
    divisiones_ciiu_rev_4_a_c_61_agrupaciones, 
    anio, 
    match(mes, c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", 
                 "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre"))
  )

cat("¡Seudopanel construido exitosamente!\n")
cat("Dimensiones finales:", nrow(seudopanel_kaleckiano), "filas.\n")
cat("Total de Sectores Únicos (Debe rondar los 61):", length(unique(seudopanel_kaleckiano$divisiones_ciiu_rev_4_a_c_61_agrupaciones)), "\n")

# Damos un vistazo a las primeras filas para confirmar
head(seudopanel_kaleckiano)

# Guarda el objeto como RDS
saveRDS(seudopanel_kaleckiano, "Seudopanel_Kaleckiano_Agrupaciones_2021_2026.rds")
write.csv(seudopanel_kaleckiano, "Seudopanel_Kaleckiano_Agrupaciones_2021_2026.csv", row.names = FALSE)
write.xlsx(seudopanel_kaleckiano, "Seudopanel_Kaleckiano_Agrupaciones_2021_2026.xlsx")


# ============================================================================== #
#             PRUEBAS DE DIAGNÓSTICO Y BALANCEO DEL PANEL (NUEVO)                #
# ============================================================================== #

cat("\n--- INICIANDO DIAGNÓSTICO DEL SEUDOPANEL POR AGRUPACIONES ---\n")

# Conteo de Apariciones (Queremos que las 61 agrupaciones estén en los 63 meses)
conteo_meses <- seudopanel_kaleckiano %>%
  group_by(divisiones_ciiu_rev_4_a_c_61_agrupaciones) %>%
  summarise(
    meses_presente = n(),
    L_promedio = mean(L, na.rm = TRUE)
  ) %>%
  arrange(meses_presente)

cat("\nSectores con menos de 50 meses de aparición (Posibles vacíos):\n")
print(conteo_meses %>% filter(meses_presente < 50))

# Limpieza final: Nos quedamos solo con las agrupaciones que tengan continuidad
umbral_meses <- 50 

agrupaciones_robustas <- conteo_meses %>%
  filter(meses_presente >= umbral_meses) %>%
  pull(divisiones_ciiu_rev_4_a_c_61_agrupaciones)

panel_kaleckiano_limpio <- seudopanel_kaleckiano %>%
  filter(divisiones_ciiu_rev_4_a_c_61_agrupaciones %in% agrupaciones_robustas) %>%
  filter(is.finite(w_medio) & is.finite(w_hora) & is.finite(tasa_formalidad)) %>%
  mutate(tasa_formalidad = ifelse(tasa_formalidad > 1, 1, tasa_formalidad))

cat("\nDimensión del Panel Limpio:", nrow(panel_kaleckiano_limpio), "filas.\n")
cat("Total de Agrupaciones (Sectores) Robustas que sobrevivieron:", length(unique(panel_kaleckiano_limpio$divisiones_ciiu_rev_4_a_c_61_agrupaciones)), "\n")

saveRDS(panel_kaleckiano_limpio, "Seudopanel_Kaleckiano_LIMPIO_2021_2026.rds")

# Guardar la versión final pulida
write.xlsx(panel_kaleckiano_limpio, "Seudopanel_Kaleckiano_LIMPIO_2021_2026.xlsx")

