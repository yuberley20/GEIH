# ============================================================================== #
#           CREACIÓN DE LA BASE MACROECONÓMICA NACIONAL (SERIES DE TIEMPO)       #
#           Fuente: Bases crudas anuales (2021 - 2026)                           #
# ============================================================================== #

# Nos centraremos en la dicotomía entre salarios (trabajadores) y ganancias (capitalistas/empleadores).

library(tidyverse)
library(tidyverse)
library(writexl) # Paquete ultrarrápido para exportar a Excel sin dependencias de Java
library(tibble)
library(dplyr)
library(tidyr)


# Cargar las bases de datos anuales en formato RDS

base_2021_cruda <- read_rds("base_anual_2021.rds")
base_2022_cruda <- read_rds("base_anual_2022.rds")
base_2023_cruda <- read_rds("base_anual_2023.rds")
base_2024_cruda <- read_rds("base_anual_2024.rds")
base_2025_cruda <- read_rds("base_anual_2025.rds")
base_2026_cruda <- read_rds("base_anual_2026.rds")

cat("\n--- CONSTRUYENDO SERIES DE TIEMPO MACROECONÓMICAS DESDE BASES CRUDAS ---\n")

# 1. Función experta para procesar la base cruda de cada año independientemente
procesar_macro_mensual <- function(base_cruda, anio_ref) {
  
  cat("Procesando agregados macroeconómicos para el año", anio_ref, "...\n")
  
  # A. Estandarización de nombres según el cambio metodológico del DANE
  if(anio_ref == 2021) {
    base_temp <- base_cruda %>%
      mutate(
        mes = mes_encuesta,
        fex = as.numeric(gsub(",", ".", fex_c_2011)),
        ini = as.numeric(ini) # En 2021 se llama ini
      )
  } else {
    base_temp <- base_cruda %>%
      mutate(
        mes = mes_encuesta,
        fex = as.numeric(gsub(",", ".", fex_c18)),
        ini = as.numeric(fft) # A partir de 2022 cambió a fft
      )
  }
  
  # B. Conversión estricta de las variables que son comunes en todos los años
  base_temp <- base_temp %>%
    mutate(
      edad = as.numeric(p6040),
      oci = as.numeric(oci),
      dsi = as.numeric(dsi),
      inglabo = as.numeric(inglabo),
      horas = as.numeric(p6800),
      posicion = as.numeric(p6430),
      pension = as.numeric(p6920),
      salud = as.numeric(p6100),
      
      # C. Creación de las 3 variables de Formalidad
      formal_pension = ifelse(pension == 1, 1, 0),
      formal_salud = ifelse(salud == 1, 1, 0),
      formal_integral = ifelse(pension == 1 & salud == 1, 1, 0)
    ) %>%
    
    # Filtro poblacional: Solo Población en Edad de Trabajar (PET >= 15 años)
    filter(edad >= 15)
  
  # D. Colapso Macroeconómico Mensual (Sumatorias expandidas)
  macro_mes <- base_temp %>%
    group_by(mes) %>%
    summarise(
      anio = anio_ref,
      
      # BLOQUE 1: CICLO ECONÓMICO (DANE)
      PET_total = sum(fex, na.rm = TRUE),
      Ocupados  = sum(fex * (oci == 1), na.rm = TRUE),
      Desocupados = sum(fex * (dsi == 1), na.rm = TRUE),
      Inactivos = sum(fex * (ini == 1), na.rm = TRUE),
      
      # BLOQUE 2: NÚCLEO DE COSTOS POSKEYNESIANO
      W_nominal_total = sum(inglabo * fex * (oci == 1), na.rm = TRUE),
      H_total = sum(horas * fex * (oci == 1), na.rm = TRUE),
      w_mediano_mensual = median(inglabo[oci == 1 & inglabo > 0], na.rm = TRUE),
      
      # BLOQUE 3: ESTRUCTURA DE CLASES DE ROBINSON (Masas de Ingreso)
      W_trabajadores = sum(inglabo * fex * (oci == 1 & posicion %in% c(1,2,3,8)), na.rm = TRUE),
      W_capitalistas = sum(inglabo * fex * (oci == 1 & posicion == 5), na.rm = TRUE),
      W_cuentapropia = sum(inglabo * fex * (oci == 1 & posicion == 4), na.rm = TRUE),
      
      # BLOQUE 4: PODER DE NEGOCIACIÓN (Cantidades Absolutas)
      L_salariados = sum(fex * (oci == 1 & posicion %in% c(1,2,3,8)), na.rm = TRUE),
      L_formal_pension = sum(fex * (oci == 1 & formal_pension == 1), na.rm = TRUE),
      L_formal_salud   = sum(fex * (oci == 1 & formal_salud == 1), na.rm = TRUE),
      L_formal_integral = sum(fex * (oci == 1 & formal_integral == 1), na.rm = TRUE),
      
      .groups = "drop"
    )
  
  return(macro_mes)
}

# 2. Ejecutar la función sobre cada base cruda
macro_2021 <- procesar_macro_mensual(base_2021_cruda, 2021)
macro_2022 <- procesar_macro_mensual(base_2022_cruda, 2022)
macro_2023 <- procesar_macro_mensual(base_2023_cruda, 2023)
macro_2024 <- procesar_macro_mensual(base_2024_cruda, 2024)
macro_2025 <- procesar_macro_mensual(base_2025_cruda, 2025)
macro_2026 <- procesar_macro_mensual(base_2026_cruda, 2026)

# 3. Ensamblaje Final y Cálculo de Tasas Relativas
meses_orden <- c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", 
                 "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")

base_macro_series <- bind_rows(
  macro_2021, macro_2022, macro_2023, macro_2024, macro_2025, macro_2026
) %>%
  mutate(
    # --- BLOQUE 1: TASAS DANE ---
    Fuerza_Trabajo = Ocupados + Desocupados,
    TGP = (Fuerza_Trabajo / PET_total) * 100,
    TO = (Ocupados / PET_total) * 100,
    TD = (Desocupados / Fuerza_Trabajo) * 100,
    
    # --- BLOQUE 2: SALARIOS Y COSTOS ---
    w_medio_mensual = W_nominal_total / Ocupados,
    w_hora_medio = W_nominal_total / H_total,
    
    # --- BLOQUE 3: DISTRIBUCIÓN DEL INGRESO (%) ---
    Total_Ingresos_Clases = W_trabajadores + W_capitalistas + W_cuentapropia,
    Part_Trabajadores_pct = (W_trabajadores / Total_Ingresos_Clases) * 100,
    Part_Capitalistas_pct = (W_capitalistas / Total_Ingresos_Clases) * 100,
    Part_Cuentapropia_pct = (W_cuentapropia / Total_Ingresos_Clases) * 100,
    
    # --- BLOQUE 4: PODER INSTITUCIONAL (%) ---
    Tasa_Asalarizacion = (L_salariados / Ocupados) * 100,
    Tasa_Formalidad_Pension = (L_formal_pension / Ocupados) * 100,
    Tasa_Formalidad_Salud = (L_formal_salud / Ocupados) * 100,
    Tasa_Formalidad_Integral = (L_formal_integral / Ocupados) * 100
  ) %>%
  
  # 4. Ordenamiento Cronológico Perfecto
  arrange(anio, match(mes, meses_orden)) %>%
  # Reorganizamos las columnas para que mes y año queden al principio
  select(anio, mes, everything())

cat("\n¡BASE MACROECONÓMICA CONSTRUIDA EXITOSAMENTE!\n")
print(dim(base_macro_series))

# 5. Exportación
write_rds(base_macro_series, "Base_Macro_Series_Tiempo_2021_2026.rds")
write.xlsx(base_macro_series, "Base_Macro_Series_Tiempo_2021_2026.xlsx")

cat("-> ✅ Base macroeconómica exportada a CSV y RDS de forma segura.\n")