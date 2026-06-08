# =============================================================================
# INTERPOLACIÓN DENTON: PIB TRIMESTRAL → MENSUAL USANDO ISE COMO INDICADOR
# =============================================================================
# Método: Denton-Cholette (tempdisagg)
# =============================================================================

library(readxl)
library(tempdisagg)
library(dplyr)
library(lubridate)
library(zoo)
library(ggplot2)
library(tidyr)
library(writexl)

archivo <- "Produccion_Nacional.xlsx"

# =============================================================================
# 1. CARGA Y PREPARACIÓN DEL ISE (mensual)
# =============================================================================

ise_raw <- read_excel(archivo, sheet = "Indicador de Seguimiento a la E")

# Renombramos forzosamente las dos primeras columnas para evitar errores de nombres.
colnames(ise_raw)[1:2] <- c("anio", "mes_num")

ise_limpio <- ise_raw %>%
  mutate(
    anio = as.numeric(anio),
    mes_num = as.numeric(mes_num),
    fecha = as.Date(paste(anio, mes_num, "01", sep = "-"))
  ) %>%
  # Eliminamos columnas basura si quedaron (como 'Trimestre' o 'Meses' extra)
  select(-any_of(c("Meses", "Trimestre"))) %>%
  arrange(fecha)

# Extraemos dinámicamente los nombres de las columnas que son actividades económicas
cols_actividades <- setdiff(names(ise_limpio), c("anio", "mes_num", "fecha"))

# =============================================================================
# 2. CONVERTIR TASAS ISE (variación % anual) → ÍNDICE DE NIVEL ENCADENADO
# =============================================================================

ise_nivel <- ise_limpio %>%
  arrange(fecha) %>%
  mutate(across(
    all_of(cols_actividades),
    ~ cumprod(1 + (1 + . / 100)^(1 / 12) - 1) * 100
  ))

# =============================================================================
# 3. CARGA Y PREPARACIÓN DEL PIB (trimestral)
# =============================================================================

pib_raw <- read_excel(archivo, sheet = "Producto Interno Bruto (PIB)")

# En el PIB, la Columna 1 es Año y la Columna 2 es Trimestre (1, 2, 3, 4)
colnames(pib_raw)[1:2] <- c("anio", "trim_num")

pib <- pib_raw %>%
  mutate(
    anio = as.numeric(anio),
    trim_num = as.numeric(trim_num),
    # Mapeamos el trimestre al mes de inicio (1->1, 2->4, 3->7, 4->10)
    mes_ini = case_when(
      trim_num == 1 ~ 1,
      trim_num == 2 ~ 4,
      trim_num == 3 ~ 7,
      trim_num == 4 ~ 10
    ),
    fecha = as.Date(paste(anio, mes_ini, "01", sep = "-"))
  ) %>%
  arrange(fecha)

# =============================================================================
# 4. FUNCIÓN DE INTERPOLACIÓN DENTON PARA UNA ACTIVIDAD (VERSIÓN CORREGIDA)
# =============================================================================

interpolar_denton <- function(nombre_col, df_pib, df_ise_nivel) {
  
  # 1. Extraer los datos del PIB como vector numérico puro
  pib_vals  <- as.numeric(pull(df_pib, all_of(nombre_col)))
  fechas_pib <- df_pib$fecha
  inicio_pib <- min(fechas_pib)
  
  if (all(is.na(pib_vals))) {
    message("  [!] Sin datos PIB en: ", nombre_col)
    return(NULL)
  }
  
  n_trimestres      <- length(pib_vals)
  n_meses_esperados <- n_trimestres * 3
  
  # 2. Extraer los datos del ISE usando pull para evitar atributos de tibble
  ise_vec <- as.numeric(pull(df_ise_nivel, all_of(nombre_col)))
  
  # Filtrar el ISE a partir de la fecha de inicio del PIB
  ise_filtrado <- ise_vec[df_ise_nivel$fecha >= inicio_pib][seq_len(n_meses_esperados)]
  
  if (any(is.na(ise_filtrado))) {
    n_validos    <- sum(!is.na(ise_filtrado))
    n_trim_ok    <- floor(n_validos / 3)
    if (n_trim_ok < 1) {
      message("  [!] ISE insuficiente para: ", nombre_col)
      return(NULL)
    }
    pib_vals     <- pib_vals[seq_len(n_trim_ok)]
    ise_filtrado <- ise_filtrado[seq_len(n_trim_ok * 3)]
  }
  
  # 3. Construcción estricta de series temporales (forzando as.vector)
  ts_pib <- ts(as.vector(pib_vals),
               start     = c(year(inicio_pib), quarter(inicio_pib)),
               frequency = 4)
  
  ts_ise <- ts(as.vector(ise_filtrado),
               start     = c(year(inicio_pib), month(inicio_pib)),
               frequency = 12)
  
  # 4. El Modelo Denton-Cholette 
  tryCatch(
    {
      # Al incluir "0 +", R entiende que ts_ise es un indicador puro, no una regresión
      modelo <- td(ts_pib ~ 0 + ts_ise,
                   method     = "denton-cholette",
                   conversion = "sum")
      predict(modelo)
    },
    error = function(e) {
      message("  [Error] Denton en '", substr(nombre_col, 1, 50), "': ", conditionMessage(e))
      NULL
    }
  )
}

# =============================================================================
# 5. APLICAR INTERPOLACIÓN A TODAS LAS ACTIVIDADES
# =============================================================================

message("\nIniciando interpolación Denton para ", length(cols_actividades), " actividades...")

fecha_inicio_pib    <- min(pib$fecha)
fecha_fin_resultado <- max(pib$fecha) %m+% months(2)
fechas_mensuales    <- seq.Date(fecha_inicio_pib, fecha_fin_resultado, by = "month")

resultado <- data.frame(fecha = fechas_mensuales)

for (col in cols_actividades) {
  # Protegemos contra columnas que puedan no existir en el PIB por diferencias de nombres
  if(col %in% names(pib)){
    cat("Procesando:", substr(col, 1, 60), "...\n")
    serie_mensual <- interpolar_denton(col, pib, ise_nivel)
    resultado[[col]] <- NA_real_
    
    if (!is.null(serie_mensual)) {
      vals <- as.numeric(serie_mensual)
      n    <- min(length(vals), nrow(resultado))
      resultado[[col]][seq_len(n)] <- vals[seq_len(n)]
    }
  } else {
    message("  [!] Columna no encontrada en PIB: ", substr(col, 1, 50))
  }
}

# Limpiar formato final
resultado <- resultado %>%
  mutate(
    anio       = year(fecha),
    mes        = month(fecha),
    mes_nombre = month.name[mes]
  ) %>%
  select(fecha, anio, mes, mes_nombre, everything())

# =============================================================================
# 6. EXPORTACIÓN Y VERIFICACIÓN
# =============================================================================

write_xlsx(resultado, "PIB_mensual_denton_FINAL.xlsx")
cat("\n¡ÉXITO! Datos exportados a: PIB_mensual_denton_FINAL.csv\n")

