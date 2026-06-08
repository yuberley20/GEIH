#------------------------------------------------------------------------------#
#                  CONSTRUCCIÓN DE INDICADORES POSKEYNESIANOS                  #
# Autor: Yuberley Cruz Caycedo
#------------------------------------------------------------------------------#

library(data.table)
library(mice) # Para la imputación
library(ggplot2)
library(dplyr)
library(scales)

# Convertimos a data.table para máxima eficiencia de RAM
setDT(panel_robinson_limpio)

# Filtro de ocupados (Universo de interés: oci == 1)
# Nos da como resuiltado una base de datos de mas de 1,8 de observaciones. 
ocupados <- panel_robinson_limpio[oci == 1]

# Acción: Imputación de ingresos
# NOTA: Como la base es masiva, imputar todo de una vez es costoso. 
# Podemos imputar por CIIU para reducir la complejidad.
ocupados[, inglabo_imputado := inglabo]

#Cuando alguien no reporta su ingreso, le estamos asignando el valor típico de alguien que tiene su mismo nivel educativo y trabaja en su misma actividad económica (CIIU).
ocupados[is.na(inglabo), inglabo_imputado := median(inglabo, na.rm = TRUE), by = .(CIIU, nivel_educativo)]

# Calculamos la tasa de formalidad por sector (CIIU): Índice de Formalidad: Es mi variable de poder de negociación
ocupados[, formalidad_sector := mean(cotiza_pension == 1, na.rm = TRUE), by = .(CIIU, anio)]

# Interpretación: Si formalidad_sector es bajo, el sector tiene menos poder de negociación (Kalecki)

# Masa salarial sectorial (W): Es el costo real que paga el capitalista por cada hora de fuerza de trabajo.
masa_salarial <- ocupados[, .(
  masa_total = sum(inglabo_imputado * fex, na.rm = TRUE),
  horas_totales = sum(horas_trabajadas * fex, na.rm = TRUE)
), by = .(CIIU, anio, dpto)]

# Calculamos el salario por hora promedio
masa_salarial[, salario_hora := masa_total / horas_totales]

# Resumimos los datos para graficar por sector
grafica_data <- masa_salarial[ocupados, on = .(CIIU, anio, dpto)]
resumen_sectorial <- unique(grafica_data[, .(formalidad_sector, salario_hora, CIIU)])

# Gráfico de dispersión: ¿A más formalidad, más salario?
ggplot(resumen_sectorial, aes(x = formalidad_sector, y = salario_hora)) +
  geom_point(alpha = 0.5, color = "darkblue") +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Relación entre Poder de Negociación (Formalidad) y Salarios",
       subtitle = "Cada punto es un sector económico (CIIU)",
       x = "Tasa de Formalidad (0 a 1)",
       y = "Salario por hora promedio") +
  theme_minimal()


#------------------------------------------------------------------------------#
#                 VISUALIZACIÓN DE INDICADORES REALES SECTORIALES              #
#------------------------------------------------------------------------------#

setDT(masa_salarial)

# 1. Reconstruimos el resumen y preparamos las etiquetas
resumen_graficos <- ocupados[, .(
  salario_hora_prom = median(inglabo_imputado, na.rm = TRUE) / 4.33 / mean(horas_trabajadas, na.rm = TRUE),
  formalidad_prom = mean(cotiza_pension == 1, na.rm = TRUE)
), by = .(rama_actividad_2)]

# Eliminamos los NAs y creamos una etiqueta más legible para el gráfico
resumen_graficos <- resumen_graficos[!is.na(rama_actividad_2)]
resumen_graficos[, sector_label := paste0("CIIU ", rama_actividad_2)]

#------------------------------------------------------------------------------#
# GRÁFICA 1: Salario por Hora Promedio por Sector (Visibilidad Mejorada)
#------------------------------------------------------------------------------#
grafica_salarios <- ggplot(resumen_graficos, 
                           aes(x = reorder(sector_label, salario_hora_prom), 
                               y = salario_hora_prom)) +
  geom_bar(stat = "identity", fill = "#2b8cbe", width = 0.7) + # Color azul corporativo
  coord_flip() +  
  # Formato de pesos colombianos para el eje X
  scale_y_continuous(labels = scales::dollar_format(prefix = "$ ", big.mark = ".", decimal.mark = ",")) +
  labs(
    title = "Salario Promedio por Hora según Rama de Actividad",
    subtitle = "Análisis basado en microdatos consolidados de la GEIH",
    x = "Rama de Actividad (CIIU 2 Dígitos)",
    y = "Salario por Hora Promedio ($ COP)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 7, face = "bold"), # Letra más pequeña para evitar amontonamiento
    axis.text.x = element_text(size = 10),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 14)
  )

print(grafica_salarios)

#------------------------------------------------------------------------------#
# GRÁFICA 2: El Poder de Negociación (Tasa de Formalidad) por Sector
#------------------------------------------------------------------------------#
grafica_formalidad <- ggplot(resumen_graficos, 
                             aes(x = reorder(sector_label, formalidad_prom), 
                                 y = formalidad_prom * 100)) +
  # SOLUCIÓN AL ERROR: Cambiamos "darkteal" por el color "teal" o un código HEX
  geom_bar(stat = "identity", fill = "#116466", width = 0.7) + 
  geom_hline(yintercept = 50, linetype = "dashed", color = "red", alpha = 0.7, linewidth = 1) +
  coord_flip() +
  # Formato de porcentaje para el eje X
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title = "Poder de Negociación Institucional por Sector",
    subtitle = "Porcentaje de trabajadores que cotizan a pensión obligatoria",
    x = "Rama de Actividad (CIIU 2 Dígitos)",
    y = "Tasa de Formalidad (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 7, face = "bold"),
    axis.text.x = element_text(size = 10),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 14)
  )

print(grafica_formalidad)



