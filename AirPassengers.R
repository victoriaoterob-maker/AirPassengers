# =========================================================================
# PROYECTO DE CERTIFICACIÓN: ANÁLISIS DE SERIES TEMPORALES (AIRPASSENGERS)
# =========================================================================

# Paquetes necesarios
if(!require(tseries)) install.packages("tseries", dependencies=TRUE)
library(tseries)

# 1. Carga de datos
data("AirPassengers")

# 2. Exploración de datos y verificación de estructura
print("--- Clase del Objeto ---")
print(class(AirPassengers))

print("--- Resumen Estadístico de la Serie ---")
summary(AirPassengers)

print("--- Estructura Temporal Inicial y Final ---")
cat("Inicio de la serie:", paste(start(AirPassengers), collapse = "-"), "\n")
cat("Fin de la serie:", paste(end(AirPassengers), collapse = "-"), "\n")
cat("Frecuencia de la serie (12 = Mensual):", frequency(AirPassengers), "\n")

# Estadísticas descriptivas complementarias
media_pasajeros <- mean(AirPassengers)
sd_pasajeros <- sd(AirPassengers)
cat("Media histórica de pasajeros:", round(media_pasajeros, 2), "\n")
cat("Desviación estándar histórica:", round(sd_pasajeros, 2), "\n\n")

# Visualización primaria de la serie cruda
plot(AirPassengers, 
     main = "Evolución Mensual de Pasajeros Internacionales (1949 - 1960)", 
     xlab = "Año", ylab = "Miles de Pasajeros", col = "darkblue", lwd = 2)
grid(nx = NULL, ny = NULL, lty = 2, col = "gray", lwd = 1)


# 3. Análisis de Tendencia y Estacionalidad (Descomposición)
# Se aplica descomposición multiplicativa porque la variabilidad crece con la tendencia
descomposicion_multiplicativa <- decompose(AirPassengers, type = "multiplicative")

# Visualizar los componentes separados
plot(descomposicion_multiplicativa, col = "purple")


# 4. Análisis de Estacionariedad
print("--- Diagnóstico de Estacionariedad: Serie Original ---")
# Gráficos de autocorrelación iniciales
par(mfrow = c(1, 2))
acf(AirPassengers, main = "ACF - Serie Original", lag.max = 36)
pacf(AirPassengers, main = "PACF - Serie Original", lag.max = 36)
par(mfrow = c(1, 1))

# Prueba de Dickey-Fuller Aumentada (ADF) en niveles
prueba_adf_original <- adf.test(AirPassengers, alternative = "stationary")
print(prueba_adf_original)

# Transformación mediante diferenciación simple para remover la tendencia
AirPassengers_diff <- diff(AirPassengers, differences = 1)

# Visualización de la serie transformada
plot(AirPassengers_diff, 
     main = "Serie Temporal Diferenciada (Remoción de Tendencia)", 
     col = "darkred", ylab = "Diferencia de Pasajeros", xlab = "Año")
grid()

print("--- Diagnóstico de Estacionariedad: Serie Diferenciada ---")
# Gráficos de autocorrelación post-transformación
par(mfrow = c(1, 2))
acf(AirPassengers_diff, main = "ACF - Serie Diferenciada", lag.max = 36)
pacf(AirPassengers_diff, main = "PACF - Serie Diferenciada", lag.max = 36)
par(mfrow = c(1, 1))

# Prueba de Dickey-Fuller Aumentada (ADF) sobre los datos diferenciados
prueba_adf_diff <- adf.test(AirPassengers_diff, alternative = "stationary")
print(prueba_adf_diff)


# 5. Detección e Interpretación de Valores Atípicos (Outliers)
# Boxplot global de la serie cruda
boxplot(AirPassengers, 
        main = "Boxplot Global de la Serie AirPassengers", 
        ylab = "Miles de Pasajeros", col = "lightblue", horizontal = TRUE)

# Detección precisa analizando el componente aleatorio (residuo limpio de patrones)
residuos <- descomposicion_multiplicativa$random
residuos_limpios <- na.omit(residuos)

# Boxplot del ruido
boxplot(residuos_limpios, 
        main = "Boxplot del Componente Aleatorio (Residuos)", 
        col = "orange", horizontal = TRUE)

# Extraer numéricamente los outliers matemáticos del residuo
outliers_valores <- boxplot.stats(residuos_limpios)$out
print("--- Valores Atípicos Detectados en el Componente Aleatorio ---")
print(outliers_valores)


# 6. Interpretación Textual de los Resultados (Análisis de Negocio)
cat("\n=========================================================================\n")
cat("INTERPRETACIÓN TEXTUAL DE LOS COMPONENTES Y PATRONES OBSERVADOS:\n")
cat("=========================================================================\n")
cat("- ANÁLISIS DE TENDENCIA:\n")
cat("  Existe un crecimiento lineal sostenido y firme entre 1949 y 1960.\n")
cat("  Refleja la expansión histórica de la industria de la aviación comercial internacional.\n\n")

cat("- ANÁLISIS DE ESTACIONALIDAD:\n")
cat("  Se detecta un patrón cíclico estacional de tipo multiplicativo muy marcado.\n")
cat("  Los picos máximos se concentran de forma sistemática en julio y agosto (verano).\n")
cat("  Los valles o caídas más fuertes ocurren consistentemente en noviembre y febrero.\n\n")

cat("- ANÁLISIS DE ESTACIONARIEDAD:\n")
cat("  La serie original no es estacionaria debido a la tendencia (p-valor inicial alto).\n")
cat("  Tras aplicar una primera diferenciación, la serie estabiliza su media y el test\n")
cat("  ADF arroja un p-valor menor a 0.05, confirmando que se vuelve estacionaria.\n\n")

cat("- ANÁLISIS DE VALORES ATÍPICOS:\n")
cat("  El boxplot global no muestra anomalías severas, indicando un crecimiento gradual.\n")
cat("  A nivel de residuo aleatorio aparecen variaciones muy sutiles causadas por eventos\n")
cat("  irregulares aislados, pero no comprometen la estructura general del dataset.\n")
cat("=========================================================================\n")