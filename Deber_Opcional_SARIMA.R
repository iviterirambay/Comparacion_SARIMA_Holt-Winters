# ==============================================================================
# DEBER OPCIONAL: Comparación de Modelos de Pronóstico
# Serie: Índice de Confianza al Consumidor (ICC)
# Objetivo: Comparar Holt-Winters vs SARIMA
# ==============================================================================

# 1. Instalar y cargar librerías necesarias

if(!require(openxlsx)) install.packages("openxlsx")
if(!require(forecast)) install.packages("forecast")
if(!require(tseries)) install.packages("tseries")

library(openxlsx)
library(forecast)
library(tseries)

# 2. Cargar los datos
setwd("C:/Users/iavit/OneDrive/ESPOL/Maestria en Estadistica Aplicada/Clases Maestria en Estadistica Aplicada/Modulo 8/MODELOS DE PRONOSTICO/Opcional SARIMA")
data <- read.xlsx("C:\\Users\\iavit\\OneDrive\\ESPOL\\Maestria en Estadistica Aplicada\\Clases Maestria en Estadistica Aplicada\\Modulo 8\\MODELOS DE PRONOSTICO\\Opcional SARIMA\\Indice de Confianza al Consumidor.xlsx", sheet = "Hoja1")

# 3. Crear la Serie de Tiempo (ts)

ICC <- ts(data$Total, start = c(2007, 10), frequency = 12)

# Inspección visual rápida
plot(ICC, main = "Historico: Índice de Confianza al Consumidor", 
     ylab = "Índice", xlab = "Tiempo", col="darkblue", lwd=2)
grid()

# ==============================================================================
# PARTE A: Modelo Holt-Winters
# ==============================================================================
# La profesora indicó "suavización exponencial con tendencia y estacionalidad"
# Usamos seasonal="multiplicative"
modelo_hw <- HoltWinters(ICC, seasonal = "multiplicative")

# Pronóstico a 12 meses
forecast_hw <- forecast(modelo_hw, h=12)

# Graficar ajuste
plot(forecast_hw, main = "Pronóstico Holt-Winters (Multiplicativo)")

# ==============================================================================
# PARTE B: Modelo SARIMA
# ==============================================================================

# 1. Estimación Automática
# auto.arima busca la mejor combinación (p,d,q)(P,D,Q) estacional
print("Calculando el mejor modelo SARIMA...")
modelo_sarima <- auto.arima(ICC, seasonal = TRUE, stepwise = FALSE, approximation = FALSE)

# 2. Ver resultados del modelo seleccionado
print("--- MEJOR MODELO SARIMA ENCONTRADO ---")
summary(modelo_sarima)

# 3. Revisión de Residuos (Ruido Blanco)
# Gráficos de diagnóstico
checkresiduals(modelo_sarima)

# 4. Pronóstico con SARIMA
forecast_sarima <- forecast(modelo_sarima, h=12)

# Graficar ajuste SARIMA
plot(forecast_sarima, main = "Pronóstico Modelo SARIMA")

# ==============================================================================
# PARTE C: Comparación Final (¿Cuál es mejor?)
# ==============================================================================

# Extraemos el RMSE (Raíz del Error Cuadrático Medio) de ambos modelos
# El valor más bajo indica mejor ajuste a los datos históricos.
error_hw <- accuracy(forecast_hw)[2]      # RMSE Holt-Winters
error_sarima <- accuracy(forecast_sarima)[2] # RMSE SARIMA

print("=========================================")
print("       COMPARACIÓN DE ERRORES (RMSE)     ")
print("=========================================")
print(paste("Error Holt-Winters:", round(error_hw, 4)))
print(paste("Error SARIMA:      ", round(error_sarima, 4)))
print("-----------------------------------------")

if(error_hw < error_sarima) {
  print("CONCLUSIÓN: El modelo Holt-Winters tiene un MENOR error histórico.")
} else {
  print("CONCLUSIÓN: El modelo SARIMA tiene un MENOR error histórico.")
}

# GRÁFICO FINAL COMPARATIVO
# Muestra la serie original y ambas proyecciones juntas
plot(ICC, main = "Comparación de Pronósticos: HW vs SARIMA", 
     xlim=c(2018, 2026), ylab="Índice", lwd=2) # Zoom a años recientes
lines(forecast_hw$mean, col = "red", lwd = 2)
lines(forecast_sarima$mean, col = "blue", lwd = 2, lty = 2)
legend("topleft", legend=c("Datos Reales", "Holt-Winters", "SARIMA"),
       col=c("black", "red", "blue"), lty=c(1,1,2), lwd=c(2,2,2))
