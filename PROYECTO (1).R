library(forecast)
library(openxlsx)
library(tidyverse)

# CARGA DE DATOS ----------------------------------------------------------
#file.choose()
datos <- read.xlsx("C:/Users/Graciela/OneDrive/Escritorio/Proyecto series/CEN.xlsx")
colnames(datos)[2] <- "GDE (GWh)"
datos <- datos[-1]

# ANÁLISIS EXPLORATORIO ---------------------------------------------------
str(datos) # Son todas numericas
summary(datos)
table(is.na(datos$`GDE (GWh)`)) # No hay datos faltantes 

hist(datos$`GDE (GWh)`,breaks = 50)

# CONSIDERAREMOS LAS OBSERVACIONES ENTRE 2005 - 2025
datos <- datos[datos$AÑO >= 2005 & datos$AÑO <= 2025, ]
# Promedio mensual de la generación eléctrica por año
resumen_anual <- aggregate(datos$`GDE (GWh)` ~ datos$AÑO,
                           FUN = function(x) c(promedio = mean(x), desviacion = sd(x)))
resumen_anual <- data.frame(
  AÑO = resumen_anual[[1]],
  promedio = resumen_anual[[2]][, "promedio"],
  desviacion = resumen_anual[[2]][, "desviacion"])
resumen_anual
plot(resumen_anual$AÑO, resumen_anual$promedio,
     type = "l",
     main = "Generación eléctrica promedio anual en Chile",
     xlab = "Año",
     ylab = "Generación eléctrica promedio (GWh)",
     col = "steelblue",
     lwd = 2)
# Se puede apreciar una tendencia creciente c/r al promedio mensual, ojo con los
# periodos cercanos al 2010 y 2020 donde no es tan notorio
# Tambien se puede apreciar que la desviación estandar dentro de cada año, existe bastante
# fluctuación lo cual podría indicar que transformar podría ser una buena idea.

# Promedio mensual con respecto a todos los años
resumen_mensual <- aggregate(datos$`GDE (GWh)` ~ datos$MES ,
                             FUN = function(x) c(promedio = mean(x), desviacion = sd(x)))
resumen_mensual <- data.frame(
  MES = resumen_mensual[[1]],
  promedio = resumen_mensual[[2]][, "promedio"],
  desviacion = resumen_mensual[[2]][, "desviacion"])
resumen_mensual
plot(resumen_mensual$MES, resumen_mensual$z,
     type = "l",
     main = "Generación eléctrica promedio mensual en Chile",
     xlab = "Mes",
     ylab = "Generación eléctrica promedio (GWh)",
     col = "steelblue",
     lwd = 2)
# Se puede observar que el pick de la generación eléctrica se alcanza en los meses
# de Diciembre  y al contrario en el mes de Febrero se alcanza el punto más bajo de
# generación.

# Box-plot por cada mes con respectoa a todos los años
boxplot(
  `GDE (GWh)` ~ factor(MES, levels = 1:12),
  data = datos,
  names = c(
    "Ene", "Feb", "Mar", "Abr", "May", "Jun",
    "Jul", "Ago", "Sep", "Oct", "Nov", "Dic"
  ),
  main = "Distribución mensual de la generación eléctrica en Chile",
  xlab = "Mes",
  ylab = "Generación eléctrica (GWh)",
  col = "plum",
  border = "purple4"
)
# SERIE DE TIEMPO ---------------------------------------------------------
energia <- ts(datos$`GDE (GWh)`,start = c(2005, 1),frequency = 12)
plot(energia,
  main = "Generación eléctrica mensual en Chile",
  xlab = "Año",
  ylab = "Generación eléctrica (GWh)",
  col = "red")
# Aqui se observa una tendencia, la cual habría que quitar -> posible solución diferenciar.
# Para intentar que sea una serie estacional, según las recomendaciones del profe como máximo
# diferenciar dos veces.

## Definimos la parte que quedará en entreno y validación según lo indica en el correo de aprobación
## del proyecto
base_entreno <- datos[1:228,]
entreno <- window(energia, end = c(2023, 12))      # Son variabel tipo calendario y NO vector
base_validacion <- datos[229:324,]
validacion <- window(energia, start = c(2024, 1))  # Son variabel tipo calendario y NO vector

## Análisis preeliminar del acf (para ver la persistencia)
acf(as.numeric(entreno),
    lag.max = 48,
    main = "Autocorrelación de la generación eléctrica mensual",
    xlab = "Rezago (meses)",
    ylab = "Autocorrelación",
    col = "steelblue",
    lwd = 2)
# Se observa un decaimiento bastante lento, lo cual indica una posible persistencia. Lo cual
# es un indicador de analizar su TENDENCIA
pacf(as.numeric(entreno),
     lag.max = 48,
     main = "Autocorrelación parcial de la generación eléctrica mensual",
     xlab = "Rezago (meses)",
     ylab = "Autocorrelación parcial",
     col = "steelblue",
     lwd = 2)
# No mucho que comentar :)

# Periodograma
spec.pgram(as.numeric(entreno), detrend = TRUE,xlab = "Frecuencia (ciclos por mes)")
abline(v = 1/12, col = "red", lty = 2)
abline(v = 2/12, col = "red", lty = 2)
abline(v = 3/12, col = "red", lty = 2)
abline(v = 4/12, col = "red", lty = 2)
abline(v = 5/12, col = "red", lty = 2)
abline(v = 6/12, col = "red", lty = 2)
# Mirando el periodograma se puede observar un patrón en un periodo o ciclos de 12 meses
# Separando por cada ventana, se logra apreciar un patrón que se repite

# Analizar si una transformación quita la tendencia
lambda <- forecast::BoxCox.lambda(entreno, method = "guerrero");lambda
# Es bastante a cercano lo cual indica que logaritmo sea una opción viable

entreno_lambda  <- forecast::BoxCox(entreno, lambda = lambda)
entreno_log <- forecast::BoxCox(entreno, lambda = 0)

resumen_anual_log <- aggregate(entreno_log ~ base_entreno$AÑO ,
                           FUN = function(x) c(promedio = mean(x), desviacion = sd(x)))
resumen_anual_log <- data.frame(
  AÑO = resumen_anual_log[[1]],
  promedio_log = resumen_anual_log[[2]][, "promedio"],
  desviacion_log = resumen_anual_log[[2]][, "desviacion"])
resumen_anual_log
plot(resumen_anual_log$AÑO, resumen_anual_log$promedio_log, type = "l")
# No es tanta la fluctuación del promedio en escala logaritmica

################################################################################
# Vuelta al mismo analisis:
energia_log <- ts(entreno_log,start = c(2005, 1),frequency = 12)
plot(energia_log,
     main = "Generación eléctrica mensual en Chile",
     xlab = "Año",
     ylab = "Generación eléctrica (GWh)",
     col = "red")
acf(as.numeric(entreno_log), lag.max = 48)
# Si bien el acf se comporta igual ahora al menos con esa transformación logramos
# reducir la varianza del promedio anual.

# ESTACIONARIDAD
# Podemos diferenciar, siempre primero haciendo el estacional (D) antes que el regular (d):
# Según el periodograma se puede observar que este es un patrón estacional de 12 meses
entreno_d12 <- diff(entreno_log, lag = 12)

par(mfrow = c(2, 1))
plot(entreno_d12, main = "Log de la generación: diferencia a 12 meses",
     ylab = "Diferencia en log")
# Si bien se ven rachas, buscamos que se estacionaria, es decir, que oscile cercano a un valor
# y se puede observar que así, aunque repetiendo que existen picos, pero no como en la versión
# original (sin diferenciar)
acf(as.numeric(entreno_d12), lag.max = 48,
    main = "ACF después de la diferencia estacional")

# (quitar la tendencia)
dif_energia_log <- diff(energia_log)

plot(dif_energia_log,
     main = "Generación eléctrica mensual en Chile",
     xlab = "Año",
     ylab = "Generación eléctrica diff(log((GWh)))",
     col = "red")

# ACF
acf(dif_energia_log,lag.max = 120,
    main = "ACF de la generación eléctrica")
# Se sigue observando un patrón, asi que habrá que aplicar algún modelo :)

### NOTA: Transformar primero (box-cox) y luego diferenciar, si es que toca, pq
# la transformación de box-cox exige valores positivos.




# OPCION 2:
datos_2 <- datos[datos$AÑO >= 2005, ]