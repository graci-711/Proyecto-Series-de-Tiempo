library(forecast)
library(openxlsx)
library(tidyverse)

# CARGA DE DATOS ----------------------------------------------------------
#file.choose()
datos <- read.xlsx("CEN.xlsx")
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
plot(resumen_mensual$MES, resumen_mensual$promedio,
     type = "l",
     main = "Generación eléctrica promedio mensual en Chile",
     xlab = "Mes",
     ylab = "Generación eléctrica promedio (GWh)",
     col = "steelblue",
     lwd = 2)
# Se puede observar que el máximo de la generación eléctrica se alcanza en los meses
# de Diciembre  y al contrario en el mes de Febrero se alcanza el punto más bajo de
# generación.

# Box-plot por cada mes con respecto a todos los años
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
# Para intentar que sea una serie estacionaria, según las recomendaciones del profe como máximo
# diferenciar dos veces.

## Definimos la parte que quedará en entreno y validación según lo indica en el correo de aprobación
## del proyecto
base_entreno <- datos[datos$AÑO <= 2023,]
entreno <- window(energia, end = c(2023, 12))      # Serie mensual de entrenamiento
base_validacion <- datos[datos$AÑO >= 2024,]
validacion <- window(energia, start = c(2024, 1))  # Serie mensual de validación
#Se tiene una partición de 90.48% para entrenamiento y un 9.52% de validación
#Esta decisión se respalda en la ventaja al interpretar 2 ciclos completos. 

# Verificar que la separación haya quedado correcta
stopifnot(
  nrow(datos) == 252,
  nrow(base_entreno) == 228,
  nrow(base_validacion) == 24,
  length(entreno) == nrow(base_entreno),
  length(validacion) == nrow(base_validacion)
)

## Análisis preliminar del acf (para ver la persistencia)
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
# Miramos los primeros rezagos junto con la ACF.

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

# Analizar si conviene transformar para estabilizar la varianza
lambda <- forecast::BoxCox.lambda(entreno, method = "guerrero");lambda
# Lambda es cercano a 0 (0.028), por lo que el logaritmo es una opción viable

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
# Si bien la ACF sigue mostrando persistencia, con el logaritmo podemos mirar
# cómo cambia la dispersión dentro de cada año.

# ESTACIONARIDAD
# Probamos primero la diferencia estacional (D) y luego miramos la regular (d).
# Según el periodograma se puede observar que este es un patrón estacional de 12 meses
entreno_d12 <- diff(entreno_log, lag = 12)

par(mfrow = c(2, 1))
plot(entreno_d12, main = "Log de la generación: diferencia a 12 meses",
     ylab = "Diferencia en log")
# Si bien se ven rachas, buscamos que sea estacionaria, es decir, que oscile cercano a un valor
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


#reevaluación de modelos SARIMA
pruebas_diferenciacion <- data.frame(
  prueba = c("OCSB (serie log)", "OCSB (1 diferencia regular)",
             "ADF (tendencia)", "KPSS (tendencia)"),
  diferencias = c(
    forecast::nsdiffs(entreno_log, test = "ocsb"),
    forecast::nsdiffs(diff(entreno_log), test = "ocsb"),
    forecast::ndiffs(entreno_log, test = "adf", type = "trend"),
    forecast::ndiffs(entreno_log, test = "kpss", type = "trend")
  )
)
print(pruebas_diferenciacion)
#ADF sugiere d=0 y KPSS sugiere d=1. OCSB sugiere D=0 en ambas pruebas.
#Por eso también tiene sentido probar una regresión con tendencia.

#comparación de diferencias visualmente
dif_regular <- diff(entreno_log, lag = 1)
dif_regular_estacional <- diff(dif_regular, lag = 12)
par(mfrow = c(2, 2))
plot(dif_regular, main = "Diferencia regular: d = 1, D = 0")
acf(as.numeric(dif_regular), lag.max = 48,
    main = "ACF con d = 1, D = 0 (rezagos mensuales)")
plot(dif_regular_estacional, main = "Diferencias regular y estacional: d = 1, D = 1")
acf(as.numeric(dif_regular_estacional), lag.max = 48,
    main = "ACF con d = 1, D = 1 (rezagos mensuales)")
par(mfrow = c(1, 1))
#la diferenciación regular se ve más estable, pero es necesario seguir estudiando para confirmar.

#Con los graficos y los resultados de los test de diferenciación da para 
# estudiar los modelos Sarima con d=1,D=0

#Ajuste de los modelos propuestos
# MODELO 1: SARIMA(0,1,1)(1,0,0)[12]
modelo_1 <- forecast::Arima(
  entreno_log,
  order = c(0, 1, 1),
  seasonal = list(order = c(1, 0, 0), period = 12),
  include.drift = FALSE,
  method = "ML"
)
summary(modelo_1)

# MODELO 2: SARIMA(0,1,1)(1,0,1)[12]
modelo_2 <- forecast::Arima(
  entreno_log,
  order = c(0, 1, 1),
  seasonal = list(order = c(1, 0, 1), period = 12),
  include.drift = FALSE,
  method = "ML"
)
summary(modelo_2)
#El coeficiente estacional es cercano a 1, por lo que se sospecha
#que falta diferenciar estacionalmente.

# MODELO 3: SARIMA(0,1,1)(0,1,1)[12]
modelo_3 <- forecast::Arima(
  entreno_log,
  order = c(0, 1, 1),
  seasonal = list(order = c(0, 1, 1), period = 12),
  include.drift = FALSE,
  method = "ML"
)
summary(modelo_3)

#AICc para modelos 1 y 2
tabla_aicc <- data.frame(
  modelo = c("M1: (0,1,1)(1,0,0)[12]", "M2: (0,1,1)(1,0,1)[12]"),
  AICc = c(modelo_1$aicc, modelo_2$aicc)
)
tabla_aicc$delta_AICc <- tabla_aicc$AICc - min(tabla_aicc$AICc)
print(tabla_aicc)
#Entre el modelo 1 y 2, el modelo 2 tiene menor AICc, pero hay que revisar
#el coeficiente estacional cercano a 1.

#Diagnostico de residuos, para los 3 modelos
#checkresiduals muestra residuos, ACF y Ljung-Box en un rezago dado.
forecast::checkresiduals(modelo_1, lag = 24)
forecast::checkresiduals(modelo_2, lag = 24)
forecast::checkresiduals(modelo_3, lag = 24)


#Test Box-Ljung para rezagos 6,12,18,24 y 36

# LJUNG-BOX EN DISTINTOS REZAGOS

modelos <- list(
  M1 = modelo_1,
  M2 = modelo_2,
  M3 = modelo_3
)

rezagos <- c(6, 12, 18, 24, 36)

pruebas_ljung <- do.call(
  rbind,
  lapply(names(modelos), function(nombre) {
    
    modelo <- modelos[[nombre]]
    
    k <- length(coef(modelo))
    
    data.frame(
      modelo = nombre,
      rezago = rezagos,
      p_value = sapply(rezagos, function(h) {
        Box.test(
          residuals(modelo),
          lag = h,
          type = "Ljung-Box",
          fitdf = k
        )$p.value
      })
    )
  })
)

print(pruebas_ljung)
#El modelo 2 y 3 tienen un mejor comportamiento que M1, pero aún se presenta dependencia a corto plazo
#al menos, hasta el rezago 6


# ACF de residuos, primeros 12 rezagos
acf_m2 <- acf(
  as.numeric(residuals(modelo_2)),
  lag.max = 12,
  plot = FALSE
)

acf_m3 <- acf(
  as.numeric(residuals(modelo_3)),
  lag.max = 12,
  plot = FALSE
)

# Tabla comparativa
data.frame(
  rezago = 1:12,
  M2 = round(as.numeric(acf_m2$acf)[-1], 4),
  M3 = round(as.numeric(acf_m3$acf)[-1], 4)
)

#Se propone estudiar incluir una estructura MA(3) dado los resultados del modelo M2
#el MA(3) podría capturar dependencia de corto plazo que el MA(1) no ha logrado explicar

# MODELO 4: SARIMA (0,1,3)(1,0,1)_[12]
modelo_4 <- forecast::Arima(
  entreno_log,
  order = c(0, 1, 3),
  seasonal = list(
    order = c(1, 0, 1),
    period = 12
  ),
  method = "ML",
  include.drift = FALSE
)

summary(modelo_4)

# Diagnóstico de residuos
forecast::checkresiduals(modelo_4, lag = 24)

# ACF de residuos del nuevo modelo
acf(
  residuals(modelo_4),
  lag.max = 36,
  main = "ACF residuos - Modelo 4"
)
#El coeficiente MA_3 no da significativo, por lo que se propone estudiar estructura MA(2)

# MODELO 5: SARIMA (0,1,2)(1,0,1)_12
modelo_5 <- forecast::Arima(
  entreno_log,
  order = c(0, 1, 2),
  seasonal = list(
    order = c(1, 0, 1),
    period = 12
  ),
  method = "ML",
  include.drift = FALSE
)

summary(modelo_5)

forecast::checkresiduals(modelo_5, lag = 24)

# Comparación de AICc entre modelos comparables
comparacion_modelos <- data.frame(
  modelo = c("M1", "M2", "M4", "M5"),
  AICc = c(
    modelo_1$aicc,
    modelo_2$aicc,
    modelo_4$aicc,
    modelo_5$aicc
  )
)

print(comparacion_modelos)

# Ljung-Box para M4 y M5
modelos_comparar <- list(
  M4 = modelo_4,
  M5 = modelo_5
)

rezagos <- c(6, 12, 18, 24, 36)

pruebas_nuevas <- do.call(
  rbind,
  lapply(names(modelos_comparar), function(nombre) {
    modelo <- modelos_comparar[[nombre]]
    
    data.frame(
      modelo = nombre,
      rezago = rezagos,
      p_value = sapply(rezagos, function(h) {
        Box.test(
          residuals(modelo),
          lag = h,
          type = "Ljung-Box",
          fitdf = length(coef(modelo))
        )$p.value
      })
    )
  })
)

print(pruebas_nuevas)
#M5 mejora el diagnóstico a corto plazo y su AICc es menor que el de M2 (por 8 puntos).
#M4 y M5 quedan muy cerca en AICc. En M5 queda pendiente estudiar el coeficiente SAR cercano a 1.

#Regresión con errores modelados en un ARMA
# Tendencia temporal y mes del año
datos_reg <- data.frame(
  tendencia = seq_along(entreno_log),
  mes = factor(
    as.integer(cycle(entreno_log)),
    levels = 1:12
  )
)

# Matriz de regresores:
# (1 tendencia + 11 variables mensuales)
X_reg <- model.matrix(
  ~ tendencia + mes,
  data = datos_reg
)[, -1, drop = FALSE]

dim(X_reg)
colnames(X_reg)


#modelo
modelo_reg_11 <- forecast::Arima(
  entreno_log,
  order = c(1, 0, 1),
  seasonal = list(
    order = c(0, 0, 0),
    period = 12
  ),
  xreg = X_reg,
  include.mean = TRUE,
  include.drift = FALSE,
  method = "ML"
)

summary(modelo_reg_11)

#Diagnostico de residuos
forecast::checkresiduals(
  modelo_reg_11,
  lag = 24
)

forecast::checkresiduals(
  modelo_reg_11,
  lag = 24
)

#Ljung-Box
rezagos_reg <- c(6, 12, 18, 24, 36)

pruebas_reg <- data.frame(
  rezago = rezagos_reg,
  p_value = sapply(rezagos_reg, function(h) {
    Box.test(
      residuals(modelo_reg_11),
      lag = h,
      type = "Ljung-Box",
      fitdf = 2
    )$p.value
  })
)

print(pruebas_reg)

#ACF residuos
acf(
  residuals(modelo_reg_11),
  lag.max = 36,
  main = "ACF residuos - Regresion ARMA(1,1)"
)

# INTERVENCIÓN EN MARZO DE 2010 
# Pulso de un mes en entrenamiento. Conservamos la generación observada.
pulso <- cbind(marzo_2010 = as.integer(base_entreno$AÑO == 2010 & base_entreno$MES == 3))
stopifnot(sum(pulso) == 1, nrow(pulso) == length(entreno_log))

modelo_5_pulso <- forecast::Arima(
  entreno_log, order = c(0, 1, 2),
  seasonal = list(order = c(1, 0, 1), period = 12),
  xreg = pulso, include.drift = FALSE, method = "ML"
)
modelo_reg_pulso <- forecast::Arima(
  entreno_log, order = c(1, 0, 1), xreg = cbind(X_reg, pulso),
  include.mean = TRUE, method = "ML"
)

# Comparamos AICc dentro de cada par con igual diferenciación.
ajustes <- list(M5 = modelo_5, M5_pulso = modelo_5_pulso,
                Reg = modelo_reg_11, Reg_pulso = modelo_reg_pulso)
print(sapply(ajustes, function(m) m$aicc))
for (m in list(M5_pulso = modelo_5_pulso, Reg_pulso = modelo_reg_pulso)) {
  beta <- coef(m)["marzo_2010"]
  print(c(beta = unname(beta), error_estandar = sqrt(m$var.coef["marzo_2010", "marzo_2010"]),
          porcentaje = unname(100 * expm1(beta))))
}

# Blancura de los residuos desde los primeros rezagos.
# Restamos los parámetros AR y MA, incluidos los estacionales.
for (nombre in names(ajustes)) {
  m <- ajustes[[nombre]]
  print(data.frame(modelo = nombre, rezago = rezagos,
    p_Ljung_Box = sapply(rezagos, function(h)
      Box.test(residuals(m), lag = h, type = "Ljung-Box",
               fitdf = sum(m$arma[1:4]))$p.value)))
}

# ACF de residuos al cuadrado antes y después, con la misma escala.
acf_cuadrados <- lapply(ajustes, function(m)
  acf(as.numeric(residuals(m))^2, lag.max = 36, plot = FALSE))
limite <- max(0.2, abs(unlist(lapply(acf_cuadrados, function(a) a$acf[-1]))))
par_anterior <- par(mfrow = c(2, 2))
for (nombre in names(acf_cuadrados)) {
  a <- acf_cuadrados[[nombre]]
  plot(a, xlim = c(1, 36), ylim = c(-limite, limite),
       main = paste("Residuos al cuadrado:", nombre), xlab = "Rezago (meses)")
  print(data.frame(modelo = nombre, rezago = c(1, 6, 12, 24),
                   acf_cuadrados = as.numeric(a$acf)[c(1, 6, 12, 24) + 1]))
}
par(par_anterior)

# M2 y M5 con el mismo pulso: ¿sigue haciendo falta el MA(2)?
modelo_2_pulso <- forecast::Arima(
  entreno_log, order = c(0, 1, 1),
  seasonal = list(order = c(1, 0, 1), period = 12),
  xreg = pulso, include.drift = FALSE, method = "ML"
)
sarima_pulso <- list(M2 = modelo_2_pulso, M5 = modelo_5_pulso)
aicc_pulso <- sapply(sarima_pulso, function(m) m$aicc)
print(data.frame(modelo = names(aicc_pulso), AICc = aicc_pulso,
                 delta_AICc = aicc_pulso - min(aicc_pulso)), row.names = FALSE)

# Revisamos si queda dependencia corta al usar el MA(1).
ljung_pulso <- data.frame(rezago = rezagos)
for (nombre in names(sarima_pulso)) {
  m <- sarima_pulso[[nombre]]
  ljung_pulso[[nombre]] <- sapply(rezagos, function(h)
    Box.test(residuals(m), lag = h, type = "Ljung-Box",
             fitdf = sum(m$arma[1:4]))$p.value)
}
print(ljung_pulso)
# M5 con pulso baja el AICc en 9.05 puntos y mejora el diagnóstico a 6 meses.

# REGRESIÓN CON ERRORES ARMA(1,2) -----------------------------------------
# Mantenemos la tendencia y los efectos mensuales en los dos ajustes.
modelo_reg_12 <- forecast::Arima(
  entreno_log, order = c(1, 0, 2), xreg = X_reg,
  include.mean = TRUE, method = "ML"
)
modelo_reg_12_pulso <- forecast::Arima(
  entreno_log, order = c(1, 0, 2), xreg = cbind(X_reg, pulso),
  include.mean = TRUE, method = "ML"
)
print(summary(modelo_reg_12))
print(summary(modelo_reg_12_pulso))

# Las cuatro regresiones tienen la misma diferenciación y muestra.
regresiones <- list(Reg_11 = modelo_reg_11, Reg_11_pulso = modelo_reg_pulso,
                    Reg_12 = modelo_reg_12, Reg_12_pulso = modelo_reg_12_pulso)
aicc_reg <- sapply(regresiones, function(m) m$aicc)
print(data.frame(modelo = names(aicc_reg), AICc = aicc_reg,
                 delta_AICc = aicc_reg - min(aicc_reg)), row.names = FALSE)

ljung_reg <- data.frame(rezago = rezagos)
for (nombre in names(regresiones)) {
  m <- regresiones[[nombre]]
  ljung_reg[[nombre]] <- sapply(rezagos, function(h)
    Box.test(residuals(m), lag = h, type = "Ljung-Box",
             fitdf = sum(m$arma[1:4]))$p.value)
}
print(ljung_reg)
forecast::checkresiduals(modelo_reg_12, lag = 24)
forecast::checkresiduals(modelo_reg_12_pulso, lag = 24)

#RESIDUOS DEL M5
forecast::checkresiduals(
  modelo_5_pulso,
  lag = 36
)

# COMPARACION DE RESIDUOS DE LOS MODELOS M5 y regresión con ARMA(1,2)

forecast::checkresiduals(modelo_5_pulso, lag = 36)
forecast::checkresiduals(modelo_reg_12_pulso, lag = 36)

modelos <- list(
  M5_pulso = modelo_5_pulso,
  Reg_12_pulso = modelo_reg_12_pulso
)

rezagos <- c(6, 12, 18, 24, 36)

comparacion_ljung <- data.frame(rezago = rezagos)

for (nombre in names(modelos)) {
  m <- modelos[[nombre]]
  
  comparacion_ljung[[nombre]] <- sapply(
    rezagos,
    function(h) {
      Box.test(
        residuals(m),
        lag = h,
        type = "Ljung-Box",
        fitdf = sum(m$arma[1:4])
      )$p.value
    }
  )
}

print(comparacion_ljung)


# ACF de residuos cuadrados para ambos modelos

par_anterior <- par(mfrow = c(1, 2))

acf(
  as.numeric(residuals(modelo_5_pulso))^2,
  lag.max = 36,
  main = "Residuos cuadrados - SARIMA M5",
  xlab = "Rezago (meses)"
)

acf(
  as.numeric(residuals(modelo_reg_12_pulso))^2,
  lag.max = 36,
  main = "Residuos cuadrados - Regresion ARMA(1,2)",
  xlab = "Rezago (meses)"
)

par(par_anterior)

#LJUNG-BOX RESIDUOS CUADRADOS

modelos <- list(
  M5_pulso = modelo_5_pulso,
  Reg_12_pulso = modelo_reg_12_pulso
)

rezagos_cuadrados <- c(1, 6, 12, 18, 24, 36)

ljung_cuadrados <- data.frame(
  rezago = rezagos_cuadrados
)

for (nombre in names(modelos)) {
  
  residuos_cuadrados <- as.numeric(
    residuals(modelos[[nombre]])
  )^2
  
  ljung_cuadrados[[nombre]] <- sapply(
    rezagos_cuadrados,
    function(h) {
      Box.test(
        residuos_cuadrados,
        lag = h,
        type = "Ljung-Box",
        fitdf = 0
      )$p.value
    }
  )
}

print(ljung_cuadrados)
#El M5 presenta evidencia de autocorrelación en el rezago 1
#pero no en los contrastes de rezagos mayores
#La regresión no rechaza en ninguno de los rezagos

#BACKTESTING INTERNO

# 1. Fijar de antemano tres cortes y un horizonte identico de 24 meses.
# Corte 2017: pronostica 2018-2019.
# Corte 2019: pronostica 2020-2021.
# Corte 2021: pronostica 2022-2023.
cortes_backtest <- c(2017L, 2019L, 2021L)
h_backtest <- 24L

stopifnot(
  length(entreno_log) == 228L,
  length(entreno) == 228L,
  nrow(pulso) == length(entreno_log),
  identical(colnames(pulso), "marzo_2010"),
  all(as.numeric(entreno) > 0)
)

# 2. Conversion a GWh igual a la usada en la validacion final.
# Intervalos: exponencial de los limites en escala logaritmica.
# Pronostico puntual: aproximacion lognormal para la media de GWh.
backtest_a_gwh <- function(fc_log) {
  mu <- as.numeric(fc_log$mean)
  li <- as.numeric(fc_log$lower[, 1])
  ls <- as.numeric(fc_log$upper[, 1])
  se <- (ls - li) / (2 * qnorm(0.975))
  data.frame(
    pronostico = exp(mu + 0.5 * se^2),
    limite_inferior = exp(li),
    limite_superior = exp(ls)
  )
}

# 3. Para cada corte, reestimar ambos modelos sin mirar el tramo pronosticado.
ejecutar_corte <- function(anio_corte) {
  y_hist <- window(entreno_log, end = c(anio_corte, 12))
  y_real <- window(entreno,
                   start = c(anio_corte + 1L, 1),
                   end = c(anio_corte + 2L, 12))
  
  n_hist <- length(y_hist)
  stopifnot(length(y_real) == h_backtest)
  
  # Pulso observado historicamente, en marzo de 2010.
  pulso_hist <- pulso[seq_len(n_hist), , drop = FALSE]
  pulso_fut <- matrix(0L, nrow = h_backtest, ncol = 1L,
                      dimnames = list(NULL, "marzo_2010"))
  stopifnot(sum(pulso_hist) == 1L)
  
  # Tendencia y meses para la regresion, SOLO en el tramo historico.
  datos_hist <- data.frame(
    tendencia = seq_len(n_hist),
    mes = factor(as.integer(cycle(y_hist)), levels = 1:12)
  )
  X_hist <- model.matrix(~ tendencia + mes, data = datos_hist)[,
                                                               -1, drop = FALSE]
  
  # Regresores futuros conocidos: fechas y tendencia; NO GWh reales.
  datos_fut <- data.frame(
    tendencia = seq.int(n_hist + 1L, length.out = h_backtest),
    mes = factor(rep(1:12, length.out = h_backtest), levels = 1:12)
  )
  X_fut <- model.matrix(~ tendencia + mes, data = datos_fut)[,
                                                             -1, drop = FALSE]
  stopifnot(identical(colnames(X_hist), colnames(X_fut)))
  
  # Modelo M5: misma especificacion que el ajuste final.
  ajuste_m5 <- forecast::Arima(
    y_hist,
    order = c(0, 1, 2),
    seasonal = list(order = c(1, 0, 1), period = 12),
    xreg = pulso_hist,
    include.drift = FALSE,
    method = "ML"
  )
  
  # Regresion con tendencia + efectos mensuales y errores ARMA(1,2).
  ajuste_reg <- forecast::Arima(
    y_hist,
    order = c(1, 0, 2),
    xreg = cbind(X_hist, pulso_hist),
    include.mean = TRUE,
    include.drift = FALSE,
    method = "ML"
  )
  
  # Pronosticar 24 meses DESDE EL CORTE. Sin actualizar con datos futuros.
  fc_m5 <- forecast::forecast(
    ajuste_m5, h = h_backtest, xreg = pulso_fut, level = 95
  )
  fc_reg <- forecast::forecast(
    ajuste_reg, h = h_backtest,
    xreg = cbind(X_fut, pulso_fut), level = 95
  )
  gwh_m5 <- backtest_a_gwh(fc_m5)
  gwh_reg <- backtest_a_gwh(fc_reg)
  
  # Reunir predicciones para evaluar SOLO despues de pronosticar.
  data.frame(
    corte = anio_corte,
    fecha = seq.Date(
      from = as.Date(sprintf("%d-01-01", anio_corte + 1L)),
      by = "month", length.out = h_backtest
    ),
    horizonte = seq_len(h_backtest),
    Real_GWh = as.numeric(y_real),
    M5_GWh = gwh_m5$pronostico,
    M5_LI95 = gwh_m5$limite_inferior,
    M5_LS95 = gwh_m5$limite_superior,
    Reg_GWh = gwh_reg$pronostico,
    Reg_LI95 = gwh_reg$limite_inferior,
    Reg_LS95 = gwh_reg$limite_superior
  )
}

# 4. Ejecutar los tres cortes y reunir 72 pronosticos por modelo.
resultados_por_corte <- lapply(cortes_backtest, ejecutar_corte)
predicciones_backtest <- do.call(rbind, resultados_por_corte)
row.names(predicciones_backtest) <- NULL
stopifnot(nrow(predicciones_backtest) == 72L)

# 5. Calcular errores de cada corte y del conjunto de 72 pronosticos.
metricas_backtest <- function(datos, nombre, col_pred, col_li, col_ls,
                              etiqueta_corte) {
  real <- datos$Real_GWh
  pred <- datos[[col_pred]]
  li <- datos[[col_li]]
  ls <- datos[[col_ls]]
  error <- real - pred
  data.frame(
    Corte = etiqueta_corte,
    Modelo = nombre,
    RMSE_GWh = sqrt(mean(error^2)),
    MAE_GWh = mean(abs(error)),
    MAPE_pct = 100 * mean(abs(error / real)),
    Cobertura_95_pct = 100 * mean(real >= li & real <= ls),
    Meses_cubiertos = sum(real >= li & real <= ls),
    Total_meses = length(real),
    Ancho_promedio_IP95_GWh = mean(ls - li)
  )
}

metricas_dos_modelos <- function(datos, etiqueta_corte) {
  rbind(
    metricas_backtest(datos, "M5_pulso", "M5_GWh", "M5_LI95",
                      "M5_LS95", etiqueta_corte),
    metricas_backtest(datos, "Reg_12_pulso", "Reg_GWh", "Reg_LI95",
                      "Reg_LS95", etiqueta_corte)
  )
}

metricas_por_corte <- do.call(rbind, lapply(resultados_por_corte, function(df) {
  metricas_dos_modelos(df, as.character(df$corte[1]))
}))
row.names(metricas_por_corte) <- NULL

# RMSE global: raiz del promedio de TODOS los errores al cuadrado.
# No se promedian los tres RMSE individuales.
metricas_globales <- metricas_dos_modelos(predicciones_backtest, "Global_72_meses")

cat("\n--- METRICAS POR CORTE (24 MESES) ---\n")
print(metricas_por_corte, row.names = FALSE)
cat("\n--- METRICAS GLOBALES (72 PRONOSTICOS) ---\n")
print(metricas_globales, row.names = FALSE)

# 6. Grafico opcional: valores reales y dos pronosticos en cada corte.
par_anterior_backtest <- par(mfrow = c(3, 1), mar = c(3.5, 4.5, 3, 1))
for (df in resultados_por_corte) {
  plot(df$fecha, df$Real_GWh, type = "l", col = "black", lwd = 2,
       ylim = range(df$Real_GWh, df$M5_GWh, df$Reg_GWh),
       main = paste("Backtesting: corte diciembre", df$corte[1]),
       xlab = "Fecha", ylab = "GWh")
  lines(df$fecha, df$M5_GWh, col = "blue", lwd = 2, lty = 2)
  lines(df$fecha, df$Reg_GWh, col = "red", lwd = 2, lty = 2)
  legend("topleft", legend = c("Real", "M5 con pulso", "Regresion con pulso"),
         col = c("black", "blue", "red"), lty = c(1, 2, 2),
         lwd = 2, bty = "n", cex = 0.8)
}
par(par_anterior_backtest)
#M5 presentó menor RMSE en los tres cortes (165.84 vs. 243.37 GWh global),
# por lo que se selecciona el SARIMA M5 con pulso.

#PREDICCIÓN
h <- 24L  # Enero de 2024 a diciembre de 2025
#regresores futuros
datos_reg_futuro <- data.frame(
  tendencia = seq.int(length(entreno_log) + 1L, length.out = h),
  mes = factor(as.integer(cycle(validacion)), levels = 1:12)
)

X_reg_futuro <- model.matrix(
  ~ tendencia + mes, data = datos_reg_futuro
)[, -1, drop = FALSE]

#dejamos el pulso en 0 para el futuro, pues es un evento puntual del pasado
pulso_futuro <- matrix(
  0L, nrow = h, ncol = 1,
  dimnames = list(NULL, "marzo_2010")
)
X_reg_futuro_pulso <- cbind(X_reg_futuro, pulso_futuro)

#verificamos que las columnas futuras coincidan con las del ajuste
stopifnot(
  identical(colnames(X_reg_futuro), colnames(X_reg)),
  identical(
    colnames(X_reg_futuro_pulso),
    colnames(cbind(X_reg, pulso))
  )
)
#Pronostico de los proximos 24 meses 
pron_m5_log <- forecast::forecast(
  modelo_5_pulso, h = h, xreg = pulso_futuro, level = 95
)
pron_reg_log <- forecast::forecast(
  modelo_reg_12_pulso, h = h,
  xreg = X_reg_futuro_pulso, level = 95
)

#regresamos de log(GWH) a GWH
convertir_a_gwh <- function(pronostico_log) {
  mu <- as.numeric(pronostico_log$mean)
  li_log <- as.numeric(pronostico_log$lower[, 1])
  ls_log <- as.numeric(pronostico_log$upper[, 1])
  se_log <- (ls_log - li_log) / (2 * qnorm(0.975))
  
  data.frame(
    pronostico_GWh = exp(mu + 0.5 * se_log^2),
    LI_95_GWh = exp(li_log),
    LS_95_GWh = exp(ls_log)
  )
}

pron_m5 <- convertir_a_gwh(pron_m5_log)
pron_reg <- convertir_a_gwh(pron_reg_log)
real_GWh <- as.numeric(validacion)


#metricas
evaluar_validacion <- function(nombre, pron, real) {
  error <- real - pron$pronostico_GWh
  cubierto <- real >= pron$LI_95_GWh & real <= pron$LS_95_GWh
  
  data.frame(
    Modelo = nombre,
    RMSE_GWh = sqrt(mean(error^2)),
    MAE_GWh = mean(abs(error)),
    MAPE_pct = 100 * mean(abs(error / real)),
    Cobertura_95_pct = 100 * mean(cubierto),
    Meses_cubiertos = sum(cubierto),
    Total_meses = length(real),
    Ancho_promedio_IP95_GWh = mean(pron$LS_95_GWh - pron$LI_95_GWh)
  )
}

metricas_validacion <- rbind(
  evaluar_validacion("M5_pulso", pron_m5, real_GWh),
  evaluar_validacion("Reg_12_pulso", pron_reg, real_GWh)
)
print(metricas_validacion, row.names = FALSE)

#guardamos los datos
fechas_validacion <- seq.Date(
  from = as.Date("2024-01-01"), by = "month", length.out = h
)

predicciones_validacion <- data.frame(
  Mes = format(fechas_validacion, "%Y-%m"),
  Real_GWh = real_GWh,
  M5_pronostico_GWh = pron_m5$pronostico_GWh,
  M5_LI95_GWh = pron_m5$LI_95_GWh,
  M5_LS95_GWh = pron_m5$LS_95_GWh,
  Reg12_pronostico_GWh = pron_reg$pronostico_GWh,
  Reg12_LI95_GWh = pron_reg$LI_95_GWh,
  Reg12_LS95_GWh = pron_reg$LS_95_GWh
)
print(predicciones_validacion)



#GRAFICO FINAL
library(ggplot2)

datos_grafico <- predicciones_validacion
datos_grafico$Fecha <- as.Date(
  paste0(datos_grafico$Mes, "-01")
)

grafico_predicciones <- ggplot(datos_grafico, aes(x = Fecha)) +
  
  # Generacion electrica observada
  geom_line(
    aes(y = Real_GWh, color = "Datos reales"),
    linewidth = 1.1
  ) +
  
  # Pronostico SARIMA M5 con pulso
  geom_line(
    aes(y = M5_pronostico_GWh, color = "SARIMA M5"),
    linewidth = 1,
    linetype = "dashed"
  ) +
  
  # Pronostico regresion con errores ARMA(1,2)
  geom_line(
    aes(y = Reg12_pronostico_GWh, color = "Regresion ARMA(1,2)"),
    linewidth = 1,
    linetype = "dashed"
  ) +
  
  scale_color_manual(
    values = c(
      "Datos reales" = "black",
      "SARIMA M5" = "#2878B5",
      "Regresion ARMA(1,2)" = "#D85A45"
    )
  ) +
  
  scale_x_date(
    date_breaks = "3 months",
    date_labels = "%b %Y"
  ) +
  
  labs(
    title = "Generacion electrica: valores reales y pronosticados",
    subtitle = "Validacion: enero 2024 - diciembre 2025",
    x = "Fecha",
    y = "Generacion electrica (GWh)",
    color = "Serie"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(face = "bold")
  )

print(grafico_predicciones)

# GRÁFICO DE VALIDACIÓN: M5 CON PULSO ---------------------------------------
grafico_m5 <- ggplot(datos_grafico, aes(x = Fecha)) +
  geom_ribbon(aes(ymin = M5_LI95_GWh, ymax = M5_LS95_GWh), fill = "#DBCBE4") +
  geom_line(aes(y = M5_pronostico_GWh, colour = "Pronóstico M5"),
            linewidth = 1, linetype = "dashed") +
  geom_line(aes(y = Real_GWh, colour = "Observado"), linewidth = 1) +
  geom_point(aes(y = Real_GWh), colour = "#192E40", size = 1.6) +
  scale_colour_manual(
    name = NULL,
    values = c("Observado" = "#192E40", "Pronóstico M5" = "#75296A")
  ) +
  scale_x_date(
    breaks = as.Date(c("2024-01-01", "2024-07-01", "2025-01-01",
                       "2025-07-01", "2025-12-01")),
    labels = c("Ene 2024", "Jul 2024", "Ene 2025", "Jul 2025", "Dic 2025"),
    expand = expansion(mult = c(0.05, 0.06))
  ) +
  labs(x = NULL, y = "Generación (GWh)",
       caption = "Banda sombreada: intervalo de predicción del 95 %") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top", legend.margin = margin(0, 0, 0, 0),
        panel.grid.minor = element_blank())

print(grafico_m5)
ggsave("validacion_M5.pdf", grafico_m5, width = 8.5, height = 3.25,
       device = grDevices::cairo_pdf)
ggsave("validacion_M5.png", grafico_m5, width = 8.5, height = 3.25, dpi = 155)
