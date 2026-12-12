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
