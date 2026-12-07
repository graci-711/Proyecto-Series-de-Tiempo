# Modelamiento y pronóstico de la generación eléctrica en Chile

Proyecto académico de series de tiempo desarrollado en R, orientado al análisis de la generación eléctrica mensual en Chile y a la comparación de modelos estadísticos de pronóstico.

## Objetivo

Identificar un modelo de series de tiempo adecuado para pronosticar la generación eléctrica mensual a un horizonte de 24 meses, considerando la tendencia, la estacionalidad y el desempeño predictivo fuera de muestra.

## Datos

| Característica | Descripción |
| --- | --- |
| Fuente | Banco Central de Chile — Base de Datos Estadísticos |
| Variable | Generación eléctrica mensual (GWh) |
| Período | Enero de 2005 a diciembre de 2025 |
| Frecuencia | Mensual |
| Observaciones | 252 |
| Entrenamiento | Enero de 2005 a diciembre de 2023 (228 observaciones) |
| Validación | Enero de 2024 a diciembre de 2025 (24 observaciones) |

[Consultar serie original del Banco Central de Chile](https://si3.bcentral.cl/siete/ES/Siete/Cuadro/CAP_IND_SEC/MN_IND_SEC20/IS_ENE?idSerie=G034.GETO.FLU.CDEC.Z.0.M)

## Metodología

1. Análisis exploratorio de la serie y de sus patrones estacionales.
2. Transformación Box-Cox y análisis de la serie en escala logarítmica.
3. Identificación de tendencia y estacionalidad mediante ACF, PACF y periodograma.
4. Ajuste de modelos SARIMA con período estacional de 12 meses.
5. Comparación de modelos mediante AIC, diagnóstico de residuos y error absoluto medio (MAE) fuera de muestra.
6. Evaluación de pronósticos a 24 meses en la escala original.

## Modelos considerados

| Modelo | Especificación |
| --- | --- |
| M1 | SARIMA(0,1,1) × (1,0,0)₁₂ |
| M2 | SARIMA(0,1,1) × (1,0,1)₁₂ |
| M3 | SARIMA(0,1,1) × (0,1,1)₁₂ |

La selección preliminar consideró el tercer modelo debido a la proximidad del coeficiente autorregresivo estacional del segundo modelo a una raíz unitaria. Los resultados definitivos y las métricas de validación se incorporarán tras revisar la versión final del análisis.

## Herramientas

- R
- `forecast`
- `FinTS`
- `openxlsx`
- `tidyverse`

## Estado del repositorio

Documentación inicial. El código, las instrucciones de reproducción, las figuras y los resultados finales aún no están publicados.

Proyecto académico grupal del curso Series de Tiempo (EYP3907), segundo semestre de 2026.
