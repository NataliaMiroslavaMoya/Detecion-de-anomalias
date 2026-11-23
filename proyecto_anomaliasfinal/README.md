# Detección de anomalías en el mercado laboral de Bolivia

Proyecto en R que aplica **GMM, LOF y distancia de Mahalanobis robusta (MCD)** a la base Persona de la
Encuesta de Hogares (INE), con un consenso entre métodos.

## Estructura
```
data/persona.csv                          <- base original del INE (colocarla aquí)
R/proyecto_anomalias_bolivia.R            <- script completo (preprocesamiento, EDA, GMM, LOF, MCD, comparación, interpretación)
output/figuras/                           <- 31 gráficos PNG
output/tablas/                            <- 26 tablas CSV (incluye bitacora_limpieza.csv)
output/bitacora_ejecucion.txt             <- bitácora con hora de cada paso
output/resultados_anomalias.csv           <- una fila por persona: puntajes, marcas y consenso
dashboard/app.R                           <- dashboard Shiny de la versión anterior (opcional)
```

## Cómo ejecutarlo
1. Abrir la carpeta del proyecto en RStudio (o `setwd()` a esa carpeta).
2. Copiar `persona.csv` a `data/`.
3. `source("R/proyecto_anomalias_bolivia.R")`  (tarda de 2 a 6 minutos; casi todo es el GMM)

El script instala los paquetes que falten: readr, dplyr, tidyr, ggplot2, scales, patchwork, mclust, dbscan,
robustbase y MASS. Si los acentos se ven mal, abrir el archivo con codificación UTF-8.

## Resultados principales (semilla 2026)
- 16,707 personas ocupadas con ingreso laboral (de 39,497 en la base original).
- GMM: modelo VEV con 9 componentes (BIC = -163,255).
- 328 anomalías de consenso (1.96 %); 110 marcadas por los tres métodos.
- Más frecuentes en el área rural (4.15 %) que en la urbana (1.36 %).
