# 🇧🇴 Detección de Anomalías en el Mercado Laboral de Bolivia

### Aplicación de GMM, LOF y Distancia de Mahalanobis Robusta (MCD) sobre la Encuesta de Hogares del INE

<p align="center">
  <strong>Un proyecto de análisis de datos y aprendizaje automático no supervisado para identificar patrones laborales atípicos en Bolivia.</strong>
</p>
LINK DEL DASHBOARD:   https://detecion-de-anomalias.onrender.com/ 
---

## 📌 Descripción del proyecto

Este proyecto tiene como finalidad identificar y analizar registros laborales que presentan comportamientos diferentes al patrón general de los trabajadores en Bolivia, utilizando técnicas de **detección de anomalías y aprendizaje automático no supervisado**.

Para su desarrollo se utiliza información de la **Encuesta de Hogares del Instituto Nacional de Estadística (INE)**, considerando variables relacionadas con las características personales y laborales de la población ocupada.

Se implementan y comparan tres métodos de detección de anomalías:

- **GMM (Gaussian Mixture Model):** identifica registros que presentan una baja probabilidad dentro de los perfiles estadísticos aprendidos.
- **LOF (Local Outlier Factor):** detecta registros que presentan una densidad local diferente a la de sus vecinos.
- **MCD (Minimum Covariance Determinant):** utiliza una estimación robusta de la covarianza y la distancia de Mahalanobis para identificar observaciones alejadas del comportamiento central.

Finalmente, los resultados se integran en un **dashboard interactivo desarrollado en R Shiny**, que permite explorar los datos, visualizar gráficos, comparar los algoritmos y analizar las características de los registros identificados.

## 🎯 Objetivos

### Objetivo general

Desarrollar un sistema de detección de anomalías en el mercado laboral de Bolivia mediante la aplicación y comparación de los algoritmos GMM, LOF y MCD, utilizando información de la Encuesta de Hogares del INE.

### Objetivos específicos

- Preparar y transformar los datos de la Encuesta de Hogares para su análisis.
- Identificar patrones y comportamientos atípicos en las características laborales.
- Aplicar tres métodos de detección de anomalías desde diferentes enfoques estadísticos.
- Comparar los resultados obtenidos mediante indicadores de similitud y coincidencia.
- Identificar características frecuentes entre los registros detectados.
- Presentar los resultados mediante un dashboard interactivo.

---

## 📊 Datos utilizados

**Fuente:** Encuesta de Hogares del Instituto Nacional de Estadística (INE) de Bolivia.

El conjunto de datos original contiene información de personas y características socioeconómicas. Para el análisis se realizaron procesos de selección, limpieza y transformación.

### Resumen del procesamiento

| Etapa | Registros |
|---|---:|
| Datos originales | 39.497 |
| Personas ocupadas | 19.479 |
| Personas ocupadas con ingreso laboral declarado | 16.709 |
| Registros con valores imposibles eliminados | 2 |
| **Datos finales para el análisis** | **16.707** |

### Variables utilizadas

| Variable | Descripción |
|---|---|
| Edad | Edad de la persona en años. |
| Años de estudio | Cantidad de años de educación alcanzados. |
| Ingreso laboral mensual | Ingreso mensual declarado por el trabajador. |
| Horas trabajadas | Cantidad de horas trabajadas semanalmente. |

### Preparación de los datos

Antes de aplicar los algoritmos se realizaron los siguientes procedimientos:

1. Selección de personas ocupadas.
2. Filtrado de registros con ingreso laboral declarado.
3. Eliminación de dos registros con valores imposibles.
4. Análisis exploratorio de las variables.
5. Transformación logarítmica del ingreso laboral para reducir su asimetría.
6. Estandarización de las variables mediante el método Z-score.

La estandarización permite que las variables se encuentren en escalas comparables, evitando que aquellas con valores numéricos más grandes dominen el análisis.

---

## 🧠 Metodología: algoritmos utilizados

El proyecto utiliza tres métodos que identifican anomalías desde perspectivas diferentes.

### 1. GMM — Gaussian Mixture Model

El Modelo de Mezclas Gaussianas representa los datos mediante una combinación de distribuciones gaussianas.

En este proyecto permite identificar diferentes perfiles laborales y calcular qué tan probable es que cada registro pertenezca al comportamiento aprendido por el modelo.

**Configuración utilizada:**
- Número de componentes: 9.
- Estructura de covarianza: VEV.
- Método de estimación: algoritmo EM.
- Indicador de anomalía: logaritmo negativo de la densidad estimada.

**Interpretación:** cuanto menor es la probabilidad de un registro dentro del modelo, mayor es su puntuación de anomalía.

### 2. LOF — Local Outlier Factor

LOF es un algoritmo que identifica anomalías comparando la densidad local de cada observación con la densidad de sus vecinos más cercanos.

A diferencia de GMM, no analiza únicamente qué tan extraño es un registro respecto al conjunto general, sino qué tan diferente es respecto a los registros que se encuentran cerca de él.

**Configuración utilizada:**
- Número de vecinos: 30.
- Evaluación de diferentes valores de vecinos para analizar la estabilidad.
- Indicador de anomalía: puntuación LOF.

**Interpretación:** un valor LOF elevado indica que el registro presenta una densidad local considerablemente menor que la de sus vecinos.

### 3. MCD — Minimum Covariance Determinant

MCD es un método estadístico robusto que estima el centro y la matriz de covarianza de los datos utilizando un subconjunto central de observaciones.

A partir de estas estimaciones se calcula la distancia de Mahalanobis robusta.

**Configuración utilizada:**
- Método: `covMcd()`.
- Parámetro alpha: 0.75.
- Indicador de anomalía: distancia de Mahalanobis robusta.

**Interpretación:** una distancia elevada indica que una observación se encuentra alejada del centro robusto considerando las relaciones entre las variables.

---

## 🔍 Comparación de los algoritmos

Los tres métodos se comparan utilizando un umbral común del 3%, con el propósito de analizar una cantidad equivalente de registros identificados por cada algoritmo.

| Método | Enfoque principal | Registros detectados |
|---|---|---:|
| GMM | Baja probabilidad estadística | 502 |
| LOF | Diferencia de densidad local | 502 |
| MCD | Distancia multivariada robusta | 502 |

La comparación también utiliza:

- **Índice de Jaccard:** mide la coincidencia entre los conjuntos de registros detectados.
- **Correlación de Spearman:** permite comparar el orden de las puntuaciones de anomalía.
- **Consenso:** identifica registros señalados por al menos dos de los tres métodos.

### Resultados de coincidencia

| Resultado | Cantidad |
|---|---:|
| Detectados por al menos dos métodos | 328 |
| Detectados por los tres métodos | 110 |
| Detectados por exactamente dos métodos | 218 |

El consenso permite dar mayor atención a los registros identificados por diferentes enfoques, sin asumir que todos ellos sean errores o casos incorrectos.

---

## 📈 Principales resultados

A partir de la aplicación de los algoritmos y el análisis de los registros identificados, se obtuvieron los siguientes resultados:

- Se analizaron **16.707 registros laborales**.
- Cada algoritmo identificó 502 registros utilizando el mismo umbral del 3%.
- Se encontraron **328 registros coincidentes en al menos dos métodos**.
- De los registros de consenso, 110 fueron identificados simultáneamente por los tres algoritmos.
- Los ingresos laborales muy bajos constituyeron la característica dominante entre los casos de consenso.
- Se observaron diferencias en las tasas de detección entre el área urbana y rural.
- GMM y MCD presentaron mayor similitud en sus resultados que las comparaciones que involucraron LOF.

Estos resultados permiten observar que los métodos pueden identificar diferentes tipos de comportamientos atípicos y que su combinación aporta una perspectiva más amplia.

**Importante:** una anomalía no necesariamente representa un error en los datos ni una situación irregular. Puede corresponder a una condición laboral poco frecuente que merece ser analizada.

---



### Secciones del dashboard

| Sección | Funcionalidad |
|---|---|
| Resumen | Presenta los principales indicadores del análisis. |
| Explorador | Permite explorar las variables y sus relaciones. |
| Métodos | Muestra y compara los resultados de GMM, LOF y MCD. |
| Datos | Permite consultar y filtrar los registros analizados. |
| Galería de figuras | Presenta las visualizaciones utilizadas en el estudio. |
| Acerca de | Explica el propósito y contexto del proyecto. |

El dashboard permite interpretar los resultados de manera visual, facilitando la comparación de los métodos y la identificación de patrones laborales atípicos.

---

## 🛠️ Tecnologías utilizadas

| Tecnología | Aplicación |
|---|---|
| R | Procesamiento y análisis estadístico. |
| R Shiny | Desarrollo del dashboard interactivo. |
| RStudio | Entorno de trabajo para el análisis. |
| GMM | Detección mediante modelos de mezclas gaussianas. |
| LOF | Detección mediante densidad local. |
| MCD | Estimación robusta y distancia de Mahalanobis. |
| ggplot2 | Elaboración de gráficos. |
| Plotly | Visualizaciones interactivas. |
| DT | Tablas interactivas. |
| dplyr / readr | Manipulación y lectura de datos. |

---

## ⚙️ Instalación y ejecución

Para ejecutar el dashboard localmente se necesita tener instalado **R**.

### 1. Clonar el repositorio

```bash
git clone URL_DE_TU_REPOSITORIO
```

### 2. Entrar a la carpeta del proyecto

```bash
cd proyecto_anomaliasfinal
```

### 3. Instalar las dependencias

Ejecutar en R:

```r
install.packages(c(
  "shiny",
  "bslib",
  "readr",
  "dplyr",
  "ggplot2",
  "plotly",
  "DT",
  "scales"
))
```

### 4. Verificar los archivos necesarios

El dashboard utiliza el archivo de resultados `resultados_anomalias.csv` y las figuras generadas durante el análisis.

Se debe mantener la estructura de carpetas y las rutas relativas utilizadas por la aplicación.

### 5. Ejecutar el dashboard

Desde la carpeta principal del proyecto, ejecutar en CMD:

```cmd
"C:\Program Files\R\R-4.6.2\bin\R.exe" -e "shiny::runApp('dashboard')"
```

También se puede abrir la carpeta `dashboard` desde RStudio y ejecutar el archivo `app.R`.

---

## 📁 Estructura general del proyecto

```text
proyecto_anomaliasfinal/
│
├── dashboard/
│   ├── app.R
│   └── resultados_anomalias.csv
│
├── output/
│   └── figuras/
│
├── README.md
│
└── Archivos de análisis y documentación
```

*La estructura es referencial. Los archivos adicionales de procesamiento, modelos y documentación deben conservar sus nombres y ubicaciones reales.*

---

## ⚠️ Consideraciones y limitaciones

- El análisis utiliza aprendizaje no supervisado, por lo que no existen etiquetas reales que permitan confirmar cuáles registros son verdaderas anomalías.
- Los métodos identifican comportamientos estadísticamente atípicos, no necesariamente errores.
- El umbral del 3% es una decisión metodológica para facilitar la comparación entre algoritmos.
- La selección de parámetros puede influir en los resultados.
- No se utilizaron ponderadores de expansión de la encuesta; por tanto, los resultados describen la muestra analizada y no deben interpretarse directamente como estimaciones representativas de toda la población ocupada de Bolivia.
- Las diferencias observadas son descriptivas y no demuestran relaciones de causa y efecto.

---

## 🎓 Conclusiones

La aplicación de GMM, LOF y MCD permitió estudiar el mercado laboral boliviano desde tres enfoques diferentes de detección de anomalías.

GMM permitió identificar registros con baja probabilidad dentro de los perfiles laborales aprendidos; LOF aportó una perspectiva basada en las diferencias de densidad local; mientras que MCD permitió analizar las observaciones mediante una estimación robusta de la estructura multivariada.

La comparación y el consenso entre los métodos permitieron identificar 328 registros señalados por al menos dos algoritmos.

Finalmente, el dashboard interactivo facilita la interpretación de los resultados y demuestra cómo las técnicas de aprendizaje automático no supervisado pueden utilizarse como herramientas de apoyo para el análisis exploratorio de información socioeconómica.

---

## 👩‍💻 Autora

**Natalia Miroslava Moya Choque**

Proyecto académico de análisis de datos y detección de anomalías.

**Universidad Mayor de San Andrés (UMSA)**  
Facultad de Ciencias Puras y Naturales  
Carrera de Informática

---

<p align="center">
  <strong>🇧🇴 Analizando patrones, identificando comportamientos atípicos y explorando el mercado laboral de Bolivia mediante ciencia de datos.</strong>
</p>
