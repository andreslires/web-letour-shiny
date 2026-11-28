# TDF Analytics

[![R](https://img.shields.io/badge/R-4.x-276DC3?style=flat&logo=r&logoColor=white)](https://www.r-project.org/)
[![Shiny](https://img.shields.io/badge/Shiny-Web_App-75AADB?style=flat&logo=rstudioide&logoColor=white)](https://shiny.posit.co/)
[![ggplot2](https://img.shields.io/badge/ggplot2-Visualización-1F65B7?style=flat)](https://ggplot2.tidyverse.org/)
[![Plotly](https://img.shields.io/badge/Plotly-Interactive-3F4F75?style=flat&logo=plotly&logoColor=white)](https://plotly.com/r/)
[![Posit Connect Cloud](https://img.shields.io/badge/Deploy-Posit_Connect_Cloud-447099?style=flat&logo=posit&logoColor=white)](https://connect.posit.cloud/)

Aplicación web en **R Shiny** para explorar y analizar la **historia del Tour de Francia (1903-2026)**: 113 ediciones, más de 3.600 ciclistas y 2.400 etapas, con resúmenes numéricos, gráficos interactivos y un modelo de regresión.

> **Demo online:** [https://andreslires-tdf-analytics.share.connect.posit.cloud/](https://andreslires-tdf-analytics.share.connect.posit.cloud/)

---

## La idea

Más de un siglo de Tour da para muchas preguntas: cómo han cambiado las distancias y el número de etapas, cuántos ciclistas llegaban a París en cada época o quién domina los palmarés. La aplicación permite explorarlas por periodos y responde con datos a una pregunta concreta: **¿es el Tour cada vez más rápido?**

La respuesta es sí: desde la Segunda Guerra Mundial, la velocidad media del ganador ha subido unos **1,2 km/h por década** (R² = 0,80; p < 0,001), aunque cada vez lo hace más despacio.

---

## Pestañas

| Pestaña | Descripción |
|---|---|
| **Inicio** | Cifras globales del conjunto de datos y rankings históricos: más títulos, más victorias de etapa, más días de maillot amarillo y ciudades más repetidas. |
| **Resumen** | Mínimo, media, máximo y desviación típica de las variables de cada edición, para el periodo elegido, con la opción de agrupar por décadas. |
| **Análisis gráfico** | Evolución de cada variable a lo largo de la historia (con las guerras mundiales marcadas), relación entre dos variables coloreada por época y distribución en histograma o diagrama de cajas. |
| **Análisis estadístico** | Regresión lineal de la velocidad media del ganador frente al año: cambio por década, R², p-valor, intervalo de confianza y predicción para un año a elegir. |
| **Ciclistas** | Buscador con todos los ciclistas clasificados: ficha, puesto en la general y victorias de etapa por año e historial de participaciones. |
| **Datos** | Vista previa y descarga en CSV de los datos de corredores, etapas o ediciones para el periodo elegido. |

---

## Tecnologías

* **Aplicación:** [Shiny](https://shiny.posit.co/) con `navbarPage`, expresiones reactivas y búsqueda de ciclistas desde el servidor.
* **Datos:** [dplyr](https://dplyr.tidyverse.org/) para la limpieza, los resúmenes por edición y los filtros.
* **Visualización:** [ggplot2](https://ggplot2.tidyverse.org/) y [plotly](https://plotly.com/r/) (`ggplotly()`) para los gráficos interactivos.
* **Modelo:** regresión lineal simple con `lm()` y `predict()`.
* **Diseño:** hoja de estilo propia (`www/estilo.css`) con la paleta del Tour y las fuentes Barlow Condensed e Inter.
* **Despliegue:** [Posit Connect Cloud](https://connect.posit.cloud/).

---

## Datos

Los datos proceden de [LeTourDataSet](https://github.com/thomascamminady/LeTourDataSet), de Thomas Camminady, publicados bajo licencia MIT (Copyright (c) 2023 Thomas Camminady). Los ficheros de `app_letour/data/` son versiones limpias de `TDF_Riders_History.csv` y `TDF_Stages_History.csv`:

- Nombres de los ciclistas normalizados (mayúsculas, sin tildes y sin el equipo entre paréntesis) para poder cruzar los dos ficheros.
- 1930: corregido un ciclista duplicado (el dorsal 18 era José Trueba, no Vicente Trueba).
- 2022: eliminadas las filas repetidas y de traslado de la etapa 1 (21 etapas en total).

El fichero de corredores solo incluye a los ciclistas que terminaron cada edición. Los Tours de 1999 a 2005 no tienen ganador (resultados anulados) y los de 1905 a 1912 se decidieron por puntos, por lo que no tienen velocidad ni margen.

---

## Estructura del proyecto

```
app_letour/
├── app.R              # Aplicación (datos, interfaz y servidor)
├── data/
│   ├── TDF_Riders.csv # Resultados de los corredores por edición
│   └── TDF_Stages.csv # Etapas: recorrido, ganador y maillot amarillo
└── www/
    └── estilo.css     # Hoja de estilo
```

---

## Puesta en marcha en local

```r
# 1. Clonar el repositorio (o descargarlo como .zip)
#    git clone https://github.com/andreslires/web-letour-shiny.git

# 2. Instalar los paquetes
install.packages(c("shiny", "dplyr", "ggplot2", "plotly"))

# 3. Ejecutar la aplicación desde la carpeta del repositorio
shiny::runApp("app_letour")
```

---

Proyecto de la asignatura *Análisis Exploratorio de Datos* del Máster en Técnicas Estadísticas (curso 2026/2027).
