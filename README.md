# TDF Analytics

Aplicación Shiny para explorar la historia del Tour de Francia masculino (1903–2026):
ediciones, ciclistas y etapas, con resúmenes numéricos, análisis gráfico (ggplot2 y plotly),
un análisis estadístico (regresión lineal: ¿es el Tour cada vez más rápido?) y descarga de datos.

Trabajo de la asignatura *Análisis Exploratorio de Datos* (Máster en Técnicas Estadísticas).

## Ejecutar la aplicación

```r
install.packages(c("shiny", "dplyr", "ggplot2", "plotly"))
shiny::runApp("app_letour")
```

## Datos

Los datos proceden de [LeTourDataSet](https://github.com/thomascamminady/LeTourDataSet),
de Thomas Camminady, publicados bajo licencia MIT (Copyright (c) 2023 Thomas Camminady).
Los ficheros de `app_letour/data/` son versiones limpias de `TDF_Riders_History.csv` y
`TDF_Stages_History.csv`. Cambios respecto a los originales:

- Nombres de los ciclistas normalizados (mayúsculas, sin tildes y sin el equipo entre
  paréntesis) para que coincidan entre los dos ficheros.
- 1930: corregido un ciclista duplicado (el dorsal 18 era José Trueba, no Vicente Trueba).
- 2022: eliminadas las filas repetidas y de traslado de la etapa 1 (21 etapas en total).
