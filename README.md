# Tour de Francia Analytics

Aplicación Shiny para explorar la historia del Tour de Francia masculino (1903–2026):
ediciones, ciclistas y etapas, con resúmenes numéricos, análisis gráfico y descarga de datos.

Trabajo de la asignatura *Análisis Exploratorio de Datos* (Máster en Técnicas Estadísticas).

## Ejecutar la aplicación

```r
install.packages(c("shiny", "dplyr"))
shiny::runApp("app_letour")
```

## Datos

Los datos proceden de [LeTourDataSet](https://github.com/thomascamminady/LeTourDataSet),
de Thomas Camminady, publicados bajo licencia MIT (Copyright (c) 2023 Thomas Camminady).
Los ficheros de `app_letour/data/` son versiones limpias de `TDF_Riders_History.csv` y
`TDF_Stages_History.csv`.
