library(shiny)
library(dplyr)

# Fuera del server ----------------------------------------------------------------------------------------

# Cargar y preparar los datos
resultados_corredores <- read.csv("data/TDF_Riders.csv") %>%
  select(Edicion = Year, 
         Nombre = Rider, 
         Equipo = Team, 
         PuestoFinal = Rank, 
         DistanciaTotalEdicion = Distance..km., 
         NumeroEtapas = Number.of.stages, 
         TipoResultado = ResultType,
         TiempoTotalSegundos = TotalSeconds, 
         DiferenciaSegundos = GapSeconds)

detalle_etapas <- read.csv("data/TDF_Stages.csv") %>%
  select(Edicion = Year, 
         DistanciaTotalEdicion = TotalTDFDistance, 
         NumeroEtapa = Stages,
         CiudadSalida = Start, 
         CiudadLlegada = End, 
         GanadorEtapa = Winner.of.stage,
         MaillotAmarillo = Yellow.Jersey)

# Cifras globales
n_ediciones <- length(unique(resultados_corredores$Edicion))
n_ciclistas_unicos <- length(unique(resultados_corredores$Nombre))
n_etapas <- nrow(detalle_etapas)
n_resultados <- nrow(resultados_corredores)

# Tabla de resumen por ediciones
resumen_ediciones <- resultados_corredores %>%
  group_by(Edicion) %>%
  summarise(DistanciaTotalEdicion = min(DistanciaTotalEdicion),
            NumeroEtapas = min(NumeroEtapas),
            NumeroParticipantes = ifelse(n() < 10, NA, n()),
            NumeroEquipos = ifelse(n() < 10, NA, length(unique(Equipo))),
            TipoResultado = min(TipoResultado),
            TiempoGanadorSegundos = if (any(PuestoFinal == 1)) 
                                      {TiempoTotalSegundos[which(PuestoFinal == 1)[1]]} 
                                    else if (any(PuestoFinal == 2)) 
                                      {i <- which(PuestoFinal == 2)[1] 
                                      TiempoTotalSegundos[i] - DiferenciaSegundos[i]} 
                                    else 
                                      {NA},
            MargenGanadorSegundos = if (any(PuestoFinal == 2)) 
                                      {DiferenciaSegundos[which(PuestoFinal == 2)[1]]} 
                                    else 
                                      {NA}) %>%
  ungroup() %>%
  mutate(VelocidadMediaGanador = ifelse(
         TipoResultado == "time" & TiempoGanadorSegundos > 0,
         DistanciaTotalEdicion / (TiempoGanadorSegundos / 3600),
         NA),
         MargenGanadorMinutos = ifelse(TipoResultado == "time",
         MargenGanadorSegundos / 60,
         NA))

# Etapas ganadas por ciclista
etapas_por_ciclista <- detalle_etapas %>%
  filter(!is.na(GanadorEtapa)) %>%
  group_by(GanadorEtapa) %>%
  summarise(EtapasGanadas = n())

# Variables para los selectInput
variables_resumen <- c("Distancia total (km)" = "DistanciaTotalEdicion",
                       "Número de etapas" = "NumeroEtapas",
                       "Participantes" = "NumeroParticipantes",
                       "Velocidad media del ganador (km/h)" = "VelocidadMediaGanador",
                       "Margen del ganador (h:mm:ss)" = "MargenGanadorMinutos",
                       "Número de equipos" = "NumeroEquipos")

variables_tendencia <- c("Participación" = "NumeroParticipantes",
                         "Velocidad media del ganador (km/h)" = "VelocidadMediaGanador",
                         "Distancia total (km)" = "DistanciaTotalEdicion",
                         "Número de etapas" = "NumeroEtapas",
                         "Margen del ganador (min)" = "MargenGanadorMinutos"
)

# Rango de ediciones para los sliders
rango_ediciones <- range(resumen_ediciones$Edicion)

# Función para formatear los tiempos
formatear_hms <- function(segundos) 
                  {segundos <- round(segundos)
                    ifelse(is.na(segundos),
                      NA,
                      sprintf("%02d:%02d:%02d", segundos %/% 3600,(segundos %% 3600) %/% 60,segundos %% 60))}


# Interfaz ---------------------------------------------------------------------------------------------------------

ui <- navbarPage(
  title = "Tour de Francia Analytics",

  # Pestaña Inicio
  tabPanel(
    "Inicio",
    h2("Análisis histórico del Tour de Francia"),
    p("Exploramos las ediciones, ciclistas y etapas del Tour de Francia a través de sus datos históricos."),

    fluidRow(column(3, h4("Ediciones"), h3(n_ediciones)),
             column(3, h4("Ciclistas únicos"), h3(n_ciclistas_unicos)),
             column(3, h4("Etapas"), h3(n_etapas)),
             column(3, h4("Resultados"), h3(n_resultados))),

    fluidRow(column(6, h4("Más títulos de la general"), plotOutput("ini_general_plot", height = "250px")),
             column(6, h4("Más victorias de etapa"), plotOutput("ini_etapas_plot", height = "250px"))),

    fluidRow(column(6, h4("Más días con el maillot amarillo"), tableOutput("ini_amarillo")),
             column(6, h4("Ciudades más frecuentes de salida o llegada"), tableOutput("ini_ciudades")))),

  # Pestaña Ciclistas
  tabPanel(
    "Ciclistas",
    h3("Estadísticas de ciclistas en el Tour de Francia"),
    sidebarLayout(
      sidebarPanel(
        selectInput(inputId = "cor_nombre",
                    label = "Ciclista",
                    choices = unique(resultados_corredores$Nombre),
                    selected = "TADEJ POGACAR"),
        helpText("Selecciona un ciclista para ver su ficha y sus participaciones.")),

      mainPanel(
        h4("Ficha del ciclista"),

        fluidRow(column(3, h4("Participaciones"), h3(textOutput("cor_participaciones"))),
                 column(3, h4("Victorias de la general"), h3(textOutput("cor_victorias"))),
                 column(3, h4("Podios"), h3(textOutput("cor_podios"))),
                 column(3, h4("Etapas ganadas"), h3(textOutput("cor_etapas_ganadas")))),

        fluidRow(column(6, h4("Puesto en la general"), plotOutput("cor_puesto")),
                 column(6, h4("Victorias de etapa por año"), plotOutput("cor_victorias_anio"))),

        h4("Historial de participaciones"),
        tableOutput("cor_tabla")
      )
    )
  ),

  # Pestaña Resumen
  tabPanel(
    "Resumen",
    h3("Resúmenes numéricos"),

    sidebarLayout(
      sidebarPanel(
        sliderInput(inputId = "res_anos",
                    label = "Rango de ediciones",
                    min = rango_ediciones[1],
                    max = rango_ediciones[2],
                    value = rango_ediciones,
                    step = 1,
                    sep = ""),
        selectInput(inputId = "res_var",
                    label = "Variable",
                    choices = variables_resumen,
                    selected = "DistanciaTotalEdicion"),
        radioButtons(inputId = "res_grupo",
                     label = "Agrupar ediciones",
                     choices = c("Sin agrupar", "Por década"),
                     selected = "Sin agrupar"),
        helpText("Selecciona el rango de ediciones y la variable que deseas analizar. Elige 'Por década' para ver además la media de cada década.")
      ),

      mainPanel(
        h4("Resumen por ediciones"),
        textOutput("res_texto"),

        fluidRow(column(3, h4("Mínimo"), h3(textOutput("res_minimo"))),
                 column(3, h4("Media"), h3(textOutput("res_media"))),
                 column(3, h4("Máximo"), h3(textOutput("res_maximo"))),
                 column(3, h4("Desviación típica"), h3(textOutput("res_desviacion")))),

        uiOutput("res_titulo_decadas"),
        tableOutput("res_tabla_decadas")
      )
    )
  ),

  # Pestaña Análisis gráfico
  tabPanel(
    "Análisis gráfico",
    h3("Análisis gráfico"),
    p("Visualizamos la evolución histórica del Tour de Francia por edición: cómo cambian sus variables con el tiempo, cómo se relacionan entre sí y cómo se distribuyen."),

    fluidRow(column(12, h4("1. Tendencias"))),
    fluidRow(column(4, wellPanel(sliderInput(inputId = "graf_anios",
                                             label = "Rango de ediciones",
                                             min = rango_ediciones[1],
                                             max = rango_ediciones[2],
                                             value = rango_ediciones,
                                             step = 1,
                                             sep = ""),
                                 selectInput(inputId = "graf_tend_var",
                                             label = "Gráfico de tendencia",
                                             choices = variables_tendencia),
                                 helpText("El rango de ediciones afecta a todos los gráficos de esta pestaña."))),
             column(8, plotOutput("graf_tendencia"))),

    fluidRow(column(12, h4("2. Explorador"))),
    fluidRow(column(4, wellPanel(selectInput(inputId = "graf_expl_x",
                                             label = "Variable X",
                                             choices = variables_resumen,
                                             selected = "DistanciaTotalEdicion"),
                                 selectInput(inputId = "graf_expl_y",
                                             label = "Variable Y",
                                             choices = variables_resumen,
                                             selected = "VelocidadMediaGanador"),
                                 checkboxInput(inputId = "graf_linea",
                                               label = "Añadir línea de tendencia",
                                               value = TRUE),
                                 helpText("Selecciona dos variables para ver su relación."))),
             column(8,plotOutput("graf_explorador"))),

    fluidRow(column(12, h4("3. Distribución"))),
    fluidRow(column(4, wellPanel(selectInput(inputId = "graf_dist_var", 
                                             label = "Variable",
                                             choices = variables_resumen,
                                             selected = "NumeroParticipantes"),
                                 helpText("Selecciona la variable que quieres distribuir."))),
             column(8, plotOutput("graf_distribucion")))
  ),

  tabPanel(
    "Análisis estadístico",
    h3("Análisis estadístico"),
    p("Pendiente de completar: regresión, clustering y análisis multivariante.")
  ),

  tabPanel(
    "Datos",
    h3("Descarga de datos"),
    sidebarLayout(
      sidebarPanel(
        radioButtons(inputId = "dat_conjunto",
                     label = "Conjunto de datos",
                     choices = c("Corredores", "Etapas", "Ediciones"),
                     selected = "Corredores"),
        sliderInput(inputId = "dat_anios",
                    label = "Rango de ediciones",
                    min = rango_ediciones[1],
                    max = rango_ediciones[2],
                    value = rango_ediciones,
                    step = 1,
                    sep = ""),
        numericInput(inputId = "dat_filas",
                     label = "Filas en la vista previa",
                     value = 10,
                     min = 1,
                     max = 50),
        downloadButton(outputId = "dat_descarga",
                       label = "Descargar CSV"),
        helpText("Elige el conjunto y el rango de ediciones. El número de filas solo afecta a la vista previa: el fichero descargado contiene todas las filas filtradas.")),

      mainPanel(
        fluidRow(column(6, h4("Filas"), h3(textOutput("dat_filas_total"))),
                 column(6, h4("Ediciones"), h3(textOutput("dat_ediciones")))),
        tableOutput("dat_tabla"))
    )
  )
)


# Server -------------------------------------------------------------

server <- function(input, output, session) {

  # Inicio
  output$ini_general_plot <- renderPlot({
    d <- resultados_corredores %>%
         filter(PuestoFinal == 1) %>%
         group_by(Ciclista = Nombre) %>%
         summarise(Títulos = n()) %>%
         arrange(desc(Títulos), Ciclista) %>%
         head(5)

    par(mar = c(3, 8, 2, 1))
    barplot(rev(d$Títulos),
            names.arg = rev(d$Ciclista),
            horiz = TRUE,
            las = 1,
            col = "steelblue",
            xlab = "Títulos")
  })

  output$ini_etapas_plot <- renderPlot({
    d <- etapas_por_ciclista %>%
         rename(Ciclista = GanadorEtapa, EtapasGanadas = EtapasGanadas) %>%
         arrange(desc(EtapasGanadas), Ciclista) %>%
         head(5)

    par(mar = c(3, 8, 2, 1))
    barplot(rev(d$EtapasGanadas),
            names.arg = rev(d$Ciclista),
            horiz = TRUE,
            las = 1,
            col = "steelblue",
            xlab = "Etapas ganadas")
  })

  output$ini_amarillo <- renderTable({
    detalle_etapas %>%
      filter(!is.na(MaillotAmarillo) & MaillotAmarillo != "") %>%
      group_by(Ciclista = MaillotAmarillo) %>%
      summarise(`Días de líder` = n()) %>%
      arrange(desc(`Días de líder`), Ciclista) %>%
      head(5)
  }, striped = FALSE, hover = FALSE, bordered = FALSE, spacing = "s", digits = 0)

  output$ini_ciudades <- renderTable({
    ts <- table(detalle_etapas$CiudadSalida[detalle_etapas$CiudadSalida != "" & !is.na(detalle_etapas$CiudadSalida)])
    tl <- table(detalle_etapas$CiudadLlegada[detalle_etapas$CiudadLlegada != "" & !is.na(detalle_etapas$CiudadLlegada)])
    ciudades <- unique(c(names(ts), names(tl)))

    data.frame(Ciudad = as.character(ciudades),
               Salidas = as.integer(ts[ciudades]),
               Llegadas = as.integer(tl[ciudades]),
               stringsAsFactors = FALSE) %>%
      mutate(Salidas = as.integer(ifelse(is.na(Salidas), 0, Salidas)),
             Llegadas = as.integer(ifelse(is.na(Llegadas), 0, Llegadas)),
             Total = Salidas + Llegadas) %>%
      arrange(desc(Total), Ciudad) %>%
      head(5)
  }, striped = FALSE, hover = FALSE, bordered = FALSE, spacing = "s", digits = 0)

  datos_resumen <- reactive({
    req(input$res_anos)
    resumen_ediciones %>%
      filter(Edicion >= input$res_anos[1],
             Edicion <= input$res_anos[2])
  })

  output$res_texto <- renderText({
    d <- datos_resumen()

    if (nrow(d) == 0) 
    {"No hay ediciones en el rango seleccionado."} 
    else 
    {nombre_variable <- names(variables_resumen)[variables_resumen == input$res_var]
     paste0("Estudiamos la variable ", nombre_variable, " en ", nrow(d), " ediciones entre ", 
           min(d$Edicion), " y ", max(d$Edicion), ".")}
  })

  valores_resumen <- reactive({
    d <- datos_resumen()
    x <- d[[input$res_var]]
    x <- x[!is.na(x)]

    if (length(x) == 0) 
     {valores <- rep("-", 4)} 
    else
     {valores <- c(min(x), mean(x), max(x), sd(x))

      if (input$res_var == "MargenGanadorMinutos") 
       {valores <- formatear_hms(valores * 60)} 
      else 
       {valores <- round(valores, 2)}}

    valores
  })

  output$res_minimo <- renderText({
    valores_resumen()[1]
  })

  output$res_media <- renderText({
    valores_resumen()[2]
  })

  output$res_maximo <- renderText({
    valores_resumen()[3]
  })

  output$res_desviacion <- renderText({
    valores_resumen()[4]
  })

  output$res_titulo_decadas <- renderUI({
    if (input$res_grupo == "Sin agrupar") 
     {NULL} 
    else 
     {h4("Media por década")}
  })

  output$res_tabla_decadas <- renderTable({
    if (input$res_grupo == "Sin agrupar") 
     {NULL} 
    else
     {d <- datos_resumen()
      d$Valor <- d[[input$res_var]]

      tabla <- d %>%
        mutate(Decada = paste0(floor(Edicion / 10) * 10, "s")) %>%
        group_by(Decada) %>%
        summarise(Ediciones = n(),
                  Media = mean(Valor, na.rm = TRUE))

      if (input$res_var == "MargenGanadorMinutos") 
       {tabla <- tabla %>% mutate(Media = formatear_hms(Media * 60))} 
      else 
       {tabla <- tabla %>% mutate(Media = round(Media, 2))}

      tabla}
  }, striped = FALSE, hover = FALSE, bordered = FALSE, spacing = "s")

  # Ciclistas
  datos_ciclista <- reactive({
    resultados_corredores %>%
      filter(Nombre == input$cor_nombre) %>%
      arrange(Edicion)
  })

  stats_ciclista <- reactive({
    d <- datos_ciclista()
    nombre_ciclista <- d$Nombre[1]

    data.frame(Participaciones = nrow(d),
              VictoriasGeneral = sum(d$PuestoFinal == 1),
              Podios = sum(d$PuestoFinal <= 3),
              EtapasGanadas = sum(etapas_por_ciclista$EtapasGanadas[etapas_por_ciclista$GanadorEtapa == nombre_ciclista]))
  })

  # Análisis gráfico
  datos_graf <- reactive({
    req(input$graf_anios)
    d <- resumen_ediciones
    d[d$Edicion >= input$graf_anios[1] & d$Edicion <= input$graf_anios[2], ]
  })

  output$graf_tendencia <- renderPlot({
    variable <- input$graf_tend_var

    d <- datos_graf()
    d <- d[!is.na(d[[variable]]), ]
    etiqueta <- names(variables_tendencia)[variables_tendencia == variable]

    plot(d$Edicion,
         d[[variable]],
         type = "b",
         pch = 19,
         xlab = "Edición",
         ylab = etiqueta,
         main = etiqueta)
  })

  output$graf_explorador <- renderPlot({
    variable_x <- input$graf_expl_x
    variable_y <- input$graf_expl_y

    d <- datos_graf()
    d <- d[!is.na(d[[variable_x]]) & !is.na(d[[variable_y]]), ]

    etiqueta_x <- names(variables_resumen)[variables_resumen == variable_x]
    etiqueta_y <- names(variables_resumen)[variables_resumen == variable_y]

    plot(d[[variable_x]],
         d[[variable_y]],
         pch = 19,
         col = "steelblue",
         xlab = etiqueta_x,
         ylab = etiqueta_y)

    if (isTRUE(input$graf_linea) && nrow(d) >= 3 && sd(d[[variable_x]]) > 0) 
      {abline(lm(d[[variable_y]] ~ d[[variable_x]]), col = "red", lwd = 2, lty = 2)}
  })

  output$graf_distribucion <- renderPlot({
    variable <- input$graf_dist_var

    d <- datos_graf()
    d <- d[!is.na(d[[variable]]), ]

    etiqueta <- names(variables_resumen)[variables_resumen == variable]

    hist(d[[variable]],
         main = etiqueta,
         xlab = etiqueta,
         col = "steelblue",
         border = "white")
  })

  output$cor_participaciones <- renderText({
    stats_ciclista()$Participaciones
  })

  output$cor_victorias <- renderText({
    stats_ciclista()$VictoriasGeneral
  })

  output$cor_podios <- renderText({
    stats_ciclista()$Podios
  })

  output$cor_etapas_ganadas <- renderText({
    stats_ciclista()$EtapasGanadas
  })

  output$cor_tabla <- renderTable({
    datos_ciclista() %>%
      mutate(Tiempo = ifelse(TipoResultado == "time", formatear_hms(TiempoTotalSegundos), NA),
             Margen = ifelse(TipoResultado == "time", formatear_hms(DiferenciaSegundos), NA)) %>%
      select(Edicion, Equipo, Puesto = PuestoFinal, Tiempo, Margen)
  }, striped = FALSE, hover = FALSE, bordered = FALSE, spacing = "s")

  output$cor_puesto <- renderPlot({
    d <- datos_ciclista()

    plot(d$Edicion,
         d$PuestoFinal,
         type = "b",
         pch = 19,
         xlab = "Edición",
         ylab = "Puesto final",
         ylim = rev(range(d$PuestoFinal)),
         main = "Puesto en la general")
  })

  output$cor_victorias_anio <- renderPlot({
    nombre_ciclista <- datos_ciclista()$Nombre[1]

    d <- detalle_etapas %>%
      filter(GanadorEtapa == nombre_ciclista) %>%
      group_by(Edicion) %>%
      summarise(Victorias = n())

    if (nrow(d) == 0) 
      {plot(0, 0, type = "n", axes = FALSE, xlab = "", ylab = "")
       text(0, 0, "Sin victorias de etapa")} 
    else 
      {plot(d$Edicion,
            d$Victorias,
            type = "h",
            lwd = 6,
            xlab = "Edición",
            ylab = "Victorias",
            main = "Victorias de etapa por año")
       points(d$Edicion, d$Victorias, pch = 19)}
  })

  # Datos
  datos_descarga <- reactive({
    if (input$dat_conjunto == "Corredores") 
     {d <- resultados_corredores} 
    else if (input$dat_conjunto == "Etapas") 
     {d <- detalle_etapas} 
    else 
     {d <- resumen_ediciones}

    d %>%
      filter(Edicion >= input$dat_anios[1],
             Edicion <= input$dat_anios[2])
  })

  output$dat_filas_total <- renderText({
    nrow(datos_descarga())
  })

  output$dat_ediciones <- renderText({
    paste0(input$dat_anios[1], " – ", input$dat_anios[2])
  })

  output$dat_tabla <- renderTable({
    req(input$dat_filas)
    head(datos_descarga(), input$dat_filas)
  }, striped = FALSE, hover = FALSE, bordered = FALSE, spacing = "s")

  output$dat_descarga <- downloadHandler(
    filename = function() 
                {paste0("tdf_", tolower(input$dat_conjunto), "_", 
                        input$dat_anios[1], "_", input$dat_anios[2], ".csv")},
    content = function(file) 
                {write.csv(datos_descarga(), file, row.names = FALSE, fileEncoding = "UTF-8")})

}


# Ejecución de la aplicación -----------------------------------------------------------------------------------
shinyApp(ui = ui, server = server)
