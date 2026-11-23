library(shiny)
library(dplyr)
library(ggplot2)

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
  mutate(VelocidadMediaGanador = ifelse(TipoResultado == "time" & TiempoGanadorSegundos > 0,
                                        DistanciaTotalEdicion / (TiempoGanadorSegundos / 3600),
                                        NA),
         MargenGanadorMinutos = ifelse(TipoResultado == "time",
                                       MargenGanadorSegundos / 60,
                                       NA),
         Epoca = factor(ifelse(Edicion < 1940, "Hasta 1939",
                        ifelse(Edicion < 1990, "1947-1989", "Desde 1990")),
                        levels = c("Hasta 1939", "1947-1989", "Desde 1990")))

# Etapas ganadas por ciclista
etapas_por_ciclista <- detalle_etapas %>%
  filter(!is.na(GanadorEtapa)) %>%
  group_by(GanadorEtapa) %>%
  summarise(EtapasGanadas = n())

# Variables para los selectInput
variables <- c("Distancia total (km)" = "DistanciaTotalEdicion",
               "Número de etapas" = "NumeroEtapas",
               "Participantes" = "NumeroParticipantes",
               "Número de equipos" = "NumeroEquipos",
               "Velocidad media del ganador (km/h)" = "VelocidadMediaGanador",
               "Margen del ganador (min)" = "MargenGanadorMinutos")

# Rango de ediciones para los sliders
rango_ediciones <- range(resumen_ediciones$Edicion)

# Colores de los gráficos (los mismos que en estilo.css)
color_grafico <- "#2a2e35"
color_linea <- "#636873"
color_suavizado <- "#FFFF00"
colores_epoca <- c("Hasta 1939" = "#ffffff",
                   "1947-1989" = "#FFFF00",
                   "Desde 1990" = "#1c1f24")

# Periodos sin Tour por las guerras mundiales (para sombrearlos en los gráficos)
guerras <- data.frame(Inicio = c(1914.5, 1939.5),
                      Fin = c(1918.5, 1946.5))

# Marcas de los ejes solo en números enteros (años, puestos, victorias)
marcas_enteras <- function(limites) 
                   {unique(round(pretty(limites)))}

# Función para formatear los tiempos
formatear_hms <- function(segundos) 
                  {segundos <- round(segundos)
                   ifelse(is.na(segundos),
                          NA,
                          sprintf("%02d:%02d:%02d", segundos %/% 3600,(segundos %% 3600) %/% 60,segundos %% 60))}


# Interfaz ---------------------------------------------------------------------------------------------------------

ui <- navbarPage(
  title = "TDF Analytics",
  header = tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "estilo.css")),
  footer = div(class = "pie",
               fluidRow(column(8, p("Datos de ",
                                    a("LeTourDataSet", href = "https://github.com/thomascamminady/LeTourDataSet", target = "_blank"))),
                        column(4, p(class = "pie-enlaces",
                                    "Andrés Lires",
                                    a(icon("github"), "GitHub", href = "https://github.com/andreslires", target = "_blank"),
                                    a(icon("linkedin"), "LinkedIn", href = "https://www.linkedin.com/in/andres-lires/", target = "_blank"),
                                    a(icon("globe"), "Web personal", href = "https://andreslires.github.io/", target = "_blank"))))),

  # Pestaña Inicio
  tabPanel(
    "Inicio",
    div(class = "portada",
        fluidRow(column(7, h2("Análisis histórico", br(), "del ", span("Tour de Francia", class = "resaltado")),
                           p("Exploramos las ediciones, ciclistas y etapas del Tour de Francia a través de sus datos históricos.")),

                 column(5, fluidRow(column(6, div(class = "cifra", strong(n_ediciones), p("Ediciones"))),
                                    column(6, div(class = "cifra", strong(n_ciclistas_unicos), p("Ciclistas únicos")))),
                           fluidRow(column(6, div(class = "cifra", strong(n_etapas), p("Etapas"))),
                                    column(6, div(class = "cifra", strong(n_resultados), p("Resultados"))))))),

    div(class = "centrado",
        fluidRow(column(6, h4("Más títulos de la general"), plotOutput("ini_general_plot", height = "250px")),
                 column(6, h4("Más victorias de etapa"), plotOutput("ini_etapas_plot", height = "250px"))),

        fluidRow(column(6, h4("Más días con el maillot amarillo"), tableOutput("ini_amarillo")),
                 column(6, h4("Ciudades más frecuentes de salida o llegada"), tableOutput("ini_ciudades"))))),

  # Pestaña Ciclistas
  tabPanel(
    "Ciclistas",
    h3("Estadísticas de ciclistas en el Tour de Francia"),
    sidebarLayout(
      sidebarPanel(width = 3,
        selectInput(inputId = "cor_nombre",
                    label = "Ciclista",
                    choices = sort(unique(resultados_corredores$Nombre)),
                    selected = "TADEJ POGACAR"),
        helpText("Escribe el nombre del ciclista para buscarlo (por ejemplo, MERCKX) y verás su ficha y sus participaciones.")),

      mainPanel(width = 9,
        h4("Ficha del ciclista"),

        fluidRow(column(3, div(class = "cifra", strong(textOutput("cor_participaciones")), p("Participaciones"))),
                 column(3, div(class = "cifra", strong(textOutput("cor_victorias")), p("Generales ganadas"))),
                 column(3, div(class = "cifra", strong(textOutput("cor_podios")), p("Podios"))),
                 column(3, div(class = "cifra", strong(textOutput("cor_etapas_ganadas")), p("Etapas ganadas")))),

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
      sidebarPanel(width = 3,
        sliderInput(inputId = "res_anos",
                    label = "Rango de ediciones",
                    min = rango_ediciones[1],
                    max = rango_ediciones[2],
                    value = rango_ediciones,
                    step = 1,
                    sep = ""),
        selectInput(inputId = "res_var",
                    label = "Variable",
                    choices = variables,
                    selected = "DistanciaTotalEdicion"),
        radioButtons(inputId = "res_grupo",
                     label = "Agrupar ediciones",
                     choices = c("Sin agrupar", "Por década"),
                     selected = "Sin agrupar"),
        helpText("Selecciona el rango de ediciones y la variable que deseas analizar. Elige 'Por década' para ver además la media de cada década.")
      ),

      mainPanel(width = 9,
        h4("Resumen por ediciones"),
        textOutput("res_texto"),

        fluidRow(column(3, div(class = "cifra", strong(textOutput("res_minimo")), p("Mínimo"))),
                 column(3, div(class = "cifra", strong(textOutput("res_media")), p("Media"))),
                 column(3, div(class = "cifra", strong(textOutput("res_maximo")), p("Máximo"))),
                 column(3, div(class = "cifra", strong(textOutput("res_desviacion")), p("Desviación típica")))),

        div(class = "centrado",
            uiOutput("res_titulo_decadas"),
            tableOutput("res_tabla_decadas"))
      )
    )
  ),

  # Pestaña Análisis gráfico
  tabPanel(
    "Análisis gráfico",
    h3("Análisis gráfico"),
    p("Visualizamos la evolución histórica del Tour de Francia por edición: cómo cambian sus variables con el tiempo, cómo se relacionan entre sí y cómo se distribuyen."),

    sidebarLayout(
      sidebarPanel(width = 3,
        sliderInput(inputId = "graf_anios_tend",
                    label = "Rango de ediciones",
                    min = rango_ediciones[1],
                    max = rango_ediciones[2],
                    value = rango_ediciones,
                    step = 1,
                    sep = ""),
        selectInput(inputId = "graf_tend_var",
                    label = "Variable",
                    choices = variables),
        checkboxInput(inputId = "graf_suavizado",
                      label = "Mostrar tendencia suavizada",
                      value = FALSE),
        helpText("Elige el periodo y la variable cuya evolución quieres ver. Las zonas sombreadas son los años sin Tour por las guerras mundiales.")),

      mainPanel(width = 9,
        h4("1. Tendencias"),
        plotOutput("graf_tendencia"))
    ),

    sidebarLayout(
      sidebarPanel(width = 3,
        sliderInput(inputId = "graf_anios_expl",
                    label = "Rango de ediciones",
                    min = rango_ediciones[1],
                    max = rango_ediciones[2],
                    value = rango_ediciones,
                    step = 1,
                    sep = ""),
        selectInput(inputId = "graf_expl_x",
                    label = "Variable X",
                    choices = variables,
                    selected = "DistanciaTotalEdicion"),
        selectInput(inputId = "graf_expl_y",
                    label = "Variable Y",
                    choices = variables,
                    selected = "VelocidadMediaGanador"),
        helpText("Elige el periodo y dos variables para ver su relación. El color indica la época de cada edición.")),

      mainPanel(width = 9,
        h4("2. Explorador"),
        plotOutput("graf_explorador"))
    ),

    sidebarLayout(
      sidebarPanel(width = 3,
        sliderInput(inputId = "graf_anios_dist",
                    label = "Rango de ediciones",
                    min = rango_ediciones[1],
                    max = rango_ediciones[2],
                    value = rango_ediciones,
                    step = 1,
                    sep = ""),
        selectInput(inputId = "graf_dist_var",
                    label = "Variable",
                    choices = variables,
                    selected = "NumeroParticipantes"),
        radioButtons(inputId = "graf_dist_tipo",
                     label = "Tipo de gráfico",
                     choices = c("Cajas por época", "Histograma"),
                     selected = "Cajas por época"),
        helpText("Elige el periodo y la variable cuya distribución quieres ver. Con las cajas se compara entre épocas.")),

      mainPanel(width = 9,
        h4("3. Distribución"),
        plotOutput("graf_distribucion"))
    )
  ),

  # Pestaña Análisis estadístico
  tabPanel(
    "Análisis estadístico",
    h3("Análisis estadístico"),
    p("Pendiente de completar: regresión, clustering y análisis multivariante.")
  ),

  # Pestaña Datos
  tabPanel(
    "Datos",
    h3("Descarga de datos"),
    sidebarLayout(
      sidebarPanel(width = 3,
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

      mainPanel(width = 9,
        fluidRow(column(6, div(class = "cifra", strong(textOutput("dat_filas_total")), p("Filas"))),
                 column(6, div(class = "cifra", strong(textOutput("dat_ediciones")), p("Ediciones")))),
        div(tableOutput("dat_tabla"), style = "overflow-x: auto;"))
    )
  )
)


# Server -------------------------------------------------------------

server <- function(input, output, session) {

  # Pestaña Inicio
  output$ini_general_plot <- renderPlot({
    top <- resultados_corredores %>%
           filter(PuestoFinal == 1) %>%
           group_by(Ciclista = Nombre) %>%
           summarise(Títulos = n()) %>%
           arrange(desc(Títulos), Ciclista) %>%
           head(5)

    d <- resultados_corredores %>%
         filter(PuestoFinal == 1, Nombre %in% top$Ciclista) %>%
         mutate(Ciclista = factor(Nombre, levels = rev(top$Ciclista)))

    top <- top %>%
           mutate(Ciclista = factor(Ciclista, levels = rev(Ciclista)))

    ggplot(d, aes(y = Ciclista)) +
      geom_bar(fill = color_grafico) +
      geom_text(data = top, aes(x = Títulos, y = Ciclista, label = Títulos),
                hjust = 1.5, colour = "white", fontface = "bold") +
      scale_x_continuous(breaks = marcas_enteras) +
      labs(x = "Títulos", y = NULL) +
      theme_minimal()
  })

  output$ini_etapas_plot <- renderPlot({
    top <- etapas_por_ciclista %>%
           arrange(desc(EtapasGanadas), GanadorEtapa) %>%
           head(5)

    d <- detalle_etapas %>%
         filter(GanadorEtapa %in% top$GanadorEtapa) %>%
         mutate(Ciclista = factor(GanadorEtapa, levels = rev(top$GanadorEtapa)))

    top <- top %>%
           mutate(Ciclista = factor(GanadorEtapa, levels = rev(GanadorEtapa)))

    ggplot(d, aes(y = Ciclista)) +
      geom_bar(fill = color_grafico) +
      geom_text(data = top, aes(x = EtapasGanadas, y = Ciclista, label = EtapasGanadas),
                hjust = 1.5, colour = "white", fontface = "bold") +
      scale_x_continuous(breaks = marcas_enteras) +
      labs(x = "Etapas ganadas", y = NULL) +
      theme_minimal()
  })

  output$ini_amarillo <- renderTable({
    detalle_etapas %>%
      filter(!is.na(MaillotAmarillo) & MaillotAmarillo != "") %>%
      group_by(Ciclista = MaillotAmarillo) %>%
      summarise(`Días de líder` = n()) %>%
      arrange(desc(`Días de líder`), Ciclista) %>%
      head(5)
  })

  output$ini_ciudades <- renderTable({
    data.frame(Ciudad = c(detalle_etapas$CiudadSalida, detalle_etapas$CiudadLlegada),
               Tipo = rep(c("Salida", "Llegada"), each = nrow(detalle_etapas))) %>%
      filter(!is.na(Ciudad), Ciudad != "") %>%
      group_by(Ciudad) %>%
      summarise(Salidas = sum(Tipo == "Salida"),
                Llegadas = sum(Tipo == "Llegada"),
                Total = n()) %>%
      arrange(desc(Total), Ciudad) %>%
      head(5)
  })

  # Pestaña Ciclistas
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
  })

  output$cor_puesto <- renderPlot({
    d <- datos_ciclista()

    ggplot(d, aes(x = Edicion, y = PuestoFinal)) +
      geom_line(colour = color_grafico) +
      geom_point(colour = color_grafico, size = 3) +
      scale_x_continuous(breaks = marcas_enteras) +
      scale_y_reverse(breaks = marcas_enteras) +
      labs(x = "Edición", y = "Puesto final") +
      theme_minimal()
  })

  output$cor_victorias_anio <- renderPlot({
    nombre_ciclista <- datos_ciclista()$Nombre[1]

    d <- detalle_etapas %>%
      filter(GanadorEtapa == nombre_ciclista)

    if (nrow(d) == 0) 
      {ggplot() +
         annotate(geom = "text", x = 0, y = 0, label = "Sin victorias de etapa", size = 6) +
         theme_void()} 
    else 
      {ggplot(d, aes(x = Edicion)) +
         geom_bar(fill = color_grafico) +
         scale_x_continuous(breaks = marcas_enteras) +
         scale_y_continuous(breaks = marcas_enteras) +
         labs(x = "Edición", y = "Victorias") +
         theme_minimal()}
  })

  # Pestaña Resumen
  datos_resumen <- reactive({
    resumen_ediciones %>%
      filter(Edicion >= input$res_anos[1],
             Edicion <= input$res_anos[2])
  })

  output$res_texto <- renderText({
    d <- datos_resumen()

    if (nrow(d) == 0) 
    {"No hay ediciones en el rango seleccionado."} 
    else 
    {nombre_variable <- names(variables)[variables == input$res_var]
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
     {valores <- round(c(min(x), mean(x), max(x), sd(x)), 2)}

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

      d %>%
        mutate(Decada = paste0(floor(Edicion / 10) * 10, "s")) %>%
        group_by(Decada) %>%
        summarise(Ediciones = n(),
                  Media = round(mean(Valor, na.rm = TRUE), 2))}
  })

  # Pestaña Análisis gráfico
  output$graf_tendencia <- renderPlot({
    variable <- input$graf_tend_var

    d <- resumen_ediciones %>%
      filter(Edicion >= input$graf_anios_tend[1],
             Edicion <= input$graf_anios_tend[2])
    d$Valor <- d[[variable]]
    d <- d %>%
      filter(!is.na(Valor)) %>%
      mutate(Tramo = cumsum(c(1, diff(Edicion) > 1)))
    etiqueta <- names(variables)[variables == variable]

    # Guerras que caen dentro del periodo elegido (recortadas a ese periodo)
    guerras_periodo <- guerras %>%
      filter(Fin >= input$graf_anios_tend[1],
             Inicio <= input$graf_anios_tend[2]) %>%
      mutate(Inicio = pmax(Inicio, input$graf_anios_tend[1]),
             Fin = pmin(Fin, input$graf_anios_tend[2]))

    grafico <- ggplot(d) +
      geom_rect(data = guerras_periodo, aes(xmin = Inicio, xmax = Fin),
                ymin = -Inf, ymax = Inf, fill = color_linea, alpha = 0.15) +
      geom_line(aes(x = Edicion, y = Valor, group = Tramo), colour = color_grafico) +
      geom_point(aes(x = Edicion, y = Valor), colour = color_grafico) +
      scale_x_continuous(breaks = marcas_enteras) +
      labs(x = "Edición", y = etiqueta) +
      theme_minimal()

    if (input$graf_suavizado) 
     {grafico <- grafico + geom_smooth(aes(x = Edicion, y = Valor), method = "loess", formula = y ~ x,
                           colour = color_suavizado, fill = color_suavizado, alpha = 0.3,
                           linewidth = 1.5)}

    grafico
  })

  output$graf_explorador <- renderPlot({
    variable_x <- input$graf_expl_x
    variable_y <- input$graf_expl_y

    d <- resumen_ediciones %>%
      filter(Edicion >= input$graf_anios_expl[1],
             Edicion <= input$graf_anios_expl[2])
    d$X <- d[[variable_x]]
    d$Y <- d[[variable_y]]
    d <- d %>% filter(!is.na(X), !is.na(Y))

    etiqueta_x <- names(variables)[variables == variable_x]
    etiqueta_y <- names(variables)[variables == variable_y]

    ggplot(d, aes(x = X, y = Y, fill = Epoca)) +
      geom_point(shape = 21, colour = color_grafico, size = 3.5) +
      scale_fill_manual(values = colores_epoca) +
      labs(x = etiqueta_x, y = etiqueta_y, fill = "Época") +
      theme_minimal() +
      theme(legend.position = "bottom")
  })

  output$graf_distribucion <- renderPlot({
    variable <- input$graf_dist_var

    d <- resumen_ediciones %>%
      filter(Edicion >= input$graf_anios_dist[1],
             Edicion <= input$graf_anios_dist[2])
    d$Valor <- d[[variable]]
    d <- d %>% filter(!is.na(Valor))

    etiqueta <- names(variables)[variables == variable]

    if (input$graf_dist_tipo == "Histograma") 
     {ggplot(d, aes(x = Valor)) +
        geom_histogram(bins = 20, fill = color_grafico, colour = "white") +
        labs(x = etiqueta, y = "Ediciones") +
        theme_minimal()} 
    else 
     {ggplot(d, aes(x = Epoca, y = Valor, fill = Epoca)) +
        geom_boxplot(colour = color_grafico, alpha = 0.4) +
        scale_fill_manual(values = colores_epoca) +
        labs(x = "Época", y = etiqueta) +
        theme_minimal() +
        theme(legend.position = "none")}
  })

  # Pestaña Datos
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
  })

  output$dat_descarga <- downloadHandler(
    filename = function() 
                {paste0("tdf_", tolower(input$dat_conjunto), "_", 
                        input$dat_anios[1], "_", input$dat_anios[2], ".csv")},
    content = function(file) 
                {write.csv(datos_descarga(), file, row.names = FALSE, fileEncoding = "UTF-8")})

}


# Ejecución de la aplicación -----------------------------------------------------------------------------------
shinyApp(ui = ui, server = server)
