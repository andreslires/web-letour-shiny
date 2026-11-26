library(shiny)
library(dplyr)
library(ggplot2)
library(plotly)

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

# Creamos tabla nueva de resumen por edición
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
  group_by(Ciclista = GanadorEtapa) %>%
  summarise(EtapasGanadas = n())

# Nombres de las variables en los selectInput
variables <- c("Distancia total (km)" = "DistanciaTotalEdicion",
               "Número de etapas" = "NumeroEtapas",
               "Participantes" = "NumeroParticipantes",
               "Número de equipos" = "NumeroEquipos",
               "Velocidad media del ganador (km/h)" = "VelocidadMediaGanador",
               "Margen del ganador (min)" = "MargenGanadorMinutos")

# Rango de ediciones para los sliders
rango_ediciones <- range(resumen_ediciones$Edicion)

# Colores para los gráficos como variables (los mismos que en estilo.css)
color_grafico <- "#2a2e35"
color_linea <- "#636873"
color_suavizado <- "#FFFF00"
colores_epoca <- c("Hasta 1939" = "#ffffff",
                   "1947-1989" = "#FFFF00",
                   "Desde 1990" = "#1c1f24")

# Títulos de los ejes en gris y algo más pequeños, como las cabeceras de las tablas
tema_ejes <- theme(axis.title = element_text(colour = color_linea, size = 10))

# Periodos sin Tour por las guerras mundiales
guerras <- data.frame(Nombre = c("I Guerra Mundial", "II Guerra Mundial"),
                      Inicio = c(1914.5, 1939.5),
                      Fin = c(1918.5, 1946.5))

# Función para formatear los tiempos
formatear_tiempo <- function(segundos) 
                     {segundos <- round(segundos)
                      horas <- segundos %/% 3600
                      minutos <- (segundos %% 3600) %/% 60
                      segs <- segundos %% 60
                      ifelse(is.na(segundos),
                             NA,
                             paste0(horas, "h ", minutos, "min ", segs, "s"))}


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
        numericInput(inputId = "ini_n",
                     label = "Puestos en cada ranking",
                     value = 7,
                     min = 3,
                     max = 10),
        helpText("Elige cuántos puestos (entre 3 y 10) se muestran en los cuatro rankings de abajo."),

        fluidRow(column(6, h4("Más títulos de la general"), plotOutput("ini_general_plot", height = "250px")),
                 column(6, h4("Más victorias de etapa"), plotOutput("ini_etapas_plot", height = "250px"))),

        fluidRow(column(6, h4("Más días con el maillot amarillo"), tableOutput("ini_amarillo")),
                 column(6, h4("Ciudades más frecuentes de salida o llegada"), tableOutput("ini_ciudades"))))),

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
        helpText("Elige el periodo y la variable cuya evolución quieres ver.")),

      mainPanel(width = 9,
        h4("1. Tendencias"),
        plotlyOutput("graf_tendencia"))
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
        plotlyOutput("graf_explorador"))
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
        plotlyOutput("graf_distribucion"))
    )
  ),

  # Pestaña Análisis estadístico
  tabPanel(
    "Análisis estadístico",
    h3("Análisis estadístico"),
    p("¿Es el Tour cada vez más rápido?", style = "font-weight: bold;"),
    p("Ajustamos una regresión lineal simple de la velocidad media del ganador frente al año de la edición para medir cuánto ha aumentado y si ese aumento es significativo."),

    sidebarLayout(
      sidebarPanel(width = 3,
        sliderInput(inputId = "est_anios",
                    label = "Rango de ediciones",
                    min = rango_ediciones[1],
                    max = rango_ediciones[2],
                    value = c(1946, rango_ediciones[2]),
                    step = 1,
                    sep = ""),
        checkboxInput(inputId = "est_ic",
                      label = "Mostrar intervalo de confianza",
                      value = TRUE),
        helpText("Elige el periodo de ediciones y selecciona si quieres mostrar el intervalo de confianza de la recta de regresión al 95%.")),

      mainPanel(width = 9,
        h4("Recta de regresión"),
        plotOutput("est_recta"),

        fluidRow(column(6, h4("Detalles estadísticos"),
                           tableOutput("est_tabla")),
                 column(6, h4("Evolución"),
                           textOutput("est_texto"),
                           fluidRow(column(6, div(class = "cifra", strong(textOutput("est_pendiente")), p("km/h más cada década"))),
                                    column(6, div(class = "cifra", strong(textOutput("est_aumento")), p("km/h más en el periodo")))))),

        h4("Predicción"),
        fluidRow(column(3, numericInput(inputId = "est_anio_pred",
                                        label = "Año (entre 1903 y 2100)",
                                        value = 2030,
                                        min = 1903,
                                        max = 2100)),
                 column(3, div(class = "cifra", strong(textOutput("est_pred")), p("km/h previstos"))),
                 column(6, textOutput("est_pred_texto"))))
    )
  ),

  # Pestaña Ciclistas
  tabPanel(
    "Ciclistas",
    h3("Estadísticas de ciclistas en el Tour de Francia"),
    sidebarLayout(
      sidebarPanel(width = 3,
        selectizeInput(inputId = "cor_nombre",
                       label = "Ciclista",
                       choices = NULL),
        helpText("Escribe el nombre del ciclista para buscarlo (por ejemplo, MERCKX) y verás su ficha y sus participaciones.")),

      mainPanel(width = 9,
        h4("Ficha del ciclista"),

        fluidRow(column(3, div(class = "cifra", strong(textOutput("cor_participaciones")), p("Participaciones"))),
                 column(3, div(class = "cifra", strong(textOutput("cor_victorias")), p("Generales ganadas"))),
                 column(3, div(class = "cifra", strong(textOutput("cor_podios")), p("Podios"))),
                 column(3, div(class = "cifra", strong(textOutput("cor_etapas_ganadas")), p("Etapas ganadas")))),

        fluidRow(column(6, h4("Puesto en la general"), plotlyOutput("cor_puesto")),
                 column(6, h4("Victorias de etapa por año"), plotlyOutput("cor_victorias_anio"))),

        h4("Historial de participaciones"),
        tableOutput("cor_tabla")
      )
    )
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
  n_ranking <- reactive({
    req(input$ini_n >= 3, input$ini_n <= 10)
    input$ini_n
  })

  output$ini_general_plot <- renderPlot({
    top_titulos <- resultados_corredores %>%
           filter(PuestoFinal == 1) %>%
           group_by(Ciclista = Nombre) %>%
           summarise(Títulos = n()) %>%
           arrange(desc(Títulos), Ciclista) %>%
           head(n_ranking()) %>%
           mutate(Ciclista = factor(Ciclista, levels = rev(Ciclista)))

    ggplot(top_titulos, aes(x = Títulos, y = Ciclista)) +
      geom_col(fill = color_grafico) +
      geom_text(aes(label = Títulos), hjust = 1.5, colour = "white") +
      labs(x = "TÍTULOS", y = NULL) +
      theme_minimal() +
      tema_ejes
  })

  output$ini_etapas_plot <- renderPlot({
    top_etapas <- etapas_por_ciclista %>%
           arrange(desc(EtapasGanadas), Ciclista) %>%
           head(n_ranking()) %>%
           mutate(Ciclista = factor(Ciclista, levels = rev(Ciclista)))

    ggplot(top_etapas, aes(x = EtapasGanadas, y = Ciclista)) +
      geom_col(fill = color_grafico) +
      geom_text(aes(label = EtapasGanadas), hjust = 1.5, colour = "white") +
      labs(x = "ETAPAS GANADAS", y = NULL) +
      theme_minimal() +
      tema_ejes
  })

  output$ini_amarillo <- renderTable({
    detalle_etapas %>%
      filter(!is.na(MaillotAmarillo) & MaillotAmarillo != "") %>%
      group_by(Ciclista = MaillotAmarillo) %>%
      summarise(Días = n()) %>%
      arrange(desc(Días), Ciclista) %>%
      head(n_ranking())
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
      head(n_ranking())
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

  estadisticos_resumen <- reactive({
    d <- datos_resumen()
    d$Valor <- d[[input$res_var]]
    d <- d %>% filter(!is.na(Valor))

    req(nrow(d) > 0)

    d %>%
      summarise(Minimo = round(min(Valor), 2),
                Media = round(mean(Valor), 2),
                Maximo = round(max(Valor), 2),
                Desviacion = round(sd(Valor), 2))
  })

  output$res_minimo <- renderText({
    estadisticos_resumen()$Minimo
  })

  output$res_media <- renderText({
    estadisticos_resumen()$Media
  })

  output$res_maximo <- renderText({
    estadisticos_resumen()$Maximo
  })

  output$res_desviacion <- renderText({
    estadisticos_resumen()$Desviacion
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
  output$graf_tendencia <- renderPlotly({
    variable <- input$graf_tend_var

    d <- resumen_ediciones %>%
      filter(Edicion >= input$graf_anios_tend[1],
             Edicion <= input$graf_anios_tend[2])
    d$Valor <- d[[variable]]
    d <- d %>% filter(!is.na(Valor))
    req(nrow(d) > 0)
    d <- d %>%
      mutate(diferencia_anios = c(1, diff(Edicion)),
             Tramo = cumsum(diferencia_anios > 1))
    etiqueta <- names(variables)[variables == variable]

    # Guerras que caen dentro del periodo elegido
    guerras_periodo <- guerras %>%
      filter(Fin >= input$graf_anios_tend[1],
             Inicio <= input$graf_anios_tend[2]) %>%
      mutate(Inicio = pmax(Inicio, input$graf_anios_tend[1]),
             Fin = pmin(Fin, input$graf_anios_tend[2]))

    # Zona sombreada de cada guerra
    sombra_guerras <- if (nrow(guerras_periodo) > 0) 
                       {geom_rect(data = guerras_periodo, aes(xmin = Inicio, xmax = Fin),
                                  ymin = min(d$Valor), ymax = max(d$Valor),
                                  fill = color_linea, alpha = 0.15)} 
                      else 
                       {NULL}

    # Nombre de cada guerra
    etiqueta_guerras <- if (nrow(guerras_periodo) > 0) 
                         {annotate(geom = "text",
                                   x = (guerras_periodo$Inicio + guerras_periodo$Fin) / 2,
                                   y = max(d$Valor),
                                   label = guerras_periodo$Nombre,
                                   size = 3,
                                   colour = color_linea)} 
                        else 
                         {NULL}

    grafico <- ggplot(d) +
      sombra_guerras +
      etiqueta_guerras +
      geom_line(aes(x = Edicion, y = Valor, group = Tramo), colour = color_grafico) +
      geom_point(aes(x = Edicion, y = Valor), colour = color_grafico) +
      labs(x = "EDICIÓN", y = toupper(etiqueta)) +
      theme_minimal() +
      tema_ejes

    if (input$graf_suavizado & nrow(d) >= 5) 
     {grafico <- grafico + geom_smooth(aes(x = Edicion, y = Valor), method = "loess", formula = y ~ x,
                           colour = color_suavizado, fill = color_suavizado, alpha = 0.3)}

    ggplotly(grafico)
  })

  output$graf_explorador <- renderPlotly({
    variable_x <- input$graf_expl_x
    variable_y <- input$graf_expl_y

    d <- resumen_ediciones %>%
      filter(Edicion >= input$graf_anios_expl[1],
             Edicion <= input$graf_anios_expl[2])
    d$X <- d[[variable_x]]
    d$Y <- d[[variable_y]]
    d <- d %>% filter(!is.na(X), !is.na(Y))
    req(nrow(d) > 0)

    etiqueta_x <- names(variables)[variables == variable_x]
    etiqueta_y <- names(variables)[variables == variable_y]

    grafico <- ggplot(d, aes(x = X, y = Y, fill = Epoca)) +
      geom_point(shape = 21, colour = color_grafico, size = 2) +
      scale_fill_manual(values = colores_epoca) +
      labs(x = toupper(etiqueta_x), y = toupper(etiqueta_y), fill = "ÉPOCA") +
      theme_minimal() +
      tema_ejes

    ggplotly(grafico)
  })

  output$graf_distribucion <- renderPlotly({
    variable <- input$graf_dist_var

    d <- resumen_ediciones %>%
      filter(Edicion >= input$graf_anios_dist[1],
             Edicion <= input$graf_anios_dist[2])
    d$Valor <- d[[variable]]
    d <- d %>% filter(!is.na(Valor))
    req(nrow(d) > 0)

    etiqueta <- names(variables)[variables == variable]

    if (input$graf_dist_tipo == "Histograma") 
     {grafico <- ggplot(d, aes(x = Valor)) +
        geom_histogram(bins = 20, fill = color_grafico, colour = "white") +
        labs(x = toupper(etiqueta), y = "EDICIONES") +
        theme_minimal() +
        tema_ejes} 
    else 
     {grafico <- ggplot(d, aes(x = Epoca, y = Valor)) +
        geom_boxplot(fill = "white", colour = color_grafico) +
        labs(x = "ÉPOCA", y = toupper(etiqueta)) +
        theme_minimal() +
        tema_ejes}

    ggplotly(grafico)
  })

  # Pestaña Análisis estadístico
  datos_modelo <- reactive({
    resumen_ediciones %>%
      filter(Edicion >= input$est_anios[1],
             Edicion <= input$est_anios[2],
             !is.na(VelocidadMediaGanador))
  })

  modelo <- reactive({
    req(nrow(datos_modelo()) >= 3)
    lm(VelocidadMediaGanador ~ Edicion, data = datos_modelo())
  })

  output$est_texto <- renderText({
    pendiente <- coef(modelo())[2]
    p_valor <- summary(modelo())$coefficients[2, 4]

    if (p_valor >= 0.05) 
     {paste0("Entre ", input$est_anios[1], " y ", input$est_anios[2], " no se puede afirmar que el Tour sea más rápido: el cambio de velocidad no es significativo.")} 
    else if (pendiente > 0) 
     {paste0("Entre ", input$est_anios[1], " y ", input$est_anios[2], ", el ganador va de media ",
             round(pendiente * 10, 1), " km/h más rápido cada década.")} 
    else 
     {paste0("Entre ", input$est_anios[1], " y ", input$est_anios[2], ", el ganador va de media ",
             round(abs(pendiente) * 10, 1), " km/h más lento cada década.")}
  })

  output$est_pendiente <- renderText({
    round(coef(modelo())[2] * 10, 2)
  })

  output$est_aumento <- renderText({
    round(coef(modelo())[2] * (input$est_anios[2] - input$est_anios[1]), 1)
  })

  prediccion <- reactive({
    req(input$est_anio_pred >= 1903,
        input$est_anio_pred <= 2100,
        input$est_anio_pred == round(input$est_anio_pred))
    predict(modelo(), newdata = data.frame(Edicion = input$est_anio_pred))
  })

  output$est_pred <- renderText({
    round(prediccion(), 1)
  })

  output$est_pred_texto <- renderText({
    velocidad <- round(prediccion(), 1)

    if (input$est_anio_pred > input$est_anios[2] | input$est_anio_pred < input$est_anios[1]) 
     {paste0("Si la tendencia del periodo elegido se mantuviera, en ", input$est_anio_pred,
             " el ganador iría de media a ", velocidad, " km/h. ",
             "Es una extrapolación: ese año está fuera del periodo con el que se ha ajustado la recta.")} 
    else 
     {paste0("Según la recta, en ", input$est_anio_pred, " se esperaría una velocidad media del ganador de ",
             velocidad, " km/h.")}
  })

  output$est_recta <- renderPlot({
    req(nrow(datos_modelo()) >= 3)

    ggplot(datos_modelo(), aes(x = Edicion, y = VelocidadMediaGanador)) +
      geom_point(colour = color_grafico) +
      geom_smooth(method = "lm", formula = y ~ x, se = input$est_ic,
                  colour = color_suavizado, fill = color_suavizado, alpha = 0.3,
                  linewidth = 1.5) +
      labs(x = "EDICIÓN", y = "VELOCIDAD MEDIA DEL GANADOR (KM/H)") +
      theme_minimal() +
      tema_ejes
  })

  output$est_tabla <- renderTable({
    p_valor <- summary(modelo())$coefficients[2, 4]

    data.frame(Estadístico = c("Pendiente (km/h por año)",
                               "R²",
                               "p-valor de la pendiente",
                               "Ediciones usadas"),
               Valor = c(round(coef(modelo())[2], 4),
                         round(summary(modelo())$r.squared, 3),
                         ifelse(p_valor < 0.001, "< 0.001", round(p_valor, 4)),
                         nrow(datos_modelo())))
  })

  # Pestaña Ciclistas

  # Para evitar warning
  updateSelectizeInput(session, "cor_nombre",
                       choices = sort(unique(resultados_corredores$Nombre)),
                       selected = "TADEJ POGACAR",
                       server = TRUE)

  datos_ciclista <- reactive({
    req(input$cor_nombre)
    resultados_corredores %>%
      filter(Nombre == input$cor_nombre) %>%
      arrange(Edicion)
  })

  stats_ciclista <- reactive({
    d <- datos_ciclista()

    data.frame(Participaciones = nrow(d),
              VictoriasGeneral = sum(d$PuestoFinal == 1),
              Podios = sum(d$PuestoFinal <= 3),
              EtapasGanadas = sum(etapas_por_ciclista$EtapasGanadas[etapas_por_ciclista$Ciclista == input$cor_nombre]))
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
      mutate(Tiempo = ifelse(TipoResultado == "time", formatear_tiempo(TiempoTotalSegundos), NA),
             Margen = ifelse(TipoResultado == "time", formatear_tiempo(DiferenciaSegundos), NA)) %>%
      select(Edicion, Equipo, Puesto = PuestoFinal, Tiempo, Margen)
  })

  output$cor_puesto <- renderPlotly({
    d <- datos_ciclista()

    # Marcas del eje Y: números redondos entre 1 y el peor puesto, sin decimales ni puesto 0
    marcas_puesto <- unique(pmax(1, round(pretty(c(1, max(d$PuestoFinal))))))

    grafico <- ggplot(d, aes(x = Edicion, y = PuestoFinal)) +
      geom_line(colour = color_grafico) +
      geom_point(colour = color_grafico, size = 2) +
      scale_x_continuous(breaks = d$Edicion) +
      scale_y_reverse(limits = c(max(d$PuestoFinal), 1), breaks = marcas_puesto) +
      labs(x = "EDICIÓN", y = "PUESTO FINAL") +
      theme_minimal() +
      tema_ejes +
      theme(axis.text.x = element_text(angle = 90, hjust = 1))

    ggplotly(grafico)
  })

  output$cor_victorias_anio <- renderPlotly({
    d <- detalle_etapas %>%
      filter(GanadorEtapa == input$cor_nombre)

    # Años de su carrera: los Tours que terminó y los años en que ganó alguna etapa
    anios <- sort(unique(c(datos_ciclista()$Edicion, d$Edicion)))

    grafico <- ggplot(d, aes(x = Edicion)) +
      geom_bar(fill = color_grafico) +
      scale_x_continuous(breaks = anios, limits = c(min(anios) - 0.5, max(anios) + 0.5)) +
      scale_y_continuous(breaks = 0:10, limits = c(0, max(1, table(d$Edicion)))) +
      labs(x = "EDICIÓN", y = "VICTORIAS") +
      theme_minimal() +
      tema_ejes +
      theme(axis.text.x = element_text(angle = 90, hjust = 1))

    ggplotly(grafico)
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
    req(input$dat_filas >= 1)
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
