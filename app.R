# Cuadro de mando: ¿Cuánto pesa jugar en casa?
# Antes de la primera vez:  Rscript preparar_datos.R
# Para abrirlo:             shiny::runApp()   (desde la carpeta del proyecto)

library(shiny)
library(shinydashboard)
library(leaflet)
library(ggplot2)
library(sf)
library(DT)

source("R/datos.R")

# Datos ----------------------------------------------------------------------
localia <- readRDS("datos/localia.rds")
mapa    <- readRDS("datos/mapa.rds")
mapa    <- merge(mapa, caida_por_pais(localia), by.x = "codigo", by.y = "pais")
mundo   <- readRDS("datos/mundo.rds")
partidos <- readRDS("datos/partidos.rds")
# Como factores, para que los filtros de la tabla sean listas desplegables
for (col in c("Temporada", "Periodo", "País", "Ganó")) partidos[[col]] <- factor(partidos[[col]])
partidos$Periodo <- factor(partidos$Periodo, levels = c("Antes", "Sin público", "Después", "Otra"))

# Colores: azul = local, gris = visitante, naranja = efecto de jugar sin público
COLOR_LOCAL   <- "#2a78d6"
COLOR_VISITA  <- "#898781"
COLOR_NARANJA <- "#eb6834"
TINTA         <- "#52514e"

COLORES_CAIDA   <- c("#d9d8d2", "#fcd9c6", "#f6a983", "#eb6834", "#b8461a")
ETIQUETAS_CAIDA <- c("No bajó", "0 a 2", "2 a 4", "4 a 6", "Más de 6")
paleta_caida <- colorBin(COLORES_CAIDA, domain = mapa$caida,
                         bins = c(-Inf, 0, 2, 4, 6, Inf), na.color = "#f0efec")

etiquetas_mapa <- lapply(
  sprintf("<b>%s</b><br>El local ganaba %.1f%% antes y %.1f%% sin público<br>%s",
          mapa$nombre, mapa$antes, mapa$sin_publico,
          ifelse(mapa$caida > 0,
                 sprintf("Bajó %.1f puntos", mapa$caida),
                 sprintf("No bajó (%+.1f puntos)", -mapa$caida))),
  HTML
)

fmt_pct   <- function(x) if (is.na(x)) "s/d" else sprintf("%.1f%%", x)
fmt_delta <- function(x) {
  if (is.na(x)) return("")
  sprintf("%s%.1f puntos porcentuales de partidos ganados por temporada",
          if (x < 0) "−" else "+", abs(x))
}
# Caja de valor: descripción y, en un segundo renglón, el cambio contra "antes"
subtitulo_caja <- function(descripcion, cambio = NULL) {
  if (is.null(cambio)) return(descripcion)
  tagList(descripcion, br(), span(class = "cambio", fmt_delta(cambio)))
}

estilos <- "
  .content-wrapper, .right-side { background-color: #f9f9f7; }
  .intro h2 { margin: 0 0 4px; font-size: 24px; font-weight: 600; color: #0b0b0b; }
  .intro p  { margin: 0 0 8px; font-size: 15px; color: #52514e; }
  .seleccion { margin: 0 0 10px; font-size: 16px; color: #0b0b0b; }
  .bg-blue   { background-color: #256abf !important; }
  .bg-orange { background-color: #b8461a !important; }
  .small-box h3 { font-size: 32px; }
  .small-box p  { font-size: 14px; min-height: 60px; }
  .small-box .cambio { font-weight: 600; font-size: 13px; }
  .box-title { font-size: 16px; }
  .leaflet-container { background: #eef2f5; }
  #tabla .selectize-dropdown { min-width: 140px; }
  #tabla thead td input { width: 100% !important; }
  #tabla thead .has-feedback .form-control { padding-left: 6px; padding-right: 20px; font-size: 13px; }
"
# La gráfica empieza en la temporada 2015-16; el eje muestra el año en que empieza (25 = 2025-26)
INICIO_GRAFICA <- 2015L
# Eje: una marca por temporada y etiqueta ("2020-21") solo en las pares, para que no se
# amontonen; así queda etiquetada la temporada sin público, que es el centro de la historia
etiqueta_eje <- function(x) ifelse(as.integer(x) %% 2L == 0L, etiqueta_temporada(x), "")

# Interfaz -------------------------------------------------------------------
ui <- dashboardPage(
  skin = "black",
  dashboardHeader(title = "Jugar en casa"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("La localía", tabName = "localia", icon = icon("house")),
      menuItem("Los datos", tabName = "datos", icon = icon("table"))
    )
  ),
  dashboardBody(
    tags$head(tags$style(HTML(estilos))),
    tabItems(
      tabItem(
        "localia",
        fluidRow(column(12, div(
          class = "intro",
          h2("¿Cuánto pesa jugar en casa?"),
          p("En la temporada 2020-21 casi todos los partidos se jugaron sin público, y el equipo local ganó menos. ",
            strong("Haz clic en un país del mapa"), " para ver su historia (aleja el mapa para ver América y Asia).")
        ))),
        fluidRow(column(12, div(class = "seleccion", uiOutput("seleccion")))),
        fluidRow(
          valueBoxOutput("caja_antes", width = 4),
          valueBoxOutput("caja_sin_publico", width = 4),
          valueBoxOutput("caja_despues", width = 4)
        ),
        fluidRow(
          box(width = 6, title = "¿Dónde bajó más la victoria local sin público?",
              leafletOutput("mapa", height = 315)),
          box(width = 6, title = textOutput("titulo_grafica", inline = TRUE),
              plotOutput("grafica", height = 315))
        )
      ),
      tabItem(
        "datos",
        fluidRow(column(12, div(
          class = "intro",
          h2("Los partidos"),
          p("Versión reducida del dataset: partidos de las temporadas 2014-15 a 2025-26 en 27 países. ",
            "Si elegiste un país en el mapa, la tabla muestra solo ese país. ",
            "Usa los filtros de cada columna o el buscador; por ejemplo, filtra ",
            strong("Periodo = Sin público"), ".")
        ))),
        fluidRow(column(12, div(class = "seleccion", uiOutput("seleccion_tabla")))),
        fluidRow(box(width = 12, DTOutput("tabla")))
      )
    )
  )
)

# Servidor -------------------------------------------------------------------
server <- function(input, output, session) {
  pais_sel <- reactiveVal(NULL)   # NULL = todos los países

  observeEvent(input$mapa_shape_click, {
    id <- input$mapa_shape_click$id
    if (!is.null(id) && id %in% PAISES$codigo) pais_sel(id)
  })
  observeEvent(input$ver_todos, pais_sel(NULL))
  observeEvent(input$ver_todos_tabla, pais_sel(NULL))

  nombre <- reactive({
    p <- pais_sel()
    if (is.null(p)) "Todos los países" else PAISES$nombre[PAISES$codigo == p]
  })
  pct <- reactive(lapply(PERIODOS, function(t) resumen_periodo(localia, t, pais_sel())$pct_local))

  output$seleccion <- renderUI({
    if (is.null(pais_sel())) {
      tagList("Mostrando: ", strong("todos los países"))
    } else {
      tagList("Mostrando: ", strong(nombre()), " · ",
              actionLink("ver_todos", "ver todos los países"))
    }
  })

  output$caja_antes <- renderValueBox(valueBox(
    fmt_pct(pct()$antes), "ganaba el local antes (2014-15 a 2018-19)",
    icon = icon("users"), color = "blue"
  ))
  output$caja_sin_publico <- renderValueBox(valueBox(
    fmt_pct(pct()$sin_publico),
    subtitulo_caja("ganó sin público (2020-21)", pct()$sin_publico - pct()$antes),
    icon = icon("user-slash"), color = "orange"
  ))
  output$caja_despues <- renderValueBox(valueBox(
    fmt_pct(pct()$despues),
    subtitulo_caja("gana con público de vuelta (2022-23 a 2025-26)",
                   pct()$despues - pct()$antes),
    icon = icon("users"), color = "blue"
  ))

  output$mapa <- renderLeaflet({
    leaflet(mapa, options = leafletOptions(minZoom = 1, worldCopyJump = TRUE)) |>
      setView(lng = 12, lat = 50, zoom = 3) |>
      addPolygons(data = mundo, fillColor = "#e4e3dd", fillOpacity = 1, color = "#ffffff",
                  weight = 0.6, options = pathOptions(interactive = FALSE)) |>
      addPolygons(
        layerId = ~codigo, fillColor = ~paleta_caida(caida), fillOpacity = 0.9,
        color = "#ffffff", weight = 1, label = etiquetas_mapa,
        highlightOptions = highlightOptions(weight = 2, color = "#0b0b0b", bringToFront = FALSE)
      ) |>
      addLegend(position = "topright", colors = COLORES_CAIDA, labels = ETIQUETAS_CAIDA,
                opacity = 0.9, title = HTML("Puntos que bajó<br>la victoria local"))
  })

  # Contorno del país elegido
  observe({
    p <- pais_sel()
    proxy <- clearGroup(leafletProxy("mapa"), "seleccion")
    if (!is.null(p)) {
      addPolygons(proxy, data = mapa[mapa$codigo == p, ], group = "seleccion", fill = FALSE,
                  color = "#0b0b0b", weight = 3, opacity = 1,
                  options = pathOptions(interactive = FALSE))
    }
  })

  # Página 2: tabla de partidos (sigue al país elegido en el mapa)
  partidos_sel <- reactive({
    p <- pais_sel()
    if (is.null(p)) partidos else partidos[partidos$pais == p, ]
  })

  output$seleccion_tabla <- renderUI({
    n <- format(nrow(partidos_sel()), big.mark = ",")
    if (is.null(pais_sel())) {
      tagList("Mostrando: ", strong("todos los países"), sprintf(" (%s partidos)", n))
    } else {
      tagList("Mostrando: ", strong(nombre()), sprintf(" (%s partidos) · ", n),
              actionLink("ver_todos_tabla", "ver todos los países"))
    }
  })

  output$tabla <- renderDT({
    datatable(
      partidos_sel()[, setdiff(names(partidos_sel()), "pais")],
      rownames = FALSE, filter = "top",
      # Sin scrollX: con él, las listas de los filtros quedan recortadas bajo el encabezado
      options = list(
        pageLength = 15, lengthMenu = c(15, 50, 100),
        language = list(url = "//cdn.datatables.net/plug-ins/1.13.6/i18n/es-ES.json"),
        # Los filtros de DT dicen "All"; al terminar de cargar la tabla se cambian a "Todos"
        initComplete = JS("function() {
          var cont = $(this.api().table().container());
          setTimeout(function() {
            cont.find('thead select').each(function() {
              if (this.selectize) { this.selectize.settings.placeholder = 'Todos'; this.selectize.updatePlaceholder(); }
            });
            cont.find('thead input[placeholder=\"All\"]').attr('placeholder', 'Todos');
          }, 0);
        }")
      )
    )
  }, server = TRUE)

  output$titulo_grafica <-renderText(paste0(nombre(), ": % de partidos ganados por temporada"))

  output$grafica <- renderPlot({
    s <- serie_temporal(localia, pais_sel())
    s <- s[s$temporada >= INICIO_GRAFICA, ]
    largo <- rbind(
      data.frame(temporada = s$temporada, pct = s$pct_local, quien = "Local"),
      data.frame(temporada = s$temporada, pct = s$pct_visita, quien = "Visitante")
    )
    largo$quien <- factor(largo$quien, levels = c("Local", "Visitante"))
    ultimo <- largo[largo$temporada == max(largo$temporada), ]
    antes  <- pct()$antes

    ggplot(largo, aes(temporada, pct, colour = quien)) +
      annotate("rect", xmin = 2019.5, xmax = 2020.5, ymin = -Inf, ymax = Inf,
               fill = COLOR_NARANJA, alpha = 0.18) +
      annotate("text", x = 2020, y = 64, label = "Sin público",
               colour = TINTA, size = 3.8, fontface = "bold") +
      geom_hline(yintercept = antes, linetype = "dashed", colour = TINTA, linewidth = 0.4) +
      geom_line(linewidth = 0.9) +
      geom_point(size = 1.6) +
      geom_text(data = ultimo, aes(label = quien), hjust = -0.2, colour = TINTA, size = 4) +
      scale_colour_manual(values = c(Local = COLOR_LOCAL, Visitante = COLOR_VISITA), name = NULL) +
      scale_x_continuous(breaks = INICIO_GRAFICA:2025L, labels = etiqueta_eje,
                         expand = expansion(add = c(0.5, 0.8))) +
      scale_y_continuous(labels = function(x) paste0(x, "%"), breaks = seq(20, 60, 10)) +
      coord_cartesian(ylim = c(15, 66), clip = "off") +
      labs(x = "Temporada", y = NULL,
           caption = sprintf("Línea punteada: el local ganaba %.1f%% antes (2014-15 a 2018-19)", antes)) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "top", legend.justification = "left",
            panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
            panel.grid.major.y = element_line(colour = "#e1e0d9"),
            axis.text = element_text(colour = "#898781"),
            axis.title.x = element_text(colour = TINTA, size = 11, margin = margin(t = 6)),
            axis.ticks.x = element_line(colour = "#c3c2b7"),
            axis.ticks.length.x = unit(4, "pt"),
            plot.caption = element_text(colour = TINTA, size = 11, hjust = 0),
            plot.caption.position = "plot",
            plot.margin = margin(5, 80, 5, 5))
  }, res = 96)
}

shinyApp(ui, server)
