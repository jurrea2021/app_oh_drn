#
# App modelo de oferta hidrica
# DRN - CAR
#
# Define UI 

library(shiny)

ui <- fluidPage(
  titlePanel("MODELO DE OFERTA HÍDRICA DRN - CAR"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      # Selector de tipo de análisis
      h4("TIPO DE ANÁLISIS"),
      radioButtons("analysis_type", 
                   "Selecciona el tipo de análisis:",
                   choices = list(
                     "Análisis por Punto" = "punto",
                     "Análisis por Área" = "area"
                   ),
                   selected = "punto"),
      
      hr(), # Línea divisoria
      
      # Panel condicional para análisis por área
      conditionalPanel(
        condition = "input.analysis_type == 'area'",
        
        h4("IMPORTAR DATOS GEOESPACIALES"),
        p("Selecciona un archivo:"),
        tags$ul(
          tags$li("ZIP: shapefile completo (.shp, .shx, .dbf, .prj)"),
          tags$li("GPKG: archivo GeoPackage")
        ),
        
        fileInput("shapefile", 
                  "Cargar archivo geoespacial:",
                  accept = c(".zip", ".gpkg")),
        
        conditionalPanel(
          condition = "output.shapefile_loaded",
          br(),
          h5("Análisis de Escorrentía y Caudal:"),
          actionButton("analyze_runoff", "Analizar Escorrentía", 
                       class = "btn-success", width = "100%"),
          
          br(), br(),
          conditionalPanel(
            condition = "output.analysis_completed",
            downloadButton("download_csv", "Descargar CSV", 
                           class = "btn-info", width = "100%")
          )
        )
      ),
      
      # Panel condicional para análisis por punto
      conditionalPanel(
        condition = "input.analysis_type == 'punto'",
        h4("ANÁLISIS POR PUNTO"),
        p("Haz clic en el mapa para agregar puntos y realizar análisis por ubicación específica."),
        br(),
        p(strong("Instrucciones:")),
        tags$ul(
          tags$li("Utiliza las herramientas de dibujo en el mapa"),
          tags$li("Dibuja puntos en las ubicaciones de interés"),
          tags$li("Los marcadores automáticos aparecerán en las ubicaciones más cercanas de la red de drenajes")
        )
      ),
      
      hr(),
      
      # Panel de advertencias
      conditionalPanel(
        condition = "output.has_warnings",
        div(
          style = "background-color: #f8d7da; border: 1px solid #f5c6cb; border-radius: 4px; padding: 10px; margin-top: 10px;",
          h5(icon("exclamation-triangle"), " Advertencias:", style = "color: #721c24; margin-top: 0;"),
          htmlOutput("warnings_display")
        )
      )
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "main_tabs",
        tabPanel("GEOVISOR",
                 value = "tab_geovisor", 
                 # Mapa principal
                 leafletOutput("mymap", height = 600),
        ),
        tabPanel("Análisis de escorrentía y caudal en áreas",
                 value = "tab_analisis",
                 # Gráfico condicional para análisis por área
                 conditionalPanel(
                   condition = "input.analysis_type == 'area' && output.analysis_completed",
                   br(),
                   h4("Análisis de Escorrentía y Caudal"),
                   plotlyOutput("runoff_plot", height = 500)
                 ),
                 
                 # Mensaje para cuando no hay análisis completado en modo área
                 conditionalPanel(
                   condition = "input.analysis_type == 'area' && !output.analysis_completed",
                   br(),
                   div(style = "text-align: center; margin-top: 50px;",
                       h5("Carga un archivo geoespacial y haz clic en 'Analizar Escorrentía' para ver los resultados", 
                          style = "color: #666666;"))
                 )
        )
      )
    )
  )
)