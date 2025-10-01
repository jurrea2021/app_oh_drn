#
# This is the server logic of a Shiny web application. You can run the
# application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

library(shiny)

source("./global.R")

# Define server logic 
server <- function(input, output, session) {
  
  ###
  # Variables reactivas
  shapefile_data <- reactiveVal(NULL)
  runoff_data <- reactiveVal(NULL)
  current_warnings <- reactiveVal(c())
  
  
  ###
  # Cambiar al tab Geovisor cuando se selecciona análisis por punto
  observeEvent(input$analysis_type, {
    if(input$analysis_type == "punto") {
      updateTabsetPanel(session, "main_tabs", selected = "tab_geovisor")
    }
  })
  
  
  ###
  # Procesar polígono geoespacial cuando se carga, en el modo de análisis de área
  observeEvent(input$shapefile, {
    req(input$shapefile)
    req(input$analysis_type == "area")
    
    tryCatch({
      showModal(modalDialog(
        title = "Procesando...",
        "Cargando archivo geoespacial y validando ubicación, por favor espera...",
        footer = NULL,
        easyClose = FALSE
      ))
      
      # Procesar el archivo
      sf_data <- process_geospatial_file(input$shapefile)
      shapefile_data(sf_data)
      
      # Limpiar datos de análisis anterior
      runoff_data(NULL)
      
      
      # Centrar automáticamente el mapa en el polígono cargado
      bbox <- st_bbox(sf_data)
      
      leafletProxy("mymap") %>%
        fitBounds(lng1 = as.numeric(bbox["xmin"]), lat1 = as.numeric(bbox["ymin"]),
                  lng2 = as.numeric(bbox["xmax"]), lat2 = as.numeric(bbox["ymax"]))
      
      removeModal()
      
      file_type <- if(tools::file_ext(tolower(input$shapefile$name)) == "gpkg") "GeoPackage" else "Shapefile"
      showNotification(paste(file_type, "cargado exitosamente"), type = "message")
      
      
      # print(sf_data)
      
      # # Validar ubicación del área
      warnings <- try(validate_area_location(sf_data, capas_completas),silent = T)
      # print(class(warnings))
      current_warnings(warnings)
      
      # Mostrar advertencias si existen
      if(length(warnings) > 0) {
        showNotification("Se detectaron advertencias de ubicación. Revisa el panel lateral.",
                         type = "warning", duration = 5)
      }
      
      
    }, error = function(e) {
      removeModal()
      showNotification(paste("Error al cargar archivo:", e$message), 
                       type = "error", duration = 10)
    })
    
    
    
  })
  
  
  ###
  # Limpiar datos cuando se cambia el tipo de análisis (área o punto)
  observeEvent(input$analysis_type, {
    if(input$analysis_type == "punto") {
      shapefile_data(NULL)
      runoff_data(NULL)
    }
    current_warnings(c())
    
    # Limpiar marcadores al cambiar a modo punto
    if(input$analysis_type == "punto") {
      leafletProxy("mymap") %>%
        clearGroup("Punto dibujado") %>%
        clearGroup("auto_markers")
    }
  })
  
  
  ###
  # Analizar escorrentía
  observeEvent(input$analyze_runoff, {
    req(shapefile_data())
    req(input$analysis_type == "area")
    
    showModal(modalDialog(
      title = "Procesando análisis...",
      "Analizando datos de escorrentía y caudal, por favor espera...",
      footer = NULL,
      easyClose = FALSE
    ))
    
    tryCatch({
      result <- process_runoff_data(shapefile_data(), ruta)
      
      if(is.null(result)) {
        stop("No se pudieron procesar los datos de escorrentía. Verifica que los archivos NetCDF estén disponibles.")
      }
      
      runoff_data(result)
      removeModal()
      
      updateTabsetPanel(session, "main_tabs", selected = "tab_analisis")
      
      showNotification("Análisis de escorrentía completado exitosamente", type = "message")
      
    }, error = function(e) {
      removeModal()
      showNotification(paste("Error en el análisis:", e$message), 
                       type = "error", duration = 10)
    })
  })
  
  
  ###
  # Variables reactivas para verificar estados
  output$shapefile_loaded <- reactive({
    !is.null(shapefile_data()) && input$analysis_type == "area"
  })
  outputOptions(output, "shapefile_loaded", suspendWhenHidden = FALSE)
  
  output$analysis_completed <- reactive({
    !is.null(runoff_data()) && input$analysis_type == "area"
  })
  outputOptions(output, "analysis_completed", suspendWhenHidden = FALSE)
  
  output$has_warnings <- reactive({
    length(current_warnings()) > 0
  })
  outputOptions(output, "has_warnings", suspendWhenHidden = FALSE)
  
  
  ###
  # Renderizar advertencias
  output$warnings_display <- renderUI({
    warnings <- current_warnings()
    if(length(warnings) > 0) {
      tags$ul(
        lapply(warnings, function(w) {
          tags$li(w, style = "color: #721c24; margin-bottom: 5px;")
        })
      )
    }
  })
  
  
  ###
  # Renderizar el mapa
  output$mymap <- renderLeaflet({
    
    # Mapa Base con la capa de la CAR y de Drenajes
    bbox2 <- st_bbox(capas_completas$jurisdiccion) # Extensión de la CAR
    
    map <- leaflet() %>%
      addTiles() %>%
      # setView(lng = -74.075577, lat = 4.848292, zoom = 10)
      fitBounds(lng1 = as.numeric(bbox2["xmin"]), lat1 = as.numeric(bbox2["ymin"]),
                lng2 = as.numeric(bbox2["xmax"]), lat2 = as.numeric(bbox2["ymax"])) %>% 
      addPolygons(
        data = capas_completas$jurisdiccion,
        group = "jurisdicción CAR",
        fillColor = "transparent",
        color = "red",
        weight = 2,
        fillOpacity = 0,
        opacity = 1,
        popup = ~paste0("<b>Jurisdicción CAR Cundinamarca</b>")
      ) %>% 
      addPolylines(
        data = capas_completas$rios,
        group = "Drenajes",
        color = "blue",
        weight = 2,
        opacity = 0.4,
        popup = ~paste0("<b>Río</b>")
      )

    # En función del tipo de análisis, cambian las capas activas del mapa 
    if(input$analysis_type == "punto") {
      
      legend_html <- "
      <div style='background-color: rgba(255,255,255,0.9); padding: 10px; border-radius: 5px; border: 1px solid #ccc; font-size: 12px; line-height: 1.4;'>
        <div style='font-weight: bold; margin-bottom: 8px; font-size: 14px;'>Leyenda</div>
        <div style='margin-bottom: 6px;'>
          <span style='color: red; margin-right: 8px;'>■</span>
          Jurisdicción CAR
        </div>
        <div style='margin-bottom: 6px;'>
          <span style='color: blue; font-weight: bold; margin-right: 8px;'>━</span>
          Red de Drenajes
        </div>
        <div style='margin-bottom: 6px;'>
          <span style='display: inline-block; width: 10px; height: 10px; background-color: #3388ff; border-radius: 50%; margin-right: 8px; border: 1px solid white;'></span>
          Punto Dibujado
        </div>
        <div>
          <span style='display: inline-block; width: 10px; height: 10px; background-color: #FF6B35; border-radius: 50%; margin-right: 8px; border: 1px solid white;'></span>
          Punto en Drenaje
        </div>
      </div>"
      
      map <- map %>%
        addDrawToolbar(
          targetGroup = 'Punto dibujado',
          polylineOptions = F,
          polygonOptions = F,
          circleOptions = F,
          rectangleOptions = F,
          circleMarkerOptions = F
        ) %>%
        addLayersControl(
          overlayGroups = c('Punto dibujado', 'jurisdicción CAR', 'Drenajes'), 
          options = layersControlOptions(collapsed = FALSE)
        ) %>%
        addControl(html = legend_html, position = "bottomleft")
      
    } else {
      
      legend_html <- "
      <div style='background-color: rgba(255,255,255,0.9); padding: 10px; border-radius: 5px; border: 1px solid #ccc; font-size: 12px; line-height: 1.4;'>
        <div style='font-weight: bold; margin-bottom: 8px; font-size: 14px;'>Leyenda</div>
        <div style='margin-bottom: 6px;'>
          <span style='color: red; margin-right: 8px;'>■</span>
          Jurisdicción CAR
        </div>
        <div style='margin-bottom: 6px;'>
          <span style='color: #FFD700; margin-right: 8px;'>■</span>
          Área de Análisis
        </div>
        <div style='margin-bottom: 6px;'>
          <span style='color: blue; font-weight: bold; margin-right: 8px;'>━</span>
          Red de Drenajes
        </div>
      </div>"
      
      map <- map %>%
        addLayersControl(
          overlayGroups = c('Área de Análisis', 'jurisdicción CAR', 'Drenajes'), 
          options = layersControlOptions(collapsed = FALSE)
        ) %>%
        addControl(html = legend_html, position = "bottomleft")
    }
    
    return(map)
  })
  
  
  ###
  # Actualizar mapa cuando cambian los datos geoespaciales
  observe({
    req(input$analysis_type == "area")
    req(shapefile_data())
    
    proxy <- leafletProxy("mymap")
    proxy %>% clearGroup("Área de Análisis")
    
    proxy %>% addPolygons(
      data = shapefile_data(),
      group = "Área de Análisis",
      fillColor = "yellow",
      color = "black",
      weight = 3,
      fillOpacity = 0.5,
      popup = ~paste0("<b>Área de Análisis - ID:</b> ", 1:nrow(shapefile_data()))
    )
  })
  
  
  ###
  # Renderizar gráfico de plotly
  output$runoff_plot <- renderPlotly({
    req(runoff_data())
    req(input$analysis_type == "area")
    
    datos <- runoff_data()
    
    p <- plot_ly(data = datos) %>%
      add_bars(x = ~fecha, y = ~escorrentia, 
               name = "Escorrentía", 
               yaxis = "y1",
               marker = list(color = "lightblue", opacity = 0.7)) %>%
      add_lines(x = ~fecha, y = ~caudal, 
                name = "Caudal", 
                yaxis = "y2",
                line = list(color = "red", width = 2)) %>%
      layout(
        title = "Escorrentía y Caudal por Fecha",
        margin = list(l = 50, r = 80, b = 80, t = 50, pad = 4),
        xaxis = list(title = "Fecha"),
        yaxis = list(
          title = "Escorrentía (mm)",
          side = "left",
          color = "blue"
        ),
        yaxis2 = list(
          title = "Caudal (m3/s)",
          side = "right",
          overlaying = "y",
          color = "red"
        ),
        legend = list(
          orientation = "h",
          x = 0.5,
          xanchor = "center",
          y = -0.15,
          yanchor = "top"
        )
      )
    
    return(p)
  })
  
  
  ###
  # Funcionalidad para descargar CSV
  output$download_csv <- downloadHandler(
    filename = function() {
      paste("analisis_escorrentia_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      req(runoff_data())
      req(input$analysis_type == "area")
      write.csv(runoff_data(), file, row.names = FALSE)
    }
  )
  
  
  ###
  # Funcionalidad para dibujar puntos (solo activa para análisis por punto)
  observeEvent(input$mymap_draw_new_feature, {
    req(input$analysis_type == "punto")
    
    feature <- input$mymap_draw_new_feature
    longitude <- feature$geometry$coordinates[[1]]
    latitude <- feature$geometry$coordinates[[2]]
    
    # Limpiar marcadores anteriores antes de agregar nuevos
    leafletProxy("mymap") %>%
      clearGroup("Punto dibujado") #%>%
    #clearGroup("auto_markers")
    
    # Agregar el marcador dibujado con color azul (por defecto de Leaflet)
    leafletProxy("mymap") %>%
      addMarkers(
        lng = longitude,
        lat = latitude,
        group = "Punto dibujado",
        popup = paste0("<b>Punto Dibujado</b><br>",
                       "Longitud: ", round(longitude, 6), "<br>",
                       "Latitud: ", round(latitude, 6)),
        layerId = "drawn_marker"
      )
    
    # Validar ubicación del punto
    warnings <- validate_point_location(longitude, latitude, capas_completas)
    current_warnings(warnings)
    
    # Mostrar advertencias si existen
    if(length(warnings) > 0) {
      showNotification("Se detectaron advertencias de ubicación. Revisa el panel lateral.", 
                       type = "warning", duration = 5)
    }
    
    # Ubicar drenaje
    if(!is.null(drenajes)) {
      
      # Ubicacion drenaje mas cercano
      resultado_geo <- locate_drainage(longitude,latitude,drenajes)
      
      # Crear un ícono personalizado para el marcador automático (color naranja)
      auto_icon <- awesomeIcons(
        icon = 'tint',
        iconColor = 'white',
        library = 'fa',
        markerColor = 'orange'
      )
      
      leafletProxy("mymap") %>%
        addAwesomeMarkers(
          lng = resultado_geo$transformed_lon, 
          lat = resultado_geo$transformed_lat,
          group = "Punto dibujado",
          popup = paste0("<b>Punto en Drenaje Más Cercano</b><br>",
                         "Longitud: ", round(resultado_geo$transformed_lon, 6), "<br>",
                         "Latitud: ", round(resultado_geo$transformed_lat, 6), "<br>",
                         "<i>Ubicación automática en red de drenajes</i>"),
          layerId = "auto_marker",
          icon = auto_icon
        )
    }
  })
  
}