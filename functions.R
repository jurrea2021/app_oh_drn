###
# Función para transformar coordenadas proyectadas
transform_coordinates <- function(longitude, latitude) {
  
  library(sf)
  
  # Crear un punto sf con las coordenadas de entrada (WGS 84)
  point_wgs84 <- st_point(c(longitude, latitude))
  point_sf <- st_sfc(point_wgs84, crs = 4326)  # EPSG:4326 (WGS 84)
  
  # Transformar a EPSG:9377
  point_transformed <- st_transform(point_sf, crs = "+proj=tmerc +lat_0=4 +lon_0=-73 +k=0.9992 +x_0=5000000 +y_0=2000000 +ellps=GRS80 +towgs84=0,0,0,0,0,0,0 +units=m +no_defs +type=crs")
  
  # Extraer las coordenadas transformadas
  coords <- st_coordinates(point_transformed)
  
  # Retornar las coordenadas como un data frame
  result <- data.frame(
    original_lon = longitude,
    original_lat = latitude,
    transformed_x = coords[1],
    transformed_y = coords[2],
    source_crs = "EPSG:4326 (WGS 84)",
    target_crs = "EPSG:9377"
  )
  
  return(result)
}


###
# Función para transformar coordenadas geográficas
transform_coordinates_geo <- function(longitude, latitude) {
  
  library(sf)
  
  # Crear un punto sf con las coordenadas de entrada (WGS 84)
  point_wgs84 <- st_point(c(longitude, latitude))
  point_sf <- st_sfc(point_wgs84, crs = "+proj=tmerc +lat_0=4 +lon_0=-73 +k=0.9992 +x_0=5000000 +y_0=2000000 +ellps=GRS80 +towgs84=0,0,0,0,0,0,0 +units=m +no_defs +type=crs")
  
  # Transformar a EPSG:9377
  point_transformed <- st_transform(point_sf, crs = 4326)
  
  # Extraer las coordenadas transformadas
  coords <- st_coordinates(point_transformed)
  
  # Retornar las coordenadas como un data frame
  result <- data.frame(
    original_x = longitude,
    original_y = latitude,
    transformed_lon = coords[1],
    transformed_lat = coords[2],
    source_crs = "EPSG:9377",
    target_crs = "EPSG:4326 (WGS 84)"
  )
  
  return(result)
}


###
# Función para ubicar el drenaje mas cercano
locate_drainage <- function(lon,lat,tif_drenajes) {
  resultado <- transform_coordinates(longitude = lon, latitude = lat)
  
  punto <- c(resultado$transformed_x, resultado$transformed_y)
  dist <- sqrt((tif_drenajes$x - punto[1])^2 + (tif_drenajes$y - punto[2])^2) |> which.min()
  
  resultado_geo <- transform_coordinates_geo(longitude = tif_drenajes[dist,]$x,
                                             latitude = tif_drenajes[dist,]$y)
  return(resultado_geo)
}


###
# Función para procesar archivo geoespacial (shapefile o geopackage)
process_geospatial_file <- function(input_file) {
  
  library(sf)
  
  file_extension <- tools::file_ext(tolower(input_file$name))
  
  if(file_extension == "zip") {
    # Procesar shapefile
    temp_dir <- tempdir()
    
    # Extraer archivos del ZIP
    zip_files <- unzip(input_file$datapath, exdir = temp_dir)
    
    # Buscar el archivo .shp
    shp_file <- zip_files[grepl("\\.shp$", zip_files, ignore.case = TRUE)]
    
    if(length(shp_file) == 0) {
      stop("No se encontró archivo .shp en el ZIP")
    }
    
    # Leer el shapefile
    geospatial_data <- st_read(shp_file[1], quiet = TRUE)
    
  } else if(file_extension == "gpkg") {
    # Procesar geopackage
    geospatial_data <- st_read(input_file$datapath, quiet = TRUE)
    
  } else {
    stop("Formato de archivo no soportado. Use archivos .zip (shapefile) o .gpkg (geopackage)")
  }
  
  # Transformar a WGS84 si no está en ese sistema
  current_crs <- st_crs(geospatial_data)
  # if(!is.na(st_crs(geospatial_data)) && st_crs(geospatial_data)$epsg != 4326) {
  if(!is.na(current_crs) && !is.null(current_crs$epsg) && current_crs$epsg != 4326) {
    geospatial_data <- st_transform(geospatial_data, crs = 4326)
  }
  
  return(geospatial_data)
}


###
# Función para procesar escorrentía y caudal
process_runoff_data <- function(polygon_data, ruta) {
  
  library(terra)
  
  # Cargar datos de escorrentía
  esc_raster <- terra::rast(ruta_escorrentia)
  
  # Extraer valores promedio para el polígono
  valores_extraidos <- terra::extract(esc_raster, polygon_data, fun = mean, na.rm = TRUE)
  valores_extraidos <- t(valores_extraidos)
  valores_extraidos <- as.data.frame(valores_extraidos)
  valores_extraidos$tipo <- rownames(valores_extraidos)
  
  # Factor de conversión
  factor_conv <- (1/1000) * (1/86400)
  valores_extraidos$caudal <- valores_extraidos$V1 * as.numeric(st_area(polygon_data)) * factor_conv
  valores_extraidos <- valores_extraidos[-1,]
  
  # Crear fechas
  fechas <- seq(as.Date("2024-03-12"), as.Date("2024-03-12") + dim(valores_extraidos)[1] - 1)
  valores_extraidos$fecha <- fechas
  valores_extraidos$tipo <- NULL
  rownames(valores_extraidos) <- NULL
  names(valores_extraidos)[1] <- "escorrentia"
  valores_extraidos <- valores_extraidos[c("fecha", "escorrentia", "caudal")]
  valores_extraidos$escorrentia = round(valores_extraidos$escorrentia,1)
  valores_extraidos$caudal = round(valores_extraidos$caudal,3)
  
  return(valores_extraidos)
}


###
# Función para validar ubicación de punto
validate_point_location <- function(longitude, latitude, validation_layers) {
  
  library(terra)
  library(sf)
  
  warnings <- c()
  
  # Transformar punto a EPSG:9377 para las validaciones
  resultado_coord <- transform_coordinates(longitude, latitude)
  punto <- c(resultado_coord$transformed_x, resultado_coord$transformed_y)
  
  punto_sf <- sf::st_point(punto) %>% 
    sf::st_sfc(crs = 9377) %>%  
    sf::st_sf()
  
  # Validar si está dentro de las cuencas de 180 metros
  if(!is.null(validation_layers$basins_180)) {
    tryCatch({
      cruce_basins <- terra::intersect(terra::vect(validation_layers$basins_180), terra::vect(punto_sf))
      if(nrow(cruce_basins) == 0) {
        warnings <- c(warnings, "El punto se encuentra fuera de las cuencas de modelación.")
      }
    }, error = function(e) {
      warnings <- c(warnings, "Error al validar ubicación en cuencas de modelación.")
    })
  }
  
  # Validar si está dentro del área de modelación
  if(!is.null(validation_layers$area_modelacion)) {
    tryCatch({
      cruce_area <- terra::intersect(terra::vect(validation_layers$area_modelacion), terra::vect(punto_sf))
      if(nrow(cruce_area) == 0) {
        warnings <- c(warnings, "El punto se encuentra fuera del área de modelación.")
      }
    }, error = function(e) {
      warnings <- c(warnings, "Error al validar ubicación en área de modelación.")
    })
  }
  
  # Validar si está dentro de la jurisdicción CAR
  if(!is.null(validation_layers$car_jurisdiccion)) {
    tryCatch({
      cruce_car <- terra::intersect(terra::vect(validation_layers$car_jurisdiccion), terra::vect(punto_sf))
      if(nrow(cruce_car) == 0) {
        warnings <- c(warnings, "El punto se encuentra fuera de la jurisdicción CAR Cundinamarca.")
      }
    }, error = function(e) {
      warnings <- c(warnings, "Error al validar ubicación en jurisdicción CAR.")
    })
  }
  
  return(warnings)
}


###
# Función para validar ubicación dentro de una región
validate_area_location <- function(polygon_data, validation_layers) {
  library(sf)
  
  warnings <- c()
  
  # Transformar polígono a EPSG:9377 si es necesario
  if(st_crs(polygon_data)$epsg != 9377) {
    polygon_9377 <- st_transform(polygon_data, crs = 9377)
  } else {
    polygon_9377 <- polygon_data
  }
  
  # Validar intersección con jurisdicción CAR
  if(!is.null(validation_layers$car_jurisdiccion)) {
    resultado_car <- tryCatch({
      # Asegurar que car_jurisdiccion esté en EPSG:9377
      if(st_crs(validation_layers$car_jurisdiccion)$epsg != 9377) {
        car_jurisdiccion_9377 <- st_transform(validation_layers$car_jurisdiccion, crs = 9377)
      } else {
        car_jurisdiccion_9377 <- validation_layers$car_jurisdiccion
      }
      
      # Intersección usando sf
      cruce_car <- suppressWarnings(st_intersection(car_jurisdiccion_9377, polygon_9377))
      
      # Calcular áreas usando sf
      area_cruce <- sum(st_area(cruce_car))
      area_poligono <- sum(st_area(polygon_9377))
      porc_car <- (area_cruce / area_poligono) * 100
      
      list(resultado = as.numeric(porc_car), warning_msg = NULL)
    }, warning = function(w) {
      list(resultado = NULL, warning_msg = w$message)
    })
    
    if(as.numeric(resultado_car$resultado) == 0) {
      warnings <- c(warnings, "Su capa geográfica se encuentra completamente fuera de la jurisdicción CAR Cundinamarca.")
      
    } else if (as.numeric(resultado_car$resultado) >= 0.1 & as.numeric(resultado_car$resultado) < 99) {
      warnings <- c(warnings, paste0("Su capa geográfica se encuentra parcialmente fuera de la jurisdicción CAR Cundinamarca (",
                                     round(100 - resultado_car$resultado, 1), "% por fuera)."))
    }
    
  }
  
  # Validar intersección con área de modelación
  if(!is.null(validation_layers$area_modelacion)) {
    resultado_area <- tryCatch({
      # Asegurar que area_modelacion esté en EPSG:9377
      if(st_crs(validation_layers$area_modelacion)$epsg != 9377) {
        area_modelacion_9377 <- st_transform(validation_layers$area_modelacion, crs = 9377)
      } else {
        area_modelacion_9377 <- validation_layers$area_modelacion
      }
      
      # Intersección usando sf
      cruce_area <- suppressWarnings(st_intersection(area_modelacion_9377, polygon_9377))
      
      # Calcular áreas usando sf
      area_cruce <- sum(st_area(cruce_area))
      area_poligono <- sum(st_area(polygon_9377))
      porc_area <- (area_cruce / area_poligono) * 100
      
      list(resultado = as.numeric(porc_area), warning_msg = NULL)
    }, warning = function(w) {
      list(resultado = NULL, warning_msg = w$message)
    })
    
    if(as.numeric(resultado_area$resultado) == 0) {
      warnings <- c(warnings, "Su capa geográfica se encuentra completamente fuera del área de modelación.")
      
    } else if (as.numeric(resultado_area$resultado) >= 0.1 & as.numeric(resultado_area$resultado) < 99) {
      warnings <- c(warnings, paste0("Su capa geográfica se encuentra parcialmente fuera del área de modelación (",
                                     round(100 - resultado_area$resultado, 3), "% por fuera)."))
    }
  }
  
  return(warnings)
}


###
# Función para cargar capas geográficas de referencia
cargar_capas_completas <- function() {

  library(sf)

  capas <- list(
    rios = NULL,
    jurisdiccion = NULL,
    car_jurisdiccion = NULL,
    basins_180 = NULL,
    area_modelacion = NULL
  )

  # Cargar capa de ríos
  rios_data <- st_read(ruta_rios, quiet = TRUE)
  if(!is.na(st_crs(rios_data)) && st_crs(rios_data)$epsg != 4326) {
    rios_data <- st_transform(rios_data, crs = 4326)
  }
  capas$rios <- rios_data

  # Cargar capa de jurisdicción para visualización
  jurisdiccion_data <- st_read(ruta_jurisdiccion, quiet = TRUE)
  if(!is.na(st_crs(jurisdiccion_data)) && st_crs(jurisdiccion_data)$epsg != 4326) {
    jurisdiccion_data <- st_transform(jurisdiccion_data, crs = 4326)
  }
  capas$jurisdiccion <- jurisdiccion_data

  # Cargar capa de jurisdicción CAR para validaciones (en EPSG:9377)
  car_data <- st_read(ruta_jurisdiccion, quiet = TRUE)
  if(st_crs(car_data)$epsg != 9377) {
    car_data <- st_transform(car_data, crs = 9377)
  }
  capas$car_jurisdiccion <- car_data

  # Cargar capa de cuencas 180
  basins_data <- st_read(ruta_basins_180, quiet = TRUE)
  if(st_crs(basins_data)$epsg != 9377) {
    basins_data <- st_transform(basins_data, crs = 9377)
  }
  capas$basins_180 <- basins_data

  # Cargar área de modelación
  area_data <- st_read(ruta_area_modelacion, quiet = TRUE)
  if(st_crs(area_data)$epsg != 9377) {
    area_data <- st_transform(area_data, crs = 9377)
  }
  capas$area_modelacion <- area_data

  return(capas)
}

