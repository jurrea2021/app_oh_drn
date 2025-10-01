packs = c("leaflet.extras","shiny","terra","sf",
          "proj4","DT","dplyr","plotly","ncdf4")

install.packages(setdiff(packs, rownames(installed.packages()))) 


library(leaflet.extras)
library(shiny)
library(terra)
library(sf)
library(proj4)
library(DT)
library(dplyr)
library(plotly)
library(ncdf4)

ruta <- "data/"

source("./functions.R")

# RUTAS PARA LAS CAPAS GEOGRÁFICAS
ruta_rios <- paste0(ruta, "180flowdir_540flowdir_cut.gpkg")
ruta_jurisdiccion <- paste0(ruta, "CAR_Cmarca.gpkg")
ruta_basins_180 <- paste0(ruta, "BASINS_180_20250816.gpkg")
ruta_area_modelacion <- paste0(ruta, "AREA_MODELACION_20250829.gpkg")

# Ruta para el nc de escorrentía
ruta_escorrentia <- paste0(ruta, "Esc_pred_2018-01_2026-02.nc")

# Cargar datos de drenajes
dir_flujo <- terra::rast(paste0(ruta, "180_flowdir.tif"))
drenajes <- as.data.frame(dir_flujo, xy = TRUE)

# Cargar capas al inicio
capas_completas <- cargar_capas_completas()