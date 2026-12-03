
# =====================================================
# Final model statistics
# =====================================================
# Calculate pixel-wise mean and standard deviation of
# final replicated Maxent models for the calibration
# area (M) and geographic projection area (G).
# =====================================================

library(kuenm)

library(kuenm)
library(terra)
library(stars)
library(stringr)
library(tidyverse)

sp_name <- "C_chilensis"
fmod_dir <- "./Contents/01_ENM/04_model_building/final_models_with_proj"
format <- "asc"
project <- TRUE
stats <- c("mean", "sd")
rep <- TRUE
scenarios <- list.dirs("./Contents/01_ENM/04_model_building/G/set_1", 
                       full.names = FALSE, recursive = FALSE)
ext_type <- "E"
out_dir <- "./Contents/01_ENM/04_model_building/final_model_stats"

kuenm_modstats(sp.name = sp_name, fmod.dir = fmod_dir, format = format, project = project, 
               statistics = stats, replicated = rep, proj.scenarios = scenarios, 
               ext.type = ext_type, out.dir = out_dir)


# =====================================================
# Raster mosaicking: final continuous suitability model
# =====================================================

chilensis_m <- terra::rast("./Contents/01_ENM/04_model_building/final_model_stats/Statistics_E/calibration_mean.tif")
chilensis_g <- terra::rast("./Contents/01_ENM/04_model_building/final_model_stats/Statistics_E/Current_mean.tif")

cont <- terra::mosaic(chilensis_m, chilensis_g, fun="mean")
plot(cont)

writeRaster(cont, "./Contents/01_ENM/04_model_building/final_model_stats/Statistics_E/continuous_mosaic.tif")

