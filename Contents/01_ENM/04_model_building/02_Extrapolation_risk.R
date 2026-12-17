
# =========================================================
# MOP analysis for extrapolation risk
# =========================================================

# Reduce spatial resolution of environmental variables

# Calibration area (M)

rm(list = ls(all = TRUE))

library(terra)

input_dir <- "./Contents/01_ENM/04_model_building/M/set_1"
output_dir <- "./Contents/01_ENM/04_model_building/MOP/M"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

files_M <- list.files(
  path = input_dir,
  pattern = "\\.asc$",
  full.names = TRUE); files_M

for (f in files_M) {
  r <- terra::rast(f)
  x <- terra::aggregate(r, fact = 5, fun = mean, na.rm = TRUE)
  
  terra::writeRaster(x,
    filename = file.path(output_dir, basename(f)),
    filetype = "AAIGrid",
    overwrite = TRUE)
}

# Projection area (G)

rm(list=ls(all=TRUE))

input_dir <- "./Contents/01_ENM/04_model_building/G/Set_1/Current"
output_dir <- "./Contents/01_ENM/04_model_building/MOP/G"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

files_G <- list.files(
  path = input_dir,
  pattern = "\\.asc$",
  full.names = TRUE); files_G

for (f in files_G) {
  r <- terra::rast(f)
  x <- terra::aggregate(r, fact = 5, fun = mean, na.rm = TRUE)
  
  terra::writeRaster(x,
                     filename = file.path(output_dir, basename(f)),
                     filetype = "AAIGrid",
                     overwrite = TRUE)
}


# =========================================================
# MOP
# =========================================================

rm(list=ls(all=TRUE))

library(kuenm)

rasters_m <- list.files("./Contents/01_ENM/04_model_building/MOP/M/", pattern = "\\.asc$",
                        full.names = TRUE)
mvars <- raster::stack(rasters_m)

rasters_g <- list.files("./Contents/01_ENM/04_model_building/MOP/G/", pattern = "\\.asc$",
                        full.names = TRUE)
gvars <- raster::stack(rasters_g)

resultado_mop <- kuenm_mop(M.variables = mvars, G.stack = gvars, percent = 10, 
                           comp.each = 2000)

raster::plot(resultado_mop)

raster::writeRaster(
  resultado_mop,
  filename = "./Contents/01_ENM/04_model_building/MOP/MOP_analysis.asc",
  format = "ascii",
  overwrite = TRUE)


