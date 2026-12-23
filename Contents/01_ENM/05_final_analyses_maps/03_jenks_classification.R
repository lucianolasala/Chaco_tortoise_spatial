
# =====================================================
# Classification MaxEnt - Fisher-Jenks in M
# =====================================================

rm(list=ls())

library(terra)
library(classInt)

# 1. Configuration

m <- "./Contents/01_ENM/04_model_building/Final_model_stats/Statistics_E/calibration_mean.tif"

# 2. Cargar raster continuo

r <- rast(m)
stopifnot(nlyr(r) == 1)

# Raster must be clipped and masked to calibration area
# Extract all valid value

vals <- values(r, mat = FALSE)
vals <- vals[is.finite(vals)]

cat("Valid pixels:", length(vals), "\n")
cat("Unique values:", length(unique(vals)), "\n")

dim(r); ncell(r)

#-------------------------------------------------------------------------------
# Random sampling 5%
#-------------------------------------------------------------------------------

set.seed(123)

n5 <- round(length(vals) * 0.05)

samples5 <- sample(
  vals,
  size = n5,
  replace = FALSE)

# Fisher-Jenks 5%
time5 <- system.time({
  jenks5 <- classIntervals(
    samples5,
    n = 3,
    style = "fisher",
    largeN = Inf,
    warnLargeN = FALSE)
  
})

print(time5)
print(jenks5$brks)


#-------------------------------------------------------------------------------
# Random sample 10%
#-------------------------------------------------------------------------------

set.seed(123)

n10 <- round(length(vals) * 0.10)

sample10 <- sample(
  vals,
  size = n10,
  replace = FALSE)

# Fisher-Jenks 10%
time10 <- system.time({
  
  jenks10 <- classIntervals(
    sample10,
    n = 3,
    style = "fisher",
    largeN = Inf,
    warnLargeN = FALSE)
  
})

print(time10)
print(jenks10$brks)


#-------------------------------------------------------------------------------
# Muestra aleatoria del 20%
#-------------------------------------------------------------------------------

set.seed(123)

n20 <- round(length(vals) * 0.20)

sample20 <- sample(
  vals,
  size = n20,
  replace = FALSE)

# Fisher-Jenks 20%

time20 <- system.time({
  jenks20 <- classIntervals(
    sample20,
    n = 3,
    style = "fisher",
    largeN = Inf,
    warnLargeN = FALSE)
  
})

print(time20)
print(jenks20$brks)


#-----------------------------------------------
# Final classification using 20% of the pixels 
#-----------------------------------------------

# Cortes del analisis del 20 %
c1 <- jenks20$brks[2]
c2 <- jenks20$brks[3]

# Reclassification matrix

mat <- matrix(
  c(-Inf, c1, 1,
    c1, c2, 2,
    c2, Inf, 3),
    ncol = 3,
    byrow = TRUE)

# Classify complete raster

r_classes <- classify(r, mat, right = FALSE)

# Etiquetar categorias

levels(r_classes) <- data.frame(
  value = 1:3,
  Idoneidad = c("Low", "Intermediate", "High"))

plot(r_classes)

# Save raster

writeRaster(r_classes, "./Contents/01_ENM/04_model_building/final_models_rasters/Jenks_model_M.tif",
            overwrite = TRUE,
            datatype = "INT1U",
            gdal = c("COMPRESS=LZW"))


# =====================================================
# Area estimation for each category inside M (km2)
# =====================================================

areas <- zonal(
  cellSize(r_classes, unit = "km"),
  r_classes,
  fun = "sum",
  na.rm = TRUE)

print(areas)

write.csv(areas, "./Contents/01_ENM/07_tables/Jenks_areas.csv")


# =====================================================
# Fisher-Jenks classification stability
# Comparison between 5%, 10% and 20% inside M
# =====================================================

# Classify using breaks
clasificar_jenks <- function(r, cortes) {
  
  mat <- matrix(
    c(-Inf, cortes[2], 1,
      cortes[2], cortes[3], 2,
      cortes[3], Inf, 3),
      ncol = 3,
      byrow = TRUE)
  
  classify(r, mat, right = FALSE)
}

# Classify raster using each set of breaks

r_5  <- clasificar_jenks(r, jenks5$brks)
r_10 <- clasificar_jenks(r, jenks10$brks)
r_20 <- clasificar_jenks(r, jenks20$brks)

# Comparison
comparar_clases <- function(r1, r2) {
  
  cambios <- global(
    ifel(r1 != r2, 1, 0),
    "sum",
    na.rm = TRUE
  )[1, 1]
  
  validos <- global(
    !is.na(r1) & !is.na(r2),
    "sum",
    na.rm = TRUE
  )[1, 1]
  
  porcentaje <- 100 * cambios / validos
  
  return(c(
    Pixeles_cambiados = cambios,
    Porcentaje_cambio = porcentaje,
    Concordancia = 100 - porcentaje
  ))
}

# Comparisons
comparacion <- rbind(
  "5% vs 10%" = comparar_clases(r_5, r_10),
  "5% vs 20%" = comparar_clases(r_5, r_20),
  "10% vs 20%" = comparar_clases(r_10, r_20))

# Results
print(round(comparacion, 5))


# =====================================================
# Jenks classification across M and G
# =====================================================

# Load continuous suitability across M + G

r_cont <- rast("./Contents/01_ENM/04_model_building/final_models_rasters/Continuous_mosaic.tif")

# Apply Fisher-Jenks thresholds derived from M

r_classes_MG <- classify(
  r_cont,
  mat,
  right = FALSE)

levels(r_classes_MG) <- data.frame(ID = 1:3,
  class = c("Low", "Intermediate", "High"))

plot(r_classes_MG)

writeRaster(r_classes_MG, "./Contents/01_ENM/04_model_building/final_models_rasters/Jenks_model_MG.tif",
            overwrite = TRUE,
            datatype = "INT1U",
            gdal = c("COMPRESS=LZW"))
