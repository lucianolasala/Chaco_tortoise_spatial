# ============================================================================
# MAPBIOMAS 2023 -> GRILLA EXACTA DE MAXENT + DIAGNOSTICO DE ERRORES
# Proyecto: Chelonoidis chilensis
# ============================================================================
# OBJETIVOS
#  1. Conservar un mosaico categorico permanente de los tiles originales (~30 m).
#  2. Calcular cobertura y proporciones de cinco clases en la grilla de Maxent.
#  3. Contar como validas SOLO las clases 1:5 (nunca los ceros).
#  4. Guardar diagnosticos de valores inesperados, sumas y cobertura.
#  5. Facilitar la comparacion espacial con limites de tiles, rios y M en QGIS.
#
# NOTAS IMPORTANTES
#  - Los tiles de entrada deben estar armonizados a 1:5 desde GEE.
#  - La carpeta de tiles debe contener SOLO los tiles originales de MapBiomas.
#  - El mosaico y los productos derivados se guardan en carpetas separadas.
#  - Se preservan los valores originales en el mosaico; los valores distintos
#    de 1:5 se excluyen SOLO del calculo de proporciones.
#  - Este script no reemplaza la comprobacion de las clases originales en GEE.
#  - La reproyeccion por vecino mas cercano puede modificar bordes; se informa.
#  - No se normalizan proporciones a posteriori para ocultar discrepancias.
# ============================================================================

rm(list=ls())
library(terra)

# ============================================================================
# 1. RUTAS Y PARAMETROS
# ============================================================================
base_dir    <- "D:/LFLS/Analyses/C_chilensis_EMN"
tiles_dir   <- file.path(base_dir, "MapBiomas")
maxent_file <- file.path(base_dir, "Molde_MapBiomas", "continuo.tif")
mosaic_dir  <- file.path(base_dir, "MapBiomas_Mosaic")
out_dir     <- file.path(base_dir, "MapBiomas_1km")
diag_dir    <- file.path(base_dir, "MapBiomas_Diagnostics")
tmp_dir     <- file.path(base_dir, "MapBiomas_processing_tmp")

# Opcional: ruta a poligono de ecorregiones disuelto M, si se desea aplicar
# una mascara geografica adicional. Dejar NA si no se conoce la ruta.
# Ejemplo: m_file <- "D:/.../Ecoregions_chilensis_diss.shp"

m_file <- "D:/LFLS/Analyses/C_chilensis_EMN/Vectores/Ecoregions/Ecoregions_chilensis_diss.shp"

# Umbral para considerar un error relevante en la suma de proporciones.
tol <- 1e-4

# Segundo umbral para identificar errores superiores al 1%.
large_error_threshold <- 0.01

# TRUE: recalcula mosaico y proporciones, sobrescribiendo salidas existentes.
# FALSE: reutiliza mosaico existente, pero recalcula las proporciones.

rebuild_mosaic <- FALSE

# FALSE: conserva temporales para investigar; TRUE: los elimina al finalizar.
remove_temp_on_success <- TRUE

for (d in c(mosaic_dir, out_dir, diag_dir, tmp_dir)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}
terraOptions(tempdir = tmp_dir, memfrac = 0.6, progress = 1)

cat("\n==== MAPBIOMAS 2023: INICIO ====\n")

# ============================================================================
# 2. PLANTILLA MAXENT E INSUMOS
# ============================================================================

if (!file.exists(maxent_file)) stop("No existe el raster Maxent: ", maxent_file)
mx <- rast(maxent_file)
if (nlyr(mx) != 1) stop("La plantilla Maxent debe tener una sola banda.")
cat("\nPlantilla Maxent:\n")
print(mx)

# Los nombres de los tiles se toman SOLO de la carpeta original (no recursivo).

mb_files <- sort(list.files(
  tiles_dir, pattern = "\\.tif$", full.names = TRUE, ignore.case = TRUE))

# Excluir, por precaucion, cualquier mosaico que se hubiera copiado ahi.

mb_files <- mb_files[!grepl("mosaic|diagnostic|error|coverage|prop_",
                            basename(mb_files), ignore.case = TRUE)]

if (length(mb_files) == 0) stop("No se encontraron tiles originales en: ", tiles_dir)
cat("\nTiles originales (", length(mb_files), "):\n", sep = "")
print(basename(mb_files))

write.csv(data.frame(tile = basename(mb_files), path = mb_files),
          file.path(diag_dir, "MB2023_input_tiles.csv"), row.names = FALSE)

# ============================================================================
# 3. MOSAICO CATEGORICO PERMANENTE (SIN MODIFICAR LOS CODIGOS)
# ============================================================================

mosaic_file <- file.path(mosaic_dir, "MB2023_mosaic_30m.tif")

if (rebuild_mosaic || !file.exists(mosaic_file)) {
  
  cat("\nConstruyendo mosaico categorico permanente...\n")
  
  mb_tiles <- lapply(mb_files, rast)
  
  # Verificar que todos los tiles tengan una sola banda
  if (!all(vapply(mb_tiles, nlyr, numeric(1)) == 1)) {
    stop("Todos los tiles deben tener una sola banda.")
  }
  
  # Crear colección de rasters
  mb_collection <- sprc(mb_tiles)
  
  # Construir y guardar mosaico permanente
  mb <- mosaic(
    mb_collection,
    fun = "first",
    filename = mosaic_file,
    overwrite = TRUE,
    wopt = list(
      datatype = "INT1U",
      gdal = "COMPRESS=LZW"
    )
  )
  
  rm(mb_tiles, mb_collection)
  gc()
  
} else {
  
  cat("\nReutilizando mosaico existente: ",
      mosaic_file, "\n", sep = "")
  
  mb <- rast(mosaic_file)
}


# IMPORTANTE: freq() puede omitir valores declarados como NoData por el TIFF.
# Los ceros que aparecen como NA a causa del metadato NoData requieren
# inspeccion adicional de los tiles originales, no pueden recuperarse aqui.

class_freq <- freq(mb)
write.csv(class_freq, file.path(diag_dir, "MB2023_mosaic_frequencies.csv"),
          row.names = FALSE)
cat("\nFrecuencia de valores categoricos del mosaico:\n")
print(class_freq)

# Identificar codigos fuera del conjunto valido 1:5 en el mosaico ORIGINAL.
# El raster diagnostico marca valores inesperados con 1 y el resto con NA.
invalid_30m_file <- file.path(diag_dir, "MB2023_unexpected_codes_30m.tif")
invalid_30m <- ifel(!is.na(mb) & (mb < 1 | mb > 5), 1, NA,
                    filename = invalid_30m_file, overwrite = TRUE,
                    wopt = list(datatype = "INT1U", gdal = "COMPRESS=LZW"))
cat("\nNumero de pixeles 30m con codigos distintos de 1:5:\n")
print(global(invalid_30m, "sum", na.rm = TRUE))
rm(invalid_30m)
gc()


# Genero raster que identifica pixels con valor 0

zeros <- ifel(mb == 0, 1, NA)

writeRaster(
  zeros,
  file.path(mosaic_dir, "MB2023_zero_pixels.tif"),
  overwrite = TRUE,
  wopt = list(
    datatype = "INT1U",
    gdal = "COMPRESS=LZW"))


# ============================================================================
# 4. PREPARACION ESPACIAL: REPROYECCION Y RECORTE
# ============================================================================

cat("\nMismo CRS mosaico/Maxent: ", same.crs(mb, mx), "\n", sep = "")
if (!same.crs(mb, mx)) {
  cat("Reproyectando clases categoricas con vecino mas cercano...\n")

mb <- project(mb, crs(mx), method = "near",
              filename = file.path(tmp_dir, "MB2023_projected.tif"),
              overwrite = TRUE, wopt = list(datatype = "INT1U"))
}

# Margen de dos celdas Maxent para evitar perder datos de borde.

margin_x <- 2 * res(mx)[1]
margin_y <- 2 * res(mx)[2]
target_ext <- ext(xmin(mx) - margin_x, xmax(mx) + margin_x,
                  ymin(mx) - margin_y, ymax(mx) + margin_y)
mb <- crop(mb, target_ext,
           filename = file.path(tmp_dir, "MB2023_crop.tif"),
           overwrite = TRUE, wopt = list(datatype = "INT1U"))

# Para reducir costo computacional, agregar primero a una resolucion
# intermedia ~4 veces mas fina que Maxent y despues remuestrear por promedio.

#ratio <- min(res(mx) / res(mb))
#fact <- max(1L, as.integer(floor(ratio / 4)))
#cat("\nFactor de agregacion intermedia: ", fact, "\n", sep = "")
#cat("Resolucion MapBiomas (CRS de Maxent): ", paste(res(mb), collapse = ", "), "\n")
#cat("Resolucion intermedia: ", paste(res(mb) * fact, collapse = ", "), "\n")
#cat("Resolucion Maxent: ", paste(res(mx), collapse = ", "), "\n")

# ============================================================================
# 5. DEFINIR COBERTURA VALIDA CORRECTAMENTE
# ============================================================================
# CORRECCION CENTRAL respecto al script original:
#   ANTES: valido = !is.na(mb), que tambien contaba valores 0 u otros.
#   AHORA: valido = codigo 1, 2, 3, 4 o 5 exclusivamente.
# Los NA y los codigos inesperados se consideran sin cobertura clasificada.
# Las cinco variables binarias y el denominador usan exactamente el MISMO
# criterio; de este modo sus fracciones deben sumar ~1 en celdas cubiertas.

valid <- ifel(!is.na(mb) & mb >= 1 & mb <= 5, 1, 0,
              filename = file.path(tmp_dir, "MB2023_valid.tif"),
              overwrite = TRUE, wopt = list(datatype = "INT1U"))

# valid_agg <- aggregate(valid, fact = fact, fun = mean, na.rm = TRUE,
#                        filename = file.path(tmp_dir, "MB2023_valid_agg.tif"),
#                        overwrite = TRUE, wopt = list(datatype = "FLT4S"))
#rm(valid)
#gc()

# Reproducir el calculo de cobertura en la grilla Maxent.
r_cov_raw <- resample(valid, mx, method = "average",
                      filename = file.path(tmp_dir, "MB2023_coverage_raw.tif"),
                      overwrite = TRUE, wopt = list(datatype = "FLT4S"))

# Diagnostico
# Rango de cobertura
global(r_cov_raw, range, na.rm = TRUE)

# Cobertura media
global(r_cov_raw, mean, na.rm = TRUE)

# Número de celdas con cobertura completa
global(r_cov_raw >= 0.9999, "sum", na.rm = TRUE)

# Número de celdas con cobertura parcial
global(r_cov_raw > 0 & r_cov_raw < 0.9999,
       "sum", na.rm = TRUE)

# Número de celdas sin cobertura
global(r_cov_raw == 0, "sum", na.rm = TRUE)

# Número de celdas fuera del intervalo esperado
global(r_cov_raw < 0 | r_cov_raw > 1,
       "sum", na.rm = TRUE)


# La mascara Maxent excluye celdas NA de la plantilla.
# NOTA: si Maxent tiene 0 como valor valido, esa celda se conserva.
r_cov <- mask(r_cov_raw, mx,
              filename = file.path(out_dir, "MB2023_coverage.tif"),
              overwrite = TRUE, wopt = list(datatype = "FLT4S", gdal = "COMPRESS=LZW"))
rm(r_cov_raw)
gc()

# ============================================================================
# 6. CALCULAR PROPORCIONES DE LAS CINCO CLASES
# ============================================================================

classes <- c(natural = 1L, agricultural = 2L, built = 3L,
             water = 4L, other = 5L)

class_prop <- function(class_value, class_name) {
  cat("\nProcesando clase: ", class_name, " (", class_value, ")\n", sep = "")
  
  # 1 si coincide con la clase, 0 en cualquier otro caso, incluidos NA.
  # Los codigos invalidos no suman en el numerador ni en el denominador.
  
  binary <- ifel(!is.na(mb) & mb == class_value, 1, 0,
                 filename = file.path(tmp_dir, paste0("binary_", class_name, ".tif")),
                 overwrite = TRUE, wopt = list(datatype = "INT1U"))
  # binary_agg <- aggregate(binary, fact = fact, fun = mean, na.rm = TRUE,
  #                         filename = file.path(tmp_dir, paste0("agg_", class_name, ".tif")),
  #                         overwrite = TRUE, wopt = list(datatype = "FLT4S"))
  #rm(binary)
  #gc()
  
  raw <- resample(binary, mx, method = "average",
                  filename = file.path(tmp_dir, paste0("raw_", class_name, ".tif")),
                  overwrite = TRUE, wopt = list(datatype = "FLT4S"))
  rm(binary)
  gc()
  
  # Proporcion condicional a cobertura MapBiomas clasificada.
  # Donde no hay cobertura, la proporcion es NA, no cero.
  
  prop_unmasked <- ifel(r_cov > 0, raw/r_cov, NA,
                        filename = file.path(tmp_dir, paste0("prop_unmasked_", class_name, ".tif")),
                        overwrite = TRUE, wopt = list(datatype = "FLT4S"))
  rm(raw)
  gc()
  
  prop <- mask(prop_unmasked, mx,
               filename = file.path(out_dir, paste0("MB2023_prop_", class_name, ".tif")),
               overwrite = TRUE, wopt = list(datatype = "FLT4S", gdal = "COMPRESS=LZW"))
  rm(prop_unmasked)
  gc()
  prop
}

props <- lapply(seq_along(classes), function(i) class_prop(classes[[i]], names(classes)[i]))
names(props) <- names(classes)

r_nat   <- props[["natural"]]
r_agric <- props[["agricultural"]]
r_built <- props[["built"]]
r_water <- props[["water"]]
r_other <- props[["other"]]

total <- r_nat + r_agric + r_built + r_water + r_other

global(total, range, na.rm = TRUE)

global(abs(total - 1) > 0.0001, "sum", na.rm = TRUE)

# Celdas sin proporciones calculadas
global(is.na(total), "sum", na.rm = TRUE)

# Celdas con cobertura válida, pero incompleta
global(r_cov > 0 & r_cov < 0.9999, "sum", na.rm = TRUE)

# Cobertura válida entre las celdas con proporciones calculadas
cov_valid <- ifel(!is.na(total), r_cov, NA); cov_valid

# Distribución de cobertura
global(cov_valid, range, na.rm = TRUE)

# Celdas con menos del 90% de cobertura
global(cov_valid < 0.90, "sum", na.rm = TRUE)

# Celdas con menos del 50% de cobertura
global(cov_valid < 0.50, "sum", na.rm = TRUE)

# Celdas con menos del 10% de cobertura
global(cov_valid < 0.10, "sum", na.rm = TRUE)

# Raster con celdas con <90% de cobertira de MapBiomas válida

low_coverage <- ifel(
  !is.na(cov_valid) & cov_valid < 0.90,
  1, NA,
  filename = file.path(out_dir, "MB2023_low_coverage_90.tif"),
  overwrite = TRUE,
  wopt = list(datatype = "INT1U"))

# Distinguir las celdas con cobertura parcial por estar en el borde 
# de M de aquellas que tienen huecos de MapBiomas dentro de M.

library(terra)

# eco = polígono de las ecorregiones que integran M
# mx  = raster plantilla de Maxent

# Paso 1. Calcular qué fracción de cada celda Maxent pertenece a M
# Asegurar que M esté en el CRS de Maxent
eco <- vect("D:/LFLS/Analyses/C_chilensis_EMN/Vectores/Ecoregions/Ecoregions_chilensis_diss.shp")

eco_m <- project(eco, crs(mx))

# Calcular la fracción de cada celda que pertenece a M
frac_M <- rasterize(
  eco_m,
  mx,
  cover = TRUE,
  background = 0,
  filename = file.path(out_dir, "MB2023_fraction_M.tif"),
  overwrite = TRUE,
  wopt = list(datatype = "FLT4S"))
frac_M 

# Paso 2. Comparar la cobertura de MapBiomas con la superficie de M

# Diferencia entre superficie de M y cobertura válida

missing_M <- clamp(
  frac_M - r_cov,
  lower = 0,
  values = TRUE)

missing_M <- mask(missing_M, frac_M > 0,
                  maskvalues = 0,
                  filename = file.path(
                    out_dir, "MB2023_missing_within_M.tif"
                  ),
                  overwrite = TRUE)


# Paso 3. Diagnóstico cuantitativo

# Rango de la fracción de M
global(frac_M, range, na.rm = TRUE)

# Rango de superficie interior sin clasificación
global(missing_M, range, na.rm = TRUE)

# Celdas con más del 10% de su superficie
# dentro de M sin clasificación válida
global(
  missing_M > 0.10,
  "sum",
  na.rm = TRUE
)

# Celdas prácticamente interiores a M
# que tienen menos del 90% de cobertura MapBiomas
global(
  frac_M >= 0.99 & r_cov < 0.90,
  "sum",
  na.rm = TRUE)


missing_10 <- ifel(
  missing_M > 0.10,
  1,
  NA,
  filename = file.path(out_dir, "MB2023_missing_within_M_10.tif"),
  overwrite = TRUE,
  wopt = list(datatype = "INT1U")
)

# Celdas con déficit estimado superior al 10%
global(missing_M > 0.10, "sum", na.rm = TRUE)

# Celdas prácticamente completas dentro de M
# pero con menos del 90% de clasificación válida
global(
  frac_M >= 0.99 & r_cov < 0.90,
  "sum",
  na.rm = TRUE
)


# ============================================================================
# 7. OPCIONAL: ENMASCARAR A ECORREGIONES M (SIN CAMBIAR LOS ORIGINALES)
# ============================================================================
# El script original solo enmascaraba con Maxent, no con el poligono M.
# Si se proporciona m_file, se generan COPIAS *_masked.tif. Si m_file es NA,
# no se intenta inferir ni inventar la ruta del shapefile.

if (!is.na(m_file) && nzchar(m_file)) {
  
  if (!file.exists(m_file)) stop("No existe el archivo de ecorregiones M: ", m_file)
  eco <- vect(m_file)
  
  if (!same.crs(eco, mx)) eco <- project(eco, crs(mx))
  for (nm in names(props)) {
    mask(props[[nm]], eco, touches = FALSE,
         filename = file.path(out_dir, paste0("MB2023_prop_", nm, "_masked.tif")),
         overwrite = TRUE,
         wopt = list(datatype = "FLT4S", gdal = "COMPRESS=LZW"))
  }
  # Diagnosticos posteriores tambien pueden restringirse a M si se desea.
}


# ============================================================================
# 8. VALIDACION FINAL DE LAS PROPORCIONES
# ============================================================================

cat("\n==== VALIDACION FINAL MAPBIOMAS ====\n")

# Verificar coincidencia con la grilla Maxent
stopifnot(all(vapply(
  props,
  function(x) compareGeom(x, mx, stopOnError = FALSE),
  logical(1)
)))

stopifnot(compareGeom(r_cov, mx, stopOnError = FALSE))

# Suma de las cinco proporciones
p_sum <- sum(do.call(c, unname(props)), na.rm = FALSE)

p_error <- abs(p_sum - 1)
p_error

# Estadísticas
sum_stats <- global(p_sum, range, na.rm = TRUE); sum_stats

n_valid <- global(!is.na(p_sum), "sum", na.rm = TRUE)[1, 1]; n_valid

n_bad <- global(
  p_error > 0.0001,
  "sum",
  na.rm = TRUE
)[1, 1]

cat("Celdas con proporciones: ", n_valid, "\n")
cat("Celdas con error > 0.0001: ", n_bad, "\n")

print(sum_stats)

# Guardar mapa de suma
writeRaster(
  p_sum,
  file.path(diag_dir, "MB2023_sum_proportions.tif"),
  overwrite = TRUE,
  wopt = list(datatype = "FLT4S", gdal = "COMPRESS=LZW"))

# Guardar mapa de cobertura válida
writeRaster(
  r_cov,
  file.path(diag_dir, "MB2023_coverage_valid.tif"),
  overwrite = TRUE,
  wopt = list(datatype = "FLT4S", gdal = "COMPRESS=LZW"))

# ============================================================================
# 9. ANTROPIZACION MAPBIOMAS
# ============================================================================

r_anthro <- props[["agricultural"]] + props[["built"]]

writeRaster(
  r_anthro,
  file.path(out_dir, "MB2023_prop_anthropized.tif"),
  overwrite = TRUE,
  wopt = list(datatype = "FLT4S", gdal = "COMPRESS=LZW")
)

cat("\nRango de antropizacion:\n")
print(global(r_anthro, range, na.rm = TRUE))



