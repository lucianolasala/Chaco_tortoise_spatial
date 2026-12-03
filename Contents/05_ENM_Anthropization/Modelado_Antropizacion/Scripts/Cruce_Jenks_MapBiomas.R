# ============================================================================
# 02 | CRUCE DE IDONEIDAD JENKS x MAPBIOMAS 2023 (PRODUCTOS ORIGINALES)
# Chelonoidis chilensis | terra
# No modifica ni recalcula los rasters de origen.
# ============================================================================

library(terra)

base_dir <- "D:/LFLS/Analyses/C_chilensis_EMN"
jenks_file <- file.path(base_dir, "Modelado", "Resultados_Jenks",
                        "C_chilensis_idoneidad_Jenks_3clases.tif")

mb_dir <- file.path(base_dir, "MapBiomas_1km")
out_dir <- file.path(base_dir, "Resultados_Antropizacion_Jenks")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

files <- c(
  jenks = jenks_file,
  fraction_M = file.path(mb_dir, "MB2023_fraction_M.tif"),
  coverage = file.path(mb_dir, "MB2023_coverage.tif"),
  anthropized = file.path(mb_dir, "MB2023_prop_anthropized.tif"),
  agricultural = file.path(mb_dir, "MB2023_prop_agricultural.tif"),
  built = file.path(mb_dir, "MB2023_prop_built.tif"))

missing_files <- files[!file.exists(files)]
if (length(missing_files)) {
  stop("Faltan archivos:\n", paste(names(missing_files), missing_files, sep = ": ", collapse = "\n"))
}

r <- lapply(files, rast)
for (nm in setdiff(names(r), "jenks")) {
  if (!compareGeom(r$jenks, r[[nm]], stopOnError = FALSE)) {
    stop("Grillas incompatibles con Jenks: ", nm,
         ". No remuestrear automáticamente; revisar origen.")
  }
}

# Dio: Error: Grillas incompatibles con Jenks: fraction_M. No remuestrear automáticamente; revisar origen. 
# Ejecutar diagnostico

cat("\n--- JENKS ---\n")
print(r$jenks)

cat("\n--- FRACTION_M ---\n")
print(r$fraction_M)

cat("\n--- COMPARACION ---\n")

cat("Mismo CRS: ",
    same.crs(r$jenks, r$fraction_M), "\n")

cat("Dimensiones Jenks: ",
    dim(r$jenks), "\n")

cat("Dimensiones fraction_M: ",
    dim(r$fraction_M), "\n")

cat("Resolucion Jenks: ",
    res(r$jenks), "\n")

cat("Resolucion fraction_M: ",
    res(r$fraction_M), "\n")

cat("Extension Jenks:\n")
print(ext(r$jenks))

cat("Extension fraction_M:\n")
print(ext(r$fraction_M))

cat("Origen Jenks: ",
    origin(r$jenks), "\n")

cat("Origen fraction_M: ",
    origin(r$fraction_M), "\n")

# Dx: El diagnóstico muestra que no necesitamos reproyectar ni remuestrear 
# fraction_M. La incompatibilidad se debe a que los rasters tienen extensiones 
# diferentes, pero comparten el mismo CRS, resolución y origen.

# Solución: recortar fraction_M a la grilla Jenks 

library(terra)

r$fraction_M <- crop(
  r$fraction_M,
  r$jenks,
  snap = "near"
)

stopifnot(
  compareGeom(
    r$jenks,
    r$fraction_M,
    stopOnError = FALSE
  )
)

cat("fraction_M alineado correctamente con Jenks.\n")

# Comprobar los demás rasters

for (nm in setdiff(names(r), "jenks")) {
  
  if (!compareGeom(
    r$jenks,
    r[[nm]],
    stopOnError = FALSE
  )) {
    
    cat("Incompatibilidad restante:", nm, "\n")
    
  } else {
    
    cat("OK:", nm, "\n")
    
  }
}

# Dx: fraction_M ya está alineado con Jenks. Los otros cuatro rasters siguen 
# siendo incompatibles, probablemente porque conservan la extensión mayor de 
# la plantilla MaxEnt original.

# Como ya verificamos que fraction_M comparte resolución, CRS y origen con 
# Jenks, podemos intentar el mismo procedimiento con los restantes, sin 
# remuestrear ni recalcular MapBiomas.

# Recortar los 4 rasters

library(terra)

pendientes <- c(
  "coverage",
  "anthropized",
  "agricultural",
  "built"
)

for (nm in pendientes) {
  
  r[[nm]] <- crop(
    r[[nm]],
    r$jenks,
    snap = "near"
  )
  
  cat("Procesado:", nm, "\n")
}

# Validar todas las geometrias

comparacion <- sapply(
  names(r),
  function(nm) {
    compareGeom(
      r$jenks,
      r[[nm]],
      stopOnError = FALSE
    )
  }
)

print(comparacion)

stopifnot(all(comparacion))



# Comprobar codificación de clases y rangos; fallar si hay valores anómalos.
classes_found <- sort(unique(na.omit(as.numeric(freq(r$jenks)$value))))
if (!identical(classes_found, c(1, 2, 3))) {
  stop("Jenks debe tener códigos 1, 2, 3. Encontrados: ",
       paste(classes_found, collapse = ", "))
}
for (nm in setdiff(names(r), "jenks")) {
  rg <- global(r[[nm]], "range", na.rm = TRUE)
  if (any(!is.finite(as.numeric(rg))) ||
      rg[1, 1] < -1e-4 || rg[1, 2] > 1 + 1e-4) {
    stop("Valores fuera de [0,1] en: ", nm)
  }
}

# La fracción M describe superficie del polígono por celda MaxEnt.
# Coverage original: proporción de MapBiomas válida por celda COMPLETA,
# no necesariamente restringida al interior de M en celdas fronterizas.
# No multiplicar coverage * fraction_M: no representa la intersección real.
cell_km2 <- cellSize(r$jenks, unit = "km")
in_domain <- !is.na(r$jenks) & r$fraction_M > 0

# Sólo para sumar áreas: ausencia de cobertura implica 0 área observada.
# Si hay cobertura positiva, exigir proporciones no NA.
coverage <- ifel(is.na(r$coverage), 0, r$coverage)
for (nm in c("anthropized", "agricultural", "built")) {
  invalid <- global((in_domain & coverage > 0 & is.na(r[[nm]])),
                    "sum", na.rm = TRUE)[1, 1]
  if (is.finite(invalid) && invalid > 0) {
    stop("Hay ", invalid, " celdas con cobertura >0 pero sin proporción: ", nm)
  }
}

# Rasters de área por celda. Se calcula en streaming mediante terra.
area_M <- cell_km2 * r$fraction_M
area_cov_original <- cell_km2 * coverage
area_anthro_original <- area_cov_original * ifel(is.na(r$anthropized), 0, r$anthropized)
area_agric_original <- area_cov_original * ifel(is.na(r$agricultural), 0, r$agricultural)
area_built_original <- area_cov_original * ifel(is.na(r$built), 0, r$built)

# Clasificación de celdas por su intersección con M.
# Interior estricto: fracción M >= 0.999 (umbral configurable).
interior_threshold <- 0.999
border <- r$fraction_M > 0 & r$fraction_M < interior_threshold
interior <- r$fraction_M >= interior_threshold

metrics <- c(
  area_M,
  area_cov_original,
  area_anthro_original,
  area_agric_original,
  area_built_original,
  ifel(border, area_M, 0),
  ifel(border, area_anthro_original, 0),
  ifel(interior, area_anthro_original, 0)
)
names(metrics) <- c("M_km2", "coverage_original_km2",
                    "anthro_original_km2", "agric_original_km2",
                    "built_original_km2", "border_M_km2",
                    "border_anthro_original_km2", "interior_anthro_original_km2")
metrics <- mask(metrics, in_domain, maskvalues = 0)

# zonal suma por clases Jenks, sin cargar los píxeles a un data.frame.
z <- zonal(metrics, r$jenks, fun = "sum", na.rm = TRUE)
if (nrow(z) != 3) stop("Se esperaban tres categorías Jenks en M.")
names(z)[1] <- "Jenks"
z <- as.data.frame(z)
z <- z[order(z$Jenks), , drop = FALSE]
z$Categoria <- c("Baja", "Media", "Alta")
z$anthro_pct_M_original <- 100 * z$anthro_original_km2 / z$M_km2
z$anthro_pct_cobertura_original <- 100 * z$anthro_original_km2 / z$coverage_original_km2
z$agric_pct_M_original <- 100 * z$agric_original_km2 / z$M_km2
z$built_pct_M_original <- 100 * z$built_original_km2 / z$M_km2
z$border_share_anthro_original_pct <- 100 * z$border_anthro_original_km2 / z$anthro_original_km2
z$border_share_M_pct <- 100 * z$border_M_km2 / z$M_km2

# Señales de advertencia: estimaciones originales pueden incluir área fuera de M.
z$coverage_exceeds_M_km2 <- pmax(0, z$coverage_original_km2 - z$M_km2)
z$anthro_exceeds_M <- z$anthro_original_km2 > z$M_km2 + 1e-6

csv <- file.path(out_dir, "Tabla_Jenks_MapBiomas2023_original_y_bordes.csv")
write.csv(z, csv, row.names = FALSE, fileEncoding = "UTF-8")

cat("\n=== RESULTADOS (estimación original, NO intersección exacta con M) ===\n")
print(z[, c("Categoria", "M_km2", "anthro_original_km2",
            "anthro_pct_M_original", "agric_original_km2",
            "built_original_km2", "border_share_anthro_original_pct")],
      row.names = FALSE, digits = 5)
cat("\nArchivo: ", csv, "\n", sep = "")
cat("\nATENCIÓN: las celdas fronterizas pueden incorporar MapBiomas fuera de M.\n")
cat("La columna border_share_anthro_original_pct cuantifica la exposición\n")
cat("de la estimación a ese problema; NO mide directamente el sesgo.\n")
cat("No usar este CSV como intersección geométrica exacta con M.\n")
