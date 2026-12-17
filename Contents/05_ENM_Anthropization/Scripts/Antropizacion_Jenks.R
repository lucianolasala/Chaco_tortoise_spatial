
#-------------------------------------------------------------------------------
# ANTROPIZACIÓN EN FUNCION DEL MODELO CATEGORIZADO
#-------------------------------------------------------------------------------
# Calcula la superficie antropizada y no antropizada (km²) para
# cada clase de idoneidad ambiental de MaxEnt (Jenks: baja,
# media y alta), utilizando la proporción continua de
# antropización de MapBiomas 2023. Estima también el porcentaje
# antropizado respecto de la superficie evaluada en cada clase
# y exporta los resultados a un archivo CSV. 
#-------------------------------------------------------------------------------

rm(list=ls())

library(terra)

# Cargar raster de idoneidad clasificada mediante Jenks
jenks <- rast("D:/LFLS/Analyses/C_chilensis_EMN/Resultados_Jenks/C_chilensis_Jenks_alineado_MapBiomas.tif")

# Cargar raster de idoneidad 
suitability_M <- rast("D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Nicho/Final_model_stats/Statistics_E/calibration_mean.tif")

# Cargar raster de covarage proporcion de área antropizada por pixel
mb_dir <- "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/MapBiomas_1km"
coverage_M <- rast(file.path(mb_dir, "MB2023_coverage.tif"))

# Cargar raster de proporcion de área antropizada por pixel
prop_ant_M <- rast(file.path(mb_dir, "MB2023_prop_anthropized.tif"))

# Verificar contenido
print(jenks)
freq(jenks)

# Visualizar
plot(jenks)

# MB2023_coverage: representa la fracción de la celda con datos válidos de MapBiomas. 
coverage <- rast("D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/MapBiomas_1km/MB2023_coverage.tif")

# Cargar la proporcion antropizada
prop_ant_M <- rast("D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/MapBiomas_1km/MB2023_prop_anthropized.tif")


# Alinear los rásteres con la grilla de Maxent
coverage_M <- crop(coverage_M, suitability_M)
prop_ant_M <- crop(prop_ant_M, suitability_M)
jenks_M <- crop(jenks, suitability_M)

# Verificar coincidencia geométrica
compareGeom(
  suitability_M,
  coverage_M,
  prop_ant_M,
  jenks_M,
  stopOnError = FALSE)

# Verificar geometria
stopifnot(compareGeom(
  jenks_M, coverage_M, prop_ant_M,
  stopOnError = FALSE))

# Error de coincidencia entre rasters
compareGeom(suitability_M, jenks_M, stopOnError = FALSE)
compareGeom(suitability_M, coverage_M, stopOnError = FALSE)
compareGeom(suitability_M, prop_ant_M, stopOnError = FALSE)

# Dimensiones
dim(jenks_M)
dim(coverage_M)
dim(prop_ant_M)

# Resolucion espacial
res(jenks_M)
res(coverage_M)
res(prop_ant_M)

# Extension geografica
ext(jenks_M)
ext(coverage_M)
ext(prop_ant_M)

# Sistema de coordenadas
crs(jenks_M)
crs(coverage_M)
crs(prop_ant_M)

# Comprobar rango
global(prop_ant, "range", na.rm = TRUE)


# Alinear los tres rásteres
jenks_M <- crop(jenks, suitability_M)
coverage_M <- crop(coverage_M, suitability_M)
prop_ant_M <- crop(prop_ant_M, suitability_M)

stopifnot(compareGeom(
  suitability_M,
  jenks_M,
  coverage_M,
  prop_ant_M,
  stopOnError = FALSE))


# Superficie real de cada celda
cell_km2 <-  cellSize(suitability_M, unit = "km")

writeRaster(cell_km2, "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/Outputs_Antrhop/cell_km2.tif",
            overwrite = TRUE)

# Superficie antropizada por celda (km²)
area_ant_M <- cell_km2 * coverage_M * prop_ant_M

# Superficie no antropizada por celda (km²)
area_no_ant_M <- cell_km2 * coverage_M * (1 - prop_ant_M)

global(area_no_ant_M > cell_km2 + 1e-6, "sum", na.rm = TRUE)

# Superficie efectivamente evaluada (km²)
area_eval_M <- ifel(
  !is.na(prop_ant_M),
  cell_km2 * coverage_M,
  NA)

dif <- area_eval_M - (area_ant_M + area_no_ant_M)
global(dif, "range", na.rm = TRUE)

# Resumir por clase Jenks
eval <- zonal(area_eval_M, jenks_M, "sum", na.rm = TRUE); eval
ant <- zonal(area_ant_M, jenks_M, "sum", na.rm = TRUE); ant
no_ant <- zonal(area_no_ant_M, jenks_M, "sum", na.rm = TRUE); no_ant

# Tabla
resultado <- data.frame(
  Clase = eval[, 1],
  Area_evaluada_km2 = eval[, 2],
  Area_antropizada_km2 = ant[, 2],
  Area_no_antropizada_km2 = no_ant[, 2])
resultado

resultado$Porcentaje_antropizado <- round(
  100 * resultado$Area_antropizada_km2 /
    resultado$Area_evaluada_km2, digits = 2)

print(resultado)

# ============================================================
# SUPERFICIE AGRÍCOLA Y CONSTRUIDA POR CLASE JENKS
# ============================================================

# 1. Cargar proporciones originales de MapBiomas
agric <- rast(file.path(mb_dir, "MB2023_prop_agricultural.tif"))
built <- rast(file.path(mb_dir, "MB2023_prop_built.tif"))

plot(agric)
plot(built)

# 2. Alinear con la grilla Jenks
agric <- crop(agric, jenks_M)
built <- crop(built, jenks_M)

stopifnot(compareGeom(jenks_M, coverage_M, agric, built, stopOnError = FALSE))

# 3. Calcular superficies por celda (km²)
area_agric_M <- cell_km2 * coverage_M * agric; area_agric_M
class(area_agric_M)

area_built_M <- cell_km2 * coverage_M * built; area_built_M
class(area_built_M)

# 4. Sumar superficies por clase Jenks
agric_z <- zonal(area_agric_M, jenks_M, "sum", na.rm = TRUE); agric_z
built_z <- zonal(area_built_M, jenks_M, "sum", na.rm = TRUE); built_z

# 5. Incorporar resultados a la tabla principal
stopifnot(identical(agric_z[, 1], built_z[, 1]),
          identical(agric_z[, 1], ant[, 1]))

resultado$Area_agricola_km2 <- agric_z[, 2]
resultado$Area_construida_km2 <- built_z[, 2]

# 6. Porcentaje respecto del área evaluada
resultado$Porcentaje_agricola <- round(
  100 * resultado$Area_agricola_km2 /
    resultado$Area_evaluada_km2, 2)

resultado$Porcentaje_construido <- round(
  100 * resultado$Area_construida_km2 /
    resultado$Area_evaluada_km2, 2)

# 7. Validar consistencia
resultado$Diferencia_antropizacion_km2 <-
  resultado$Area_antropizada_km2 -
  (resultado$Area_agricola_km2 +
     resultado$Area_construida_km2)

stopifnot(max(abs(resultado$Diferencia_antropizacion_km2)) < 1e-3)

# ============================================================
# AGREGAR FILA TOTAL
# ============================================================

total <- resultado[1, , drop = FALSE]
total[1, ] <- NA
total$Clase <- "Total"

# Sumar superficies y diferencias
columnas_suma <- c(
  "Area_evaluada_km2",
  "Area_antropizada_km2",
  "Area_no_antropizada_km2",
  "Area_agricola_km2",
  "Area_construida_km2",
  "Diferencia_km2",
  "Diferencia_antropizacion_km2")

total[columnas_suma] <- lapply(
  resultado[columnas_suma],
  sum,
  na.rm = TRUE)

# Calcular porcentajes totales
total$Porcentaje_antropizado <- round(
  100 * total$Area_antropizada_km2 /
    total$Area_evaluada_km2, 2)

total$Porcentaje_agricola <- round(
  100 * total$Area_agricola_km2 /
    total$Area_evaluada_km2, 2)

total$Porcentaje_construido <- round(
  100 * total$Area_construida_km2 /
    total$Area_evaluada_km2, 2)

# Incorporar fila al final
resultado <- rbind(resultado, total)

print(resultado)

write.csv(resultado,
  "D:/LFLS/Analyses/C_chilensis_EMN/Resultados_Jenks/Antropizacion_Jenks.csv",
  row.names = FALSE)

#-------------------------------------------------
# Exportación de productos finales (rasters)
#-------------------------------------------------

# Crear directorio
dir.create(
  "./Modelado/Outputs_Antrhop",
  recursive = TRUE,
  showWarnings = FALSE)


#--------------------------------------------------------------------------
# Rasters derivados
#--------------------------------------------------------------------------

# Idoneidad clasificada en Baja, Media y Alta
writeRaster(jenks_M, "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/Outputs_Antrhop/jenks_M.tif", overwrite = TRUE)

# Proporción antropizada por celda, de 0 a 1
writeRaster(prop_ant_M,
  "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/Outputs_Antrhop/prop_anthropized_M.tif",
  overwrite = TRUE)

# Superficie válida evaluada por celda (km²)
writeRaster(
  coverage_M,
  "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/Outputs_Antrhop/coverage_M.tif",
  overwrite = TRUE)

# Superficie antropizada por celda (km²)
writeRaster(area_ant_M,
  "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/Outputs_Antrhop/area_anthropized_M.tif",
  overwrite = TRUE)

# Superficie no antropizada por celda (km²)
writeRaster(
  area_no_ant_M,
  "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/Outputs_Antrhop/area_non_anthropized_M.tif",
  overwrite = TRUE)

# Estadísticas del raster
global(area_no_ant_M, "range", na.rm = TRUE)
global(area_no_ant_M, "mean", na.rm = TRUE)
global(area_no_ant_M, "sd", na.rm = TRUE)

# Superficie real de las celdas
global(cell_km2, "range", na.rm = TRUE)

# Valores negativos
global(area_no_ant_M < -1e-6, "sum", na.rm = TRUE)

# Valores superiores a la superficie de su celda
global(area_no_ant_M > cell_km2 + 1e-6, "sum", na.rm = TRUE)

# Quiero verificar que los tres rásteres de superficie sean coherentes entre sí
# Diferencia entre superficie evaluada
# y suma de superficies antropizada y no antropizada

dif <- area_eval_M - (area_ant_M + area_no_ant_M)
global(dif, "range", na.rm = TRUE)

# Máscara de superficie efectivamente evaluada
writeRaster(area_eval_M,
  "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/Outputs_Antrhop/area_evaluated_M.tif",
  overwrite = TRUE)

# Tabla final
write.csv(
  resultado,
  "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/Outputs_Antrhop/anthropization_by_suitability.csv",
  row.names = FALSE)


# ==========================================
# VALIDACIONES FINALES
# ==========================================

# 1. Coincidencia de clases
stopifnot(
  identical(eval[, 1], ant[, 1]),
  identical(eval[, 1], no_ant[, 1])
)

# 2. Consistencia de superficies por clase
resultado$Diferencia_km2 <-
  resultado$Area_evaluada_km2 -
  (resultado$Area_antropizada_km2 +
     resultado$Area_no_antropizada_km2)

stopifnot(
  max(abs(resultado$Diferencia_km2)) < 1e-4
)

# 3. Resultados finales
print(resultado)

# 4. Totales
totales <- colSums(
  resultado[, c(
    "Area_evaluada_km2",
    "Area_antropizada_km2",
    "Area_no_antropizada_km2"
  )]
)

print(totales)

# 5. Porcentaje antropizado total
porcentaje_total <-
  100 * totales["Area_antropizada_km2"] /
  totales["Area_evaluada_km2"]

cat(
  "\nAntropización total (%):",
  round(porcentaje_total, 2), "\n")


#===============================================================================
# ANÁLISIS DE EFECTO LIMITE DE M SOBRE ESTIMACION DE ÁREAS
#===============================================================================
# 1. Primero: comprobar cuánto afecta el límite de M
#===============================================================================

# Cargar raster de idoneidad 
suitability_M <- rast("D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Nicho/Final_model_stats/Statistics_E/calibration_mean.tif")

# Cargar raster de covarage proporcion de área antropizada por pixel
mb_dir <- "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/MapBiomas_1km"
coverage_M <- rast(file.path(mb_dir, "MB2023_coverage.tif"))

cell_km2 <- rast("D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/Outputs_Antrhop/cell_km2.tif")


mb_dir <- "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/MapBiomas_1km"

# Fracción de cada celda que pertenece a M
frac_M <- rast(file.path(mb_dir, "MB2023_fraction_M.tif"))

# Alinear con Maxent
frac_M <- crop(frac_M, suitability_M)

# Identifiquemos qué ráster no coincide
compareGeom(suitability_M, frac_M, stopOnError = FALSE)
compareGeom(suitability_M, coverage_M, stopOnError = FALSE)

ext(suitability_M)
ext(frac_M)
ext(coverage_M)

coverage_M <- crop(coverage_M, suitability_M)

stopifnot(compareGeom(
  suitability_M,
  frac_M,
  coverage_M,
  stopOnError = FALSE))

# Identificar celdas parcialmente dentro de M
borde <- frac_M > 0 & frac_M < 0.999

# Número de celdas fronterizas
global(borde, "sum", na.rm = TRUE)

# Superficie total de esas celdas (km²)
area_borde <- ifel(borde, cell_km2, NA)
global(area_borde, "sum", na.rm = TRUE)

# Superficie de esas celdas dentro de M (km²)
area_borde_M <- ifel(
  borde,
  cell_km2 * frac_M,
  NA)

global(area_borde_M, "sum", na.rm = TRUE)

#-----------------------------------------------------
# Cuantificar el efecto por clase Jenks
#-----------------------------------------------------

# Superficies correspondientes a celdas fronterizas
eval_borde <- ifel(borde, area_eval_M, NA)
ant_borde  <- ifel(borde, area_ant_M, NA)

# Resumir por clase Jenks
eval_borde_jenks <- zonal(
  eval_borde, jenks_M, "sum", na.rm = TRUE)

ant_borde_jenks <- zonal(ant_borde, jenks_M, "sum", na.rm = TRUE)

print(eval_borde_jenks)
print(ant_borde_jenks)

#==========================================================
# Resultados científicos que conservaría
#==========================================================

# 1. Tabla con:
# Idoneidad	
# Superficie evaluada (km²)	
# Superficie antropizada (km²)	
# Antropización (%)

# 2. Figura. Mapa de idoneidad ambiental clasificada
# Tres clases Jenks (baja, media, alta), con el límite de M y una leyenda 
# que incluya los umbrales numéricos de cada clase. Utilizaría jenks_M.tif.

# 3. Figura. Mapa de proporción antropizada
# Representación continua de 0 a 100% a partir de prop_anthropized_M.tif. 

# 4. Figura. Porcentaje antropizado por clase de idoneidad
# Un gráfico de barras sencillo que permita comparar directamente las tres clases.


