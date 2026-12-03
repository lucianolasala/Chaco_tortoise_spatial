
#-------------------------------------------------------------------------------
# ANTROPIZACIÓN EN FUNCION DEL MODELO CONTINUO
#-------------------------------------------------------------------------------
# ¿Qué queremos responder?
# Podemos abordar dos preguntas diferentes:
# 1. ¿Las áreas de mayor idoneidad presentan una proporción mayor de 
# antropización? 
# Esto permite investigar si la transformación del paisaje se concentra 
# proporcionalmente en ambientes más favorables para la especie.
# 2. ¿Cuánta superficie antropizada y no antropizada queda disponible por encima 
# de determinados umbrales de idoneidad? Esto permite cuantificar la superficie 
# potencialmente favorable que permanece sin antropizar.
#-------------------------------------------------------------------------------

# Primer análisis: antropización a lo largo del gradiente de idoneidad
# La idea es dividir el gradiente continuo de idoneidad en intervalos pequeños, 
# por ejemplo, de 0,05 unidades de idoneidad.

rm(list=ls())
library(terra)

# Directorio de MapBiomas
mb_dir <- "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Antropizacion/MapBiomas_1km"

# Cargar rasters
suitability_M <- rast(
  "D:/LFLS/Analyses/C_chilensis_EMN/Modelado_Nicho/Final_model_stats/Statistics_E/calibration_mean.tif")

coverage <- rast(file.path(mb_dir, "MB2023_coverage.tif"))

prop_ant <- rast(file.path(mb_dir, "MB2023_prop_anthropized.tif"))

jenks <- rast("D:/LFLS/Analyses/C_chilensis_EMN/Resultados_Jenks/C_chilensis_Jenks_alineado_MapBiomas.tif")

# Verificar geometría
compareGeom(
  suitability_M,
  coverage,
  prop_ant,
  stopOnError = FALSE)

# Resultado: FALSE
# Que compareGeom() devuelva FALSE significa que los tres rásteres no 
# tienen exactamente la misma geometría espacial y, por lo tanto, no podemos 
# cruzarlos directamente mediante operaciones celda por celda sin revisar 
# primero sus diferencias.

# Verificar rango de idoneidad
global(suitability_M, "range", na.rm = TRUE)

# Comparar por pares
compareGeom(suitability_M, coverage, stopOnError = FALSE) # Resultado: FALSE
compareGeom(coverage, prop_ant, stopOnError = FALSE) # Resultado: TRUE
compareGeom(suitability_M, prop_ant, stopOnError = FALSE) # Resultado: FALSE

# Comparar propiedades espaciales
cat("\n--- RESOLUCION ---\n")
res(suitability_M)
res(coverage)
res(prop_ant)

# Resultado: resoluciones idénticas

cat("\n--- EXTENSION ---\n")
ext(suitability_M)
ext(coverage)
ext(prop_ant)

# Resultado: suitability_M tiene extension diferente

cat("\n--- DIMENSIONES ---\n")
dim(suitability_M)
dim(coverage)
dim(prop_ant)

# Resultado: suitability_M tiene dimension diferente

cat("\n--- CRS ---\n")
same.crs(suitability_M, coverage)
same.crs(suitability_M, prop_ant)
same.crs(prop_ant, coverage)

# Resultado: los 3 rasters tienen mismo CRS

cat("\n--- ORIGEN ---\n")
origin(suitability_M)
origin(coverage)
origin(prop_ant)

# Resultado: origen identico en los 3 rasters

# CORRECCION
# Ajustar la extensión de las capas de antropización
# Como el análisis continuo se realizará exclusivamente dentro de M, utilizaremos 
# la extensión de suitability_M para recortar los rasters de superficie.

library(terra)

# Recortar rasters a la extensión de suitability_M
coverage_M <- crop(
  coverage,
  suitability_M)

prop_ant_M <- crop(
  prop_ant,
  suitability_M)

# Verificar geometría
compareGeom(
  suitability_M,
  coverage_M,
  prop_ant_M,
  stopOnError = FALSE)

# Verificar coincidencia con Jenks
jenks_M <- crop(
  jenks,
  suitability_M)

compareGeom(
  suitability_M,
  jenks_M,
  coverage_M,
  prop_ant_M,
  stopOnError = FALSE)

# Verificar correspondencia de máscaras
mascara_suitability <- !is.na(suitability_M)
mascara_jenks <- !is.na(jenks_M)

# Cantidad de celdas con diferencias entre máscaras
global(mascara_suitability != mascara_jenks, "sum", na.rm = TRUE)

#-----------------------------------------------------------------
# La validación espacial fue satisfactoria. Podemos avanzar con el 
# análisis continuo de idoneidad y antropización.

# Confirmamos que:
# - Los cuatro rasters tienen exactamente la misma geometría (compareGeom = TRUE).
# - suitability_M y jenks_M tienen idénticas máscaras de datos válidos (0 celdas diferentes).
# - No fue necesario remuestrear ni interpolar valores.

# Ahora construiremos intervalos de idoneidad de 0,05 unidades y calcularemos la
# superficie antropizada, no antropizada y evaluada dentro de cada intervalo.
#-----------------------------------------------------------------

library(terra)

# 1. Verificar rango de idoneidad
global(suitability_M, "range", na.rm = TRUE)

# 2. Definir intervalos de 0.05
breaks <- seq(0, 1, by = 0.05)

# 3. Clasificar idoneidad continua
# Intervalos: [0,0.05), [0.05,0.10), etc.
# El último intervalo incluye 1.

rcl <- cbind(
  breaks[-length(breaks)],
  breaks[-1],
  seq_len(length(breaks) - 1))

intervalos <- classify(
  suitability_M,
  rcl = rcl,
  right = FALSE,
  include.lowest = TRUE
)

# Verificar frecuencias
freq(intervalos)


#-----------------------------------------------------------------
# Calcular superficies por intervalo
#-----------------------------------------------------------------

# Superficie antropizada por celda
cell_km2 <- cellSize(suitability_M, unit = "km")
area_ant_M <- cell_km2 * coverage_M * prop_ant_M
class(area_ant_M)

# Superficie no antropizada por celda
area_no_ant_M <- cell_km2 * coverage_M * (1 - prop_ant_M)
class(area_no_ant_M)

# Superficie real de cada celda (km²)
cell_km2 <- cellSize(suitability_M, unit = "km")

# Superficie efectivamente evaluada (km²)
area_eval_M <- ifel(
  !is.na(prop_ant_M),
  cell_km2 * coverage_M,
  NA)

# Resumir superficies por intervalo
eval_cont <- zonal(
  area_eval_M,
  intervalos,
  "sum",
  na.rm = TRUE
)

ant_cont <- zonal(
  area_ant_M,
  intervalos,
  "sum",
  na.rm = TRUE
)

no_ant_cont <- zonal(
  area_no_ant_M,
  intervalos,
  "sum",
  na.rm = TRUE
)

# Unir resultados por identificador de intervalo
names(eval_cont) <- c("Intervalo", "Area_evaluada_km2")
names(ant_cont) <- c("Intervalo", "Area_antropizada_km2")
names(no_ant_cont) <- c("Intervalo", "Area_no_antropizada_km2")

resultado_cont <- Reduce(
  function(x, y) merge(x, y, by = "Intervalo", all = TRUE),
  list(eval_cont, ant_cont, no_ant_cont)
)

# Calcular porcentaje antropizado
resultado_cont$Porcentaje_antropizado <-
  100 * resultado_cont$Area_antropizada_km2 /
  resultado_cont$Area_evaluada_km2

# Punto medio de cada intervalo
resultado_cont$Idoneidad_media_intervalo <-
  (breaks[resultado_cont$Intervalo] +
     breaks[resultado_cont$Intervalo + 1]) / 2

print(resultado_cont)

#-----------------------------------------------------------------
# Comprobar que no persimos superficie evaluada
#-----------------------------------------------------------------

# Totales del análisis continuo
totales_cont <- colSums(
  resultado_cont[, c(
    "Area_evaluada_km2",
    "Area_antropizada_km2",
    "Area_no_antropizada_km2"
  )],
  na.rm = TRUE
)

print(totales_cont)

# Comparación con el análisis Jenks
totales_jenks <- colSums(
  resultado[, c(
    "Area_evaluada_km2",
    "Area_antropizada_km2",
    "Area_no_antropizada_km2"
  )]
)

print(totales_jenks)

# Diferencias
print(totales_cont - totales_jenks)

#-----------------------------------------------------------------------------
# Visualización: Porcentaje antropizado por intervalos de idoneidad de 0,05
#-----------------------------------------------------------------------------
library(ggplot2)

ggplot(
  resultado_cont,
  aes(
    x = Idoneidad_media_intervalo,
    y = Porcentaje_antropizado
  )
) +
  geom_line(
    color = "#21618C",
    linewidth = 1
  ) +
  geom_point(
    aes(size = Area_evaluada_km2),
    color = "#21618C",
    alpha = 0.8
  ) +
  scale_size_continuous(
    name = "Superficie evaluada (km²)"
  ) +
  scale_x_continuous(
    breaks = seq(0, 1, 0.1),
    limits = c(0, 1)
  ) +
  labs(
    x = "Idoneidad ambiental (MaxEnt)",
    y = "Superficie antropizada (%)",
    title = "Antropización a lo largo del gradiente de idoneidad"
  ) +
  theme_classic(base_size = 13)

#-----------------------------------------------------------------------------
# Superficie evaluada (km²) por intervalo de idoneidad
#-----------------------------------------------------------------------------

ggplot(
  resultado_cont,
  aes(
    x = Idoneidad_media_intervalo,
    y = Area_evaluada_km2
  )
) +
  geom_col(
    width = 0.045,
    fill = "#5D6D7E"
  ) +
  scale_x_continuous(
    breaks = seq(0, 1, 0.1),
    limits = c(0, 1)
  ) +
  labs(
    x = "Idoneidad ambiental (MaxEnt)",
    y = "Superficie evaluada (km²)",
    title = "Distribución de superficie por idoneidad"
  ) +
  theme_classic(base_size = 13)

# Porcentaje de la superficie total representado por cada intervalo de idoneidad

resultado_cont$Porcentaje_area_total <-
  100 * resultado_cont$Area_evaluada_km2 /
  sum(resultado_cont$Area_evaluada_km2)

print(
  resultado_cont[, c(
    "Idoneidad_media_intervalo",
    "Area_evaluada_km2",
    "Porcentaje_area_total",
    "Porcentaje_antropizado"
  )],
  row.names = FALSE
)

#--------------------------------------------------------------------------
# 1. Interpretación de la distribución de superficie
#--------------------------------------------------------------------------

# Identifico tres características importantes.
# A. Gran concentración de superficie en idoneidades muy bajas (0–0,05).
# El primer intervalo contiene aproximadamente 400.000 km², considerablemente 
# más que cualquier otro. Esto indica que una parte importante del área M presenta 
# idoneidad ambiental muy baja, aunque se encuentre dentro del área de calibración 
# del modelo.

# B. Superficie considerable en idoneidades intermedias y relativamente altas 
# (0,50–0,80). Entre 0,50 y 0,80 encontramos intervalos con aproximadamente 
# 130.000–200.000 km² cada uno. Por lo tanto, los porcentajes de antropización 
# observados en ese sector del gradiente representan superficies extensas y merecen 
# especial atención.

# C. Muy poca superficie con idoneidad superior a 0,85.
# La superficie evaluada disminuye abruptamente después de 0,85. Los últimos 
# intervalos contienen superficies muy pequeñas.

# Esto explica por qué debemos ser cautelosos con el máximo de antropización cercano al 48 % que observamos alrededor de 0,875.

# Interpretación preliminar: no observamos una relación monotónica clara entre 
# idoneidad ambiental y proporción antropizada. La antropización parece mantenerse 
# en niveles relativamente similares a lo largo de buena parte del gradiente, 
# con variaciones locales. No obstante, todavía no podemos establecer si existe 
# una asociación estadística ni interpretar las causas ecológicas de estas variaciones.


#------------------------------------------------
# Umbrales acumulativos de idoneidad
#------------------------------------------------

# A diferencia del gráfico anterior, donde cada punto representa un intervalo 
# independiente, ahora cada punto incluirá toda la superficie con idoneidad 
# igual o superior a un umbral.

library(dplyr)

# Ordenar intervalos de menor a mayor idoneidad
acumulado <- resultado_cont |>
  arrange(Intervalo) |>
  mutate(
    Umbral = (Intervalo - 1) * 0.05)

# Acumular desde la idoneidad más alta
acumulado <- acumulado |>
  mutate(
    Area_evaluada_acum_km2 =
      rev(cumsum(rev(Area_evaluada_km2))),
    
    Area_antropizada_acum_km2 =
      rev(cumsum(rev(Area_antropizada_km2))),
    
    Area_no_antropizada_acum_km2 =
      rev(cumsum(rev(Area_no_antropizada_km2))),
    
    Porcentaje_antropizado_acum =
      100 * Area_antropizada_acum_km2 /
      Area_evaluada_acum_km2
  )

print(acumulado)

#----------------------------------------------------------------------
# Visualizacion: Porcentaje antropizado acumulado para umbrales mínimos 
# de idoneidad
#----------------------------------------------------------------------

ggplot(
  acumulado,
  aes(
    x = Umbral,
    y = Porcentaje_antropizado_acum
  )
) +
  geom_line(
    color = "#21618C",
    linewidth = 1
  ) +
  geom_point(
    aes(size = Area_evaluada_acum_km2),
    color = "#21618C",
    alpha = 0.8
  ) +
  scale_x_continuous(
    breaks = seq(0, 1, 0.1)
  ) +
  labs(
    x = "Umbral mínimo de idoneidad (MaxEnt)",
    y = "Superficie antropizada acumulada (%)",
    size = "Superficie evaluada (km²)",
    title = "Antropización por encima de umbrales de idoneidad"
  ) +
  theme_classic(base_size = 13)


#----------------------------------------------
# Cuantificar la superficie disponible
#----------------------------------------------

# Para la conservación, también necesitamos conocer las superficies absolutas.

# Gráfico que muestra simultáneamente:
# - Superficie antropizada por encima de cada umbral.
# - Superficie no antropizada por encima de cada umbral.
# Esto permitirá identificar cuánta superficie potencialmente favorable permanece 
# sin antropizar al aumentar las exigencias de idoneidad.

library(ggplot2)
library(tidyr)
library(dplyr)

# Preparar datos
areas_acum <- acumulado |>
  select(
    Umbral,
    Area_antropizada_acum_km2,
    Area_no_antropizada_acum_km2
  ) |>
  pivot_longer(
    cols = c(
      Area_antropizada_acum_km2,
      Area_no_antropizada_acum_km2
    ),
    names_to = "Condicion",
    values_to = "Area_km2"
  ) |>
  mutate(
    Condicion = recode(
      Condicion,
      Area_antropizada_acum_km2 = "Antropizada",
      Area_no_antropizada_acum_km2 = "No antropizada"
    )
  )

#------------------------------------------------------------------
# Gráfico: Superficie antropizada y no antropizada acumulada (km²)
#------------------------------------------------------------------

ggplot(
  areas_acum,
  aes(
    x = Umbral,
    y = Area_km2,
    color = Condicion
  )
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_color_manual(
    values = c(
      "Antropizada" = "#C0392B",
      "No antropizada" = "#239B56"
    )
  ) +
  scale_x_continuous(
    breaks = seq(0, 1, 0.1)
  ) +
  scale_y_continuous(
    labels = scales::label_number(
      big.mark = ".",
      decimal.mark = ","
    )
  ) +
  labs(
    x = "Umbral mínimo de idoneidad (MaxEnt)",
    y = "Superficie acumulada (km²)",
    color = "Condición",
    title = "Superficie antropizada y no antropizada",
    subtitle = "Áreas con idoneidad igual o superior a cada umbral"
  ) +
  theme_classic(base_size = 13)

#------------------------------------------------------------------
# porcentaje de toda la superficie no antropizada se encuentra por 
# encima de diferentes umbrales de idoneidad.
#------------------------------------------------------------------

acumulado$Porcentaje_no_ant_total <-
  100 * acumulado$Area_no_antropizada_acum_km2 /
  max(acumulado$Area_no_antropizada_acum_km2)

# Mostrar umbrales seleccionados
subset(
  acumulado,
  round(Umbral, 2) %in% c(0, 0.2, 0.4, 0.6, 0.8),
  select = c(
    Umbral,
    Area_no_antropizada_acum_km2,
    Porcentaje_no_ant_total,
    Porcentaje_antropizado_acum
  )
)

#---------------------------------------------
# Tabla comparativa
#---------------------------------------------

library(dplyr)

# Seleccionar umbrales de interés
comparacion_alta <- acumulado |>
  filter(
    round(Umbral, 2) %in% c(0.70, 0.75, 0.80, 0.85)
  ) |>
  mutate(
    Porcentaje_no_antropizado =
      100 - Porcentaje_antropizado_acum,
    
    Porcentaje_area_M =
      100 * Area_evaluada_acum_km2 /
      sum(resultado_cont$Area_evaluada_km2)
  ) |>
  select(
    Umbral,
    Area_evaluada_acum_km2,
    Area_antropizada_acum_km2,
    Area_no_antropizada_acum_km2,
    Porcentaje_antropizado_acum,
    Porcentaje_no_antropizado,
    Porcentaje_area_M
  )

print(comparacion_alta, digits = 6)

#------------------------------------------------------------------------
# Comparación de antropización para umbrales ≥0,70, ≥0,75, ≥0,80 y ≥0,85 
#------------------------------------------------------------------------

ggplot(
  comparacion_alta,
  aes(
    x = factor(Umbral),
    y = Porcentaje_antropizado_acum
  )
) +
  geom_col(
    fill = "#C0392B",
    width = 0.65
  ) +
  geom_text(
    aes(
      label = sprintf(
        "%.1f%%",
        Porcentaje_antropizado_acum
      )
    ),
    vjust = -0.5,
    size = 4
  ) +
  geom_hline(
    yintercept = 18.68517,
    linetype = "dashed",
    color = "#555555"
  ) +
  coord_cartesian(ylim = c(0, 50)) +
  labs(
    x = "Umbral mínimo de idoneidad",
    y = "Superficie antropizada (%)",
    title = "Antropización en ambientes de alta idoneidad",
    subtitle = "Línea discontinua: antropización total en M (18,69 %)"
  ) +
  theme_classic(base_size = 13)


#----------------------------------------------------------------------
# ¿Qué proporción de antropización presenta cada intervalo de idoneidad 
# muy alta considerado por separado?
# Podríamos comparar los intervalos:
# - 0,70–0,75
# - 0,75–0,80
# - 0,80–0,85
# - ≥ 0,85
# Esto permitiría distinguir si el incremento acumulativo responde a un 
# patrón relativamente gradual o si está dominado por un intervalo 
# particularmente antropizado.
#----------------------------------------------------------------------

comparacion_intervalos <- resultado_cont |>
  filter(Intervalo >= 15) |>
  mutate(
    Rango_idoneidad = ifelse(
      Intervalo == 20,
      "0.95–1.00",
      sprintf(
        "%.2f–%.2f",
        (Intervalo - 1) * 0.05,
        Intervalo * 0.05
      )
    )
  ) |>
  select(
    Rango_idoneidad,
    Area_evaluada_km2,
    Area_antropizada_km2,
    Porcentaje_antropizado
  )

print(comparacion_intervalos)

#----------------------------------------------------------------------
# 1. Localizar geográficamente las celdas con idoneidad 0,85–0,90.
# 2. Identificar cuáles de esas celdas presentan mayor proporción antropizada.
# 3. Determinar si se concentran en una o varias regiones.
# 4. Examinar la contribución de las categorías agrícola y construida de MapBiomas.
# Esto permitiría establecer si el máximo de 48,11 % está asociado con un patrón espacial concreto y potencialmente relevante para la conservación.
#----------------------------------------------------------------------

library(terra)

# Mapa 1. Distribución espacial de idoneidad 0,85–0,90
# Identificar celdas del intervalo

zona_085_090 <- ifel(
  suitability_M >= 0.85 & suitability_M < 0.90, 1, NA)

# Mapa
plot(
  zona_085_090,
  main = "Idoneidad ambiental 0,85–0,90",
  col = "#21618C",
  legend = FALSE)

# Mapa 2. Proporción antropizada dentro del intervalo 0,85–0,90
# Extraer proporción antropizada

ant_085_090 <- mask(
  prop_ant_M,
  zona_085_090
)

# Mapa
plot(
  ant_085_090,
  main = "Antropización en áreas de idoneidad 0,85–0,90",
  col = hcl.colors(100, "YlOrRd"),
  range = c(0, 1)
)

library(terra)

# Directorio de salida
dir.create(
  "outputs/MapBiomas",
  recursive = TRUE,
  showWarnings = FALSE)

# 1. Raster de idoneidad 0,85–0,90
# 1 = dentro del intervalo; NA = fuera

writeRaster(
  zona_085_090,
  "Modelado/Outputs_Antrhop/idoneidad_085_090.tif",
  filetype = "GTiff",
  datatype = "INT1U",
  NAflag = 255,
  gdal = c("COMPRESS=LZW"),
  overwrite = TRUE)

# 2. Raster de proporción antropizada
# Valores entre 0 y 1 dentro del intervalo

writeRaster(
  ant_085_090,
  "Modelado/Outputs_Antrhop/antropizacion_085_090.tif",
  filetype = "GTiff",
  datatype = "FLT4S",
  gdal = c("COMPRESS=LZW"),
  overwrite = TRUE
)
