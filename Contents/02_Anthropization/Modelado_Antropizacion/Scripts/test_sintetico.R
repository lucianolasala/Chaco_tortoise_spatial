# Prueba opcional de integración con una grilla artificial (no usa datos reales).
# Desde la raíz del proyecto: Rscript ./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/test_sintetico.R
# Crea su propio proyecto temporal y ejecuta allí los cuatro pasos.
test_pipeline <- function() {
  library(terra)
  oldwd <- getwd()
  src <- normalizePath("./Contents/02_Anthropization/Modelado_Antropizacion/Scripts", mustWork = TRUE)
  tmp <- tempfile("prueba_pipeline_")
  dir.create(tmp)
  on.exit(setwd(oldwd), add = TRUE)
  dest <- file.path(tmp, "./Contents/02_Anthropization/Modelado_Antropizacion/Scripts")
  dir.create(dest, recursive = TRUE)
  stopifnot(all(file.copy(list.files(src, pattern = "\\.R$", full.names = TRUE), dest)))
  setwd(tmp)
  # Sólo en el proyecto temporal: la prueba tiene exactamente dos tiles.
  config_test <- "./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/00_config.R"
  cat("\ncfg$expected_tile_count <- 2L\n", file = config_test, append = TRUE)
  source("./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/00_config.R", local = TRUE, encoding = "UTF-8")
  for (d in c(cfg$tiles_dir, dirname(cfg$molde_file), dirname(cfg$calibration_file),
              dirname(cfg$jenks_file), dirname(cfg$m_file))) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  mx <- rast(nrows = 4, ncols = 4, xmin = 500000, xmax = 504000,
             ymin = 6000000, ymax = 6004000, crs = "EPSG:32719")
  values(mx) <- c(.01,.05,.15,.20,.30,.40,.50,.60,.70,.75,.80,.85,.90,.95,1,NA)
  # Molde con extensión mayor (misma grilla), como en el proyecto original.
  mold <- extend(mx, ext(499000,505000,5999000,6005000))
  writeRaster(mold, cfg$molde_file, overwrite = TRUE)
  writeRaster(mx, cfg$calibration_file, overwrite = TRUE)
  jenks <- classify(mx, rbind(c(0,.3,1), c(.3,.7,2), c(.7,1,3)),
                    right = FALSE, include.lowest = TRUE, others = NA)
  writeRaster(jenks, cfg$jenks_file, overwrite = TRUE)
  # Polígono intersecta parte de la primera/última columna (celdas de borde).
  e <- as.polygons(ext(500200,503800,6000000,6004000), crs = crs(mx))
  writeVector(e, cfg$m_file, overwrite = TRUE)
  # Dentro de cada celda completa de 1km: 50% natural y 50% agrícola.
  # A la primera celda se le asigna cero (sin clasificación válida).
  fine <- rast(nrows = 60, ncols = 60, xmin = 499000, xmax = 505000,
               ymin = 5999000, ymax = 6005000, crs = crs(mx))
  xy <- xyFromCell(fine, seq_len(ncell(fine)))
  v <- ifelse(((xy[,1] - 499000) %% 1000) < 500, 1, 2)
  v[xy[,1] < 501000 & xy[,1] >= 500000 & xy[,2] > 6003000 & xy[,2] < 6004000] <- 0
  values(fine) <- v
  writeRaster(crop(fine, ext(499000,502000,5999000,6005000)), file.path(cfg$tiles_dir, "tile_01.tif"),
              overwrite = TRUE, datatype = "INT1U")
  writeRaster(crop(fine, ext(502000,505000,5999000,6005000)), file.path(cfg$tiles_dir, "tile_02.tif"),
              overwrite = TRUE, datatype = "INT1U")

  # El runner ejecuta en entornos separados y no usa los objetos de esta función.
  source(file.path(cfg$script_dir, "run_all.R"), local = new.env(parent = globalenv()), encoding = "UTF-8")
  out <- cfg$area_dir
  mb <- cfg$mb_dir
  tab <- read.csv(file.path(out, "anthropization_by_suitability.csv"))
  sm <- read.csv(file.path(out, "MB2023_anthropization_M_summary.csv"))
  expected_metrics <- c("M_total_km2", "MapBiomas_valid_km2", "MapBiomas_valid_pct_M",
                        "Anthropized_km2", "Anthropized_pct_valid", "Anthropized_observed_pct_M")
  stopifnot(identical(as.character(sm$metric), expected_metrics))
  vsm <- setNames(sm$value, sm$metric)
  tot <- tab[tab$Clase == "Total", ]
  stopifnot(isTRUE(all.equal(unname(vsm["MapBiomas_valid_km2"]), tot$Area_evaluada_km2)),
            isTRUE(all.equal(unname(vsm["Anthropized_km2"]), tot$Area_antropizada_km2)),
            vsm["M_total_km2"] > vsm["MapBiomas_valid_km2"],
            abs(vsm["Anthropized_pct_valid"] - 50) < 1e-5,
            abs(vsm["Anthropized_observed_pct_M"] -
                  100 * vsm["Anthropized_km2"] / vsm["M_total_km2"]) < 1e-8)
  cont <- read.csv(file.path(out, "Antropizacion_Maxent_intervalos.csv"))
  cross <- read.csv(file.path(cfg$cross_dir, "Tabla_Jenks_MapBiomas2023_original_y_bordes.csv"))
  cov <- rast(file.path(mb, "MB2023_coverage.tif"))
  ant <- rast(file.path(mb, "MB2023_prop_anthropized.tif"))
  stopifnot(nrow(tab) == 4, nrow(cont) == 20, nrow(cross) == 3,
            tab$Porcentaje_antropizado[tab$Clase == "Total"] == 50,
            cont$Area_evaluada_km2[1] == 0,
            is.na(cont$Porcentaje_antropizado[1]),
            cont$Area_evaluada_km2[20] > 0,
            sum(cont$Area_evaluada_km2) > 0,
            file.exists(cfg$aligned_jenks))
  stopifnot(all(abs(values(ant)[!is.na(values(ant))] - .5) < 1e-5))
  stopifnot(any(values(cov) == 0, na.rm = TRUE))
  message("PRUEBA SINTÉTICA OK. Productos de prueba en: ", tmp)
  invisible(tmp)
}
test_pipeline()
