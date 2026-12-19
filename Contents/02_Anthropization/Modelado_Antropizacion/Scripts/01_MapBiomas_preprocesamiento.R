# MapBiomas 2023: mosaico categórico -> cobertura y proporciones en el molde.
# Conserva la metodología original: promedio de indicadores binarios,
# proporciones condicionadas a cobertura válida, máscara del molde.
source("./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/00_config.R", local = TRUE, encoding = "UTF-8")
source(file.path(cfg$script_dir, "00_helpers.R"), local = TRUE, encoding = "UTF-8")

preprocess <- function() {
  require_files(c(cfg$molde_file, cfg$calibration_file, cfg$m_file))
  ensure_dirs(c(cfg$mosaic_dir, cfg$mb_dir, cfg$diag_dir, cfg$tmp_dir))
  mx <- load_r(cfg$molde_file)
  cal <- load_r(cfg$calibration_file)
  # Verificar que el molde cubre la grilla de calibración y que no pierde celdas M.
  check_lattice(mx, cal, "molde / calibración")
  mx_cal <- align_crop(mx, cal, "molde / calibración")
  if (n_true(!is.na(cal) & is.na(mx_cal)) > 0)
    stop("El molde excluye celdas válidas de calibración")
  rm(mx_cal, cal)

  tiles <- input_tiles()
  save_csv(data.frame(tile = basename(tiles), path = tiles),
           file.path(cfg$diag_dir, "MB2023_input_tiles.csv"))

  # Temporales propios de esta ejecución, nunca se borran archivos de otras corridas.
  tmp <- tempfile("MB2023_", tmpdir = cfg$tmp_dir)
  dir.create(tmp)
  old_temp <- terraOptions(print = FALSE)$tempdir
  success <- FALSE
  terraOptions(tempdir = normalizePath(tmp), memfrac = 0.6, progress = 1)
  on.exit({
    terraOptions(tempdir = old_temp)
    if (!success) message("Ejecución incompleta. Temporales conservados en: ", tmp)
    # Se limpian al salir de la función, donde los SpatRaster ya están fuera de uso.
  }, add = TRUE)
  mosaic_file <- file.path(cfg$mosaic_dir, "MB2023_mosaic_30m.tif")
  if (cfg$rebuild_mosaic || !file.exists(mosaic_file)) {
    r <- lapply(tiles, load_r)
    # INT1U conserva 0:254; validar el supuesto de tiles categóricos armonizados.
    for (i in seq_along(r)) {
      rg <- as.numeric(global(r[[i]], "range", na.rm = TRUE)[1, ])
      if (any(is.finite(rg) & (rg < 0 | rg > 254)))
        stop("Código no representable en INT1U: ", tiles[i])
      if (n_true(!is.na(r[[i]]) & r[[i]] != round(r[[i]])) > 0)
        stop("Tile no categórico entero: ", tiles[i])
      check_lattice(r[[i]], r[[1]], basename(tiles[i]))
    }
    if (length(r) == 1) mb <- save_tif(r[[1]], mosaic_file, "INT1U") else
      mb <- mosaic(sprc(r), fun = "first", filename = mosaic_file,
                   overwrite = TRUE, wopt = list(datatype = "INT1U", gdal = "COMPRESS=LZW"))
    rm(r)
    gc()
  } else {
    message("Reutilizando mosaico (sin comprobar cambios de tiles): ", mosaic_file)
    mb <- load_r(mosaic_file)
  }
  save_csv(freq(mb), file.path(cfg$diag_dir, "MB2023_mosaic_frequencies.csv"))
  # No es posible recuperar ceros que el archivo fuente declare como NoData.
  invalid <- ifel(!is.na(mb) & !(mb == 1 | mb == 2 | mb == 3 | mb == 4 | mb == 5), 1, NA)
  save_tif(invalid, file.path(cfg$diag_dir, "MB2023_unexpected_codes_30m.tif"), "INT1U")
  save_tif(ifel(mb == 0, 1, NA), file.path(cfg$mosaic_dir, "MB2023_zero_pixels.tif"), "INT1U")
  rm(invalid)

  if (!same.crs(mb, mx)) {
    message("Reproyección categórica por vecino más cercano")
    mb <- project(mb, crs(mx), method = "near", filename = file.path(tmp, "MB2023_projected.tif"),
                  overwrite = TRUE, wopt = list(datatype = "INT1U"))
  }
  dx <- 2 * res(mx)[1]; dy <- 2 * res(mx)[2]
  mb <- crop(mb, ext(xmin(mx)-dx, xmax(mx)+dx, ymin(mx)-dy, ymax(mx)+dy),
             filename = file.path(tmp, "MB2023_crop.tif"),
             overwrite = TRUE, wopt = list(datatype = "INT1U"))
  classes <- c(natural = 1L, agricultural = 2L, built = 3L, water = 4L, other = 5L)
  valid <- ifel(!is.na(mb) & (mb == 1 | mb == 2 | mb == 3 | mb == 4 | mb == 5), 1, 0,
                filename = file.path(tmp, "MB2023_valid.tif"), overwrite = TRUE,
                wopt = list(datatype = "INT1U"))
  raw_cov <- resample(valid, mx, method = "average",
                      filename = file.path(tmp, "MB2023_coverage_raw.tif"),
                      overwrite = TRUE, wopt = list(datatype = "FLT4S"))
  cov <- save_tif(mask(raw_cov, mx), mb_path("coverage"))
  assert_fraction(cov, "coverage")
  if (!n_true(cov > 0)) stop("No hay cobertura válida")

  props <- lapply(names(classes), function(nm) {
    message("MapBiomas: ", nm)
    binary <- ifel(!is.na(mb) & mb == classes[[nm]], 1, 0,
                   filename = file.path(tmp, paste0("binary_", nm, ".tif")),
                   overwrite = TRUE, wopt = list(datatype = "INT1U"))
    raw <- resample(binary, mx, method = "average",
                    filename = file.path(tmp, paste0("raw_", nm, ".tif")),
                    overwrite = TRUE, wopt = list(datatype = "FLT4S"))
    p <- save_tif(mask(ifel(cov > 0, raw / cov, NA), mx), mb_path(paste0("prop_", nm)))
    if (!compareGeom(mx, p, res = TRUE, stopOnError = FALSE)) stop("Grilla incorrecta: ", nm)
    assert_fraction(p, nm)
    if (n_true(cov > 0 & is.na(p)) > 0) stop("Cobertura sin proporción: ", nm)
    p
  })
  names(props) <- names(classes)
  p_sum <- Reduce(`+`, props)
  p_error <- abs(p_sum - 1)
  save_tif(p_sum, file.path(cfg$diag_dir, "MB2023_sum_proportions.tif"))
  save_tif(cov, file.path(cfg$diag_dir, "MB2023_coverage_valid.tif"))
  save_tif(ifel(!is.na(p_sum) & cov < 0.90, 1, NA),
           mb_path("low_coverage_90"), "INT1U")
  bad <- n_true(p_error > cfg$tol)
  diag <- data.frame(
    metric = c("valid_cells", "sum_error_gt_tol", "sum_error_gt_0.01",
               "coverage_full", "coverage_partial", "coverage_zero", "coverage_lt_90_pct",
               "coverage_lt_50_pct", "coverage_lt_10_pct"),
    value = c(n_true(!is.na(p_sum)), bad, n_true(p_error > .01),
              n_true(cov >= .9999), n_true(cov > 0 & cov < .9999), n_true(cov == 0),
              n_true(!is.na(p_sum) & cov < .9), n_true(!is.na(p_sum) & cov < .5),
              n_true(!is.na(p_sum) & cov < .1)))
  save_csv(diag, file.path(cfg$diag_dir, "MB2023_quality_summary.csv"))
  if (bad > 0) stop("Las 5 proporciones no suman 1 en ", bad, " celdas")

  eco <- vect(cfg$m_file)
  if (!same.crs(eco, mx)) eco <- project(eco, crs(mx))
  frac <- rasterize(eco, mx, cover = TRUE, background = 0,
                    filename = mb_path("fraction_M"), overwrite = TRUE,
                    wopt = list(datatype = "FLT4S", gdal = "COMPRESS=LZW"))
  assert_fraction(frac, "fraction_M")
  # Diagnóstico aproximado, NO una intersección exacta de cobertura y M.
  missing <- save_tif(mask(clamp(frac - cov, lower = 0, values = TRUE),
                           frac > 0, maskvalues = 0), mb_path("missing_within_M"))
  save_tif(ifel(missing > .10, 1, NA), mb_path("missing_within_M_10"), "INT1U")
  save_csv(data.frame(metric = c("missing_proxy_gt_10_pct", "interior_coverage_lt_90_pct"),
                      count = c(n_true(missing > .10), n_true(frac >= .99 & cov < .90))),
           file.path(cfg$diag_dir, "MB2023_M_coverage_diagnostics.csv"))
  if (cfg$export_masked) {
    for (nm in names(props))
      save_tif(mask(props[[nm]], eco, touches = FALSE), mb_path(paste0("prop_", nm, "_masked")))
  }
  anthro <- props[["agricultural"]] + props[["built"]]
  assert_fraction(anthro, "anthropized")
  save_tif(anthro, mb_path("prop_anthropized"))
  success <- TRUE
  message("MapBiomas completo")
  tmp
}
temp_run <- preprocess()
gc()
if (cfg$remove_temp_on_success) {
  status <- unlink(temp_run, recursive = TRUE)
  if (status != 0) warning("No se pudo eliminar algún temporal: ", temp_run)
}
