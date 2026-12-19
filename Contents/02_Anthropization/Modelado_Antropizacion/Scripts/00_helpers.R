library(terra)

ensure_dirs <- function(paths) {
  for (p in paths) dir.create(p, recursive = TRUE, showWarnings = FALSE)
}
require_files <- function(paths) {
  missing <- paths[!file.exists(paths)]
  if (length(missing)) stop("Faltan insumos:\n", paste(missing, collapse = "\n"), call. = FALSE)
}
load_r <- function(path) {
  require_files(path)
  x <- rast(path)
  if (nlyr(x) != 1 || !nzchar(crs(x))) stop("Se requiere raster de una banda con CRS: ", path)
  x
}
mb_path <- function(nm) file.path(cfg$mb_dir, paste0("MB2023_", nm, ".tif"))
area_path <- function(nm) file.path(cfg$area_dir, paste0(nm, ".tif"))
save_tif <- function(x, path, type = "FLT4S") {
  writeRaster(x, path, overwrite = TRUE,
              wopt = list(datatype = type, gdal = "COMPRESS=LZW"))
}
save_csv <- function(x, path) {
  write.csv(x, path, row.names = FALSE, fileEncoding = "UTF-8")
}
# No se interpola ni se reproyecta ningún producto de 1 km.
# Se comprueba la fase de la grilla mediante coordenadas en unidades de celda.
check_lattice <- function(x, template, label) {
  if (!same.crs(x, template) ||
      any(abs(res(x) / res(template) - 1) > 1e-7)) {
    stop("CRS/resolución incompatibles: ", label)
  }
  offset <- c((xmin(x) - xmin(template)) / res(template)[1],
              (ymin(x) - ymin(template)) / res(template)[2])
  if (any(abs(offset - round(offset)) > 1e-6)) stop("Origen incompatible: ", label)
}
align_crop <- function(x, template, label, allow_extend = FALSE) {
  check_lattice(x, template, label)
  if (!allow_extend) {
    eps <- res(template) * 1e-6
    if (xmin(x) > xmin(template) + eps[1] || xmax(x) < xmax(template) - eps[1] ||
        ymin(x) > ymin(template) + eps[2] || ymax(x) < ymax(template) - eps[2])
      stop("La extensión no cubre la plantilla: ", label)
  }
  if (!compareGeom(x, template, res = TRUE, stopOnError = FALSE)) {
    x <- crop(x, template, snap = "near", extend = allow_extend)
  }
  if (!compareGeom(x, template, res = TRUE, stopOnError = FALSE))
    stop("No se pudo alinear sin interpolar: ", label)
  x
}
n_true <- function(x) {
  v <- as.numeric(global(x, "sum", na.rm = TRUE)[1, 1])
  if (is.na(v)) 0 else v
}
raster_sum <- function(x) n_true(x)
assert_fraction <- function(x, label, tol = cfg$tol) {
  rg <- as.numeric(global(x, "range", na.rm = TRUE)[1, ])
  if (length(rg) != 2 || any(!is.finite(rg)) || rg[1] < -tol || rg[2] > 1 + tol)
    stop("Rango incorrecto o sin datos: ", label)
}
assert_zero <- function(x, msg, tol = cfg$tol) {
  if (n_true(abs(x) > tol) > 0) stop(msg)
}

pct <- function(num, den) {
  ifelse(is.finite(num) & is.finite(den) & den > 0,
         100 * num / den, NA_real_)
}

assert_area_equal <- function(x, y, label) {
  if (any(!is.finite(x)) || any(!is.finite(y)) ||
      any(abs(x-y) > pmax(1e-4, 1e-7 * pmax(abs(x), abs(y)))))
    stop("Inconsistencia de superficies: ", label)
}
# NA = no evaluado en raster; cero sólo dentro de las sumas de área.
# La tabla incluye todos los códigos pedidos, aun si están ausentes.
sum_zones <- function(metrics, zones, ids, id_name) {
  if (!compareGeom(metrics, zones, stopOnError = FALSE))
    stop("Geometría incompatible en resumen zonal")
  nms <- names(metrics)
  z <- as.data.frame(zonal(ifel(is.na(metrics), 0, metrics),
                           zones, fun = "sum", na.rm = TRUE))
  names(z) <- c(id_name, nms)
  if (any(!z[[id_name]] %in% ids)) stop("Códigos zonales inesperados")
  out <- merge(setNames(data.frame(ids), id_name), z,
               by = id_name, all.x = TRUE, sort = TRUE)
  for (nm in nms) out[[nm]][is.na(out[[nm]])] <- 0
  out
}
load_mb_M <- function(mx, nm) {
  x <- align_crop(load_r(mb_path(nm)), mx, nm)
  mask(x, mx)
}
load_jenks <- function(mx) {
  x <- align_crop(load_r(cfg$aligned_jenks), mx, "Jenks alineado")
  if (n_true(is.na(x) != is.na(mx)) != 0) stop("Máscaras MaxEnt/Jenks diferentes")
  if (n_true(!is.na(x) & !(x == 1 | x == 2 | x == 3)) != 0)
    stop("Códigos Jenks incorrectos")
  x
}
area_names <- c("Area_evaluada_km2", "Area_antropizada_km2", "Area_no_antropizada_km2")

# Tiles originales: mismo criterio de selección en preflight y paso 01.
input_tiles <- function() {
  if (!dir.exists(cfg$tiles_dir)) stop("No existe el directorio de tiles: ", cfg$tiles_dir)
  tiles <- sort(list.files(cfg$tiles_dir, pattern = "\\.tif$", full.names = TRUE,
                           ignore.case = TRUE))
  tiles <- tiles[!grepl("mosaic|diagnostic|error|coverage|prop_", basename(tiles),
                        ignore.case = TRUE)]
  if (!length(tiles)) stop("No hay tiles MapBiomas originales: ", cfg$tiles_dir)
  if (!is.null(cfg$expected_tile_count) && length(tiles) != cfg$expected_tile_count)
    stop("Número de tiles diferente del esperado: ", length(tiles), " vs ", cfg$expected_tile_count)
  tiles
}

prepare_jenks <- function(mx) {
  original <- load_r(cfg$jenks_file)
  # Mantener los códigos numéricos de Jenks (sin recalcular cortes).
  if (is.factor(original)) levels(original) <- NULL
  jenks <- align_crop(original, mx, "Jenks original", allow_extend = TRUE)
  if (n_true(!is.na(jenks) & !(jenks == 1 | jenks == 2 | jenks == 3)) > 0)
    stop("Jenks debe contener sólo clases 1, 2, 3")
  if (n_true(is.na(jenks) != is.na(mx)) > 0)
    stop("Las máscaras Jenks/MaxEnt no coinciden. Verificar modelo de origen; no modificar automáticamente.")
  if (!identical(sort(as.numeric(freq(jenks)$value)), c(1, 2, 3)))
    stop("Se esperan las tres clases Jenks en el dominio de calibración")
  jenks
}

# Chequeo previo sin escribir en las carpetas del proyecto.
check_inputs <- function() {
  require_files(c(cfg$molde_file, cfg$calibration_file, cfg$jenks_file, cfg$m_file,
                  sub("\\.shp$", ".shx", cfg$m_file, ignore.case = TRUE),
                  sub("\\.shp$", ".dbf", cfg$m_file, ignore.case = TRUE),
                  sub("\\.shp$", ".prj", cfg$m_file, ignore.case = TRUE)))
  tiles <- input_tiles()
  message("Tiles MapBiomas encontrados: ", length(tiles))
  print(basename(tiles))
  if (is.null(cfg$expected_tile_count))
    message("Cantidad esperada no especificada: verificar contra el inventario original.")
  mx <- load_r(cfg$calibration_file)
  assert_fraction(mx, "calibration_mean", tol = 0)
  mould <- align_crop(load_r(cfg$molde_file), mx, "molde / calibración")
  if (n_true(!is.na(mx) & is.na(mould)) > 0)
    stop("El molde excluye celdas válidas de calibración")
  j <- prepare_jenks(mx)
  cat("\nFrecuencia por clase Jenks original alineada a M:\n")
  print(freq(j))
  m <- vect(cfg$m_file)
  if (!nzchar(crs(m)) || nrow(m) == 0) stop("El polígono M carece de CRS o está vacío")
  message("Preflight correcto: fuentes espaciales y grillas básicas comprobadas.")
  invisible(tiles)
}
