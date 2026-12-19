# Alineación explícita de Jenks + diagnóstico de exposición a celdas de borde.
# Estimación ORIGINAL de cobertura de la celda completa, no intersección con M.
source("./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/00_config.R", local = TRUE, encoding = "UTF-8")
source(file.path(cfg$script_dir, "00_helpers.R"), local = TRUE, encoding = "UTF-8")

local({
  ensure_dirs(c(cfg$jenks_dir, cfg$cross_dir))
  mx <- load_r(cfg$calibration_file)
  assert_fraction(mx, "suitability_M")
  jenks <- prepare_jenks(mx)
  # Regenerar el único raster alineado, usando el nombre histórico jenks_M.tif.
  # Jenks sólo admite 1, 2 y 3. Reservar explícitamente 0 como NoData.
  # No modificar save_tif(): en otros productos, cero sí es un dato válido.
  writeRaster(jenks, cfg$aligned_jenks, overwrite = TRUE,
              wopt = list(datatype = "INT1U", NAflag = 0, gdal = "COMPRESS=LZW"))

  # Verificar el archivo del disco antes de continuar (no sólo el objeto en RAM).
  jenks_disk <- load_jenks(mx)
  if (n_true(jenks_disk != jenks) > 0)
    stop("Los códigos Jenks cambiaron durante la exportación")
  message("GeoTIFF verificado: geometría, máscara y clases Jenks correctas.")
  message("Jenks alineado y guardado: ", cfg$aligned_jenks)

  frac <- align_crop(load_r(mb_path("fraction_M")), mx, "fraction_M")
  cov <- load_mb_M(mx, "coverage")
  ant <- load_mb_M(mx, "prop_anthropized")
  agric <- load_mb_M(mx, "prop_agricultural")
  built <- load_mb_M(mx, "prop_built")
  for (nm in c("frac", "cov", "ant", "agric", "built")) assert_fraction(get(nm), nm)
  domain <- !is.na(jenks) & frac > 0
  if (!n_true(domain)) stop("No hay celdas Jenks con fracción M positiva")
  for (p in list(ant, agric, built))
    if (n_true(domain & cov > 0 & is.na(p)) > 0) stop("Cobertura positiva sin proporción")
  assert_zero(ant - (agric + built), "Antropización no coincide con agrícola + construido")
  cell <- cellSize(mx, unit = "km")
  area_M <- cell * frac
  area_cov <- cell * ifel(is.na(cov), 0, cov)
  anthro <- area_cov * ifel(is.na(ant), 0, ant)
  ag <- area_cov * ifel(is.na(agric), 0, agric)
  bu <- area_cov * ifel(is.na(built), 0, built)
  border <- frac > 0 & frac < cfg$interior_threshold
  interior <- frac >= cfg$interior_threshold

  metrics <- c(area_M, area_cov, anthro, ag, bu, ifel(border, area_M, 0),
               ifel(border, anthro, 0), ifel(interior, anthro, 0))
  names(metrics) <- c("M_km2", "coverage_original_km2", "anthro_original_km2",
                      "agric_original_km2", "built_original_km2", "border_M_km2",
                      "border_anthro_original_km2", "interior_anthro_original_km2")
  zones <- ifel(domain, jenks, NA)
  for (i in 1:3) if (!n_true(zones == i)) stop("Falta clase en dominio M: ", i)
  z <- sum_zones(metrics, zones, 1:3, "Jenks")
  z$Categoria <- c("Baja", "Media", "Alta")
  z$anthro_pct_M_original <- pct(z$anthro_original_km2, z$M_km2)
  z$anthro_pct_cobertura_original <- pct(z$anthro_original_km2, z$coverage_original_km2)
  z$agric_pct_M_original <- pct(z$agric_original_km2, z$M_km2)
  z$built_pct_M_original <- pct(z$built_original_km2, z$M_km2)
  z$border_share_anthro_original_pct <- pct(z$border_anthro_original_km2, z$anthro_original_km2)
  z$border_share_M_pct <- pct(z$border_M_km2, z$M_km2)
  z$coverage_exceeds_M_km2 <- pmax(0, z$coverage_original_km2 - z$M_km2)
  z$anthro_exceeds_M <- z$anthro_original_km2 > z$M_km2 + 1e-6
  save_csv(z, file.path(cfg$cross_dir, "Tabla_Jenks_MapBiomas2023_original_y_bordes.csv"))
  print(z)
  message("ATENCIÓN: el cruce no es una intersección geométrica exacta dentro de M.")
})
