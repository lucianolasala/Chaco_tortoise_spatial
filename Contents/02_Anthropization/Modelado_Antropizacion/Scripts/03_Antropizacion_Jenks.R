# Superficies antropizadas/no antropizadas por clase: grilla de calibración.
# Genera las áreas compartidas por los dos análisis (Jenks y continuo).
source("./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/00_config.R", local = TRUE, encoding = "UTF-8")
source(file.path(cfg$script_dir, "00_helpers.R"), local = TRUE, encoding = "UTF-8")

local({
  ensure_dirs(c(cfg$area_dir, cfg$jenks_dir))
  mx <- load_r(cfg$calibration_file)
  jenks <- load_jenks(mx)
  cov <- load_mb_M(mx, "coverage")
  ant <- load_mb_M(mx, "prop_anthropized")
  agric <- load_mb_M(mx, "prop_agricultural")
  built <- load_mb_M(mx, "prop_built")
  frac <- align_crop(load_r(mb_path("fraction_M")), mx, "fraction_M")
  for (nm in c("cov", "ant", "agric", "built", "frac")) assert_fraction(get(nm), nm)
  for (p in list(ant, agric, built))
    if (n_true(cov > 0 & is.na(p)) > 0) stop("Cobertura positiva sin proporción")
  assert_zero(ant - (agric + built), "Antropización distinta de agrícola + construido")
  cell <- cellSize(mx, unit = "km")
  evaluated <- ifel(!is.na(ant), cell * cov, NA)
  anthropized <- cell * cov * ant
  non_anthropized <- cell * cov * (1 - ant)
  agricultural <- cell * cov * agric
  constructed <- cell * cov * built

  # Validaciones antes de guardar.
  assert_zero(evaluated - anthropized - non_anthropized, "Áreas no suman área evaluada", 1e-6)
  assert_zero(anthropized - agricultural - constructed, "Agrícola + construido no suman antropización", 1e-6)
  for (r in list(evaluated, anthropized, non_anthropized, agricultural, constructed)) {
    if (n_true(r < -1e-6 | r > cell + 1e-6) > 0) stop("Área inválida por celda")
  }

  areas <- c(evaluated, anthropized, non_anthropized, agricultural, constructed)
  names(areas) <- c(area_names, "Area_agricola_km2", "Area_construida_km2")
  tab <- sum_zones(areas, jenks, 1:3, "Clase")
  assert_area_equal(tab$Area_evaluada_km2,
                    tab$Area_antropizada_km2 + tab$Area_no_antropizada_km2, "Jenks")
  assert_area_equal(tab$Area_antropizada_km2,
                    tab$Area_agricola_km2 + tab$Area_construida_km2, "Jenks agrícola/construida")
  # Total calculado exactamente una vez, sin incluir porcentajes ni una fila Total previa.
  # Construcción con tipos numéricos explícitos.
  total <- data.frame(Clase = "Total", as.list(colSums(tab[, names(areas)])), check.names = FALSE)
  tab$Clase <- as.character(tab$Clase)
  resultado <- rbind(tab, total)

  # Resumen global, comparable con MB2023_anthropization_M_summary.csv histórico
  # cuando coinciden el dominio y el método de cálculo.
  # M = superficie de las celdas completas con MaxEnt válido (máscara de M).
  # NO es una intersección geométrica exacta con el polígono vectorial.
  M_total_km2 <- raster_sum(mask(cell, mx))
  valid_km2 <- total$Area_evaluada_km2
  anthro_km2 <- total$Area_antropizada_km2

  if (!is.finite(M_total_km2) || M_total_km2 <= 0)
    stop("Superficie del dominio M inválida")
  area_tol <- max(1e-4, 1e-7 * M_total_km2)
  if (any(!is.finite(c(valid_km2, anthro_km2))) ||
      valid_km2 < -area_tol || valid_km2 > M_total_km2 + area_tol ||
      anthro_km2 < -area_tol || anthro_km2 > valid_km2 + area_tol)
    stop("Inconsistencia en el resumen global: 0 <= área antropizada <= área evaluada <= área de M")

  resumen_global <- data.frame(
    metric = c("M_total_km2",
               "MapBiomas_valid_km2",
               "MapBiomas_valid_pct_M",
               "Anthropized_km2",
               "Anthropized_pct_valid",
               "Anthropized_observed_pct_M"),
    value = c(M_total_km2,
              valid_km2,
              pct(valid_km2, M_total_km2),
              anthro_km2,
              pct(anthro_km2, valid_km2),
              pct(anthro_km2, M_total_km2))
  )
  resultado$Porcentaje_antropizado <- round(pct(resultado$Area_antropizada_km2, resultado$Area_evaluada_km2), 2)
  resultado$Porcentaje_agricola <- round(pct(resultado$Area_agricola_km2, resultado$Area_evaluada_km2), 2)
  resultado$Porcentaje_construido <- round(pct(resultado$Area_construida_km2, resultado$Area_evaluada_km2), 2)
  resultado$Diferencia_km2 <- resultado$Area_evaluada_km2 -
    (resultado$Area_antropizada_km2 + resultado$Area_no_antropizada_km2)
  resultado$Diferencia_antropizacion_km2 <- resultado$Area_antropizada_km2 -
    (resultado$Area_agricola_km2 + resultado$Area_construida_km2)

  # Diagnóstico del efecto potencial de borde (no mide directamente sesgo).
  border <- frac > 0 & frac < cfg$interior_threshold
  edge_metrics <- c(ifel(border, cell, 0), ifel(border, cell * frac, 0),
                    ifel(border, evaluated, 0), ifel(border, anthropized, 0))
  names(edge_metrics) <- c("Area_celdas_borde_km2", "Area_borde_dentro_M_km2",
                           "Area_evaluada_borde_km2", "Area_antropizada_borde_km2")
  edge_tab <- sum_zones(edge_metrics, jenks, 1:3, "Clase")
  edge_tab$N_celdas_borde <- sum_zones(setNames(ifel(border, 1, 0), "n"), jenks, 1:3, "Clase")$n
  save_csv(edge_tab, file.path(cfg$area_dir, "Antropizacion_Jenks_bordes.csv"))
  # Diagnóstico global original, incluyendo celdas fronterizas de la extensión
  # aunque no tengan valor de calibración.
  save_csv(data.frame(N_celdas_borde = n_true(border),
                      Area_celdas_borde_km2 = raster_sum(ifel(border, cell, NA)),
                      Area_borde_dentro_M_km2 = raster_sum(ifel(border, cell * frac, NA))),
           file.path(cfg$area_dir, "Bordes_M_resumen.csv"))

  # Salidas persistentes: las superficies se guardan en doble precisión para
  # que el análisis continuo pueda reutilizarlas con mínima pérdida numérica.
  # jenks_M.tif ya fue generado por el paso 02: no sobrescribir ni duplicar.
  save_tif(cov, area_path("coverage_M"))
  save_tif(ant, area_path("prop_anthropized_M"))
  rasters <- list(cell_km2 = cell, area_evaluated_M = evaluated,
                  area_anthropized_M = anthropized, area_non_anthropized_M = non_anthropized,
                  area_agricultural_M = agricultural, area_built_M = constructed)
  for (nm in names(rasters)) save_tif(rasters[[nm]], area_path(nm), "FLT8S")
  save_csv(resultado, cfg$jenks_csv)
  save_csv(resumen_global, file.path(cfg$area_dir, "MB2023_anthropization_M_summary.csv"))
  message("Resumen global del área de calibración M:")
  print(resumen_global)
  save_csv(resultado, file.path(cfg$jenks_dir, "Antropizacion_Jenks.csv")) # alias histórico
  print(resultado)
})
