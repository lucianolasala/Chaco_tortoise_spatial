# Antropización por intervalos de 0,05 y umbrales acumulativos.
# Reutiliza los rasters de área del paso 03, no requiere Jenks en memoria.

source("./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/00_config.R", local = TRUE, encoding = "UTF-8")
source(file.path(cfg$script_dir, "00_helpers.R"), local = TRUE, encoding = "UTF-8")
library(ggplot2)

local({
  ensure_dirs(c(cfg$area_dir, cfg$plots_dir))
  mx <- load_r(cfg$calibration_file)
  assert_fraction(mx, "suitability_M", tol = 0)
  files <- c("area_evaluated_M", "area_anthropized_M", "area_non_anthropized_M")
  area_list <- lapply(files, function(nm) {
    x <- align_crop(load_r(area_path(nm)), mx, nm)
    if (n_true(is.na(mx) & !is.na(x)) > 0) stop("Áreas fuera de máscara MaxEnt: ", nm)
    x
  })
  areas <- do.call(c, area_list)
  names(areas) <- area_names
  assert_zero(areas[[1]] - areas[[2]] - areas[[3]], "Áreas no cierran", 1e-6)
  breaks <- seq(0, 1, by = 0.05)
  rcl <- cbind(head(breaks, -1), tail(breaks, -1), 1:20)
  intervalos <- classify(mx, rcl, right = FALSE, include.lowest = TRUE, others = NA)
  if (n_true(is.na(mx) != is.na(intervalos)) > 0)
    stop("Clasificación en intervalos perdió celdas (revisar extremos)")
  resultado_cont <- sum_zones(areas, intervalos, 1:20, "Intervalo")
  resultado_cont$Idoneidad_media_intervalo <-
    (breaks[resultado_cont$Intervalo] + breaks[resultado_cont$Intervalo + 1]) / 2
  resultado_cont$Porcentaje_antropizado <- pct(resultado_cont$Area_antropizada_km2,
                                              resultado_cont$Area_evaluada_km2)
  resultado_cont$Porcentaje_area_total <- pct(resultado_cont$Area_evaluada_km2,
                                             sum(resultado_cont$Area_evaluada_km2))

  # Comparación independiente de la sesión R: leer CSV y excluir Total.
  require_files(cfg$jenks_csv)
  j <- read.csv(cfg$jenks_csv, stringsAsFactors = FALSE)
  if (!all(c("Clase", area_names) %in% names(j))) stop("CSV Jenks incompatible")
  j <- j[as.character(j$Clase) %in% c("1", "2", "3"), , drop = FALSE]
  if (nrow(j) != 3 || anyDuplicated(j$Clase)) stop("CSV Jenks debe tener una fila por clase")
  tot_cont <- colSums(resultado_cont[, area_names])
  tot_jenks <- colSums(j[, area_names])
  assert_area_equal(tot_cont, tot_jenks, "Jenks vs continuo")
  assert_area_equal(tot_cont[1], sum(tot_cont[2:3]), "evaluada vs antropizada + no antropizada")
  save_csv(data.frame(Metrica = area_names, Continuo_km2 = unname(tot_cont),
                      Jenks_km2 = unname(tot_jenks), Diferencia_km2 = unname(tot_cont-tot_jenks)),
           file.path(cfg$area_dir, "Validacion_Jenks_Maxent.csv"))
  baseline_pct <- pct(tot_cont[2], tot_cont[1])
  if (!is.finite(baseline_pct)) stop("No hay superficie evaluada")

  acumulado <- resultado_cont
  acumulado$Umbral <- breaks[acumulado$Intervalo]
  for (nm in area_names) {
    col <- sub("_km2$", "_acum_km2", nm)
    acumulado[[col]] <- rev(cumsum(rev(acumulado[[nm]])))
  }
  acumulado$Porcentaje_antropizado_acum <- pct(acumulado$Area_antropizada_acum_km2,
                                             acumulado$Area_evaluada_acum_km2)
  acumulado$Porcentaje_no_ant_total <- pct(acumulado$Area_no_antropizada_acum_km2,
                                         tot_cont[3])
  comparacion_alta <- acumulado[round(acumulado$Umbral, 2) %in% c(.70, .75, .80, .85), ]
  comparacion_alta$Porcentaje_no_antropizado <- 100 - comparacion_alta$Porcentaje_antropizado_acum
  # Denominador original: superficie EVALUADA, no todo el polígono M.
  comparacion_alta$Porcentaje_area_evaluada_total <- pct(comparacion_alta$Area_evaluada_acum_km2,
                                                       tot_cont[1])
  comparacion_alta <- comparacion_alta[, c("Umbral", "Area_evaluada_acum_km2",
                                          "Area_antropizada_acum_km2", "Area_no_antropizada_acum_km2",
                                          "Porcentaje_antropizado_acum", "Porcentaje_no_antropizado",
                                          "Porcentaje_area_evaluada_total")]
  comparacion_intervalos <- resultado_cont[resultado_cont$Intervalo >= 15, ]
  i <- comparacion_intervalos$Intervalo
  comparacion_intervalos$Rango_idoneidad <- sprintf("%.2f–%.2f", breaks[i], breaks[i+1])
  comparacion_intervalos <- comparacion_intervalos[, c("Rango_idoneidad", "Area_evaluada_km2",
                                                       "Area_antropizada_km2", "Porcentaje_antropizado")]
  selected <- acumulado[round(acumulado$Umbral, 2) %in% c(0,.2,.4,.6,.8),
                        c("Umbral", "Area_no_antropizada_acum_km2",
                          "Porcentaje_no_ant_total", "Porcentaje_antropizado_acum")]

  save_csv(resultado_cont, file.path(cfg$area_dir, "Antropizacion_Maxent_intervalos.csv"))
  save_csv(acumulado, file.path(cfg$area_dir, "Antropizacion_Maxent_acumulado.csv"))
  save_csv(comparacion_alta, file.path(cfg$area_dir, "Antropizacion_Maxent_umbral_alto.csv"))
  save_csv(comparacion_intervalos, file.path(cfg$area_dir, "Antropizacion_Maxent_intervalos_altos.csv"))
  save_csv(selected, file.path(cfg$area_dir, "Antropizacion_Maxent_umbrales_seleccionados.csv"))

  # Figuras originales, ahora exportadas explícitamente a PNG.
  common_x <- scale_x_continuous(breaks = seq(0,1,.1), limits = c(0,1))
  theme <- theme_classic(base_size = 13)
  save_plot <- function(p, nm) {
    ggsave(file.path(cfg$plots_dir, paste0(nm, ".png")), plot = p,
           width = 8, height = 5, dpi = 300)
  }
  
  # Conservar los NA para señalar intervalos sin cobertura; no imputar porcentajes cero.
  
  p1 <- ggplot(resultado_cont, aes(Idoneidad_media_intervalo, Porcentaje_antropizado)) +
    geom_line(color = "#21618C", linewidth = 1, na.rm = TRUE) +
    geom_point(aes(size = Area_evaluada_km2), color = "#21618C", alpha = .8, na.rm = TRUE) +
    common_x + labs(x = "Idoneidad ambiental (MaxEnt)", y = "Superficie antropizada (%)",
      size = "Superficie evaluada (km²)", title = "Antropización a lo largo del gradiente de idoneidad") + theme
  
  p2 <- ggplot(resultado_cont, aes(Idoneidad_media_intervalo, Area_evaluada_km2)) +
    geom_col(width = .045, fill = "#5D6D7E") + common_x +
    labs(x = "Idoneidad ambiental (MaxEnt)", y = "Superficie evaluada (km²)",
         title = "Distribución de superficie por idoneidad") + theme
  
  p3 <- ggplot(acumulado, aes(Umbral, Porcentaje_antropizado_acum)) +
    geom_line(color = "#21618C", linewidth = 1, na.rm = TRUE) +
    geom_point(aes(size = Area_evaluada_acum_km2), color = "#21618C", alpha = .8, na.rm = TRUE) +
    common_x + labs(x = "Umbral mínimo de idoneidad (MaxEnt)", y = "Superficie antropizada acumulada (%)",
      size = "Superficie evaluada (km²)", title = "Antropización por encima de umbrales de idoneidad") + theme
  areas_acum <- rbind(
    data.frame(Umbral = acumulado$Umbral, Condicion = "Antropizada", Area_km2 = acumulado$Area_antropizada_acum_km2),
    data.frame(Umbral = acumulado$Umbral, Condicion = "No antropizada", Area_km2 = acumulado$Area_no_antropizada_acum_km2))
  
  p4 <- ggplot(areas_acum, aes(Umbral, Area_km2, color = Condicion)) +
    geom_line(linewidth = 1.1) + geom_point(size = 2) +
    scale_color_manual(values = c(Antropizada = "#C0392B", "No antropizada" = "#239B56")) +
    common_x + scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
    labs(x = "Umbral mínimo de idoneidad (MaxEnt)", y = "Superficie acumulada (km²)",
         color = "Condición", title = "Superficie antropizada y no antropizada",
         subtitle = "Áreas con idoneidad igual o superior a cada umbral") + theme
  
  p5 <- ggplot(comparacion_alta, aes(factor(Umbral), Porcentaje_antropizado_acum)) +
    geom_col(fill = "#C0392B", width = .65, na.rm = TRUE) +
    geom_text(aes(label = sprintf("%.1f%%", Porcentaje_antropizado_acum)), vjust = -.5, na.rm = TRUE) +
    geom_hline(yintercept = baseline_pct, linetype = "dashed", color = "#555555") +
    expand_limits(y = baseline_pct * 1.1) +
    labs(x = "Umbral mínimo de idoneidad", y = "Superficie antropizada (%)",
         title = "Antropización en ambientes de alta idoneidad",
         subtitle = sprintf("Línea discontinua: antropización total evaluada en M (%.2f%%)", baseline_pct)) + theme
  
  save_plot(p1, "fig_01_gradiente_antropizacion")
  save_plot(p2, "fig_02_superficie_intervalos")
  save_plot(p3, "fig_03_antropizacion_umbral")
  save_plot(p4, "fig_04_superficies_acumuladas")
  save_plot(p5, "fig_05_umbral_alto")

  # Mapas de interés 0,85 a <0,90 (mismo intervalo del análisis original).
  zone <- ifel(intervalos == 18, 1, NA)
  prop <- align_crop(load_r(area_path("prop_anthropized_M")), mx, "prop_anthropized_M")
  ant_zone <- mask(prop, zone)
  save_tif(intervalos, area_path("idoneidad_intervalos_005"), "INT1U")
  save_tif(zone, area_path("idoneidad_085_090"), "INT1U")
  save_tif(ant_zone, area_path("antropizacion_085_090"))
  if (n_true(!is.na(zone)) > 0) {
    png(file.path(cfg$plots_dir, "mapa_idoneidad_085_090.png"), width = 1800, height = 1600, res = 200)
    tryCatch(plot(zone, main = "Idoneidad ambiental 0,85–0,90", col = "#21618C", legend = FALSE),
             finally = dev.off())
    if (n_true(!is.na(ant_zone)) > 0) {
      png(file.path(cfg$plots_dir, "mapa_antropizacion_085_090.png"), width = 1800, height = 1600, res = 200)
      tryCatch(plot(ant_zone, main = "Antropización en idoneidad 0,85–0,90",
                    col = hcl.colors(100, "YlOrRd"), range = c(0,1)), finally = dev.off())
    }
  }
  print(resultado_cont)
  print(comparacion_alta)
  print(selected)
})
