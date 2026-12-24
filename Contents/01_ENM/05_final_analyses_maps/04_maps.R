# =========================================================
# Libraries
# =========================================================

rm(list = ls())

library(terra)
library(tidyterra)
library(ggplot2)
library(sf)
library(geosphere)


# =========================================================
# Models mapping
# =========================================================

r_cont <- rast("./Contents/01_ENM/04_model_building/final_models_rasters/Continuous_mosaic.tif")
r_bin <- rast("./Contents/01_ENM/04_model_building/final_models_rasters/binary_thresh_10perc.tif") 
r_mop <- rast("./Contents/01_ENM/04_model_building/MOP/MOP_analysis.asc")

crs(r_mop) <- crs(r_cont)

# =========================================================
# Administrative boundaries
# =========================================================

arg_adm1 <- st_read(
  file.path("./Contents/06_Vectors/ARG_adm/ARG_adm1.shp"),
  quiet = TRUE)

bol_adm1 <- st_read(
  file.path("./Contents/06_Vectors/BOL_adm/BOL_adm1.shp"),
  quiet = TRUE)

pry_adm1 <- st_read(
  file.path("./Contents/06_Vectors/PRY_adm/PRY_adm1.shp"),
  quiet = TRUE)

provincial_limits <- rbind(
  st_sf(geometry = st_geometry(arg_adm1)),
  st_sf(geometry = st_geometry(bol_adm1)),
  st_sf(geometry = st_geometry(pry_adm1)))

provincial_limits <- st_transform(
  provincial_limits, crs = 4326)

national_limits <- rbind(
  st_sf(
    country = "Argentina",
    geometry = st_union(st_geometry(arg_adm1))),
  st_sf(
    country = "Bolivia",
    geometry = st_union(st_geometry(bol_adm1))),
  st_sf(
    country = "Paraguay",
    geometry = st_union(st_geometry(pry_adm1))))

national_limits <- st_transform(
  national_limits, crs = 4326)

# =========================================================
# Country labels
# =========================================================

country_centroids <- data.frame(
  country = c("AR", "BO", "PY"),
  X = c(-66.0, -64.7, -58.5),
  Y = c(-36.0, -16.7, -23.5))

# =========================================================
# Map extent and margins
# =========================================================

map_extent <- ext(r_cont)

x_pad_left  <- (map_extent[2] - map_extent[1]) * 0.06
x_pad_right <- (map_extent[2] - map_extent[1]) * 0.20
y_pad       <- (map_extent[4] - map_extent[3]) * 0.025

x_min <- map_extent[1] - x_pad_left
x_max <- map_extent[2] + x_pad_right

y_min <- map_extent[3] - y_pad
y_max <- map_extent[4] + y_pad

# =========================================================
# Custom scale bar (500 km)
# =========================================================

# Scale bar position
scale_y <- y_min + 3
scale_center <- x_max - 7

# Calculate distances at the actual scale bar latitude
p_center <- c(scale_center, scale_y)

p0 <- destPoint(
  p = p_center,
  b = 270,
  d = 250000)

p250 <- p_center

p500 <- destPoint(
  p = p_center,
  b = 90,
  d = 250000)

# Bar dimensions
scale_height <- 0.40

# Label position
label_y <- scale_y - 0.65


# =========================================================
# Common map elements
# =========================================================

base_map <- list(
  
  # Provincial boundaries
  geom_sf(
    data = provincial_limits,
    fill = NA,
    colour = "grey25",
    linewidth = 0.2,
    inherit.aes = FALSE),
  
  # National boundaries
  geom_sf(
    data = national_limits,
    fill = NA,
    colour = "black",
    linewidth = 0.3,
    inherit.aes = FALSE),
  
  # Map extent
  coord_sf(
    crs = st_crs(4326),
    xlim = c(x_min, x_max),
    ylim = c(y_min, y_max),
    expand = FALSE),
  
  # Scale bar: 0-500 km
  annotate(
    "rect",
    xmin = c(p0[1], p250[1]),
    xmax = c(p250[1], p500[1]),
    ymin = scale_y,
    ymax = scale_y + scale_height,
    fill = c("black", "white"),
    colour = "black",
    linewidth = 0.3),
  
  # Scale bar labels
  annotate(
    "text",
    x = c(p0[1], p250[1], p500[1]),
    y = label_y,
    label = c("0", "250", "500 km"),
    hjust = 0.5,
    size = 4),
  
  # Axis labels
  labs(x = "Longitude", y = "Latitude"),
  
  # Theme
  theme_grey(base_size = 14),
  theme(axis.title.x = element_text(
        margin = margin(t = 12)),
        axis.title.y = element_text(
        margin = margin(r = 12)),
        legend.background = element_blank(),
        legend.box.background = element_blank(),
        legend.title = element_text(
        face = "bold",
        size = 13,
        margin = margin(b = 10)),
        legend.text = element_text(size = 11),
        legend.key.height = unit(0.5, "cm"),
        legend.key.width = unit(0.55, "cm"),
        legend.spacing.y = unit(0.3, "cm"),
        legend.margin = margin(5, 7, 5, 7)))


# =========================================================
# 1. Continuous model
# =========================================================

# Check range

global(r_cont, c("min", "max"), na.rm = TRUE)

# Continuous suitability map

mod_breaks <- seq(0, 1, by = 0.1)

mod_palette <- colorRampPalette(
  c(
    "#3288BD",
    "#ABDAA4",
    "#FEE08B",
    "#FC8D59",
    "#D53E4F"))(10)

# Mapping

p_cont <- ggplot() +
geom_spatraster(data = r_cont, maxcell = 1e6) +
  
scale_fill_stepsn(
    colours = mod_palette,
    limits = c(0, 1),
    breaks = mod_breaks,
    labels = scales::label_number(accuracy = 0.1),
    name = "Environmental\nsuitability",
    na.value = "transparent",
    
    guide = guide_coloursteps(
      even.steps = TRUE,
      show.limits = TRUE,
      barheight = unit(5.5, "cm"),
      barwidth = unit(0.65, "cm"),
      ticks = TRUE,
      frame.colour = "grey50")) +
  
base_map +
  
# Country labels
  
geom_text(
    data = country_centroids,
    aes(X, Y, label = country),
    fontface = "bold",
    size = 4.5) +
  
theme(
    legend.position = "right",
    legend.box = "vertical",
    legend.box.just = "left")

p_cont

# Export

ggsave(
  filename = file.path("./Contents/01_ENM/06_maps/Continuous_model.png"),
  plot = p_cont,
  width = 8,
  height = 10,
  units = "in",
  dpi = 600,
  bg = "white")


# =========================================================
# 2. Binary model
# =========================================================

# Check range

global(r_bin, c("min", "max"), na.rm = TRUE)

# Convert to categorical raster

r_bin <- as.factor(r_bin)

levels(r_bin) <- data.frame(
  ID = c(0, 1),
  class = c("Absence", "Presence"))


# Mapping

p_bin <- ggplot() +
  
  geom_spatraster(
    data = r_bin,
    maxcell = 1e6) +
  
  scale_fill_manual(
    values = c(
      "Absence" = "#E8D5B5",
      "Presence" = "#3F6B25"),
    name = "Potential\ndistribution",
    na.value = "transparent",
    na.translate = FALSE) +
  
  base_map +
  
# Country labels
  
  geom_text(
    data = country_centroids,
    aes(X, Y, label = country),
    fontface = "bold",
    size = 4.5) +
  
  theme(
    legend.position = "right",
    legend.box = "vertical",
    legend.box.just = "left")

p_bin

# Export

ggsave(
  filename = file.path("./Contents/01_ENM/06_maps/Binary_model.png"),
  plot = p_bin,
  width = 8,
  height = 10,
  units = "in",
  dpi = 600,
  bg = "white")


# =========================================================
# MOP mapping
# =========================================================

# Check MOP range

global(r_mop, c("min", "max"), na.rm = TRUE)

# Separate strict extrapolation from continuous MOP values

r_mop_cont <- ifel(r_mop == 0, NA, r_mop)
r_mop_strict <- ifel(r_mop == 0, 1, NA)

names(r_mop_cont) <- "MOP"
names(r_mop_strict) <- "Strict_extrapolation"

# ---------------------------------------------------------
# Continuous MOP map
# ---------------------------------------------------------

mop_breaks <- c(
  0.750,
  0.850,
  0.930,
  0.960,
  0.980,
  0.985,
  0.990,
  0.993,
  1.000)

mop_palette <- c(
  "#D53E4F",
  "#F46D43",
  "#FDAE61",
  "#FEE08B",
  "#D9EF8B",
  "#ABDDA4",
  "#74ADD1",
  "#3288BD")


# Strict extrapolation as a categorical raster

r_mop_strict <- as.factor(
  ifel(r_mop == 0, 1, NA))

levels(r_mop_strict) <- data.frame(
  ID = 1,
  class = "Strict extrapolation")

p_mop <- ggplot() +
  
# Continuous environmental similarity
  
  geom_spatraster(
    data = r_mop_cont,
    maxcell = 1e6) +
  
  scale_fill_stepsn(
    colours = mop_palette,
    limits = range(mop_breaks),
    breaks = mop_breaks,
    
    values = scales::rescale(
      head(mop_breaks, -1) + diff(mop_breaks) / 2),
    
    labels = scales::label_number(accuracy = 0.001),
    name = "Environmental\nsimilarity (MOP)",
    na.value = "transparent",
    
    guide = guide_coloursteps(
      even.steps = TRUE,
      show.limits = TRUE,
      barheight = unit(5.5, "cm"),
      barwidth = unit(0.65, "cm"),
      ticks = TRUE,
      frame.colour = "grey50",
      order = 1)) +
  
  # Strict extrapolation
  
  ggnewscale::new_scale_fill() +
  
  geom_spatraster(
    data = r_mop_strict,
    maxcell = 1e6) +
  
  scale_fill_manual(
    values = c("Strict extrapolation" = "#67001F"),
    name = NULL,
    na.value = "transparent",
    na.translate = FALSE,
    guide = guide_legend(order = 2)) +
  
  base_map +
  
  geom_text(
    data = country_centroids,
    aes(X, Y, label = country),
    fontface = "bold",
    size = 4.5) +
  
  theme(legend.position = "right",
        legend.box = "vertical",
        legend.box.just = "left")
p_mop

# Export

ggsave(filename = file.path("./Contents/01_ENM/06_maps/MOP.png"),
       plot = p_mop,
       width = 8,
       height = 10,
       units = "in",
       dpi = 600,
       bg = "white")


# =========================================================
# Jenks mapping
# =========================================================

# Load raster

r_jenks <- rast(
  "./Contents/01_ENM/04_model_building/final_models_rasters/Jenks_model_MG.tif")

global(r_jenks, c("min", "max"), na.rm = TRUE)

# Convert to categorical raster

r_jenks <- as.factor(r_jenks)

levels(r_jenks) <- data.frame(
  ID = 1:3,
  class = c("Low", "Intermediate", "High"))

# Colour palette

# Sequential green palette: low, intermediate and high suitability.
jenks_palette <- c(
  "Low" = "#D9F0A3",
  "Intermediate" = "#78C679",
  "High" = "#006837")

# Mapping

p_jenks <- ggplot() +
  
  geom_spatraster(
    data = r_jenks,
    maxcell = 1e6) +
  
  scale_fill_manual(
    values = jenks_palette,
    breaks = c("Low", "Intermediate", "High"),
    name = "Environmental\nsuitability",
    na.value = "transparent",
    na.translate = FALSE) +
  
  base_map +
  
  # Country labels
  
  geom_text(
    data = country_centroids,
    aes(X, Y, label = country),
    fontface = "bold",
    size = 4.5) +
  
  theme(
    legend.position = "right",
    legend.box = "vertical",
    legend.box.just = "left")

p_jenks

# Export

ggsave(
  filename = file.path(
    "./Contents/01_ENM/06_maps/Jenks_model_MG.png"),
  plot = p_jenks,
  width = 8,
  height = 10,
  units = "in",
  dpi = 600,
  bg = "white")


# =========================================================
# Anthropogenic land-cover modification mapping (within M)
# =========================================================

# Fraction (0-1) of valid classified MapBiomas land cover that
# is agricultural or built-up. Generated by 03_Antropizacion_Jenks.R.
# NA outside M or where no valid land-cover data are available.

anthro_file <- file.path(
  "./Contents/02_Anthropization/Modelado_Antropizacion",
  "Outputs_Antrhop",
  "prop_anthropized_M.tif")

if (file.exists(anthro_file)) {

  r_anthro <- rast(anthro_file)

  # Check valid fraction range; do not convert NA to zero.
  anthro_range <- global(r_anthro, c("min", "max"), na.rm = TRUE)
  print(anthro_range)
  stopifnot(
    nlyr(r_anthro) == 1,
    all(is.finite(as.numeric(unlist(anthro_range[1, ])))),
    anthro_range$min >= -1e-4,
    anthro_range$max <= 1 + 1e-4)

  # YlOrRd: pale yellow (low) to dark red (high).
  anthro_breaks <- seq(0, 1, by = 0.1)

  anthro_palette <- colorRampPalette(
    c("#FFFFCC", "#FFEDA0", "#FED976", "#FEB24C",
      "#FD8D3C", "#FC4E2A", "#E31A1C", "#BD0026",
      "#800026"))(length(anthro_breaks) - 1)

  p_anthro <- ggplot() +

    geom_spatraster(
      data = r_anthro,
      maxcell = 1e6) +

    scale_fill_stepsn(
      colours = anthro_palette,
      limits = c(0, 1),
      oob = scales::squish,
      breaks = anthro_breaks,
      labels = scales::label_number(scale = 100, accuracy = 1),
      name = "Anthropized land",
      na.value = "transparent",

      guide = guide_coloursteps(
        even.steps = TRUE,
        show.limits = TRUE,
        barheight = unit(5.5, "cm"),
        barwidth = unit(0.65, "cm"),
        ticks = TRUE,
        frame.colour = "grey50")) +

    base_map +

    geom_text(
      data = country_centroids,
      aes(X, Y, label = country),
      fontface = "bold",
      size = 4.5) +

    theme(
      legend.position = "right",
      legend.box = "vertical",
      legend.box.just = "left")

  print(p_anthro)

  ggsave(
    filename = file.path(
      "./Contents/01_ENM/06_maps/Anthropization_M.png"),
    plot = p_anthro,
    width = 8,
    height = 10,
    units = "in",
    dpi = 600,
    bg = "white")

} else {

  warning(
    "Anthropization raster not found. Run 03_Antropizacion_Jenks.R first: ",
    anthro_file,
    call. = FALSE)

}
