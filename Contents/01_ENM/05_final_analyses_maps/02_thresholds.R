# =====================================================
# Binary ecological niche models
# =====================================================

rm(list = ls())

library(terra)
library(tidyverse)


# =====================================================
# Input data
# =====================================================

model_dir <- "./Contents/01_ENM/04_model_building"
out_dir <- file.path(model_dir, "final_models_rasters")

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

selected <- read_csv(
  file.path(model_dir, "best_models/selected_models.csv"),
  show_col_types = FALSE
)

paths <- file.path(
  model_dir,
  "final_models_with_proj",
  paste0(selected$Model, "_E"),
  "maxentResults.csv"
)

# Mean continuous suitability model (calibration area)

cont_cal <- terra::rast(
  file.path(model_dir,
            "final_model_stats/Statistics_E/calibration_mean.tif"))

# Final continuous suitability mosaic

cont <- terra::rast(
  file.path(out_dir, "Continuous_mosaic.tif"))


# =====================================================
# Maximum training sensitivity plus specificity (MSS)
# =====================================================

get_threshold <- function(paths, column, n_reps = 10) {
  
  values <- map(paths, function(x) {
    
    results <- read_csv(x, show_col_types = FALSE)
    
    stopifnot(nrow(results) >= n_reps)
    stopifnot(column %in% names(results))
    
    results[[column]][seq_len(n_reps)]
    
  }) %>%
    unlist()
  
  stopifnot(length(values) > 0)
  stopifnot(all(is.finite(values)))
  
  mean(values)
}

th_MSS <- get_threshold(
  paths,
  "Maximum training sensitivity plus specificity Cloglog threshold")


# =====================================================
# Suitability at spatially thinned occurrence locations
# =====================================================

occ <- read_csv(
  "./Contents/01_ENM/02_occurrence_data/occ_joint_thinned.csv",
  show_col_types = FALSE
)

# Occurrence coordinates (longitude and latitude)

coords <- as.matrix(occ[, 2:3])

# Extract suitability values from the calibration model

o_suit <- terra::extract(cont_cal, coords)[, 1]

stopifnot(length(o_suit) > 0)
stopifnot(all(is.finite(o_suit)))


# =====================================================
# Occurrence-based omission thresholds
# =====================================================

get_omission_threshold <- function(values, omission_rate) {
  
  values <- sort(values)
  
  values[floor(length(values) * omission_rate) + 1]
  
}

# 5% omission threshold

th_5perc <- get_omission_threshold(o_suit, 0.05)

# 10% omission threshold

th_10perc <- get_omission_threshold(o_suit, 0.10)


# =====================================================
# Threshold summary
# =====================================================

thresholds <- tibble(
  method = c("MSS", "5perc", "10perc"),
  threshold = c(th_MSS, th_5perc, th_10perc),
  observed_omission_pct = map_dbl(
    threshold,
    ~ mean(o_suit < .x) * 100
  )
)

print(thresholds)

write_csv(
  thresholds,
  file.path(out_dir, "thresholds.csv")
)


# =====================================================
# Generate binary suitability models
# =====================================================

for (i in seq_len(nrow(thresholds))) {
  
  binary <- terra::ifel(
    cont >= thresholds$threshold[i], 1, 0
  )
  
  terra::writeRaster(
    binary,
    filename = file.path(
      out_dir,
      paste0("binary_thresh_", thresholds$method[i], ".tif")
    ),
    datatype = "INT1U",
    overwrite = TRUE
  )
  
}


# =====================================================
# Validate binary suitability models
# =====================================================

for (method in thresholds$method) {
  
  r <- terra::rast(
    file.path(out_dir,
              paste0("binary_thresh_", method, ".tif"))
  )
  
  frequencies <- terra::freq(r)
  
  stopifnot(all(frequencies$value %in% c(0, 1)))
  
  print(method)
  print(frequencies)
  
}
