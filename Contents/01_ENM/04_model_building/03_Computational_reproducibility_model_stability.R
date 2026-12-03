
# =========================================================
# Computational reproducibility assessment
# =========================================================

rm(list = ls())

library(terra)

# Load raster models
original <- rast("D:/LFLS/Analyses/C_chilensis_spatial/Modelado_JV/chelsa_5vars/final_models_no_proj/M_0.25_F_lqp_set_1/C_chilensis_avg.asc")
new <- rast("D:/LFLS/Analyses/C_chilensis_spatial/Chaco_tortoise_spatial/Contents/01_ENM/04_model_building/final_models_no_proj/M_0.25_F_lqp_Set_1/C_chilensis_avg.asc")

# Check spatial geometry
compareGeom(original, new, stopOnError = TRUE)

# Extract pixel values
v_original <- values(original, mat = FALSE)
v_new <- values(new, mat = FALSE)

# Retain pixels with valid predictions in both models
valid <- is.finite(v_original) & is.finite(v_new)

x <- v_original[valid]
y <- v_new[valid]

# Absolute differences
abs_diff <- abs(y - x)

# Reproducibility metrics
results <- data.frame(
  N_pixels = length(x),
  Pearson_r = cor(x, y, method = "pearson"),
  MAE = mean(abs_diff),
  P95_absolute_error = quantile(
    abs_diff, 0.95, names = FALSE
  )
)

print(results, digits = 6)
