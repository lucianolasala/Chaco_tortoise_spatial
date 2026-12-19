# Run from the project root directory:
# source("./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/run_all.R", encoding = "UTF-8")
# Alternatively, run from the terminal:
# Rscript ./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/run_all.R

if (!file.exists("./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/00_config.R"))
  stop("The working directory must be the project root")

for (pkg in c("terra", "ggplot2", "scales"))
  if (!requireNamespace(pkg, quietly = TRUE)) stop("Missing R package: ", pkg)

source("./Contents/02_Anthropization/Modelado_Antropizacion/Scripts/00_config.R", local = TRUE, encoding = "UTF-8")
source(file.path(cfg$script_dir, "00_helpers.R"), local = TRUE, encoding = "UTF-8")

check_inputs()

steps <- c("01_MapBiomas_preprocesamiento.R", "02_Cruce_Jenks_MapBiomas.R",
           "03_Antropizacion_Jenks.R", "04_Antropizacion_Maxent.R")

for (step in steps) {
  message("\n========== ", step, " ==========")
  
  # Run each step in its own environment, independently of objects created in other steps.
  e <- new.env(parent = globalenv())
  source(file.path(cfg$script_dir, step), local = e, encoding = "UTF-8")
  rm(e)
  gc()
}

ensure_dirs(cfg$area_dir)
writeLines(capture.output(sessionInfo()), file.path(cfg$area_dir, "sessionInfo.txt"))

message("Pipeline completed successfully: ", cfg$area_dir)
