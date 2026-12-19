# Configuración única para Chaco_tortoise_spatial.
# Directorio de trabajo: raíz del proyecto, donde está el archivo .Rproj.
anthro_dir <- "./Contents/02_Anthropization/Modelado_Antropizacion"
enm_dir <- "./Contents/01_ENM"
model_dir <- file.path(enm_dir, "04_model_building")

cfg <- list(
  script_dir = file.path(anthro_dir, "Scripts"),
  tiles_dir = file.path(anthro_dir, "MapBiomas"),
  molde_file = file.path(anthro_dir, "Molde_MapBiomas", "continuo.tif"),
  calibration_file = file.path(model_dir, "final_model_stats", "Statistics_E", "calibration_mean.tif"),
  jenks_file = file.path(model_dir, "jenks_model", "Jenks_model_M.tif"),
  m_file = file.path(enm_dir, "01_data_preparation", "Vectors", "Ecoregions", "Ecoregions_chilensis_diss.shp"),
  mosaic_dir = file.path(anthro_dir, "MapBiomas_Mosaic"),
  mb_dir = file.path(anthro_dir, "MapBiomas_1km"),
  diag_dir = file.path(anthro_dir, "MapBiomas_Diagnostics"),
  tmp_dir = file.path(anthro_dir, "MapBiomas_processing_tmp"),
  area_dir = file.path(anthro_dir, "Outputs_Antrhop"),
  plots_dir = file.path(anthro_dir, "Plots"),
  rebuild_mosaic = TRUE,  # FALSE sólo si el mosaico es correcto y los tiles no cambiaron
  remove_temp_on_success = TRUE,
  export_masked = TRUE,
  tol = 1e-4,
  interior_threshold = 0.999,
  expected_tile_count = NULL  # indicar el número original de tiles si se conoce
)
# Mantener exactamente el nombre de la carpeta actual: Outputs_Antrhop.
# Todas las tablas y rásteres de los análisis 02–04 en el mismo directorio.
cfg$jenks_dir <- cfg$area_dir
cfg$cross_dir <- cfg$area_dir
# Un único Jenks alineado: se regenera a partir de Jenks_model_M.tif.
cfg$aligned_jenks <- file.path(cfg$area_dir, "jenks_M.tif")
cfg$jenks_csv <- file.path(cfg$area_dir, "anthropization_by_suitability.csv")
