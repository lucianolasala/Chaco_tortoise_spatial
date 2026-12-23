library(sf)

url <- paste0(
  "https://geoservice.dlr.de/eoc/ogc/features/",
  "collections/land%3APROTECTED_AREAS_FOREST_PRY/",
  "items/PROTECTED_AREAS_FOREST_PRY.12?f=application%2Fgeo%2Bjson"
)

salazar <- st_read(url)

stopifnot(nrow(salazar) > 0)

salazar <- st_make_valid(salazar)
salazar <- st_transform(salazar, 4326)

# Atributos
print(st_drop_geometry(salazar))

# Coordenadas del centroide
centroide <- salazar |>
  st_transform(32721) |>
  st_centroid() |>
  st_transform(4326)

st_coordinates(centroide)

# Superficie en hectáreas
as.numeric(st_area(st_transform(salazar, 32721))) / 10000

# Visualización
plot(st_geometry(salazar), col = "darkgreen")

# Exportación
st_write(
  salazar,
  "Reserva_Fortin_Salazar.gpkg",
  delete_layer = TRUE)

getwd()
