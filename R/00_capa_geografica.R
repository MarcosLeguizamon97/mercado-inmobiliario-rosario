library(sf)
library(tidyverse)
library(stringi)

if (!requireNamespace("osmdata", quietly = TRUE)) install.packages("osmdata")

dir.create("data/geo", recursive = TRUE, showWarnings = FALSE)

# Una sola consulta optimizada (regex) sin saturar el servidor con consultas previas
q_barrios <- osmdata::opq(bbox = c(-60.785, -33.012, -60.600, -32.871), timeout = 90) |>
  osmdata::add_osm_feature(key = "boundary", value = "administrative") |>
  osmdata::add_osm_feature(key = "admin_level", value = "^(9|10)$", value_exact = FALSE)

servidores_osm <- c(
  "https://overpass-api.de/api/interpreter",
  "https://overpass.private.coffee/api/interpreter"
)

osm_res <- NULL
for (srv in servidores_osm) {
  osmdata::set_overpass_url(srv)
  osm_res <- tryCatch(osmdata::osmdata_sf(q_barrios), error = function(e) NULL)
  if (!is.null(osm_res) && !is.null(osm_res$osm_multipolygons) && nrow(osm_res$osm_multipolygons) > 0) {
    message("Polígonos descargados desde: ", srv)
    break
  }
}

if (is.null(osm_res) || is.null(osm_res$osm_multipolygons) || nrow(osm_res$osm_multipolygons) == 0) {
  stop("Los servidores de OpenStreetMap están ocupados. Espera 30 segundos y vuelve a ejecutar.")
}

corregir_ortografia_barrio <- function(x) {
  base <- x |>
    str_squish() |>
    str_to_title(locale = "es") |>
    str_replace_all(c(
      "\\bDe\\b" = "de", "\\bLa\\b" = "la", "\\bLas\\b" = "las",
      "\\bLos\\b" = "los", "\\bDel\\b" = "del", "\\bY\\b" = "y"
    )) |>
    str_replace("^([a-záéíóúñ])", toupper)
  
  correcciones <- c(
    "Republica de la Sexta" = "República de la Sexta",
    "Republica del Saladillo" = "República del Saladillo",
    "Refineria" = "Refinería",
    "Martin" = "Martín",
    "General Jose de San Martin" = "General José de San Martín",
    "Nuestra Senora de Lourdes" = "Nuestra Señora de Lourdes",
    "Nuestra Senora de la Guardia" = "Nuestra Señora de la Guardia",
    "Luduena Sur y Norte" = "Ludueña Sur y Norte",
    "La Ceramica y Cuyo" = "La Cerámica y Cuyo",
    "Antartida Argentina" = "Antártida Argentina",
    "Triangulo y Moderno" = "Triángulo y Moderno",
    "Azcuenaga" = "Azcuénaga",
    "Espana y Hospitales" = "España y Hospitales",
    "Jose Ignacio Rucci" = "José Ignacio Rucci",
    "Roque Saenz Pena" = "Roque Sáenz Peña"
  )
  
  coalesce(unname(correcciones[base]), base)
}

sf_use_s2(FALSE)

# Separar polígonos individuales y filtrar estrictamente el ejido de Rosario
# (excluye Villa Gobernador Gálvez al sur del Arroyo Saladillo y Pérez al suroeste)
poligonos_limpios <- osm_res$osm_multipolygons |>
  st_make_valid() |>
  st_transform(4326) |>
  filter(!is.na(name)) |>
  transmute(
    barrio = corregir_ortografia_barrio(name),
    barrio_key = stri_trans_general(str_to_lower(barrio), "Latin-ASCII")
  ) |>
  filter(!str_detect(barrio_key, "^distrito |^municipio ")) |>
  st_cast("POLYGON")

pts_test <- st_coordinates(st_point_on_surface(poligonos_limpios))

barrios_rosario <- poligonos_limpios |>
  mutate(.lon = pts_test[, "X"], .lat = pts_test[, "Y"]) |>
  filter(
    .lon > -60.785, .lon < -60.600,
    .lat > -33.012, .lat < -32.871,
    !(.lon < -60.740 & .lat < -32.975)
  ) |>
  group_by(barrio, barrio_key) |>
  summarise(geometry = st_union(geometry), .groups = "drop") |>
  st_cast("MULTIPOLYGON")

sf_use_s2(TRUE)

# Calcular punto interior garantizado (st_point_on_surface) en proyección métrica
puntos_interiores <- barrios_rosario |>
  st_transform(5347) |>
  st_point_on_surface() |>
  st_transform(4326)

coords_centros <- st_coordinates(puntos_interiores)

nombres_comerciales_map <- c(
  "lisandro de la torre" = "Arroyito",
  "alberto olmedo" = "Pichincha",
  "general jose de san martin" = "Martin",
  "las malvinas" = "Puerto Norte / Refinería",
  "nuestra senora de lourdes" = "Lourdes",
  "del abasto" = "Abasto",
  "espana y hospitales" = "Hospitales",
  "larrea y empalme graneros" = "Empalme Graneros",
  "luduena sur y norte" = "Ludueña",
  "la ceramica y cuyo" = "La Cerámica",
  "jose ignacio rucci" = "Rucci"
)

barrios_rosario <- barrios_rosario |>
  mutate(
    id_barrio = row_number(),
    nombre_comercial = coalesce(unname(nombres_comerciales_map[barrio_key]), barrio),
    lon_centro = coords_centros[, "X"],
    lat_centro = coords_centros[, "Y"],
    .before = geometry
  )

write_rds(barrios_rosario, "data/geo/barrios_rosario.rds")
st_write(barrios_rosario, "data/geo/barrios_rosario.geojson", delete_dsn = TRUE, quiet = TRUE)

message("Capa guardada con éxito: ", nrow(barrios_rosario), " barrios cargados en Rosario.")
