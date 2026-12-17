# ==============================================================================
# R/00_capa_geografica.R - Descarga, normalización y caché de polígonos (OSM)
# ==============================================================================

library(sf)
library(tidyverse)
library(stringi)

if (!requireNamespace("osmdata", quietly = TRUE)) install.packages("osmdata")

dir.create("data/geo", recursive = TRUE, showWarnings = FALSE)

ruta_rds <- "data/geo/barrios_rosario.rds"
ruta_geojson <- "data/geo/barrios_rosario.geojson"
ruta_homologacion <- "data/geo/homologacion_poligonos_ml.rds"

# Evitar consultas repetidas a Overpass si la capa local ya existe
if (!exists("forzar_descarga")) forzar_descarga <- FALSE

if (!forzar_descarga && file.exists(ruta_rds) && file.exists(ruta_geojson) && file.exists(ruta_homologacion)) {
  barrios_rosario <- read_rds(ruta_rds)
  message(
    "Capa geográfica cargada desde caché local (", nrow(barrios_rosario),
    " barrios). Usa `forzar_descarga <- TRUE` antes de ejecutar si deseas actualizarla."
  )
} else {
  # Consulta única incluyendo límite municipal (admin_level 8) y barrios (9 y 10)
  q_barrios <- osmdata::opq(bbox = c(-60.785, -33.012, -60.600, -32.871), timeout = 90) |>
    osmdata::add_osm_feature(key = "boundary", value = "administrative") |>
    osmdata::add_osm_feature(key = "admin_level", value = "^(8|9|10)$", value_exact = FALSE)

  servidores_osm <- c(
    "https://overpass.private.coffee/api/interpreter",
    "https://overpass-api.de/api/interpreter"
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
      "Remedios de Escalada de San Martin" = "Remedios de Escalada de San Martín",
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
      "Latinoámerica" = "Latinoamérica",
      "Presidente Roque Saenz Peña" = "Presidente Roque Sáenz Peña",
    )

    coalesce(unname(correcciones[base]), base)
  }

  sf_use_s2(FALSE)

  multipoligonos_osm <- osm_res$osm_multipolygons |>
    st_make_valid() |>
    st_transform(4326) |>
    filter(!is.na(name))

  # Extraer el polígono oficial del municipio de Rosario (admin_level 8)
  limite_rosario <- if ("admin_level" %in% names(multipoligonos_osm)) {
    multipoligonos_osm |>
      filter(admin_level == "8", str_to_lower(str_squish(name)) == "rosario") |>
      st_union()
  } else {
    st_sfc(crs = 4326)
  }

  # Descartar polígonos de nivel municipal (admin_level 8) y distritos antes de desagregar barrios
  poligonos_limpios <- multipoligonos_osm |>
    filter(!("admin_level" %in% names(multipoligonos_osm)) | is.na(admin_level) | admin_level != "8") |>
    transmute(
      barrio = corregir_ortografia_barrio(name),
      barrio_key = stri_trans_general(str_to_lower(barrio), "Latin-ASCII")
    ) |>
    filter(
      !str_detect(barrio_key, "^distrito |^municipio |^comuna "),
      !barrio_key %in% c("rosario", "villa gobernador galvez", "perez", "funes", "granadero baigorria", "ibarlucea", "soldini")
    ) |>
    st_cast("POLYGON")

  pts_test <- st_point_on_surface(poligonos_limpios)
  coords_test <- st_coordinates(pts_test)

  # Filtrar estrictamente los barrios cuyo punto interior cae dentro del límite oficial de Rosario
  if (length(limite_rosario) > 0 && !st_is_empty(limite_rosario)) {
    dentro_rosario <- lengths(st_within(pts_test, limite_rosario)) > 0
    poligonos_filtrados <- poligonos_limpios |>
      filter(dentro_rosario)
  } else {
    poligonos_filtrados <- poligonos_limpios |>
      mutate(.lon = coords_test[, "X"], .lat = coords_test[, "Y"]) |>
      filter(
        .lon > -60.785, .lon < -60.600,
        .lat > -33.012, .lat < -32.871,
        !(.lon < -60.740 & .lat < -32.975)
      ) |>
      select(-.lon, -.lat)
  }

  barrios_rosario <- poligonos_filtrados |>
    group_by(barrio, barrio_key) |>
    summarise(geometry = st_union(geometry), .groups = "drop") |>
    st_cast("MULTIPOLYGON")

  sf_use_s2(TRUE)

  # Calcular punto interior garantizado (st_point_on_surface) en proyección métrica POSGAR
  puntos_interiores <- barrios_rosario |>
    st_transform(5347) |>
    st_point_on_surface() |>
    st_transform(4326)

  coords_centros <- st_coordinates(puntos_interiores)

  nombres_comerciales_map <- c(
    "lisandro de la torre" = "Arroyito",
    "alberto olmedo" = "Pichincha",
    "general jose de san martin" = "Tablada",
    "las malvinas" = "Puerto Norte / Refinería",
    "nuestra senora de lourdes" = "Lourdes",
    "del abasto" = "Abasto",
    "espana y hospitales" = "Hospitales",
    "larrea y empalme graneros" = "Empalme Graneros",
    "luduena sur y norte" = "Ludueña",
    "la ceramica y cuyo" = "La Cerámica",
    "jose ignacio rucci" = "Rucci",
    "general las heras" = "Las Heras",
    "republica del saladillo" = "Saladillo",
    "remedios de escalada de san martin" = "Remedios de Escalada",
    "rosario centro" = "Centro",
    "islas malvinas" = "Puerto Norte / Refinería",
    "domingo matheu" = "Matheu",
    "general san martin" = "Tablada",
    "general jose de san martin" = "Tablada",
    "saladillo sur" = "Saladillo",
    "presidente roque saenz pena" = "Roque Sáenz Peña",
    "celedonio escalada" = "La Florida",
  )

  barrios_rosario <- barrios_rosario |>
    mutate(
      id_barrio = row_number(),
      nombre_comercial = coalesce(unname(nombres_comerciales_map[barrio_key]), barrio),
      nombre_comercial_key = stri_trans_general(str_to_lower(nombre_comercial), "Latin-ASCII"),
      lon_centro = coords_centros[, "X"],
      lat_centro = coords_centros[, "Y"],
      .before = geometry
    )

  # Tabla de homologación entre sub-barrios de Mercado Libre y polígonos contenedores
  homologacion_poligonos_ml <- tribble(
    ~barrio_ml,      ~nombre_comercial_poligono,
    "Microcentro",   "Centro",
    "Macrocentro",   "Centro",
    "Puerto Norte",  "Puerto Norte / Refinería",
    "Refinería",     "Puerto Norte / Refinería",
    "Martin", "Centro"
  )

  write_rds(barrios_rosario, ruta_rds)
  st_write(barrios_rosario, ruta_geojson, delete_dsn = TRUE, quiet = TRUE)
  write_rds(homologacion_poligonos_ml, ruta_homologacion)

  message("Capa guardada con éxito: ", nrow(barrios_rosario), " barrios cargados en Rosario.")
}
