# ==============================================================================
# Geocodificación en cascada de avisos dudosos y cruce con barrios existentes
# Ejecutar desde la raíz del proyecto.
# ==============================================================================

if (!requireNamespace("tidygeocoder", quietly = TRUE)) {
  stop(
    "Falta el paquete 'tidygeocoder'. Instálalo con install.packages('tidygeocoder') ",
    "y vuelve a ejecutar este script.",
    call. = FALSE
  )
}

library(tidyverse)
library(sf)
library(tidygeocoder)

source("R/utils_barrios.R")

# Parámetros configurables
modo_piloto <- TRUE
max_consultas <- 20L
distancia_tolerancia_m <- 50
pausa_seg <- 1.1
metodo_geo <- "osm"
guardar_historico <- FALSE

# Para evaluar Georef de datos.gob.ar, comparar cobertura y precisión contra OSM
# en una muestra revisada manualmente antes de cambiar metodo_geo.
if (modo_piloto && guardar_historico) {
  warning("El modo piloto impide guardar cambios en el histórico.")
  guardar_historico <- FALSE
}

if (!identical(metodo_geo, "osm")) {
  stop("Este script implementa actualmente metodo_geo = 'osm'.", call. = FALSE)
}
if (modo_piloto && (!is.numeric(max_consultas) || max_consultas < 0)) {
  stop("'max_consultas' debe ser un número no negativo.", call. = FALSE)
}

ruta_historico <- "data/historico_rosario.rds"
ruta_barrios <- "data/geo/barrios_rosario.rds"
ruta_cache <- "data/geo/cache_geocodificacion.rds"

if (!file.exists(ruta_historico)) {
  stop("No existe data/historico_rosario.rds.", call. = FALSE)
}
if (!file.exists(ruta_barrios)) {
  stop("No existe data/geo/barrios_rosario.rds; no se regenerará la capa geográfica.", call. = FALSE)
}

historico <- readr::read_rds(ruta_historico)
barrios_rosario <- readr::read_rds(ruta_barrios)

if (!inherits(barrios_rosario, "sf")) {
  stop("data/geo/barrios_rosario.rds no contiene una capa sf.", call. = FALSE)
}
if (is.na(sf::st_crs(barrios_rosario))) {
  stop("La capa de barrios no tiene un CRS definido.", call. = FALSE)
}
if (!"nombre_comercial" %in% names(barrios_rosario)) {
  stop("La capa de barrios no contiene la columna 'nombre_comercial'.", call. = FALSE)
}

barrios_rosario <- sf::st_transform(barrios_rosario, 5347)

columnas_requeridas <- c(
  "barrio",
  "calle",
  "altura_cuadra",
  "barrio_origen",
  "barrio_no_mapeado",
  "fuente_barrio"
)
if (!"barrio" %in% names(historico)) {
  stop("El histórico no contiene la columna 'barrio'.", call. = FALSE)
}
for (columna in setdiff(columnas_requeridas, names(historico))) {
  if (columna == "barrio_no_mapeado") {
    historico[[columna]] <- FALSE
  } else if (columna == "altura_cuadra") {
    historico[[columna]] <- NA_integer_
  } else {
    historico[[columna]] <- NA_character_
  }
}

if (!file.exists(ruta_cache)) {
  cache_geocodificacion <- tibble::tibble(
    calle_key = character(),
    calle = character(),
    altura_cuadra = integer(),
    lat = double(),
    lon = double(),
    estado = character(),
    fecha_consulta = as.POSIXct(character(), tz = "UTC")
  )
  readr::write_rds(cache_geocodificacion, ruta_cache)
} else {
  cache_geocodificacion <- readr::read_rds(ruta_cache)
}

columnas_cache <- c(
  "calle_key",
  "calle",
  "altura_cuadra",
  "lat",
  "lon",
  "estado",
  "fecha_consulta"
)
faltan_cache <- setdiff(columnas_cache, names(cache_geocodificacion))
if (length(faltan_cache) > 0) {
  stop(
    "La caché de geocodificación no tiene las columnas requeridas: ",
    paste(faltan_cache, collapse = ", "),
    call. = FALSE
  )
}
if (!inherits(cache_geocodificacion$fecha_consulta, "POSIXt")) {
  cache_geocodificacion$fecha_consulta <- as.POSIXct(
    as.character(cache_geocodificacion$fecha_consulta),
    tz = "UTC"
  )
}

cache_geocodificacion <- cache_geocodificacion |>
  transmute(
    calle_key = norm_key(as.character(calle_key), quitar_prefijo_barrio = FALSE),
    calle = as.character(calle),
    altura_cuadra = as.integer(altura_cuadra),
    lat = as.numeric(lat),
    lon = as.numeric(lon),
    estado = as.character(estado),
    fecha_consulta = as.POSIXct(fecha_consulta, tz = "UTC")
  ) |>
  distinct(calle_key, altura_cuadra, .keep_all = TRUE)

historico <- historico |>
  mutate(
    barrio = as.character(barrio),
    calle = as.character(calle),
    altura_cuadra = as.integer(altura_cuadra),
    barrio_origen = as.character(barrio_origen),
    barrio_no_mapeado = as.logical(barrio_no_mapeado),
    fuente_barrio = as.character(fuente_barrio),
    .fila_historico = row_number()
  )

avisos_dudosos <- historico |>
  mutate(
    calle_key = norm_key(calle, quitar_prefijo_barrio = FALSE),
    es_dudoso = coalesce(barrio_origen == "filtro", FALSE) |
      coalesce(barrio_no_mapeado, FALSE) |
      coalesce(barrio == "Sin especificar", FALSE)
  ) |>
  filter(
    !is.na(calle),
    stringr::str_squish(calle) != "",
    !is.na(altura_cuadra),
    !is.na(calle_key),
    es_dudoso,
    is.na(fuente_barrio) | fuente_barrio != "geocodificado"
  )

pares_candidatos <- avisos_dudosos |>
  group_by(calle_key, altura_cuadra) |>
  summarise(calle = first(calle), .groups = "drop") |>
  select(calle_key, calle, altura_cuadra)

pares_consulta <- pares_candidatos |>
  anti_join(
    cache_geocodificacion |> distinct(calle_key, altura_cuadra),
    by = c("calle_key", "altura_cuadra")
  )

if (modo_piloto) {
  pares_consulta <- pares_consulta |>
    slice_head(n = as.integer(max_consultas))
}

pares_consulta <- pares_consulta |>
  mutate(
    direccion_query = paste0(
      calle,
      " ",
      altura_cuadra,
      ", Rosario, Santa Fe, Argentina"
    )
  )

resultados_consultas <- tibble::tibble(
  calle_key = character(),
  altura_cuadra = integer(),
  estado = character()
)

for (i in seq_len(nrow(pares_consulta))) {
  consulta <- pares_consulta[i, ]
  mensaje_error <- NULL

  respuesta <- tryCatch(
    tidygeocoder::geocode(
      tibble::tibble(direccion_query = consulta$direccion_query),
      address = direccion_query,
      method = metodo_geo,
      lat = lat,
      long = lon,
      limit = 1,
      quiet = TRUE
    ),
    error = function(e) {
      mensaje_error <<- conditionMessage(e)
      NULL
    }
  )

  if (!is.null(mensaje_error)) {
    warning(
      "Falló la consulta '",
      consulta$direccion_query,
      "': ",
      mensaje_error,
      call. = FALSE
    )
  }

  latitud <- NA_real_
  longitud <- NA_real_
  if (!is.null(respuesta) && nrow(respuesta) > 0) {
    if ("lat" %in% names(respuesta)) {
      latitud <- suppressWarnings(as.numeric(respuesta$lat[[1]]))
    }
    if ("lon" %in% names(respuesta)) {
      longitud <- suppressWarnings(as.numeric(respuesta$lon[[1]]))
    } else if ("long" %in% names(respuesta)) {
      longitud <- suppressWarnings(as.numeric(respuesta$long[[1]]))
    }
  }

  estado <- if (!is.null(mensaje_error)) {
    "error"
  } else if (is.na(latitud) || is.na(longitud)) {
    "sin_resultado"
  } else if (
    longitud < -60.82 || longitud > -60.58 ||
      latitud < -33.04 || latitud > -32.85
  ) {
    "fuera_rosario"
  } else {
    "ok"
  }

  nueva_consulta <- tibble::tibble(
    calle_key = consulta$calle_key,
    calle = consulta$calle,
    altura_cuadra = as.integer(consulta$altura_cuadra),
    lat = latitud,
    lon = longitud,
    estado = estado,
    fecha_consulta = Sys.time()
  )

  cache_geocodificacion <- bind_rows(cache_geocodificacion, nueva_consulta) |>
    distinct(calle_key, altura_cuadra, .keep_all = TRUE)
  readr::write_rds(cache_geocodificacion, ruta_cache)
  resultados_consultas <- bind_rows(
    resultados_consultas,
    nueva_consulta |> select(calle_key, altura_cuadra, estado)
  )

  message(
    "Consulta ",
    i,
    "/",
    nrow(pares_consulta),
    ": ",
    estado,
    " - ",
    consulta$direccion_query
  )
  Sys.sleep(pausa_seg)
}

cache_candidatos <- cache_geocodificacion |>
  semi_join(pares_candidatos, by = c("calle_key", "altura_cuadra"))

puntos_validos <- cache_candidatos |>
  filter(
    estado == "ok",
    !is.na(lat),
    !is.na(lon),
    between(lon, -60.82, -60.58),
    between(lat, -33.04, -32.85)
  )

barrios_poligonos <- barrios_rosario |>
  select(barrio_geo = nombre_comercial)

if (nrow(puntos_validos) > 0) {
  puntos_sf <- sf::st_as_sf(
    puntos_validos,
    coords = c("lon", "lat"),
    crs = 4326,
    remove = FALSE
  ) |>
    sf::st_transform(5347)

  puntos_con_barrio <- sf::st_join(
    puntos_sf,
    barrios_poligonos,
    join = sf::st_within,
    left = TRUE
  )
  puntos_con_barrio$metodo_cruce <- ifelse(
    is.na(puntos_con_barrio$barrio_geo),
    NA_character_,
    "exacto"
  )

  indices_sin_barrio <- which(is.na(puntos_con_barrio$barrio_geo))
  if (length(indices_sin_barrio) > 0) {
    puntos_pendientes <- puntos_con_barrio[indices_sin_barrio, ]
    indices_cercanos <- sf::st_nearest_feature(puntos_pendientes, barrios_poligonos)
    distancias_m <- as.numeric(sf::st_distance(
      puntos_pendientes,
      sf::st_geometry(barrios_poligonos)[indices_cercanos],
      by_element = TRUE
    ))
    dentro_tolerancia <- distancias_m <= distancia_tolerancia_m
    indices_asignables <- indices_sin_barrio[dentro_tolerancia]

    if (length(indices_asignables) > 0) {
      puntos_con_barrio$barrio_geo[indices_asignables] <-
        barrios_poligonos$nombre_comercial[indices_cercanos[dentro_tolerancia]]
      puntos_con_barrio$metodo_cruce[indices_asignables] <- "tolerancia"
    }
  }

  barrios_por_cuadra <- puntos_con_barrio |>
    sf::st_drop_geometry() |>
    select(calle_key, altura_cuadra, barrio_geo, metodo_cruce)
} else {
  barrios_por_cuadra <- tibble::tibble(
    calle_key = character(),
    altura_cuadra = integer(),
    barrio_geo = character(),
    metodo_cruce = character()
  )
}

resultados_cuadras <- pares_candidatos |>
  left_join(
    cache_candidatos |>
      select(calle_key, altura_cuadra, estado, lat, lon),
    by = c("calle_key", "altura_cuadra")
  ) |>
  left_join(barrios_por_cuadra, by = c("calle_key", "altura_cuadra")) |>
  rename(lat_geo = lat, lon_geo = lon)

avisos_con_resultado <- avisos_dudosos |>
  left_join(
    resultados_cuadras |>
      select(
        calle_key,
        altura_cuadra,
        estado,
        lat_geo,
        lon_geo,
        barrio_geo,
        metodo_cruce
      ),
    by = c("calle_key", "altura_cuadra")
  )

tasa_exito <- if (nrow(resultados_consultas) > 0) {
  mean(resultados_consultas$estado == "ok") * 100
} else {
  NA_real_
}
cuadras_exactas <- sum(resultados_cuadras$metodo_cruce == "exacto", na.rm = TRUE)
cuadras_tolerancia <- sum(resultados_cuadras$metodo_cruce == "tolerancia", na.rm = TRUE)

avisos_cambiarian <- avisos_con_resultado |>
  filter(
    !is.na(barrio_geo),
    is.na(barrio) | norm_key(barrio) != norm_key(barrio_geo)
  ) |>
  transmute(
    barrio_anterior = coalesce(barrio, "Sin especificar"),
    barrio_geo
  ) |>
  count(barrio_anterior, barrio_geo, name = "avisos", sort = TRUE)

cat("\nResumen de geocodificación:\n")
cat("Cuadras consultadas en esta ejecución: ", nrow(pares_consulta), "\n", sep = "")
cat(
  "Tasa de éxito dentro del área de Rosario: ",
  if (is.na(tasa_exito)) "sin consultas" else paste0(round(tasa_exito, 1), "%"),
  "\n",
  sep = ""
)
cat("Cuadras dentro de un polígono: ", cuadras_exactas, "\n", sep = "")
cat(
  "Cuadras asignadas por tolerancia (≤ ",
  distancia_tolerancia_m,
  " m): ",
  cuadras_tolerancia,
  "\n",
  sep = ""
)
cat(
  "Avisos cuyo barrio cambiaría: ",
  sum(avisos_cambiarian$avisos),
  "\n",
  sep = ""
)
if (nrow(avisos_cambiarian) > 0) {
  print(avisos_cambiarian)
}

if (guardar_historico) {
  if (!"barrio_key" %in% names(historico)) historico$barrio_key <- NA_character_
  if (!"lat" %in% names(historico)) historico$lat <- NA_real_
  if (!"lon" %in% names(historico)) historico$lon <- NA_real_

  actualizaciones <- avisos_con_resultado |>
    filter(!is.na(barrio_geo)) |>
    select(.fila_historico, barrio_geo, lat_geo, lon_geo)

  historico_actualizado <- historico |>
    mutate(
      barrio_key = as.character(barrio_key),
      lat = as.numeric(lat),
      lon = as.numeric(lon)
    ) |>
    left_join(actualizaciones, by = ".fila_historico") |>
    mutate(
      actualizar_barrio = !is.na(barrio_geo),
      barrio = if_else(actualizar_barrio, barrio_geo, barrio),
      barrio_key = if_else(actualizar_barrio, norm_key(barrio_geo), barrio_key),
      barrio_no_mapeado = if_else(
        actualizar_barrio,
        FALSE,
        coalesce(barrio_no_mapeado, FALSE)
      ),
      fuente_barrio = if_else(
        actualizar_barrio,
        "geocodificado",
        fuente_barrio
      ),
      lat = if_else(actualizar_barrio, lat_geo, lat),
      lon = if_else(actualizar_barrio, lon_geo, lon)
    ) |>
    select(-.fila_historico, -barrio_geo, -lat_geo, -lon_geo, -actualizar_barrio)

  readr::write_rds(historico_actualizado, ruta_historico)
  message("Histórico actualizado con los barrios geocodificados.")
} else {
  message("Modo de prueba: el histórico no fue sobrescrito.")
}
