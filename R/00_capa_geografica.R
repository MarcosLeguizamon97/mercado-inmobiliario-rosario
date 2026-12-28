# ==============================================================================
# R/00_capa_geografica.R - Descarga, limpieza topológica y caché (OSM)
# ==============================================================================

library(sf)
library(tidyverse)
library(stringi)

if (!requireNamespace("osmdata", quietly = TRUE)) install.packages("osmdata")

dir.create("data/geo", recursive = TRUE, showWarnings = FALSE)

ruta_rds          <- "data/geo/barrios_rosario.rds"
ruta_oficiales    <- "data/geo/barrios_rosario_oficiales.rds"
ruta_geojson      <- "data/geo/barrios_rosario.geojson"
ruta_homologacion <- "data/geo/homologacion_poligonos_ml.rds"

forzar <- isTRUE(get0("forzar_descarga", ifnotfound = FALSE))

if (
  !forzar &&
  file.exists(ruta_rds) &&
  file.exists(ruta_oficiales) &&
  file.exists(ruta_geojson) &&
  file.exists(ruta_homologacion)
) {
  barrios_rosario <- read_rds(ruta_rds)
  message(
    "Capa geográfica cargada desde caché local (", nrow(barrios_rosario),
    " polígonos comerciales). Usa `forzar_descarga <- TRUE` para regenerarla."
  )
} else {
  # ----------------------------------------------------------------------------
  # 1. Descarga desde Overpass con reintentos (bbox ampliado para no cortar bordes)
  # ----------------------------------------------------------------------------
  q_barrios <- osmdata::opq(bbox = c(-60.815, -33.035, -60.590, -32.855), timeout = 120) |>
    osmdata::add_osm_feature(key = "boundary", value = "administrative") |>
    osmdata::add_osm_feature(key = "admin_level", value = "^(8|9|10)$", value_exact = FALSE)
  
  servidores_osm <- c(
    "https://overpass.private.coffee/api/interpreter",
    "https://overpass-api.de/api/interpreter"
  )
  
  osm_res <- NULL
  tiene_datos <- FALSE
  for (srv in servidores_osm) {
    osmdata::set_overpass_url(srv)
    for (intento in 1:2) {
      osm_res <- tryCatch(osmdata::osmdata_sf(q_barrios), error = function(e) NULL)
      tiene_datos <- !is.null(osm_res) && (
        (!is.null(osm_res$osm_multipolygons) && nrow(osm_res$osm_multipolygons) > 0) ||
          (!is.null(osm_res$osm_polygons) && nrow(osm_res$osm_polygons) > 0)
      )
      if (tiene_datos) {
        message("Polígonos descargados desde: ", srv, " (intento ", intento, ")")
        break
      }
      Sys.sleep(3)
    }
    if (!is.null(osm_res) && tiene_datos) break
  }
  
  if (is.null(osm_res) || !tiene_datos) {
    stop("Los servidores de OpenStreetMap no respondieron. Espera 30 segundos y reintenta.")
  }
  
  # ----------------------------------------------------------------------------
  # 2. Funciones auxiliares (texto y topología en EPSG:5347, metros)
  # ----------------------------------------------------------------------------
  norm_key <- function(x) {
    x |>
      str_squish() |>
      str_to_lower() |>
      stri_trans_general("Latin-ASCII")
  }
  
  corregir_ortografia_barrio <- function(x) {
    limpio <- str_squish(x)
    key <- norm_key(limpio)
    
    # Buscar por clave ASCII evita descalces por tildes faltantes o mal ubicadas
    correcciones_por_key <- c(
      "republica de la sexta"              = "República de la Sexta",
      "republica del saladillo"            = "República del Saladillo",
      "refineria"                          = "Refinería",
      "martin"                             = "Martin",
      "general jose de san martin"         = "General José de San Martín",
      "remedios de escalada de san martin" = "Remedios de Escalada de San Martín",
      "nuestra senora de lourdes"          = "Nuestra Señora de Lourdes",
      "nuestra senora de la guardia"       = "Nuestra Señora de la Guardia",
      "luduena sur y norte"                = "Ludueña Sur y Norte",
      "la ceramica y cuyo"                 = "La Cerámica y Cuyo",
      "antartida argentina"                = "Antártida Argentina",
      "triangulo y moderno"                = "Triángulo y Moderno",
      "azcuenaga"                          = "Azcuénaga",
      "espana y hospitales"                = "España y Hospitales",
      "jose ignacio rucci"                 = "José Ignacio Rucci",
      "roque saenz pena"                   = "Roque Sáenz Peña",
      "presidente roque saenz pena"        = "Presidente Roque Sáenz Peña",
      "latinoamerica"                      = "Latinoamérica",
      "jose ingenieros"                    = "José Ingenieros",
      "nicolas avellaneda"                 = "Nicolás Avellaneda"
    )
    
    base <- limpio |>
      str_to_title(locale = "es") |>
      str_replace_all(c(
        "\\bDe\\b" = "de", "\\bLa\\b" = "la", "\\bLas\\b" = "las",
        "\\bLos\\b" = "los", "\\bDel\\b" = "del", "\\bY\\b" = "y"
      )) |>
      str_replace("^([a-záéíóúñ])", toupper)
    
    coalesce(unname(correcciones_por_key[key]), base)
  }
  
  # Preserva exactamente 1 fila por elemento convirtiendo POLYGON/COLLECTION a MULTIPOLYGON
  asegurar_multipolygon <- function(sfc_geom) {
    crs_actual <- st_crs(sfc_geom)
    res <- lapply(sfc_geom, function(g) {
      if (st_is_empty(g)) return(st_multipolygon())
      if (inherits(g, "GEOMETRYCOLLECTION")) {
        polys <- suppressWarnings(st_collection_extract(st_sfc(g, crs = crs_actual), "POLYGON"))
        if (length(polys) == 0) return(st_multipolygon())
        g <- st_union(polys)[[1]]
      }
      if (inherits(g, "POLYGON")) {
        st_cast(g, "MULTIPOLYGON")
      } else if (inherits(g, "MULTIPOLYGON")) {
        g
      } else {
        st_multipolygon()
      }
    })
    st_sfc(res, crs = crs_actual)
  }
  
  cerrar_fisuras <- function(sfc_geom, tol_m = 0.5) {
    sfc_geom |>
      st_buffer(tol_m) |>
      st_buffer(-tol_m) |>
      st_make_valid() |>
      asegurar_multipolygon()
  }
  
  extraer_capa_osm <- function(obj) {
    if (is.null(obj) || nrow(obj) == 0) return(NULL)
    cols_keep <- intersect(c("osm_id", "name", "admin_level", "boundary"), names(obj))
    out <- obj |> select(all_of(cols_keep))
    for (col in c("osm_id", "name", "admin_level", "boundary")) {
      if (!col %in% names(out)) out[[col]] <- NA_character_
    }
    out <- out |>
      mutate(across(c(osm_id, name, admin_level, boundary), as.character)) |>
      filter(!is.na(name), str_squish(name) != "") |>
      st_transform(5347) |>
      st_make_valid()
    if (nrow(out) == 0) return(NULL)
    out <- suppressWarnings(st_collection_extract(out, "POLYGON"))
    if (nrow(out) == 0) return(NULL)
    st_geometry(out) <- asegurar_multipolygon(st_geometry(out))
    out |> filter(!st_is_empty(geometry))
  }
  
  # ----------------------------------------------------------------------------
  # 3. Unificar multipolygons + polígonos simples sin duplicar
  # ----------------------------------------------------------------------------
  mp_limpios <- extraer_capa_osm(osm_res$osm_multipolygons)
  pg_limpios <- extraer_capa_osm(osm_res$osm_polygons)
  
  if (!is.null(pg_limpios) && nrow(pg_limpios) > 0) {
    ids_mp     <- if (!is.null(mp_limpios)) mp_limpios$osm_id else character(0)
    nombres_mp <- if (!is.null(mp_limpios)) norm_key(mp_limpios$name) else character(0)
    
    pg_limpios <- pg_limpios |>
      filter(
        boundary == "administrative",
        admin_level %in% c("8", "9", "10"),
        !osm_id %in% ids_mp,
        !norm_key(name) %in% nombres_mp
      )
  }
  
  capa_osm <- if (is.null(mp_limpios) || nrow(mp_limpios) == 0) {
    pg_limpios
  } else if (is.null(pg_limpios) || nrow(pg_limpios) == 0) {
    mp_limpios
  } else {
    rbind(mp_limpios, pg_limpios)
  }
  
  if (is.null(capa_osm) || nrow(capa_osm) == 0) {
    stop("No se obtuvieron polígonos válidos dentro del bounding box.")
  }
  
  # ----------------------------------------------------------------------------
  # 4. Límite municipal oficial de Rosario (admin_level 8) en EPSG:5347
  # ----------------------------------------------------------------------------
  limite_sf <- capa_osm |>
    filter(
      admin_level == "8",
      str_detect(norm_key(name), "^(municipio de )?rosario$")
    )
  
  geom_limite <- if (nrow(limite_sf) > 0) {
    limite_sf |>
      st_union() |>
      st_make_valid() |>
      st_buffer(0) |>
      asegurar_multipolygon()
  } else {
    st_sfc(crs = 5347)
  }
  
  # ----------------------------------------------------------------------------
  # 5. Filtrado, recorte exacto al límite municipal y limpieza de astillas
  # ----------------------------------------------------------------------------
  municipios_vecinos <- c(
    "rosario", "villa gobernador galvez", "perez", "funes",
    "granadero baigorria", "ibarlucea", "soldini", "roldan",
    "arroyo seco", "alvarez", "pinero"
  )
  
  poligonos_limpios <- capa_osm |>
    filter(is.na(admin_level) | admin_level != "8") |>
    mutate(
      barrio     = corregir_ortografia_barrio(name),
      barrio_key = norm_key(barrio)
    ) |>
    filter(
      !str_detect(barrio_key, "^(distrito|municipio|comuna|departamento)\\b"),
      !barrio_key %in% municipios_vecinos
    ) |>
    select(barrio, barrio_key, admin_level, geometry) |>
    # Precisión de 1 m en POSGAR para alinear vértices casi coincidentes
    st_set_precision(1) |>
    st_make_valid()
  
  st_geometry(poligonos_limpios) <- asegurar_multipolygon(st_geometry(poligonos_limpios))
  
  if (length(geom_limite) > 0 && !all(st_is_empty(geom_limite))) {
    pts_test <- st_point_on_surface(poligonos_limpios)
    poligonos_filtrados <- poligonos_limpios |>
      filter(lengths(st_within(pts_test, geom_limite)) > 0)
    
    if (nrow(poligonos_filtrados) == 0) {
      stop("Ningún barrio quedó dentro del límite municipal de Rosario.")
    }
    
    # Recortar desbordes hacia el río o localidades vecinas y limpiar astillas < 5.000 m²
    poligonos_filtrados <- suppressWarnings(
      st_intersection(poligonos_filtrados, geom_limite)
    ) |>
      st_make_valid() |>
      st_collection_extract("POLYGON") |>
      st_cast("POLYGON", warn = FALSE) |>
      mutate(.area_m2 = as.numeric(st_area(geometry))) |>
      group_by(barrio_key, admin_level) |>
      filter(.area_m2 >= 5000 | .area_m2 == max(.area_m2)) |>
      ungroup() |>
      select(-.area_m2)
  } else {
    warning("No se encontró admin_level = 8 para Rosario; usando filtro por bbox aproximado.")
    pts_4326 <- poligonos_limpios |> st_point_on_surface() |> st_transform(4326) |> st_coordinates()
    poligonos_filtrados <- poligonos_limpios |>
      mutate(.lon = pts_4326[, "X"], .lat = pts_4326[, "Y"]) |>
      filter(
        .lon > -60.785, .lon < -60.600,
        .lat > -33.012, .lat < -32.871,
        !(.lon < -60.740 & .lat < -32.975)
      ) |>
      select(-.lon, -.lat)
  }
  
  # Si un mismo barrio aparece en admin_level 9 y 10, priorizar nivel 10
  poligonos_unicos <- poligonos_filtrados |>
    mutate(
      nivel_orden = case_when(
        admin_level == "10" ~ 1L,
        admin_level == "9"  ~ 2L,
        TRUE                ~ 3L
      )
    ) |>
    group_by(barrio_key, nivel_orden) |>
    summarise(
      barrio      = first(barrio),
      admin_level = first(admin_level),
      geometry    = st_union(geometry),
      .groups     = "drop"
    ) |>
    group_by(barrio_key) |>
    slice_min(nivel_orden, n = 1, with_ties = FALSE) |>
    ungroup() |>
    select(-nivel_orden) |>
    st_make_valid()
  
  st_geometry(poligonos_unicos) <- asegurar_multipolygon(st_geometry(poligonos_unicos))
  
  # Excluir polígonos admin_level 9 que sean distritos sin prefijo (cubren >= 2 barrios nivel 10)
  poligonos_unicos <- poligonos_unicos |>
    mutate(.area_m2 = as.numeric(st_area(geometry))) |>
    filter(!(
      admin_level == "9" &
        barrio_key %in% c("centro", "norte", "noroeste", "oeste", "sudoeste", "sur") &
        .area_m2 > 6e6
    )) |>
    select(-.area_m2)
  
  idx_n9  <- which(poligonos_unicos$admin_level == "9")
  idx_n10 <- which(poligonos_unicos$admin_level == "10")
  
  if (length(idx_n9) > 0 && length(idx_n10) > 0) {
    n10_ref <- poligonos_unicos[idx_n10, ] |>
      mutate(.area_n10 = as.numeric(st_area(geometry)))
    
    excluir_n9 <- integer(0)
    for (i in idx_n9) {
      inter <- suppressWarnings(st_intersection(n10_ref, st_geometry(poligonos_unicos[i, ])))
      if (nrow(inter) > 0) {
        prop <- as.numeric(st_area(inter)) / inter$.area_n10
        if (sum(prop >= 0.6) >= 2) {
          excluir_n9 <- c(excluir_n9, i)
          message("Excluido polígono contenedor (admin_level 9): ", poligonos_unicos$barrio[i])
        }
      }
    }
    if (length(excluir_n9) > 0) poligonos_unicos <- poligonos_unicos[-excluir_n9, ]
  }
  
  # ----------------------------------------------------------------------------
  # 6. Mapeo comercial, disolución sin keys duplicadas y simplificación
  # ----------------------------------------------------------------------------
  nombres_comerciales_map <- c(
    "lisandro de la torre"               = "Arroyito",
    "alberto olmedo"                     = "Pichincha",
    "general jose de san martin"         = "Tablada",
    "general san martin"                 = "Tablada",
    "las malvinas"                       = "Puerto Norte / Refinería",
    "islas malvinas"                     = "Puerto Norte / Refinería",
    "nuestra senora de lourdes"          = "Lourdes",
    "del abasto"                         = "Abasto",
    "espana y hospitales"                = "Hospitales",
    "larrea y empalme graneros"          = "Empalme Graneros",
    "luduena sur y norte"                = "Ludueña",
    "la ceramica y cuyo"                 = "La Cerámica",
    "jose ignacio rucci"                 = "Rucci",
    "general las heras"                  = "Las Heras",
    "republica del saladillo"            = "Saladillo",
    "saladillo sur"                      = "Saladillo",
    "remedios de escalada de san martin" = "Remedios de Escalada",
    "rosario centro"                     = "Centro",
    "domingo matheu"                     = "Matheu",
    "presidente roque saenz pena"        = "Roque Sáenz Peña",
    "celedonio escalada"                 = "La Florida"
  )
  
  barrios_oficiales_5347 <- poligonos_unicos |>
    mutate(
      nombre_comercial     = coalesce(unname(nombres_comerciales_map[barrio_key]), barrio),
      nombre_comercial_key = norm_key(nombre_comercial),
      area_km2             = round(as.numeric(st_area(geometry)) / 1e6, 3)
    ) |>
    arrange(barrio_key)
  
  # Fusionar por nombre_comercial_key para garantizar 1 fila por clave (evita joins duplicados)
  barrios_5347 <- barrios_oficiales_5347 |>
    mutate(.area_m2 = as.numeric(st_area(geometry))) |>
    group_by(nombre_comercial_key) |>
    summarise(
      nombre_comercial = first(nombre_comercial),
      barrios_osm      = paste(sort(unique(barrio)), collapse = " | "),
      n_barrios_osm    = n_distinct(barrio_key),
      barrio           = barrio[which.max(.area_m2)],
      barrio_key       = barrio_key[which.max(.area_m2)],
      geometry         = st_union(geometry),
      .groups          = "drop"
    ) |>
    st_make_valid()
  
  st_geometry(barrios_5347) <- asegurar_multipolygon(st_geometry(barrios_5347))
  
  # Cerrar micro-grietas internas solo donde se fusionaron >= 2 polígonos OSM
  idx_fusionados <- which(barrios_5347$n_barrios_osm > 1)
  if (length(idx_fusionados) > 0) {
    st_geometry(barrios_5347)[idx_fusionados] <- cerrar_fisuras(
      st_geometry(barrios_5347)[idx_fusionados], tol_m = 0.5
    )
  }
  
  # Simplificación topológica (preserva bordes compartidos sin abrir huecos)
  if (requireNamespace("rmapshaper", quietly = TRUE)) {
    barrios_5347 <- rmapshaper::ms_simplify(
      barrios_5347,
      keep = 0.40,
      keep_shapes = TRUE,
      explode = FALSE
    ) |>
      st_set_crs(5347) |>
      st_make_valid()
    st_geometry(barrios_5347) <- asegurar_multipolygon(st_geometry(barrios_5347))
    message("Bordes simplificados topológicamente con rmapshaper (keep = 0.40).")
  } else {
    message("Tip: instalá `rmapshaper` para simplificar bordes compartidos y achicar el GeoJSON.")
  }
  
  # ----------------------------------------------------------------------------
  # 6b. Excluir polígonos anidados >= 90% dentro de otro más grande
  # ----------------------------------------------------------------------------
  areas_m2  <- as.numeric(st_area(barrios_5347))
  pares     <- st_intersects(barrios_5347)
  descartar <- integer(0)
  
  for (i in seq_len(nrow(barrios_5347))) {
    for (j in pares[[i]]) {
      if (j != i && areas_m2[i] < areas_m2[j]) {
        inter <- suppressWarnings(
          st_intersection(st_geometry(barrios_5347[i, ]), st_geometry(barrios_5347[j, ]))
        )
        prop_dentro <- if (length(inter) == 0) 0 else sum(as.numeric(st_area(inter))) / areas_m2[i]
        if (prop_dentro >= 0.90) {
          descartar <- c(descartar, i)
          message(sprintf(
            "Excluido polígono anidado: %s (%.1f%% dentro de %s)",
            barrios_5347$nombre_comercial[i], 100 * prop_dentro, barrios_5347$nombre_comercial[j]
          ))
          break
        }
      }
    }
  }
  if (length(descartar) > 0) {
    barrios_5347 <- barrios_5347[-unique(descartar), ]
  }
  
  # ----------------------------------------------------------------------------
  # 6c. Incorporar Martin y Barrio Parque recortándolos de Centro y vecinos
  # ----------------------------------------------------------------------------
  ruta_manual <- "data/geo/subbarrios_centro.geojson"
  if (file.exists(ruta_manual)) {
    sub_manual <- st_read(ruta_manual, quiet = TRUE) |>
      st_zm(drop = TRUE, what = "ZM") |>
      st_transform(5347) |>
      st_make_valid() |>
      filter(!is.na(nombre_comercial), str_squish(nombre_comercial) != "") |>
      mutate(
        nombre_comercial     = str_squish(nombre_comercial),
        nombre_comercial_key = norm_key(nombre_comercial),
        barrio               = nombre_comercial,
        barrio_key           = nombre_comercial_key,
        barrios_osm          = "Recorte manual",
        n_barrios_osm        = 0L
      ) |>
      select(
        nombre_comercial_key, nombre_comercial,
        barrios_osm, n_barrios_osm, barrio, barrio_key, geometry
      )
    
    st_geometry(sub_manual) <- asegurar_multipolygon(st_geometry(sub_manual))
    
    union_manual <- st_union(sub_manual) |> st_make_valid()
    barrios_5347 <- barrios_5347 |>
      filter(!nombre_comercial_key %in% sub_manual$nombre_comercial_key)
    
    idx_tocar <- which(lengths(st_intersects(barrios_5347, union_manual)) > 0)
    if (length(idx_tocar) > 0) {
      diff_geom <- lapply(st_geometry(barrios_5347)[idx_tocar], function(g) {
        d <- suppressWarnings(
          st_difference(st_sfc(g, crs = 5347), union_manual)
        )
        if (length(d) == 0 || all(st_is_empty(d))) {
          st_multipolygon()
        } else {
          st_union(d)[[1]]
        }
      })
      st_geometry(barrios_5347)[idx_tocar] <- st_sfc(diff_geom, crs = 5347) |>
        st_make_valid() |>
        asegurar_multipolygon()
    }
    
    barrios_5347 <- barrios_5347 |>
      filter(!st_is_empty(geometry), as.numeric(st_area(geometry)) >= 5000) |>
      rbind(sub_manual)
    
    message("Recortes manuales integrados: ", paste(sub_manual$nombre_comercial, collapse = ", "))
  } else {
    warning("No se encontró ", ruta_manual, "; se omitió la integración de subbarrios manuales.")
  }
  
  # ----------------------------------------------------------------------------
  # 7. Auditoría topológica (en metros, antes de pasar a EPSG:4326)
  # ----------------------------------------------------------------------------
  n_invalidos  <- sum(!st_is_valid(barrios_5347))
  n_duplicados <- sum(duplicated(barrios_5347$nombre_comercial_key))
  
  message(sprintf(
    "Auditoría: %d polígonos comerciales (%d OSM origen) | inválidos: %d | keys duplicadas: %d",
    nrow(barrios_5347), nrow(barrios_oficiales_5347), n_invalidos, n_duplicados
  ))
  
  pares_ov <- st_intersects(barrios_5347)
  solapes <- list()
  for (i in seq_along(pares_ov)) {
    for (j in pares_ov[[i]]) {
      if (j > i) {
        inter <- suppressWarnings(
          st_intersection(st_geometry(barrios_5347[i, ]), st_geometry(barrios_5347[j, ]))
        )
        a_ov <- sum(as.numeric(st_area(inter)))
        if (a_ov > 1000) {
          solapes[[length(solapes) + 1]] <- tibble(
            barrio_a   = barrios_5347$nombre_comercial[i],
            barrio_b   = barrios_5347$nombre_comercial[j],
            solape_km2 = round(a_ov / 1e6, 4)
          )
        }
      }
    }
  }
  if (length(solapes) > 0) {
    df_solapes <- bind_rows(solapes) |> arrange(desc(solape_km2))
    warning(
      "Se detectaron ", nrow(df_solapes), " solapamientos/contenciones > 1.000 m²:\n",
      paste(capture.output(print(head(df_solapes, 10))), collapse = "\n")
    )
  } else {
    message("Sin solapamientos ni contenciones > 1.000 m² entre polígonos.")
  }
  
  if (length(geom_limite) > 0 && !all(st_is_empty(geom_limite))) {
    area_ciudad   <- sum(as.numeric(st_area(geom_limite)))
    area_cubierta <- sum(as.numeric(st_area(suppressWarnings(
      st_intersection(st_union(barrios_5347), geom_limite)
    ))))
    message(sprintf(
      "Cobertura sobre límite municipal: %.1f%% (sin cubrir: %.2f km²).",
      100 * area_cubierta / area_ciudad,
      (area_ciudad - area_cubierta) / 1e6
    ))
  }
  
  # ----------------------------------------------------------------------------
  # 8. Centroides interiores garantizados y exportación a EPSG:4326
  # ----------------------------------------------------------------------------
  barrios_5347_ord <- barrios_5347 |>
    arrange(nombre_comercial_key)
  
  coords_centros <- barrios_5347_ord |>
    st_point_on_surface() |>
    st_set_precision(0) |>
    st_transform(4326) |>
    st_coordinates()
  
  barrios_rosario <- barrios_5347_ord |>
    mutate(area_km2 = round(as.numeric(st_area(geometry)) / 1e6, 3)) |>
    st_set_precision(0) |>
    st_transform(4326) |>
    mutate(
      id_barrio  = row_number(),
      lon_centro = coords_centros[, "X"],
      lat_centro = coords_centros[, "Y"],
      .before = geometry
    ) |>
    select(
      id_barrio, barrio, barrio_key,
      nombre_comercial, nombre_comercial_key,
      barrios_osm, n_barrios_osm, area_km2,
      lon_centro, lat_centro, geometry
    )
  
  barrios_oficiales <- barrios_oficiales_5347 |>
    st_set_precision(0) |>
    st_transform(4326)
  
  # Tabla de homologación entre sub-barrios de Mercado Libre y polígonos contenedores
  homologacion_poligonos_ml <- tribble(
    ~barrio_ml,      ~nombre_comercial_poligono,
    "Microcentro",   "Centro",
    "Macrocentro",   "Centro",
    "Puerto Norte",  "Puerto Norte / Refinería",
    "Refinería",     "Puerto Norte / Refinería"
  )
  
  # Avisar si algún destino de homologación no existe en los polígonos descargados
  faltantes_hom <- setdiff(homologacion_poligonos_ml$nombre_comercial_poligono, barrios_rosario$nombre_comercial)
  if (length(faltantes_hom) > 0) {
    warning("Destinos de homologación ausentes en la capa: ", paste(faltantes_hom, collapse = ", "))
  }
  
  write_rds(barrios_rosario, ruta_rds)
  write_rds(barrios_oficiales, ruta_oficiales)
  st_write(
    barrios_rosario, ruta_geojson,
    delete_dsn = TRUE,
    layer_options = "COORDINATE_PRECISION=6",
    quiet = TRUE
  )
  write_rds(homologacion_poligonos_ml, ruta_homologacion)
  
  message("Capa guardada con éxito: ", nrow(barrios_rosario), " polígonos comerciales en Rosario.")
}