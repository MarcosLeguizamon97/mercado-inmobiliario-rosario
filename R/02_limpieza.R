# ==============================================================================
# R/02_limpieza.R - Limpieza, homologación barrial y consolidación histórica
# ==============================================================================

library(tidyverse)
library(stringi)

source("R/utils_barrios.R")

# 1. Localizar el archivo crudo más reciente en data/raw/
archivos_raw <- list.files(
  "data/raw",
  pattern = "^\\d{4}-\\d{2}_mercadolibre_rosario\\.csv$",
  full.names = TRUE
)

if (length(archivos_raw) == 0) {
  stop("No se encontraron archivos crudos en 'data/raw/'. Ejecuta primero R/01_scraping.R.")
}

archivo_reciente <- sort(archivos_raw, decreasing = TRUE)[1]
cat("Procesando archivo crudo:", archivo_reciente, "\n")

raw <- read_csv(archivo_reciente, show_col_types = FALSE)

# Garantizar compatibilidad si se procesa un CSV de meses anteriores sin columnas nuevas
cols_char <- c(
  "barrio_filtro",
  "barrio_raw",
  "barrio_key",
  "direccion_raw",
  "inmobiliaria",
  "tipo_anunciante",
  "barrio_origen",
  "ubicacion"
)
for (col in cols_char) {
  if (!col %in% names(raw)) raw[[col]] <- NA_character_
}
if (!"dormitorios" %in% names(raw)) raw[["dormitorios"]] <- NA_real_
raw <- raw |>
  mutate(across(all_of(cols_char), as.character))

# 2. Extraer barrio y dirección desde la ubicación publicada
partes_validas_ubicacion <- function(ubicacion) {
  if (is.na(ubicacion) || stringr::str_squish(ubicacion) == "") {
    return(character())
  }

  stringr::str_split(ubicacion, ",")[[1]] |>
    stringr::str_squish() |>
    purrr::discard(~ .x == "")
}

extraer_barrio_ubicacion <- function(ubicacion) {
  purrr::map_chr(ubicacion, \(u) {
    partes <- partes_validas_ubicacion(u)
    n <- length(partes)
    barrio <- NA_character_

    if (n >= 4) {
      barrio <- partes[n - 2]
    } else if (n == 3) {
      barrio <- if (es_texto_direccion(partes[1])) partes[2] else partes[1]
    }

    if (norm_key(barrio) %in% c("rosario", "santa fe")) NA_character_ else barrio
  })
}

direccion_ubicacion <- function(ubicacion) {
  purrr::map_chr(ubicacion, \(u) {
    partes <- partes_validas_ubicacion(u)
    if (length(partes) > 0 && es_texto_direccion(partes[1])) return(partes[1])
    NA_character_
  })
}

# 3. Trazabilidad barrial, limpieza, deduplicación y cálculo de precio por m²
datos_limpios <- raw |>
  mutate(
    fecha_relevamiento = as.Date(fecha_relevamiento),
    operacion = str_to_lower(str_squish(operacion)),
    moneda = case_when(
      moneda %in% c("$", "ARS", "ars") ~ "ARS",
      moneda %in% c("U$S", "US$", "USD", "usd") ~ "USD",
      TRUE ~ NA_character_
    ),
    ubicacion_partes_validas = purrr::map(ubicacion, partes_validas_ubicacion),
    direccion_raw = coalesce(
      na_if(str_squish(direccion_raw), ""),
      direccion_ubicacion(ubicacion)
    ),
    barrio_ubicacion = extraer_barrio_ubicacion(ubicacion),
    barrio_raw = na_if(str_squish(barrio_raw), ""),
    barrio_filtro = na_if(str_squish(barrio_filtro), ""),
    barrio_candidato = coalesce(barrio_raw, barrio_ubicacion, barrio_filtro),
    filtro_key = norm_key(barrio_filtro),
    origen_inferido = case_when(
      (!is.na(barrio_raw) &
        (is.na(filtro_key) | norm_key(barrio_raw) != filtro_key)) |
        (!is.na(barrio_ubicacion) &
          (is.na(filtro_key) | norm_key(barrio_ubicacion) != filtro_key)) ~ "tarjeta",
      purrr::map_lgl(
        ubicacion_partes_validas,
        \(partes) length(partes) >= 3 && !es_texto_direccion(partes[1])
      ) ~ "tarjeta",
      !is.na(barrio_filtro) ~ "filtro",
      TRUE ~ "sin_dato"
    ),
    barrio_origen = coalesce(
      na_if(str_squish(barrio_origen), ""),
      origen_inferido
    )
  )

normalizacion_barrio <- normalizar_barrio_comercial(datos_limpios$barrio_candidato)
datos_limpios$barrio <- normalizacion_barrio$barrio
datos_limpios$barrio_no_mapeado <- normalizacion_barrio$barrio_no_mapeado

direcciones_parseadas <- separar_calle_altura(datos_limpios$direccion_raw)
datos_limpios$direccion_parseada <- direcciones_parseadas
datos_limpios <- tidyr::unpack(datos_limpios, direccion_parseada) |>
  mutate(
    barrio_key = if_else(
      barrio %in% c("Sin especificar", "Fuera de Rosario"),
      NA_character_,
      norm_key(barrio)
    ),
    inmobiliaria = if_else(
      is.na(inmobiliaria) |
        str_squish(inmobiliaria) == "" |
        stringr::str_detect(
          norm_key(inmobiliaria, quitar_prefijo_barrio = FALSE),
          "^(excelente|buena)\\s+atencion$"
        ),
      "Sin especificar",
      str_squish(inmobiliaria)
    ),
    tipo_anunciante = case_when(
      is.na(na_if(str_squish(tipo_anunciante), "")) ~ if_else(
        inmobiliaria == "Sin especificar",
        "Sin especificar",
        "Inmobiliaria"
      ),
      norm_key(tipo_anunciante, quitar_prefijo_barrio = FALSE) == "inmobiliaria" &
        inmobiliaria == "Sin especificar" ~ "Sin especificar",
      TRUE ~ str_squish(tipo_anunciante)
    ),
    fuente_barrio = case_when(
      barrio != "Sin especificar" & barrio_origen == "geocodificado" ~ "geocodificado",
      barrio != "Sin especificar" & barrio_origen == "tarjeta" ~ "tarjeta",
      barrio != "Sin especificar" & barrio_origen == "filtro" ~ "filtro",
      TRUE ~ "sin_dato"
    ),
    ambientes = coalesce(as.numeric(ambientes), as.numeric(dormitorios) + 1),
    ambientes = if_else(between(ambientes, 1, 10), ambientes, NA_real_),
    dormitorios = if_else(between(as.numeric(dormitorios), 0, 9), as.numeric(dormitorios), NA_real_),
    banos = if_else(between(as.numeric(banos), 1, 8), as.numeric(banos), NA_real_),
    m2_cubiertos = if_else(between(as.numeric(m2_cubiertos), 15, 600), as.numeric(m2_cubiertos), NA_real_),
    precio = as.numeric(precio)
  ) |>
  # Excluir localidades vecinas, registros inválidos u outliers evidentes de Mercado Libre
  filter(
    barrio != "Fuera de Rosario",
    !is.na(id_aviso),
    !is.na(moneda),
    !is.na(precio),
    (operacion == "venta" & moneda == "USD" & between(precio, 10000, 3000000)) |
      (operacion == "alquiler" & moneda == "ARS" & between(precio, 80000, 15000000)) |
      (operacion == "alquiler" & moneda == "USD" & between(precio, 150, 10000))
  ) |>
  # Priorizar origen del barrio y luego barrio identificado al deduplicar avisos
  arrange(
    operacion,
    id_aviso,
    desc(barrio != "Sin especificar"),
    match(fuente_barrio, c("geocodificado", "tarjeta", "filtro", "sin_dato"))
  ) |>
  distinct(operacion, id_aviso, .keep_all = TRUE) |>
  mutate(
    precio_m2_raw = if_else(!is.na(m2_cubiertos), round(precio / m2_cubiertos, 2), NA_real_),
    precio_m2 = case_when(
      operacion == "venta" & moneda == "USD" & between(precio_m2_raw, 350, 7500) ~ precio_m2_raw,
      operacion == "alquiler" & moneda == "ARS" & between(precio_m2_raw, 1500, 60000) ~ precio_m2_raw,
      operacion == "alquiler" & moneda == "USD" & between(precio_m2_raw, 3, 80) ~ precio_m2_raw,
      TRUE ~ NA_real_
    )
  ) |>
  select(
    fecha_relevamiento,
    operacion,
    id_aviso,
    ubicacion,
    barrio_filtro,
    barrio_raw,
    barrio_origen,
    barrio,
    barrio_key,
    barrio_no_mapeado,
    fuente_barrio,
    direccion_raw,
    calle,
    altura,
    altura_cuadra,
    titulo,
    inmobiliaria,
    tipo_anunciante,
    moneda,
    precio,
    m2_cubiertos,
    precio_m2,
    ambientes,
    dormitorios,
    banos,
    destacado,
    url
  )

# 5. Consolidar en data/historico_rosario.rds (reemplazando el mismo mes si ya existía)
ruta_historico <- "data/historico_rosario.rds"
mes_procesado <- format(max(datos_limpios$fecha_relevamiento), "%Y-%m")

if (file.exists(ruta_historico)) {
  historico_previo <- read_rds(ruta_historico) |>
    filter(format(as.Date(fecha_relevamiento), "%Y-%m") != mes_procesado)
  
  historico_actualizado <- bind_rows(historico_previo, datos_limpios) |>
    arrange(fecha_relevamiento, operacion, barrio, id_aviso)
} else {
  historico_actualizado <- datos_limpios |>
    arrange(fecha_relevamiento, operacion, barrio, id_aviso)
}

write_rds(historico_actualizado, ruta_historico)

# 6. Auditoría de calidad en consola
cat("\n====================================================================\n")
cat("RESUMEN DE LIMPIEZA Y CONSOLIDACIÓN (", mes_procesado, ")\n", sep = "")
cat("====================================================================\n")

datos_limpios |>
  group_by(operacion, moneda) |>
  summarise(
    avisos_validos = n(),
    con_barrio_pct = round(mean(barrio != "Sin especificar") * 100, 1),
    con_m2_valido_pct = round(mean(!is.na(precio_m2)) * 100, 1),
    mediana_precio = median(precio, na.rm = TRUE),
    mediana_m2 = median(precio_m2, na.rm = TRUE),
    .groups = "drop"
  ) |>
  print()

cat("\nTop 8 inmobiliarias por volumen de publicaciones activas:\n")
datos_limpios |>
  filter(inmobiliaria != "Sin especificar") |>
  count(inmobiliaria, sort = TRUE) |>
  head(8) |>
  print()

cat("\nCobertura de direcciones:\n")
cat(
  "Registros con calle válida: ",
  round(mean(!is.na(datos_limpios$calle) & str_squish(datos_limpios$calle) != "") * 100, 1),
  "%\n",
  sep = ""
)
cat(
  "Registros con altura válida: ",
  round(mean(!is.na(datos_limpios$altura)) * 100, 1),
  "%\n",
  sep = ""
)

cat("\nConteo por fuente del barrio:\n")
datos_limpios |>
  count(fuente_barrio, name = "avisos") |>
  print()

barrios_no_mapeados <- datos_limpios |>
  filter(barrio_no_mapeado) |>
  count(barrio, sort = TRUE)

cat("\nBarrios no mapeados para revisión manual:\n")
if (nrow(barrios_no_mapeados) > 0) {
  print(barrios_no_mapeados)
} else {
  cat("No se encontraron barrios no mapeados.\n")
}

cat("\nHistórico actualizado en:", ruta_historico, "-> Total acumulado:", nrow(historico_actualizado), "registros.\n")