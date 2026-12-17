# ==============================================================================
# R/02_limpieza.R - Limpieza, homologación barrial y consolidación histórica
# ==============================================================================

library(tidyverse)
library(stringi)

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
cols_char <- c("barrio_filtro", "barrio_raw", "barrio_key", "direccion_raw", "inmobiliaria", "tipo_anunciante")
for (col in cols_char) {
  if (!col %in% names(raw)) raw[[col]] <- NA_character_
}
if (!"dormitorios" %in% names(raw)) raw[["dormitorios"]] <- NA_real_

# 2. Función para extraer barrio desde 'ubicacion' si faltara en barrio_raw
extraer_barrio_ubicacion <- function(ubicacion) {
  map_chr(ubicacion, \(u) {
    if (is.na(u) || u == "") return(NA_character_)
    partes <- str_split(u, ",")[[1]] |> str_squish()
    n <- length(partes)
    case_when(
      n >= 4 ~ partes[n - 2],
      n == 3 ~ partes[1],
      TRUE ~ NA_character_
    )
  })
}

# 3. Normalización de nombres comerciales de barrios de Rosario
normalizar_barrio_comercial <- function(x) {
  clave <- x |>
    str_to_lower() |>
    stri_trans_general("Latin-ASCII") |>
    str_remove("^barrio\\s+") |>
    str_squish()
  
  nombres_limpios <- c(
    "centro" = "Centro",
    "microcentro" = "Microcentro",
    "macrocentro" = "Macrocentro",
    "pichincha" = "Pichincha",
    "alberto olmedo" = "Pichincha",
    "martin" = "Martin",
    "general jose de san martin" = "Tablada",
    "general san martin" = "Tablada",
    "abasto" = "Abasto",
    "del abasto" = "Abasto",
    "echesortu" = "Echesortu",
    "lourdes" = "Lourdes",
    "nuestra senora de lourdes" = "Lourdes",
    "alberdi" = "Alberdi",
    "arroyito" = "Arroyito",
    "lisandro de la torre" = "Arroyito",
    "refineria" = "Refinería",
    "puerto norte" = "Puerto Norte",
    "fisherton" = "Fisherton",
    "republica de la sexta" = "República de la Sexta",
    "sexta" = "República de la Sexta",
    "parque espana" = "Parque España",
    "luis agote" = "Luis Agote",
    "remedios de escalada" = "Remedios de Escalada",
    "bella vista" = "Bella Vista",
    "hospitales" = "Hospitales",
    "espana y hospitales" = "Hospitales",
    "parque independencia" = "Parque Independencia",
    "tablada" = "Tablada",
    "la tablada" = "Tablada",
    "la florida" = "La Florida",
    "azcuenaga" = "Azcuénaga",
    "belgrano" = "Belgrano",
    "empalme graneros" = "Empalme Graneros",
    "luduena" = "Ludueña",
    "cinco esquinas" = "Cinco Esquinas",
    "matheu" = "Matheu",
    "tiro suizo" = "Tiro Suizo",
    "saladillo" = "Saladillo",
    "las heras" = "Las Heras",
    "general las heras" = "Las Heras",
    "godoy" = "Godoy",
    "la ceramica" = "La Cerámica",
    "rucci" = "Rucci",
    "jose ignacio rucci" = "Rucci",
    "sorrento" = "Sorrento",
    "urquiza" = "Urquiza",
    "las delicias" = "Las Delicias",
    "roque saenz pena" = "Roque Sáenz Peña",
    "inmobiliaria" = "Sin especificar",
    "dueno directo" = "Sin especificar",
    "dueño directo" = "Sin especificar",
    "funes" = "Fuera de Rosario",
    "granadero baigorria" = "Fuera de Rosario",
    "pueblo esther" = "Fuera de Rosario",
    "zavalla" = "Fuera de Rosario",
    "ibarlucea" = "Fuera de Rosario",
    "roldan" = "Fuera de Rosario",
    "perez" = "Fuera de Rosario",
    "villa gobernador galvez" = "Fuera de Rosario",
    "arroyo seco" = "Fuera de Rosario",
    "la carolina" = "Fuera de Rosario"
  )
  
  resultado <- coalesce(unname(nombres_limpios[clave]), str_to_title(str_squish(x), locale = "es"))
  
  if_else(
    is.na(resultado) | resultado == "" | str_to_lower(resultado) %in% c("rosario", "santa fe", "sin especificar"),
    "Sin especificar",
    resultado
  )
}

# 4. Limpieza, deduplicación y cálculo de precio por m²
datos_limpios <- raw |>
  mutate(
    fecha_relevamiento = as.Date(fecha_relevamiento),
    operacion = str_to_lower(str_squish(operacion)),
    moneda = case_when(
      moneda %in% c("$", "ARS", "ars") ~ "ARS",
      moneda %in% c("U$S", "US$", "USD", "usd") ~ "USD",
      TRUE ~ NA_character_
    ),
    barrio_candidato = coalesce(
      na_if(barrio_raw, ""),
      na_if(barrio_filtro, ""),
      extraer_barrio_ubicacion(ubicacion)
    ),
    barrio = normalizar_barrio_comercial(barrio_candidato),
    barrio_key = if_else(
      barrio %in% c("Sin especificar", "Fuera de Rosario"),
      NA_character_,
      stri_trans_general(str_to_lower(barrio), "Latin-ASCII")
    ),
    inmobiliaria = if_else(
      is.na(inmobiliaria) |
        str_squish(inmobiliaria) == "" |
        str_to_lower(str_squish(inmobiliaria)) == "excelente atención",
      "Sin especificar",
      str_squish(inmobiliaria)
    ),
    tipo_anunciante = coalesce(na_if(tipo_anunciante, ""), "Sin especificar"),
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
  # Priorizar el registro con barrio identificado al deduplicar avisos
  arrange(id_aviso, barrio == "Sin especificar") |>
  distinct(id_aviso, .keep_all = TRUE) |>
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
    barrio,
    barrio_key,
    direccion_raw,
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

cat("\nHistórico actualizado en:", ruta_historico, "-> Total acumulado:", nrow(historico_actualizado), "registros.\n")