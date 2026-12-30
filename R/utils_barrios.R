# Helpers compartidos de texto y direcciones para barrios de Rosario.
# Las claves se mantienen en ASCII; los nombres de salida conservan su escritura.

norm_key <- function(x, quitar_prefijo_barrio = TRUE) {
  limpio <- stringr::str_squish(x)
  clave <- limpio |>
    stringr::str_to_lower() |>
    stringi::stri_trans_general("Latin-ASCII")

  if (quitar_prefijo_barrio) {
    clave <- clave |>
      stringr::str_remove("^barrio\\s+") |>
      stringr::str_squish()
  }

  vacio <- is.na(x) | (!is.na(clave) & clave == "")
  clave[vacio] <- NA_character_
  clave
}

.title_case_barrio <- function(x) {
  titulo <- stringr::str_to_title(x, locale = "es")
  titulo <- stringr::str_replace_all(
    titulo,
    c(
      "\\bDe\\b" = "de",
      "\\bLa\\b" = "la",
      "\\bLas\\b" = "las",
      "\\bLos\\b" = "los",
      "\\bDel\\b" = "del",
      "\\bY\\b" = "y"
    )
  )
  stringr::str_replace(
    titulo,
    "^([[:alpha:]])",
    function(letra) stringr::str_to_upper(letra, locale = "es")
  )
}

corregir_ortografia_barrio <- function(x) {
  limpio <- stringr::str_squish(x)
  clave <- norm_key(limpio, quitar_prefijo_barrio = FALSE)
  correcciones_por_key <- c(
    "republica de la sexta" = "República de la Sexta",
    "republica del saladillo" = "República del Saladillo",
    "refineria" = "Refinería",
    "martin" = "Martin",
    "general jose de san martin" = "General José de San Martín",
    "remedios de escalada de san martin" = "Remedios de Escalada de San Martín",
    "nuestra senora de lourdes" = "Nuestra Señora de Lourdes",
    "nuestra senora de la guardia" = "Nuestra Señora de la Guardia",
    "luduena sur y norte" = "Ludueña Sur y Norte",
    "la ceramica y cuyo" = "La Cerámica y Cuyo",
    "antartida argentina" = "Antártida Argentina",
    "triangulo y moderno" = "Triángulo y Moderno",
    "azcuenaga" = "Azcuénaga",
    "espana y hospitales" = "España y Hospitales",
    "jose ignacio rucci" = "José Ignacio Rucci",
    "roque saenz pena" = "Roque Sáenz Peña",
    "presidente roque saenz pena" = "Presidente Roque Sáenz Peña",
    "latinoamerica" = "Latinoamérica",
    "jose ingenieros" = "José Ingenieros",
    "nicolas avellaneda" = "Nicolás Avellaneda"
  )

  correccion <- unname(correcciones_por_key[clave])
  dplyr::coalesce(correccion, .title_case_barrio(limpio))
}

# Equivalencias usadas por limpieza; Puerto Norte y Refinería se conservan
# separados para no alterar esa distinción en historico_rosario.rds.
diccionario_barrios_ml <- c(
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
  "domingo faustino sarmiento" = "Sorrento",
  "barrio sarmiento" = "Sorrento",
  "d f sarmiento" = "Sorrento",
  "df sarmiento" = "Sorrento",
  "urquiza" = "Urquiza",
  "las delicias" = "Las Delicias",
  "roque saenz pena" = "Roque Sáenz Peña",
  "barrio parque" = "Barrio Parque",
  "parque" = "Barrio Parque",
  "jorge cura" = "Jorge Cura",
  "inmobiliaria" = "Sin especificar",
  "dueno directo" = "Sin especificar",
  "celedonio escalada" = "La Florida",
  "domingo matheu" = "Matheu",
  "republica del saladillo" = "Saladillo",
  "saladillo sur" = "Saladillo",
  "la ceramica y cuyo" = "La Cerámica",
  "larrea y empalme graneros" = "Empalme Graneros",
  "luduena sur y norte" = "Ludueña",
  "remedios de escalada de san martin" = "Remedios de Escalada",
  "rosario centro" = "Centro",
  "las malvinas" = "Puerto Norte / Refinería",
  "islas malvinas" = "Puerto Norte / Refinería"
)

# Incorporar el mapeo geográfico actual sobre la base de limpieza; si una clave
# existe en ambas fuentes, prevalece el nombre comercial del mapa de polígonos.
diccionario_barrios_comerciales <- diccionario_barrios_ml
diccionario_barrios_comerciales[c(
  "lisandro de la torre",
  "alberto olmedo",
  "general jose de san martin",
  "general san martin",
  "las malvinas",
  "islas malvinas",
  "nuestra senora de lourdes",
  "del abasto",
  "espana y hospitales",
  "larrea y empalme graneros",
  "luduena sur y norte",
  "la ceramica y cuyo",
  "jose ignacio rucci",
  "general las heras",
  "republica del saladillo",
  "saladillo sur",
  "remedios de escalada de san martin",
  "rosario centro",
  "domingo matheu",
  "presidente roque saenz pena",
  "celedonio escalada"
)] <- c(
  "Arroyito",
  "Pichincha",
  "Tablada",
  "Tablada",
  "Puerto Norte / Refinería",
  "Puerto Norte / Refinería",
  "Lourdes",
  "Abasto",
  "Hospitales",
  "Empalme Graneros",
  "Ludueña",
  "La Cerámica",
  "Rucci",
  "Las Heras",
  "Saladillo",
  "Saladillo",
  "Remedios de Escalada",
  "Centro",
  "Matheu",
  "Roque Sáenz Peña",
  "La Florida"
)

# En los polígonos, las cuatro denominaciones representan una misma zona.
diccionario_barrios_poligono <- c(
  "lisandro de la torre" = "Arroyito",
  "alberto olmedo" = "Pichincha",
  "general jose de san martin" = "Tablada",
  "general san martin" = "Tablada",
  "las malvinas" = "Puerto Norte / Refinería",
  "islas malvinas" = "Puerto Norte / Refinería",
  "nuestra senora de lourdes" = "Lourdes",
  "del abasto" = "Abasto",
  "espana y hospitales" = "Hospitales",
  "larrea y empalme graneros" = "Empalme Graneros",
  "luduena sur y norte" = "Ludueña",
  "la ceramica y cuyo" = "La Cerámica",
  "jose ignacio rucci" = "Rucci",
  "general las heras" = "Las Heras",
  "republica del saladillo" = "Saladillo",
  "saladillo sur" = "Saladillo",
  "remedios de escalada de san martin" = "Remedios de Escalada",
  "rosario centro" = "Centro",
  "domingo matheu" = "Matheu",
  "presidente roque saenz pena" = "Roque Sáenz Peña",
  "celedonio escalada" = "La Florida",
  "puerto norte" = "Puerto Norte / Refinería",
  "refineria" = "Puerto Norte / Refinería"
)

homologacion_poligonos_ml <- tibble::tibble(
  barrio_ml = c("Microcentro", "Macrocentro", "Puerto Norte", "Refinería"),
  nombre_comercial_poligono = c(
    "Centro",
    "Centro",
    "Puerto Norte / Refinería",
    "Puerto Norte / Refinería"
  )
)

localidades_fuera_rosario <- c(
  "funes",
  "granadero baigorria",
  "pueblo esther",
  "zavalla",
  "ibarlucea",
  "roldan",
  "perez",
  "villa gobernador galvez",
  "arroyo seco",
  "la carolina",
  "alvarez",
  "pinero"
)

normalizar_barrio_comercial <- function(x) {
  clave <- norm_key(x)
  mapeado <- unname(diccionario_barrios_comerciales[clave])
  generico <- is.na(clave) | clave %in% c(
    "rosario",
    "santa fe",
    "sin especificar",
    "inmobiliaria",
    "dueno directo"
  )
  fuera <- !is.na(clave) & clave %in% localidades_fuera_rosario
  barrio_no_mapeado <- !generico & !fuera & is.na(mapeado)

  sin_mapa <- is.na(mapeado)
  mapeado[sin_mapa] <- corregir_ortografia_barrio(
    stringr::str_remove(stringr::str_squish(x), "(?i)^barrio\\s+")
  )[sin_mapa]
  mapeado[generico] <- "Sin especificar"
  mapeado[fuera] <- "Fuera de Rosario"

  tibble::tibble(
    barrio = mapeado,
    barrio_no_mapeado = barrio_no_mapeado
  )
}

normalizar_barrio_simple <- function(x) {
  normalizar_barrio_comercial(x)$barrio
}

separar_calle_altura <- function(dir) {
  limpio <- stringr::str_squish(dir)
  limpio <- stringr::str_remove(
    limpio,
    "(?i)(?:\\s*[-,]\\s*\\d{1,2}[°º]?)?\\s+(?:piso|depto|departamento|unidad|uf|oficina|of\\.?|local|loc\\.?|pb)(?:\\s|$).*$"
  )
  limpio <- stringr::str_replace(
    limpio,
    "(?i)^(.+?\\d)\\s+torre\\b.*$",
    "\\1"
  )
  limpio <- stringr::str_replace_all(
    limpio,
    "(?i)\\b(?:nro\\.?|n[°º])\\s*",
    ""
  )
  limpio <- stringr::str_replace_all(
    limpio,
    "(\\d{1,5})\\s*[-/]\\s*\\d{1,5}",
    "\\1"
  )
  limpio <- stringr::str_remove(limpio, "\\s*[-–—]+\\s*$")
  limpio <- stringr::str_squish(limpio)
  
  patron_altura <- "^(.+?)\\s+(?:al\\s+)?(\\d{1,5})(?:\\s*bis)?(?:\\s+\\d{1,2}[°º]?){0,2}\\s*$"
  coincide <- stringr::str_match(limpio, stringr::regex(patron_altura, ignore_case = TRUE))
  altura <- suppressWarnings(as.integer(coincide[, 3]))
  altura[!is.na(altura) & (altura <= 0L | altura > 15000L)] <- NA_integer_
  
  interseccion <- stringr::str_detect(
    limpio,
    stringr::regex("\\b(?:esquina|esq\\.?)\\b", ignore_case = TRUE)
  ) | (
    stringr::str_detect(
      limpio,
      stringr::regex("\\bentre\\b|\\s+y\\s+", ignore_case = TRUE)
    ) &
      is.na(altura)
  )
  interseccion[is.na(interseccion)] <- FALSE
  
  calle <- ifelse(!is.na(coincide[, 2]), coincide[, 2], limpio)
  calle[interseccion] <- limpio[interseccion]
  altura[interseccion] <- NA_integer_
  altura_cuadra <- ifelse(
    !is.na(altura),
    as.integer(floor(altura / 100) * 100),
    NA_integer_
  )
  
  tibble::tibble(
    calle = as.character(calle),
    altura = as.integer(altura),
    altura_cuadra = as.integer(altura_cuadra)
  )
}

es_texto_direccion <- function(x) {
  clave <- norm_key(x)
  barrio_conocido <- !is.na(clave) &
    clave %in% names(diccionario_barrios_comerciales)
  esquinas <- !is.na(clave) & clave %in% c("cinco esquinas", "5 esquinas")
  parseado <- separar_calle_altura(x)
  tiene_interseccion <- stringr::str_detect(
    x,
    stringr::regex("\\b(?:esquina|esq\\.?|entre)\\b|\\s+y\\s+", ignore_case = TRUE)
  )

  !is.na(x) &
    stringr::str_squish(x) != "" &
    !barrio_conocido &
    !esquinas &
    (!is.na(parseado$altura) | (!is.na(tiene_interseccion) & tiene_interseccion))
}
