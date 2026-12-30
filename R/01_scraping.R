# ==============================================================================
# R/01_scraping.R - Extracción mensual por barrio con bisección por precio (ML)
# ==============================================================================

library(chromote)
library(rvest)
library(tidyverse)

source("R/utils_barrios.R")

# Catálogo base de slugs de barrios de Rosario en Mercado Libre
barrios_catalogo_ml <- tribble(
  ~slug,                    ~barrio_nombre,
  "centro",                 "Centro",
  "microcentro",            "Microcentro",
  "macrocentro",            "Macrocentro",
  "pichincha",              "Pichincha",
  "martin",                 "Martin",
  "abasto",                 "Abasto",
  "echesortu",              "Echesortu",
  "lourdes",                "Lourdes",
  "alberdi",                "Alberdi",
  "arroyito",               "Arroyito",
  "refineria",              "Refinería",
  "puerto-norte",           "Puerto Norte",
  "fisherton",              "Fisherton",
  "republica-de-la-sexta",  "República de la Sexta",
  "parque-espana",          "Parque España",
  "luis-agote",             "Luis Agote",
  "remedios-de-escalada",   "Remedios de Escalada",
  "bella-vista",            "Bella Vista",
  "hospitales",             "Hospitales",
  "parque-independencia",   "Parque Independencia",
  "tablada",                "Tablada",
  "la-florida",             "La Florida",
  "lisandro-de-la-torre",   "Lisandro de la Torre",
  "azcuenaga",              "Azcuénaga",
  "belgrano",               "Belgrano",
  "empalme-graneros",       "Empalme Graneros",
  "luduena",                "Ludueña",
  "cinco-esquinas",         "Cinco Esquinas",
  "matheu",                 "Matheu",
  "tiro-suizo",             "Tiro Suizo",
  "saladillo",              "Saladillo",
  "las-heras",              "Las Heras",
  "godoy",                  "Godoy",
  "la-ceramica",            "La Cerámica",
  "rucci",                  "Rucci",
  "sorrento",               "Sorrento"
)

# Extraer la cantidad total de publicaciones anunciadas en la cabecera de búsqueda
extraer_total_anuncios <- function(html_doc) {
  txt_cant <- html_doc |>
    html_element(".ui-search-search-result__quantity-results, .shops__result-count") |>
    html_text(trim = TRUE)

  if (is.na(txt_cant) || txt_cant == "") {
    txt_cant <- html_doc |>
      html_elements("span, p, div") |>
      html_text(trim = TRUE) |>
      str_subset("^\\d[\\d\\.]*\\s+resultados?$") |>
      first()
  }

  if (is.na(txt_cant) || length(txt_cant) == 0) return(NA_integer_)

  txt_cant |>
    str_remove_all("\\.") |>
    str_extract("\\d+") |>
    as.integer()
}

# Detectar automáticamente enlaces de barrios visibles en la barra lateral de ML
extraer_slugs_sidebar <- function(html_doc, operacion) {
  patron_url <- paste0("/departamentos/", operacion, "/santa-fe/rosario/([^/_?#]+)")

  links <- html_doc |>
    html_elements("a[href*='/santa-fe/rosario/']") |>
    html_attr("href") |>
    na.omit() |>
    unique()

  slugs_detectados <- str_match(links, patron_url)[, 2] |>
    na.omit() |>
    unique()

  # Descartar filtros de tipo de anunciante y localidades vecinas
  slugs_invalidos <- c(
    "inmobiliaria", "dueno-directo", "funes", "granadero-baigorria",
    "pueblo-esther", "zavalla", "ibarlucea", "roldan", "perez", "villa-gobernador-galvez"
  )
  slugs_detectados <- setdiff(slugs_detectados, slugs_invalidos)

  if (length(slugs_detectados) == 0) {
    return(tibble(slug = character(), barrio_nombre = character()))
  }

  tibble(
    slug = slugs_detectados,
    barrio_nombre = slugs_detectados |>
      str_replace_all("-", " ") |>
      str_to_title(locale = "es")
  )
}

# Extraer las tarjetas de una página HTML de Mercado Libre
extraer_tarjetas_ml <- function(html_doc, operacion, pagina, barrio_filtro) {
  html_doc |>
    html_elements("li.ui-search-layout__item") |>
    map_dfr(\(card) {
      atributos_txt <- card |>
        html_elements(".poly-attributes_list__item") |>
        html_text(trim = TRUE)

      ubicacion_raw <- card |>
        html_element(".poly-component__location") |>
        html_text(trim = TRUE)

      url_raw <- card |>
        html_element(".poly-component__title") |>
        html_attr("href")

      # Desagregar ubicación ("Dirección, Barrio, Rosario, Santa Fe")
      partes_ubic <- if (!is.na(ubicacion_raw)) {
        str_split(ubicacion_raw, ",")[[1]] |>
          str_squish() |>
          discard(~ .x == "")
      } else {
        character(0)
      }
      n_partes <- length(partes_ubic)

      barrio_tarjeta <- if (n_partes >= 4) {
        partes_ubic[n_partes - 2]
      } else if (n_partes == 3 && !es_texto_direccion(partes_ubic[1])) {
        partes_ubic[1]
      } else {
        NA_character_
      }

      # Si la tarjeta omite el barrio, heredarlo del filtro activo de búsqueda
      barrio_final <- coalesce(barrio_tarjeta, barrio_filtro)

      direccion_extraida <- if (n_partes >= 4) {
        paste(partes_ubic[seq_len(n_partes - 3)], collapse = ", ")
      } else if (n_partes > 0 && es_texto_direccion(partes_ubic[1])) {
        partes_ubic[1]
      } else {
        NA_character_
      }

      barrio_clave <- if (!is.na(barrio_final) && str_squish(barrio_final) != "") {
        norm_key(barrio_final)
      } else {
        NA_character_
      }

      # Limpiar nombre de la inmobiliaria o anunciante
      inmobiliaria_raw <- card |>
        html_element(".poly-component__seller, .ui-search-official-store-label, .poly-footer__seller") |>
        html_text(trim = TRUE)

      inmobiliaria_limpia <- if (!is.na(inmobiliaria_raw) && inmobiliaria_raw != "") {
        inmobiliaria_raw |>
          str_remove(regex("^(publicado\\s+por|por)\\s+", ignore_case = TRUE)) |>
          str_squish()
      } else {
        NA_character_
      }

      if (
        !is.na(inmobiliaria_limpia) &&
          norm_key(inmobiliaria_limpia, quitar_prefijo_barrio = FALSE) %in%
            c("excelente atencion", "buena atencion")
      ) {
        inmobiliaria_limpia <- NA_character_
      }

      tipo_anunciante <- case_when(
        is.na(inmobiliaria_limpia) ~ "Sin especificar",
        str_detect(str_to_lower(inmobiliaria_limpia), "due[nñ]o\\s+directo|particular") ~ "Dueño directo",
        TRUE ~ "Inmobiliaria"
      )
      id_extraido <- str_extract(url_raw, "MLA-?\\d+")
      id_aviso <- if (!is.na(id_extraido)) {
        str_replace(id_extraido, "^MLA-?(\\d+)$", "MLA-\\1")
      } else {
        NA_character_
      }
      barrio_origen <- case_when(
        !is.na(barrio_tarjeta) ~ "tarjeta",
        !is.na(barrio_filtro) ~ "filtro",
        TRUE ~ "sin_dato"
      )

      ambientes_val <- str_subset(atributos_txt, "amb")[1] |>
        str_extract("\\d+") |>
        as.numeric()

      dormitorios_val <- str_subset(atributos_txt, "dorm")[1] |>
        str_extract("\\d+") |>
        as.numeric()

      tibble(
        fecha_relevamiento = Sys.Date(),
        operacion = operacion,
        barrio_filtro = barrio_filtro,
        barrio_origen = barrio_origen,
        pagina = pagina,
        id_aviso = id_aviso,
        titulo = card |> html_element(".poly-component__title") |> html_text(trim = TRUE),
        inmobiliaria = inmobiliaria_limpia,
        tipo_anunciante = tipo_anunciante,
        moneda = card |> html_element(".andes-money-amount__currency-symbol") |> html_text(trim = TRUE),
        precio = card |>
          html_element(".andes-money-amount__fraction") |>
          html_text(trim = TRUE) |>
          str_remove_all("\\.") |>
          as.numeric(),
        ambientes = coalesce(ambientes_val, dormitorios_val + 1),
        dormitorios = dormitorios_val,
        banos = str_subset(atributos_txt, "bañ")[1] |> str_extract("\\d+") |> as.numeric(),
        m2_cubiertos = str_subset(atributos_txt, "m²")[1] |> str_remove_all("\\.") |> str_extract("\\d+") |> as.numeric(),
        ubicacion = ubicacion_raw,
        direccion_raw = direccion_extraida,
        barrio_raw = barrio_final,
        barrio_key = barrio_clave,
        destacado = card |> html_element(".poly-component__float-highlight") |> html_text(trim = TRUE),
        url = str_remove(url_raw, "#.*")
      )
    })
}

# Navegar a una URL y leer su HTML + tarjetas con reintento ante carga lenta
leer_pagina_ml <- function(b, url, operacion, pagina, barrio_nombre) {
  b$Page$navigate(url)
  Sys.sleep(runif(1, 3.0, 4.6))

  doc <- b$DOM$getDocument()
  html_doc <- read_html(b$DOM$getOuterHTML(nodeId = doc$root$nodeId)$outerHTML)
  df <- extraer_tarjetas_ml(html_doc, operacion = operacion, pagina = pagina, barrio_filtro = barrio_nombre)

  # Si la página vino vacía por demora de renderizado, esperar 3 s y releer una vez
  if (nrow(df) == 0) {
    Sys.sleep(3.0)
    doc <- b$DOM$getDocument()
    html_doc <- read_html(b$DOM$getOuterHTML(nodeId = doc$root$nodeId)$outerHTML)
    df <- extraer_tarjetas_ml(html_doc, operacion = operacion, pagina = pagina, barrio_filtro = barrio_nombre)
  }

  list(html = html_doc, df = df)
}

# Bisección recursiva (Divide y Vencerás) por rango de precio para superar el techo de 2.016 avisos
scrapear_barrio_biseccion_precio <- function(b, operacion, slug, barrio_nombre, max_paginas_limite = 42L) {
  max_avisos_tramo <- max_paginas_limite * 48L
  url_base <- paste0("https://inmuebles.mercadolibre.com.ar/departamentos/", operacion, "/santa-fe/rosario/", slug, "/")

  # En alquiler se barren ARS y USD; en venta se barre USD
  cola <- if (operacion == "venta") {
    list(list(min = 0, max = 3000000, moneda = "USD"))
  } else {
    list(
      list(min = 0, max = 15000000, moneda = "ARS"),
      list(min = 0, max = 20000, moneda = "USD")
    )
  }

  datos_tramos <- list()
  paginas_extra <- 0L

  cat(sprintf(
    "   -> Activando bisección por precio en [%s | %s]...\n",
    toupper(operacion), barrio_nombre
  ))

  while (length(cola) > 0) {
    tramo <- cola[[1]]
    cola <- cola[-1]

    min_p <- tramo$min
    max_p <- tramo$max
    moneda_t <- tramo$moneda
    paso_minimo <- if (moneda_t == "USD") 500 else 5000

    sufijo_precio <- sprintf("_PriceRange_%.0f%s-%.0f%s", min_p, moneda_t, max_p, moneda_t)
    url_tramo_1 <- paste0(url_base, sufijo_precio, "_NoIndex_True")

    lectura_1 <- tryCatch(
      leer_pagina_ml(b, url_tramo_1, operacion = operacion, pagina = 1L, barrio_nombre = barrio_nombre),
      error = function(e) NULL
    )
    if (is.null(lectura_1)) next

    paginas_extra <- paginas_extra + 1L
    pub_tramo <- extraer_total_anuncios(lectura_1$html)

    if (is.na(pub_tramo) || pub_tramo == 0) next
    if (nrow(lectura_1$df) == 0) {
      if (pub_tramo > max_avisos_tramo) {
        warning(sprintf(
          "[%s | %s] El tramo %.0f-%.0f %s informó %d avisos (supera el tope de %d) pero no devolvió tarjetas; se omitió.",
          toupper(operacion), barrio_nombre, min_p, max_p, moneda_t, pub_tramo, max_avisos_tramo
        ), call. = FALSE)
      }
      next
    }

    # Si el sub-rango sigue superando 2.016 avisos, dividir en dos mitades
    if (pub_tramo > max_avisos_tramo && (max_p - min_p) > paso_minimo) {
      mid <- floor((min_p + max_p) / 2)
      cola <- c(
        list(
          list(min = min_p, max = mid, moneda = moneda_t),
          list(min = mid + 1, max = max_p, moneda = moneda_t)
        ),
        cola
      )
      next
    }

    if (pub_tramo > max_avisos_tramo && (max_p - min_p) <= paso_minimo) {
      warning(sprintf(
        "[%s | %s] El tramo %.0f-%.0f %s aún tiene %d avisos y no puede subdividirse más; quedará truncado en %d páginas.",
        toupper(operacion),
        barrio_nombre,
        min_p,
        max_p,
        moneda_t,
        pub_tramo,
        max_paginas_limite
      ), call. = FALSE)
      cat(sprintf(
        "      ! Tramo %.0f-%.0f %s truncado en %d páginas.\n",
        min_p,
        max_p,
        moneda_t,
        max_paginas_limite
      ))
    }

    cat(sprintf(
      "      * Tramo %.0f-%.0f %s: %d avisos\n",
      min_p, max_p, moneda_t, pub_tramo
    ))

    datos_tramos[[length(datos_tramos) + 1]] <- lectura_1$df
    max_pags_tramo <- min(ceiling(pub_tramo / 48), max_paginas_limite)

    if (max_pags_tramo >= 2L) {
      for (pag in seq(2L, max_pags_tramo)) {
        desde <- (pag - 1L) * 48L + 1L
        url_pag <- paste0(url_base, "_Desde_", desde, sufijo_precio, "_NoIndex_True")

        lectura_p <- tryCatch(
          leer_pagina_ml(b, url_pag, operacion = operacion, pagina = pag, barrio_nombre = barrio_nombre),
          error = function(e) NULL
        )
        if (is.null(lectura_p)) next

        paginas_extra <- paginas_extra + 1L
        if (nrow(lectura_p$df) == 0) break

        datos_tramos[[length(datos_tramos) + 1]] <- lectura_p$df
      }
    }
  }

  df_bisec <- bind_rows(datos_tramos)
  list(datos = df_bisec, paginas = paginas_extra)
}

# Scrapear un barrio específico y devolver sus datos + registro de auditoría
scrapear_barrio_ml <- function(b, operacion, slug, barrio_nombre, max_paginas_limite = 42L) {
  url_barrio <- paste0("https://inmuebles.mercadolibre.com.ar/departamentos/", operacion, "/santa-fe/rosario/", slug, "/")

  nav_ok <- tryCatch({
    b$Page$navigate(url_barrio)
    Sys.sleep(runif(1, 3.0, 4.8))
    TRUE
  }, error = function(e) FALSE)

  if (!nav_ok) {
    return(list(
      datos = tibble(),
      auditoria = tibble(
        fecha_relevamiento = Sys.Date(),
        operacion = operacion,
        barrio_filtro = barrio_nombre,
        slug = slug,
        anuncios_publicados = NA_integer_,
        paginas_recorridas = 0L,
        tarjetas_extraidas = 0L,
        anuncios_cargados = 0L,
        diferencia = NA_integer_,
        cobertura_pct = NA_real_,
        observacion = "Error de navegación"
      )
    ))
  }

  # Verificar que ML no haya redirigido a /rosario/ general por slug inexistente
  url_actual <- tryCatch(
    b$Runtime$evaluate("window.location.href")$result$value,
    error = function(e) ""
  )

  if (!str_detect(url_actual, fixed(paste0("/rosario/", slug)))) {
    return(list(
      datos = tibble(),
      auditoria = tibble(
        fecha_relevamiento = Sys.Date(),
        operacion = operacion,
        barrio_filtro = barrio_nombre,
        slug = slug,
        anuncios_publicados = 0L,
        paginas_recorridas = 0L,
        tarjetas_extraidas = 0L,
        anuncios_cargados = 0L,
        diferencia = 0L,
        cobertura_pct = NA_real_,
        observacion = "Sin filtro propio en ML (redirigido)"
      )
    ))
  }

  doc_1 <- b$DOM$getDocument()
  html_1 <- read_html(b$DOM$getOuterHTML(nodeId = doc_1$root$nodeId)$outerHTML)
  total_publicados <- extraer_total_anuncios(html_1)

  df_pag_1 <- extraer_tarjetas_ml(html_1, operacion = operacion, pagina = 1L, barrio_filtro = barrio_nombre)

  if (nrow(df_pag_1) == 0 || (!is.na(total_publicados) && total_publicados == 0)) {
    return(list(
      datos = tibble(),
      auditoria = tibble(
        fecha_relevamiento = Sys.Date(),
        operacion = operacion,
        barrio_filtro = barrio_nombre,
        slug = slug,
        anuncios_publicados = coalesce(total_publicados, 0L),
        paginas_recorridas = 1L,
        tarjetas_extraidas = 0L,
        anuncios_cargados = 0L,
        diferencia = coalesce(total_publicados, 0L),
        cobertura_pct = 0,
        observacion = "Sin publicaciones activas"
      )
    ))
  }

  max_paginas <- if (!is.na(total_publicados) && total_publicados > 0) {
    min(ceiling(total_publicados / 48), max_paginas_limite)
  } else {
    15L
  }

  resultados <- list(df_pag_1)
  paginas_leidas <- 1L

  if (max_paginas >= 2L) {
    for (pag in seq(2L, max_paginas)) {
      desde <- (pag - 1L) * 48L + 1L
      url_pag <- paste0(url_barrio, "_Desde_", desde, "_NoIndex_True")

      lectura <- tryCatch(
        leer_pagina_ml(b, url_pag, operacion = operacion, pagina = pag, barrio_nombre = barrio_nombre),
        error = function(e) {
          warning(sprintf("[%s - %s] Error en página %d: %s", toupper(operacion), barrio_nombre, pag, e$message))
          NULL
        }
      )

      if (is.null(lectura)) next
      paginas_leidas <- paginas_leidas + 1L

      if (nrow(lectura$df) == 0) break
      resultados[[pag]] <- lectura$df
    }
  }

  df_bruto <- bind_rows(resultados)
  df_unico <- df_bruto |> distinct(id_aviso, .keep_all = TRUE)

  n_publicados <- coalesce(total_publicados, nrow(df_unico))
  n_cargados <- nrow(df_unico)
  cob_pct <- if (n_publicados > 0) round((n_cargados / n_publicados) * 100, 1) else NA_real_

  # Disparar bisección por precio si supera 2.016 avisos o cobertura < 80%
  uso_biseccion <- FALSE
  if (n_publicados > (max_paginas_limite * 48L) || (!is.na(cob_pct) && cob_pct < 80)) {
    res_bisec <- scrapear_barrio_biseccion_precio(
      b = b,
      operacion = operacion,
      slug = slug,
      barrio_nombre = barrio_nombre,
      max_paginas_limite = max_paginas_limite
    )

    if (nrow(res_bisec$datos) > 0) {
      uso_biseccion <- TRUE
      df_bruto <- bind_rows(df_bruto, res_bisec$datos)
      df_unico <- df_bruto |> distinct(id_aviso, .keep_all = TRUE)
      paginas_leidas <- paginas_leidas + res_bisec$paginas
      n_cargados <- nrow(df_unico)
      cob_pct <- if (n_publicados > 0) round((n_cargados / n_publicados) * 100, 1) else NA_real_
    }
  }

  diff_avisos <- n_publicados - n_cargados

  nota_auditoria <- case_when(
    uso_biseccion && cob_pct >= 95 ~ "Completa (con bisección por precio)",
    uso_biseccion ~ "Alta (bisección por precio aplicada)",
    cob_pct >= 98 ~ "Completa",
    cob_pct >= 90 ~ "Alta (leve variación durante el recorrido)",
    TRUE ~ "Parcial (avisos pausados o reordenados)"
  )

  cat(sprintf(
    "[%s | %-22s] Publicados: %5d | Cargados: %5d (%5.1f%%) | Págs: %2d\n",
    toupper(operacion), barrio_nombre, n_publicados, n_cargados, cob_pct, paginas_leidas
  ))

  list(
    datos = df_unico,
    auditoria = tibble(
      fecha_relevamiento = Sys.Date(),
      operacion = operacion,
      barrio_filtro = barrio_nombre,
      slug = slug,
      anuncios_publicados = n_publicados,
      paginas_recorridas = paginas_leidas,
      tarjetas_extraidas = nrow(df_bruto),
      anuncios_cargados = n_cargados,
      diferencia = diff_avisos,
      cobertura_pct = cob_pct,
      observacion = nota_auditoria
    )
  )
}

# Recorrer todos los barrios de una operación ("alquiler" o "venta")
scrapear_operacion_por_barrios <- function(b, operacion = "alquiler") {
  url_general <- paste0("https://inmuebles.mercadolibre.com.ar/departamentos/", operacion, "/santa-fe/rosario/")

  cat(sprintf("\n=== INICIANDO %s POR BARRIOS ===\n", toupper(operacion)))
  b$Page$navigate(url_general)
  Sys.sleep(runif(1, 3.5, 5.0))

  doc_gen <- b$DOM$getDocument()
  html_gen <- read_html(b$DOM$getOuterHTML(nodeId = doc_gen$root$nodeId)$outerHTML)

  total_general_pagina <- extraer_total_anuncios(html_gen)
  cat(sprintf(
    "[%s] Total general anunciado en Rosario: %s publicaciones\n",
    toupper(operacion), format(total_general_pagina, big.mark = ".", decimal.mark = ",")
  ))

  # Combinar barrios detectados en la barra lateral + catálogo base sin repetir slugs
  slugs_sidebar <- extraer_slugs_sidebar(html_gen, operacion)
  lista_barrios <- bind_rows(barrios_catalogo_ml, slugs_sidebar) |>
    distinct(slug, .keep_all = TRUE)

  corridas <- pmap(lista_barrios, \(slug, barrio_nombre) {
    scrapear_barrio_ml(b, operacion = operacion, slug = slug, barrio_nombre = barrio_nombre)
  })

  datos_op <- map(corridas, "datos") |>
    bind_rows() |>
    arrange(
      operacion,
      id_aviso,
      barrio_origen != "tarjeta",
      is.na(direccion_raw)
    ) |>
    distinct(operacion, id_aviso, .keep_all = TRUE)

  auditoria_op <- map(corridas, "auditoria") |>
    bind_rows() |>
    mutate(total_general_rosario_pagina = total_general_pagina)

  list(datos = datos_op, auditoria = auditoria_op)
}

# --- EJECUCIÓN DEL SCRAPING MENSUAL POR BARRIOS ---
b <- ChromoteSession$new()
tryCatch({
  dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)

  b$Network$setUserAgentOverride(
    userAgent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/134.0.0.0 Safari/537.36"
  )

  res_alquiler <- scrapear_operacion_por_barrios(b, operacion = "alquiler")
  res_venta <- scrapear_operacion_por_barrios(b, operacion = "venta")

  # 1. Guardar base cruda consolidada
  datos_crudos <- bind_rows(res_alquiler$datos, res_venta$datos)
  archivo_datos <- sprintf("data/raw/%s_mercadolibre_rosario.csv", format(Sys.Date(), "%Y-%m"))
  write_csv(datos_crudos, archivo_datos)

  # 2. Guardar auditoría detallada (Publicados vs. Cargados por barrio)
  auditoria_total <- bind_rows(res_alquiler$auditoria, res_venta$auditoria) |>
    arrange(operacion, desc(anuncios_publicados))

  archivo_auditoria <- sprintf("data/raw/%s_auditoria_scraping.csv", format(Sys.Date(), "%Y-%m"))
  write_csv(auditoria_total, archivo_auditoria)

  # 3. Reporte resumen en consola: Publicado vs. Cargado
  resumen_global <- auditoria_total |>
    filter(anuncios_publicados > 0) |>
    group_by(operacion) |>
    summarise(
      barrios_con_oferta = n(),
      publicados_portada_rosario = first(total_general_rosario_pagina),
      suma_publicados_barrios = sum(anuncios_publicados, na.rm = TRUE),
      suma_cargados_barrios = sum(anuncios_cargados, na.rm = TRUE),
      .groups = "drop"
    ) |>
    left_join(
      datos_crudos |> count(operacion, name = "unicos_finales_deduplicados"),
      by = "operacion"
    ) |>
    mutate(
      cobertura_vs_portada_pct = round((unicos_finales_deduplicados / publicados_portada_rosario) * 100, 1)
    )

  cat("\n====================================================================\n")
  cat("AUDITORÍA DE EXTRACCIÓN: PUBLICADOS EN PÁGINA VS. CARGADOS EN BASE\n")
  cat("====================================================================\n")
  print(resumen_global)

  cat("\nTop barrios con mayor diferencia entre publicado y cargado:\n")
  auditoria_total |>
    filter(anuncios_publicados > 0) |>
    select(operacion, barrio_filtro, anuncios_publicados, anuncios_cargados, diferencia, cobertura_pct, observacion) |>
    arrange(desc(abs(diferencia))) |>
    head(15) |>
    print(n = 15)

  cat("\nArchivos guardados:\n")
  cat(" - Datos:", archivo_datos, "\n")
  cat(" - Auditoría:", archivo_auditoria, "\n")
}, finally = try(b$close(), silent = TRUE))
