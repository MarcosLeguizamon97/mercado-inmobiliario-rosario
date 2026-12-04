# ==============================================================================
# R/01_scraping.R - Extracción mensual de departamentos en Rosario (Alquiler y Venta)
# ==============================================================================

library(chromote)
library(rvest)
library(tidyverse)

# Función para extraer las tarjetas de una página HTML de Mercado Libre
extraer_tarjetas_ml <- function(html_doc, operacion, pagina) {
  html_doc |>
    html_elements("li.ui-search-layout__item") |>
    map_dfr(\(card) {
      atributos_txt <- card |>
        html_elements(".poly-attributes_list__item") |>
        html_text(trim = TRUE)
      
      ubicacion_raw <- card |> html_element(".poly-component__location") |> html_text(trim = TRUE)
      url_raw <- card |> html_element(".poly-component__title") |> html_attr("href")
      
      tibble(
        fecha_relevamiento = Sys.Date(),
        operacion = operacion,
        pagina = pagina,
        id_aviso = str_extract(url_raw, "MLA-\\d+"),
        titulo = card |> html_element(".poly-component__title") |> html_text(trim = TRUE),
        inmobiliaria = card |> html_element(".poly-component__seller") |> html_text(trim = TRUE),
        moneda = card |> html_element(".andes-money-amount__currency-symbol") |> html_text(trim = TRUE),
        precio = card |>
          html_element(".andes-money-amount__fraction") |>
          html_text(trim = TRUE) |>
          str_remove_all("\\.") |>
          as.numeric(),
        ambientes = str_subset(atributos_txt, "amb")[1] |> str_extract("\\d+") |> as.numeric(),
        banos = str_subset(atributos_txt, "bañ")[1] |> str_extract("\\d+") |> as.numeric(),
        m2_cubiertos = str_subset(atributos_txt, "m²")[1] |> str_remove_all("\\.") |> str_extract("\\d+") |> as.numeric(),
        ubicacion = ubicacion_raw,
        destacado = card |> html_element(".poly-component__float-highlight") |> html_text(trim = TRUE),
        url = str_remove(url_raw, "#.*")
      )
    })
}

# Función para recorrer todas las páginas de una operación ("alquiler" o "venta")
scrapear_operacion_ml <- function(b, operacion = "alquiler", max_paginas = 25) {
  url_base <- paste0("https://inmuebles.mercadolibre.com.ar/departamentos/", operacion, "/santa-fe/rosario/")
  resultados <- list()
  
  for (pag in seq_len(max_paginas)) {
    # Mercado Libre pagina de a 48 resultados: pág 1 sin sufijo, pág 2 _Desde_49, pág 3 _Desde_97...
    url_pag <- if (pag == 1) {
      url_base
    } else {
      desde <- (pag - 1) * 48 + 1
      paste0(url_base, "_Desde_", desde, "_NoIndex_True")
    }
    
    cat(sprintf("[%s] Descargando página %d...\n", toupper(operacion), pag))
    b$Page$navigate(url_pag)
    Sys.sleep(runif(1, 3.5, 5.5)) # Pausa aleatoria para no saturar el servidor
    
    doc <- b$DOM$getDocument()
    html_pag <- read_html(b$DOM$getOuterHTML(nodeId = doc$root$nodeId)$outerHTML)
    
    df_pag <- extraer_tarjetas_ml(html_pag, operacion = operacion, pagina = pag)
    
    # Si una página devuelve 0 avisos, llegamos al final del listado
    if (nrow(df_pag) == 0) {
      cat("Fin del listado alcanzado en página", pag, "\n")
      break
    }
    
    resultados[[pag]] <- df_pag
  }
  
  bind_rows(resultados) |> distinct(id_aviso, .keep_all = TRUE)
}

# --- EJECUCIÓN DEL SCRAPING MENSUAL ---
b <- ChromoteSession$new()
b$Network$setUserAgentOverride(
  userAgent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36"
)

df_alquiler <- scrapear_operacion_ml(b, operacion = "alquiler", max_paginas = 25)
df_venta <- scrapear_operacion_ml(b, operacion = "venta", max_paginas = 35)

b$close()

# Unir y guardar foto cruda del mes
datos_crudos <- bind_rows(df_alquiler, df_venta)
archivo_salida <- sprintf("data/raw/%s_mercadolibre_rosario.csv", format(Sys.Date(), "%Y-%m"))
write_csv(datos_crudos, archivo_salida)

cat("\nExtracción completada:", nrow(datos_crudos), "avisos únicos guardados en", archivo_salida, "\n")
