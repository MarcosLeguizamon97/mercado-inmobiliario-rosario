# ==============================================================================
# R/02_limpieza.R - Normalización de barrios, precio/m2 y base histórica
# ==============================================================================

source("https://raw.githubusercontent.com/MarcosLeguizamon97/r-utils/main/cargar_todo.R")
library(tidyverse)

# 1. Leer el último archivo crudo descargado en data/raw/
archivos_raw <- list.files("data/raw", pattern = "\\.csv$", full.names = TRUE)
ultimo_csv <- sort(archivos_raw, decreasing = TRUE)[1]
cat("Procesando archivo:", ultimo_csv, "\n")

crudo <- read_csv(ultimo_csv, show_col_types = FALSE)

# 2. Limpieza y extracción de variables clave
limpio <- crudo |>
  mutate(
    # Estandarizar moneda ("US$" -> "USD", "$" -> "ARS")
    moneda = case_when(
      moneda %in% c("US$", "U$S", "USD") ~ "USD",
      moneda == "$" ~ "ARS",
      TRUE ~ moneda
    ),
    # Extraer el barrio desde "Calle 123, Centro, Rosario, Santa Fe"
    # Toma el segmento inmediatamente anterior a ", Rosario"
    barrio = str_match(ubicacion, ",\\s*([^,]+),\\s*Rosario")[, 2] |> str_squish(),
    barrio = if_else(is.na(barrio) | barrio == "", "Sin especificar", barrio),
    # Calcular precio por metro cuadrado (filtrando superficies absurdas < 15 m2 o > 1000 m2)
    m2_valido = if_else(m2_cubiertos >= 15 & m2_cubiertos <= 1000, m2_cubiertos, NA_real_),
    precio_m2 = round(precio / m2_valido, 2)
  ) |>
  # Filtrar precios claramente erróneos (ej. $1 o $1234)
  filter(
    (operacion == "alquiler" & moneda == "ARS" & precio >= 80000 & precio <= 10000000) |
      (operacion == "alquiler" & moneda == "USD" & precio >= 150 & precio <= 15000) |
      (operacion == "venta" & moneda == "USD" & precio >= 15000 & precio <= 3000000) |
      (operacion == "venta" & moneda == "ARS" & precio >= 15000000)
  )

# 3. Auditoría rápida con tu función de r-utils
diagnosticar_dataset(limpio)

# 4. Actualizar histórico consolidado (reemplaza el mes actual si lo vuelves a correr)
ruta_historico <- "data/historico_rosario.rds"

if (file.exists(ruta_historico)) {
  historico_previo <- read_rds(ruta_historico) |>
    filter(format(fecha_relevamiento, "%Y-%m") != format(unique(limpio$fecha_relevamiento)[1], "%Y-%m"))
  historico_final <- bind_rows(historico_previo, limpio)
} else {
  historico_final <- limpio
}

write_rds(historico_final, ruta_historico)
cat("Histórico actualizado. Total de registros acumulados:", nrow(historico_final), "\n")