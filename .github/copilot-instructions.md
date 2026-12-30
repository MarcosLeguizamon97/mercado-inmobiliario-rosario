# Instrucciones para futuras tareas

- Escribe en español los comentarios, los mensajes de consola y las descripciones de pull request.
- Respeta la estructura del repositorio: scripts en `R/` (`00_capa_geografica.R`, `01_scraping.R`, `02_limpieza.R`); datos en `data/` (`historico_rosario.rds`, `data/raw/`, `data/geo/`); informe en `index.qmd`; y salida publicada en `docs/`.
- Restricción estricta de geometrías: no modifiques, borres ni regeneres `data/geo/barrios_rosario.geojson`, `data/geo/barrios_rosario.rds`, `data/geo/barrios_rosario_oficiales.rds` ni `data/geo/subbarrios_centro.geojson`. No ejecutes `forzar_descarga <- TRUE` ni modifiques los polígonos manuales existentes de Barrio Martin y Barrio Parque.
- No modifiques archivos binarios (`.rds`, `.geojson`) ni archivos de `docs/`, salvo que el usuario lo pida explícitamente.
- Usa EPSG:5347 (POSGAR 2007 / Argentina 5) como proyección espacial de trabajo en metros. Exporta los mapas finales en EPSG:4326.
- Mantén la compatibilidad con los nombres de columnas actuales de `data/historico_rosario.rds` para no romper `index.qmd`.
- Al ejecutar `source("R/utils_barrios.R")`, asume que el directorio de trabajo es la raíz del proyecto, donde se encuentra `mercado-inmobiliario-rosario.Rproj`.
- Al final de cada pull request, incluye una lista breve de los archivos modificados y los comandos que se deben ejecutar localmente en RStudio para validar los cambios.
