# Observatorio Inmobiliario Rosario

Pipeline automatizado de extracción, geoprocesamiento, limpieza y análisis estadístico de la oferta de alquiler y venta de departamentos en la ciudad de **Rosario, Santa Fe (Argentina)** publicados en Mercado Libre.

🌐 **Informe web publicado:** [https://marcosleguizamon97.github.io/mercado-inmobiliario-rosario/](https://marcosleguizamon97.github.io/mercado-inmobiliario-rosario/)

---

## 🎯 Objetivo del proyecto

Relevar mensualmente de forma reproducible y transparente los precios publicados, superficies cubiertas, tipologías, actores del mercado y distribución espacial de departamentos en Rosario. El análisis combina estimadores de tendencia central y dispersión (**mediana**, **media**, **desvío estándar**, **intervalos de confianza del 95 % por bootstrap** y **rangos mínimo–máximo**) para ofrecer referencias objetivas tanto a particulares como a tasadores e inversores.

---

## 📊 Origen, cobertura y criterios de depuración

* **Fuente principal:** Publicaciones activas de departamentos en **Mercado Libre Inmuebles** (alquileres en `ARS` y ventas en `USD` en los barrios de Rosario, Santa Fe).
* **Extracción exhaustiva por bisección de precios:** Para superar el límite técnico de 2.016 avisos por consulta en Mercado Libre (especialmente en barrios de alta densidad como *Centro*), el scraper implementa un algoritmo recursivo de **Divide y Vencerás** por rangos de precio junto con registros internos de auditoría por barrio.
* **Variables relevadas:** Identificador único (`MLA-...`), operación, barrio homologado, dirección, título, inmobiliaria, tipo de anunciante (*Inmobiliaria* / *Dueño directo*), moneda (`ARS` / `USD`), precio publicado, superficie cubierta ($m^2$), valor unitario ($\text{precio}/m^2$), ambientes, dormitorios, baños y fecha de relevamiento.
* **Criterios de limpieza (`R/02_limpieza.R`):**
  * Estandarización de monedas (`ARS` y `USD`) y filtrado de valores atípicos de carga.
  * Homologación de nombres comerciales de barrios de Rosario (unificando variantes de Mercado Libre como *Alberto Olmedo* $\rightarrow$ *Pichincha* o *Lisandro de la Torre* $\rightarrow$ *Arroyito*) y exclusión de localidades vecinas (*Funes*, *Roldán*, *Pérez*, *Villa Gobernador Gálvez*, *Granadero Baigorria*, *Arroyo Seco*, *La Carolina*, etc.).
  * Depuración de anunciantes (reemplazando etiquetas de reputación como `"Excelente atención"` por `"Sin especificar"`).
  * Cálculo del precio por metro cuadrado ($\text{precio} / m^2$ cubiertos) restringido a superficies cubiertas válidas entre **15 y 600 m²**.
  * Deduplicación por `id_aviso` y consolidación mensual en `data/historico_rosario.rds`.

---

## 🛠️ Stack tecnológico y herramientas

* **Lenguaje y entorno:** R (v4.5+) y RStudio.
* **Web Scraping:** `chromote` (navegación headless en Chrome) y `rvest` (parseo HTML), con reintentos automáticos y bisección por rango de precio.
* **Geoprocesamiento y Mapas:** `sf`, `osmdata` (descarga y caché de polígonos oficiales de barrios de Rosario desde OpenStreetMap) y `leaflet` (mapas coropléticos interactivos multicapa: Venta USD/m², Alquiler ARS y Volumen de oferta).
* **Procesamiento, Estadística y Visualización:** `tidyverse`, `stringi`, `scales`, `knitr` y `plotly` (gráficos interactivos por barrio y cartera de oferentes), apoyado en utilidades propias desde [`MarcosLeguizamon97/r-utils`](https://github.com/MarcosLeguizamon97/r-utils).
* **Síntesis automatizada en el informe:** Paquete `ellmer` conectado a la API de Google Gemini para redactar las viñetas ejecutivas (*Claves del Mes*) a partir de los indicadores calculados.
* **Publicación y despliegue:** Quarto (`index.qmd` $\rightarrow$ HTML estático en `/docs`) alojado mediante **GitHub Pages**.
* **Asistencia de desarrollo:** El diseño de arquitectura, refactorización de scripts y documentación de este proyecto fueron asistidos por **Gemini (modelo Hydrogen)**.

---

## 📁 Estructura del repositorio

```text
mercado-inmobiliario-rosario/
├── R/
│   ├── 00_capa_geografica.R           # Construye y conserva la capa geográfica de barrios
│   ├── 01_scraping.R                  # Extracción mensual por barrio con bisección por precio
│   ├── 02_limpieza.R                  # Depuración, homologación barrial y consolidación histórica
│   ├── 02b_geocodificacion.R          # Geocodifica direcciones dudosas y asigna barrios espacialmente
│   └── utils_barrios.R                # Helpers compartidos de normalización y correspondencias barriales
├── data/
│   ├── geo/
│   │   ├── barrios_rosario.rds        # Capa espacial comercial usada por el informe
│   │   ├── barrios_rosario.geojson    # Misma capa comercial en formato GeoJSON
│   │   ├── barrios_rosario_oficiales.rds # Capa de polígonos oficiales antes de adaptar nombres comerciales
│   │   ├── subbarrios_centro.geojson  # Recortes manuales preservados para el área central
│   │   ├── homologacion_poligonos_ml.rds # Equivalencia entre barrios de ML y polígonos
│   │   └── cache_geocodificacion.rds  # Caché de consultas y puntos geocodificados
│   ├── raw/
│   │   ├── AAAA-MM_mercadolibre_rosario.csv # Base cruda mensual relevada
│   │   └── AAAA-MM_auditoria_scraping.csv   # Control interno de cobertura por barrio
│   └── historico_rosario.rds          # Base histórica limpia lista para análisis
├── docs/                              # Sitio web compilado por Quarto para GitHub Pages
├── index.qmd                          # Código fuente del informe interactivo (mapas, gráficos y tablas)
├── _quarto.yml                        # Configuración visual y de salida del proyecto Quarto
├── mercado-inmobiliario-rosario.Rproj # Proyecto de RStudio
└── README.md                          # Documentación general del proyecto
```

Los scripts viven en `R/` y asumen la raíz del proyecto como directorio de trabajo. La capa geográfica de trabajo usa **EPSG:5347 (POSGAR 2007 / Argentina 5)** y las exportaciones que consume el informe se presentan en **EPSG:4326**. Las fuentes con geometría y los archivos publicados bajo `docs/` no deben modificarse manualmente ni regenerarse salvo que el cambio sea parte explícita de la tarea.

---

## 🔄 Flujo de actualización mensual

0. **Capa geográfica (solo ante cambios de límites):** Abrir el proyecto en RStudio y ejecutar `R/00_capa_geografica.R`. El script reutiliza `data/geo/barrios_rosario.rds` por defecto y no descarga ni modifica polígonos manualmente.
1. **Extracción:** Ejecutar `R/01_scraping.R` para relevar la oferta vigente del mes y guardar los archivos crudos en `data/raw/`.
2. **Limpieza:** Ejecutar `R/02_limpieza.R` para depurar registros, homologar barrios y actualizar `data/historico_rosario.rds`.
3. **Geocodificación opcional:** Ejecutar `R/02b_geocodificacion.R` cuando existan direcciones dudosas. Usa la API Georef de datos.gob.ar y una caché local para completar o corregir barrios antes de actualizar el histórico.
4. **Compilación:** Abrir `index.qmd` en RStudio y presionar **Render** (`Ctrl + Shift + K`) para regenerar el sitio en `docs/`.
5. **Publicación:** Realizar **Commit** y **Push** a la rama `main` para actualizar el sitio en GitHub Pages.

---

## 👤 Autor y créditos

**Marcos Esteban Leguizamón**  
Análisis de Datos y Estadística Aplicada — Rosario, Santa Fe, Argentina  
* [GitHub](https://github.com/MarcosLeguizamon97)
* *Proyecto desarrollado con asistencia de **Gemini (modelo Hydrogen)**.*
