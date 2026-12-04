# Observatorio Inmobiliario Rosario

Pipeline automatizado de recolección, limpieza y análisis estadístico del mercado de alquiler y venta de departamentos en la ciudad de **Rosario, Santa Fe (Argentina)**.

🌐 **Informe web publicado:** [https://marcosleguizamon97.github.io/mercado-inmobiliario-rosario/](https://marcosleguizamon97.github.io/mercado-inmobiliario-rosario/)

---

## 🎯 Objetivo del proyecto

Generar un relevamiento mensual reproducible y transparente sobre los precios de oferta, superficie y distribución geográfica de departamentos en Rosario, utilizando métricas estadísticas robustas (**mediana** y **rango intercuartílico — IQR**) para evitar el sesgo de valores extremos típico del sector inmobiliario.

---

## 📊 Origen y alcance de los datos

* **Fuente principal:** Publicaciones activas de departamentos en **Mercado Libre Inmuebles** (segmentos *Alquiler* y *Venta* en Rosario, Santa Fe).
* **Variables relevadas:** Identificador único de publicación (`MLA-...`), tipo de operación, título, inmobiliaria/anunciante, moneda (`ARS` / `USD`), precio publicado, superficie cubierta ($m^2$), ambientes, baños, dirección, barrio normalizado y fecha de relevamiento.
* **Criterios de depuración:**
  * Estandarización de monedas (`ARS` y `USD`).
  * Extracción y normalización del barrio desde la ubicación del aviso.
  * Cálculo del valor por metro cuadrado ($\text{precio} / m^2$ cubiertos), filtrando superficies atípicas ($< 15\ m^2$ o $> 1000\ m^2$) y precios de carga erróneos.
  * Consolidación en una base histórica (`data/historico_rosario.rds`) que permite comparar la evolución mes a mes sin duplicar registros.

---

## 🛠️ Stack tecnológico y herramientas

* **Lenguaje y entorno:** R (v4.5+) y RStudio.
* **Web Scraping:** `chromote` (navegación real en segundo plano) y `rvest` (extracción y parseo HTML).
* **Procesamiento y análisis de datos:** `tidyverse` (`dplyr`, `stringr`, `purrr`, `readr`), `ggplot2` y `scales`, apoyado en funciones propias reutilizables desde [`MarcosLeguizamon97/r-utils`](https://github.com/MarcosLeguizamon97/r-utils).
* **Síntesis asistida por IA:** API de Google Gemini integrada en R para redactar automáticamente las conclusiones ejecutivas de cada edición a partir de las tablas agregadas.
* **Publicación y despliegue:** Quarto (`.qmd` $\rightarrow$ HTML estático) alojado de forma gratuita mediante **GitHub Pages** desde la carpeta `/docs`.

---

## 📁 Estructura del repositorio

```text
mercado-inmobiliario-rosario/
├── R/
│   ├── 01_scraping.R          # Extracción automatizada de avisos de alquiler y venta
│   └── 02_limpieza.R          # Estandarización, cálculo de precio/m² y actualización histórica
├── data/
│   ├── raw/                   # Capturas mensuales crudas en formato CSV (AAAA-MM)
│   └── historico_rosario.rds  # Base de datos limpia y consolidada lista para análisis
├── docs/                      # Sitio web compilado por Quarto para GitHub Pages
├── index.qmd                  # Código fuente del informe mensual (texto, gráficos y tablas)
├── _quarto.yml                # Configuración visual y de salida del proyecto Quarto
└── README.md                  # Documentación general del proyecto
```

---

## 🔄 Flujo de actualización mensual

1. **Extracción:** Ejecutar `R/01_scraping.R` para descargar los avisos vigentes del mes en `data/raw/`.
2. **Limpieza:** Ejecutar `R/02_limpieza.R` para depurar los registros y actualizar `data/historico_rosario.rds`.
3. **Compilación:** Abrir `index.qmd` en RStudio y presionar **Render** para regenerar `docs/index.html` con los gráficos y el resumen actualizado.
4. **Publicación:** Realizar **Commit** y **Push** a la rama `main` para actualizar automáticamente el sitio en GitHub Pages.

---

## 👤 Autor

**Marcos Esteban Leguizamón**  
Análisis de Datos y Estadística Aplicada — Rosario, Argentina  
* [GitHub](https://github.com/MarcosLeguizamon97)
