# Cómo probar y programar SAYWA en tu computadora

## Probar sin instalar

Abre `saywa.Rproj` en RStudio y en la Consola:

```r
install.packages(c("devtools", "shiny", "bslib", "shinydashboard", "leaflet", "DT",
                   "colourpicker", "writexl", "sf", "terra", "maptiles", "elevatr",
                   "mirai", "ragg", "svglite", "jpeg", "png", "curl", "jsonlite"))
devtools::load_all()          # carga el código de esta carpeta, sin instalar
shiny::runApp("inst/saywa")   # abre la app con tus cambios
```

Cada vez que cambies algo: cierra la app (Esc en la Consola) y vuelve a correr
las dos últimas líneas.

## Dónde está cada cosa

| Quieres cambiar...                         | Archivo                         |
|--------------------------------------------|---------------------------------|
| Pestañas, tarjetas, botones, textos        | `inst/saywa/ui.R`               |
| Lo que hace cada botón, descargas          | `inst/saywa/server.R`           |
| Colores, tamaños, estilo                   | `inst/saywa/www/saywa.css`      |
| Vista 3D                                   | `inst/saywa/www/saywa3d.js`     |
| Proyectos recientes (Inicio)               | `inst/saywa/www/saywa_ui.js`    |
| Lámina de ubicación                        | `R/saywa_map.R`, `R/saywa_insets.R` |
| Índices satelitales                        | `R/saywa_indices.R`, `R/saywa_ndvi.R` |
| Clima                                      | `R/saywa_clima.R`, `R/saywa_site.R` |
| Riego (FAO-56)                             | `R/saywa_riego.R`               |

Los textos de la app van en dos idiomas: `tr("español", "english")`.

## Video del tutorial (Inicio)

Pon el video como `inst/saywa/www/tutorial.mp4`, o usa un video de YouTube:

```r
options(saywa.tutorial = "https://www.youtube.com/embed/CODIGO_DEL_VIDEO")
```

## Antes de compartir cambios

```r
devtools::document()   # actualiza la ayuda si cambiaste funciones de R/
devtools::test()       # pruebas automáticas
devtools::check()      # revisión tipo CRAN: 0 errors, 0 warnings
```
