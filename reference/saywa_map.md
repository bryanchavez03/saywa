# Location map for theses and reports

Build a cartographic sheet with the location of the experiment,
following the layout of Peruvian theses: the district with the study
area as main map; secondary maps with the country, the department and
the province; the experimental layout; a legend and a title block
(cajetin).

## Usage

``` r
saywa_map(
  georef,
  limits = NULL,
  fill = "tratamiento",
  label = "plots",
  title = NULL,
  project = NULL,
  author = NULL,
  advisor = NULL,
  institution = NULL,
  sheet = "L-01",
  date = format(Sys.Date(), "%d/%m/%Y"),
  fondo = c("topografico", "relieve", "satelital", "altitud", "ndvi", "ndre", "ndmi",
    "ndwi", "vhi", "ninguno"),
  distrito = NULL,
  provincia = NULL,
  departamento = NULL,
  foto = NULL,
  foto_pos = "auto",
  detalle = TRUE,
  capas = TRUE,
  qr = "maps",
  width = 42,
  style = saywa_style()
)
```

## Arguments

- georef:

  `sf` object returned by
  [`saywa_georef()`](https://bryanchavez03.github.io/saywa/reference/saywa_georef.md).

- limits:

  `sf` object with district boundaries and the columns `departamento`,
  `provincia` and `distrito`. When `NULL` (default), the INEI boundaries
  included in the `geoperu` package are used.

- fill:

  Character scalar. Column used to color the plots in the experimental
  layout panel (default = `"tratamiento"` when available).

- label:

  Character scalar. Column with the plot number shown in the
  experimental layout panel (default = `"plots"`). `NULL` hides it.

- title:

  Character scalar. Map title. When `NULL`, "Mapa de ubicacion del area
  de estudio" (with accents) is used.

- project:

  Character scalar. Thesis or project title (optional).

- author:

  Character scalar. Author or thesis student (optional).

- advisor:

  Character scalar. Advisor (optional).

- institution:

  Character scalar. Institution (optional).

- sheet:

  Character scalar. Sheet code (default = `"L-01"`).

- date:

  Character scalar. Date shown in the title block.

- fondo:

  Character scalar. Background of the main map: `"topografico"`
  (default), `"relieve"` or `"satelital"` (Esri); `"altitud"` (elevation
  coloured with hill shading, inside the district, needs `elevatr`); a
  Sentinel-2 index `"ndvi"`, `"ndre"`, `"ndmi"` or `"ndwi"`; `"vhi"`
  (drought, NOAA 4 km); or `"ninguno"`. See
  [`saywa_indices()`](https://bryanchavez03.github.io/saywa/reference/saywa_indices.md).
  Requires internet and the `terra` package; Esri basemaps also need
  `maptiles`.

- distrito:

  Character scalar. Name of the district shown in the sheet, to correct
  the name found in the INEI limits (default = `NULL`, keep it). Only
  the text changes; the boundary drawn is still the INEI one.

- provincia, departamento:

  Character scalars. Names shown on the sheet, to correct the INEI ones
  (default = `NULL`, keep them). Only the text changes.

- foto:

  Character scalar. Path of a photo of the trial (`.jpg` or `.png`)
  pasted on the main map with a line to the study area, as in ArcGIS
  layouts (default = `NULL`, no photo).

- foto_pos:

  Character scalar. Corner of the photo: `"auto"` (the farthest from the
  study area), `"arriba_izq"`, `"arriba_der"`, `"abajo_izq"` or
  `"abajo_der"`.

- detalle:

  Logical. When `TRUE` (default), download the complete INEI boundaries
  of the department (not simplified) with `geoperu`.

- capas:

  Logical. When `TRUE` (default), download rivers and roads of the
  district from OpenStreetMap. Downloads are cached, so the next maps
  are faster. When a server does not answer, the map is made without the
  layer and a warning is shown.

- qr:

  Character scalar. Content of the QR code printed on the sheet. By
  default, a Google Maps link to the study area, so the location opens
  on the phone when it is scanned. Use any URL (thesis, repository) or
  `NULL` to omit it. Requires the `qrcode` package, the same one used by
  `huito`.

- width:

  Numeric scalar. Printed width of the sheet in cm, used to calculate
  the numeric scale of each map (default = 42, A3 landscape).

- style:

  List of colors and font created by
  [`saywa_style()`](https://bryanchavez03.github.io/saywa/reference/saywa_style.md).
  Everything that is not geographic (colors, font) can be changed here;
  maps, limits, scales and coordinates are calculated automatically.
  Falls back to `"sans"` when the font is not installed.

## Value

A `ggplot` object. Save it with the same width used in `width`, for
example `ggsave("mapa.png", width = 42, height = 29.7, units = "cm")`.

## Examples

``` r
if (FALSE) { # \dontrun{

plots  <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
georef <- saywa_georef(plots, lon = -77.8712, lat = -6.2318, angulo = 20)

mapa <- saywa_map(georef, author = "Bryan Chavez", institution = "UNTRM")
ggplot2::ggsave("mapa_ubicacion.png", mapa, width = 42, height = 29.7,
                units = "cm", dpi = 300)

} # }
```
