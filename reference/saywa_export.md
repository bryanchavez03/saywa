# Export georeferenced plots

Save the plots created by
[`saywa_georef()`](https://bryanchavez03.github.io/saywa/reference/saywa_georef.md)
in formats used in the field and in GIS software.

## Usage

``` r
saywa_export(
  georef,
  file,
  format = c("kml", "gpx", "shp", "geojson"),
  label = "plots",
  info = NULL,
  fill = info,
  palette = c("#86CD80", "#F4CB8C", "#F3BB00", "#0198CD", "#FE6673")
)
```

## Arguments

- georef:

  `sf` object returned by
  [`saywa_georef()`](https://bryanchavez03.github.io/saywa/reference/saywa_georef.md).

- file:

  Character scalar. Output file path. The extension is added
  automatically when it is missing.

- format:

  Character scalar. One of `"kml"` (Google Earth and mobile apps),
  `"gpx"` (GPS: one waypoint at the center of each plot), `"shp"` (QGIS
  / ArcGIS) or `"geojson"` (web maps).

- label:

  Character scalar. Column used as the plot name (default = `"plots"`).

- info:

  Character scalar. Column used as the plot description, for example the
  treatment. When `NULL` no description is added.

- fill:

  Character scalar. Column used to color the plots in the KML file, for
  example the treatment. Colors follow the TARPUY palette. When `NULL`
  the plots are drawn with a red border only.

- palette:

  Character vector. Colors of the `fill` levels (default = TARPUY
  palette), the same used by
  [`saywa_style()`](https://bryanchavez03.github.io/saywa/reference/saywa_style.md).

## Value

The output file path, invisibly.

## Examples

``` r
if (FALSE) { # \dontrun{

plots  <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
georef <- saywa_georef(plots, lon = -77.8712, lat = -6.2318, angulo = 20)

saywa_export(georef, "ensayo", format = "kml", info = "tratamiento",
             fill = "tratamiento")
saywa_export(georef, "ensayo", format = "gpx", info = "tratamiento")

} # }
```
