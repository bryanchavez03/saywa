# Georeference experimental plots

Rotate and place the plots created by
[`saywa_plots()`](https://bryanchavez03.github.io/saywa/reference/saywa_plots.md)
on the real world. The origin `(0, 0)`, the upper-left corner of the
plot in row 1 and column 1, is placed on the GPS point (`lon`, `lat`).
The layout is rotated clockwise by `angulo` degrees: with `angulo = 0`
the columns grow to the east and the rows grow to the south.

## Usage

``` r
saywa_georef(plots, lon, lat, angulo = 0)
```

## Arguments

- plots:

  `sf` object returned by
  [`saywa_plots()`](https://bryanchavez03.github.io/saywa/reference/saywa_plots.md).

- lon:

  Numeric scalar. Longitude of the origin corner (decimal degrees).

- lat:

  Numeric scalar. Latitude of the origin corner (decimal degrees).

- angulo:

  Numeric scalar. Clockwise rotation in degrees (default = 0).

## Value

An `sf` object in WGS84 (EPSG:4326).

## Details

The calculation is done in the UTM zone of the GPS point, where units
are meters, and the result is returned in WGS84 (EPSG:4326), the system
used by GPS, Google Earth and web maps.

## Examples

``` r

plots <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
georef <- saywa_georef(plots, lon = -77.8712, lat = -6.2318, angulo = 20)
```
