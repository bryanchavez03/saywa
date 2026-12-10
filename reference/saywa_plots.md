# Experimental plots in real dimensions

Convert the fieldbook layout (`rows` and `cols`) into polygons in
meters. The upper-left corner of the plot in row 1 and column 1 is the
origin `(0, 0)`. Columns grow to the right (x) and rows grow downwards
(negative y), the same orientation used by the TARPUY sketch.

## Usage

``` r
saywa_plots(data, ancho, largo, calle = 0)
```

## Arguments

- data:

  Fieldbook data frame with `rows` and `cols` columns.

- ancho:

  Numeric scalar. Plot width in meters (x direction).

- largo:

  Numeric scalar. Plot length in meters (y direction).

- calle:

  Numeric scalar. Space between plots in meters (default = 0).

## Value

An `sf` object with one polygon per plot and all fieldbook columns.

## Examples

``` r

plots <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
plot(sf::st_geometry(plots))

```
