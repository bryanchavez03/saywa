# Style of saywa maps

Colors and font used by
[`saywa_map()`](https://bryanchavez03.github.io/saywa/reference/saywa_map.md).
Change any of them to adapt the sheet to your institution; the
geographic content is not affected.

## Usage

``` r
saywa_style(
  font = "Arial",
  accent = "#C0392B",
  palette = c("#86CD80", "#F4CB8C", "#F3BB00", "#0198CD", "#FE6673"),
  site = "#FE6673",
  focus = "#F3BB00",
  arrow = "#325d88",
  river = "#3B8BD0",
  roads = c(nacional = "#E4572E", departamental = "#F2C14E", vecinal = "grey35")
)
```

## Arguments

- font:

  Character scalar. Font family (default = `"Arial"`, the font used by
  ArcGIS). Falls back to `"sans"` when it is not installed.

- accent:

  Character scalar. Color of titles and highlights (default red, as in
  professional map sheets).

- palette:

  Character vector. Colors of the treatments in the experimental layout
  (default = TARPUY palette).

- site:

  Character scalar. Color of the study area point.

- focus:

  Character scalar. Color of the highlighted unit in the secondary maps.

- arrow:

  Character scalar. Color of the arrows between maps.

- river:

  Character scalar. Color of rivers and streams.

- roads:

  Named character vector with the colors of the `nacional`,
  `departamental` and `vecinal` road network.

## Value

A list used by the `style` argument of
[`saywa_map()`](https://bryanchavez03.github.io/saywa/reference/saywa_map.md).

## Examples

``` r

saywa_style(accent = "#1B5E20", palette = c("#264653", "#2A9D8F", "#E9C46A"))
#> $font
#> [1] "Arial"
#> 
#> $accent
#> [1] "#1B5E20"
#> 
#> $palette
#> [1] "#264653" "#2A9D8F" "#E9C46A"
#> 
#> $site
#> [1] "#FE6673"
#> 
#> $focus
#> [1] "#F3BB00"
#> 
#> $arrow
#> [1] "#325d88"
#> 
#> $river
#> [1] "#3B8BD0"
#> 
#> $roads
#>      nacional departamental       vecinal 
#>     "#E4572E"     "#F2C14E"      "grey35" 
#> 
```
