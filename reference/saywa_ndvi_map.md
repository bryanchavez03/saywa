# Map sheet of NDVI

Sheet with the NDVI of
[`saywa_ndvi()`](https://bryanchavez03.github.io/saywa/reference/saywa_ndvi.md)
in five classes, the plots on top, the share of each class, the scene
date and the source, ready for a thesis (save it with
[`saywa_save()`](https://bryanchavez03.github.io/saywa/reference/saywa_save.md)
in A3 or A4).

## Usage

``` r
saywa_ndvi_map(
  x,
  title = NULL,
  project = NULL,
  author = NULL,
  advisor = NULL,
  institution = NULL,
  suave = FALSE,
  imagen = TRUE,
  opacidad = 0.85,
  style = saywa_style()
)
```

## Arguments

- x:

  Object returned by
  [`saywa_ndvi()`](https://bryanchavez03.github.io/saywa/reference/saywa_ndvi.md).

- title, project, author, advisor, institution:

  Character scalars. Texts of the sheet (optional). `title = NULL` uses
  "Índice de vegetación (NDVI) del área de estudio".

- suave:

  Logical. Bilinear resampling of the pixels before classing (default =
  `FALSE`: each Sentinel-2 pixel in the colour of its class, as ArcGIS
  shows a classified index).

- imagen:

  Logical. High resolution Esri imagery under the index (default =
  `TRUE`; needs `maptiles` and internet).

- opacidad:

  Numeric scalar. Opacity of the index over the imagery (default =
  0.85).

- style:

  Output of
  [`saywa_style()`](https://bryanchavez03.github.io/saywa/reference/saywa_style.md).

## Value

A `ggplot` object.
