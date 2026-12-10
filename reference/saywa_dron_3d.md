# Interactive 3D view of the point cloud

Opens the normalized point cloud of the experiment in 3D (rotate and
zoom with the mouse), colored by height, with the `lidR` viewer.

## Usage

``` r
saywa_dron_3d(dron, max_puntos = 5e+05, web = FALSE)
```

## Arguments

- dron:

  Object returned by
  [`saywa_dron()`](https://bryanchavez03.github.io/saywa/reference/saywa_dron.md)
  from a point cloud.

- max_puntos:

  Numeric scalar. Points drawn at most; the cloud is thinned at random
  above this number (default = 500 000).

- web:

  Logical. When `TRUE`, return an `rglwidget` for web pages and Shiny
  instead of opening a window.

## Value

Invisibly, the drawn `LAS`, or an `rglwidget` when `web = TRUE`.
