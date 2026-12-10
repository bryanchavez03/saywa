# Canopy metrics of each plot

Summarizes the canopy height model inside each plot. The result has the
`plots` column, so it can be joined to the field book of tarpuy and
analyzed with yupana.

## Usage

``` r
saywa_dron_metrics(dron, min_altura = 0.05, borde = 0.25)
```

## Arguments

- dron:

  Object returned by
  [`saywa_dron()`](https://bryanchavez03.github.io/saywa/reference/saywa_dron.md).

- min_altura:

  Numeric scalar. Height (m) above which a cell counts as covered by
  plants (default = 0.05).

- borde:

  Numeric scalar. Meters removed from the border of each plot to avoid
  the effect of the neighbor plots (default = 0.25).

## Value

A data frame with one row per plot: `plots`, `altura_media`,
`altura_p95`, `altura_max`, `cobertura` (percent) and `n` (cells).
