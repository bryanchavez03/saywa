# Map of canopy height of the experiment

Figure of the canopy height model with the plots on top, ready for a
thesis or an article.

## Usage

``` r
saywa_dron_plot(
  dron,
  label = "plots",
  title = "Altura del dosel",
  font = "sans"
)
```

## Arguments

- dron:

  Object returned by
  [`saywa_dron()`](https://bryanchavez03.github.io/saywa/reference/saywa_dron.md).

- label:

  Column of the plots used as label (default = `"plots"`).

- title:

  Character scalar. Title of the figure.

- font:

  Character scalar. Font family (default = `"sans"`).

## Value

A `ggplot` object.
