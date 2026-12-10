# Gráfico del clima de la campaña (figura para tesis)

Figura de varios paneles con el formato de un artículo científico,
pensada para el ancho de una página A4 (16 cm): (a) temperatura diaria
(rango, media y temperatura base), (b) precipitación y
evapotranspiración de referencia (ET0) diarias, (c) balance hídrico
acumulado (lluvia frente a ET0; el área naranja es el déficit que tuvo
que cubrir el riego) y (d) grados-día acumulados. El eje X marca la
fecha y los días después de la siembra (dds).

## Usage

``` r
saywa_clima_plot(x, font = "sans", resumen = TRUE)
```

## Arguments

- x:

  Objeto de
  [`saywa_clima()`](https://bryanchavez03.github.io/saywa/reference/saywa_clima.md)
  con campaña (`siembra` indicada).

- font:

  Fuente.

- resumen:

  Lógico. Línea con el resumen de la campaña arriba de la figura
  (`TRUE`). Usa `FALSE` si el título va en el texto de la tesis.

## Value

Un objeto ggplot (cowplot). Guárdalo a 16 x 20 cm, por ejemplo
`ggplot2::ggsave("clima.png", p, width = 16, height = 20, units = "cm", dpi = 600)`.
