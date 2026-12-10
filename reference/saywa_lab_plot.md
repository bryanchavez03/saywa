# Dibujar el croquis de laboratorio

Dibujar el croquis de laboratorio

## Usage

``` r
saywa_lab_plot(
  lab,
  fill = NULL,
  label = "plots",
  title = NULL,
  lugar = NULL,
  palette = c("#86CD80", "#F4CB8C", "#F3BB00", "#0198CD", "#FE6673"),
  font = "sans"
)
```

## Arguments

- lab:

  Objeto devuelto por
  [`saywa_lab()`](https://bryanchavez03.github.io/saywa/reference/saywa_lab.md).

- fill:

  Columna para el color (tratamiento).

- label:

  Columna para el número de cada unidad (normalmente `plots`, el mismo
  número de la etiqueta de huito).

- title:

  Título del croquis.

- lugar:

  Texto libre: mesa, invernadero, incubadora...

- palette:

  Colores para los tratamientos.

- font:

  Fuente; "sans" funciona en cualquier dispositivo. En la app se usa la
  que elijas (Arial por defecto).

## Value

Un objeto ggplot. Guárdalo con `saywa_save(..., paper = "A4")` o con
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).

## Examples

``` r
lab <- saywa_lab(fieldbook_demo, unidad = "maceta", bloque = "block")
saywa_lab_plot(lab, fill = "tratamiento", label = "plots")
```
