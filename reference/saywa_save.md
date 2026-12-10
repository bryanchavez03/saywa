# Guardar la lámina en PNG o PDF, en A3 o A4

La lámina de
[`saywa_map()`](https://bryanchavez03.github.io/saywa/reference/saywa_map.md)
está diseñada para A3 apaisado (42 x 29.7 cm). En A4 se entrega como una
reducción de esa misma lámina, igual que una fotocopia reducida: todo
queda en su lugar y el texto sale un 30 % más pequeño.

## Usage

``` r
saywa_save(plot, file, paper = c("A3", "A4"), dpi = 300)
```

## Arguments

- plot:

  Lámina devuelta por
  [`saywa_map()`](https://bryanchavez03.github.io/saywa/reference/saywa_map.md).
  En SVG (y en PDF A3) la lámina es vectorial y los textos siguen siendo
  texto: se abre en Inkscape (gratis), Illustrator, CorelDRAW o
  PowerPoint (Insertar \> Imagen \> "Convertir en forma") para mover
  recuadros, cambiar textos, colores o agregar logos.

- file:

  Ruta del archivo; la extensión (`.png`, `.pdf` o `.svg`) decide el
  formato.

- paper:

  `"A3"` o `"A4"`.

- dpi:

  Resolución del PNG.

## Value

La ruta del archivo, de forma invisible.

## Details

En PDF se prueba primero el dispositivo cairo y, si no carga (en macOS
necesita XQuartz), el dispositivo Quartz del sistema.
