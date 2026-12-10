# Croquis de laboratorio, invernadero o vivero

Ubica cada unidad experimental del libro de campo (el mismo de tarpuy)
en una mesa, estante o cama, en centímetros. No usa GPS ni imagen
satelital: sirve para macetas en invernadero, placas Petri en incubadora
y bandejas de germinación.

## Usage

``` r
saywa_lab(
  data,
  unidad = c("maceta", "placa", "bandeja"),
  ancho = NULL,
  largo = NULL,
  separacion = NULL,
  bloque = NULL
)
```

## Arguments

- data:

  Libro de campo con columnas `rows` y `cols`.

- unidad:

  `"maceta"`, `"placa"` o `"bandeja"`.

- ancho:

  Diámetro (maceta, placa) o ancho (bandeja), en cm.

- largo:

  Largo de la bandeja, en cm. Se ignora en macetas y placas.

- separacion:

  Espacio entre unidades, en cm.

- bloque:

  Nombre de la columna de bloque o repetición (por ejemplo `"block"`),
  para dibujar cada bloque como una mesa o repisa. `NULL` para no
  separar.

## Value

Un objeto `sf` en centímetros (sin sistema de coordenadas) con las
columnas del libro de campo más `x_cm` y `y_cm`, el centro de cada
unidad medido desde la esquina de la unidad 1.

## Details

La conexión con el ecosistema es el libro de campo: las columnas `plots`
y `qrcode` son las mismas que huito imprime en las etiquetas, así que
cada etiqueta coincide con una posición del croquis.

## Examples

``` r
lab <- saywa_lab(fieldbook_demo, unidad = "maceta", bloque = "block")
head(sf::st_drop_geometry(lab))
#>           qrcode plots ntreat tratamiento sort block rows cols design x_cm y_cm
#> 1 inkaverse_1001  1001      5          T5    1     1    1    1   rcbd   10   10
#> 2 inkaverse_1002  1002      2          T2    2     1    1    2   rcbd   40   10
#> 3 inkaverse_1003  1003      1          T1    3     1    1    3   rcbd   70   10
#> 4 inkaverse_1004  1004      4          T4    4     1    1    4   rcbd  100   10
#> 5 inkaverse_1005  1005      3          T3    5     1    1    5   rcbd  130   10
#> 6 inkaverse_2001  2001      2          T2    1     2    2    1   rcbd   10   60
```
