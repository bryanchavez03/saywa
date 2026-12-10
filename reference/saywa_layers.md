# Capas de la lámina para editarla en QGIS o ArcGIS

Guarda en un GeoPackage (`.gpkg`) todas las capas que usó
[`saywa_map()`](https://bryanchavez03.github.io/saywa/reference/saywa_map.md):
Perú, departamento, provincia, distrito, ríos, vías, parcelas y el punto
del área de estudio. Un solo archivo que QGIS y ArcGIS Pro abren con
todas sus capas, para armar o retocar la lámina con sus propias
herramientas.

## Usage

``` r
saywa_layers(mapa, file = NULL)
```

## Arguments

- mapa:

  Lámina devuelta por
  [`saywa_map()`](https://bryanchavez03.github.io/saywa/reference/saywa_map.md).

- file:

  Ruta del `.gpkg`. `NULL` devuelve las capas.

## Value

La ruta del archivo (invisible) o una lista de objetos `sf`.

## Details

Sin `file`, devuelve la lista de capas (`sf`) para usarlas en R. Los
paneles de la lámina también se guardan por separado como `ggplot` en
`attr(mapa, "saywa_panels")` (principal, leyenda, peru, departamento,
provincia, croquis, cajetin), para cambiar uno y volver a armar la
lámina.

## Examples

``` r
if (FALSE) { # \dontrun{
mapa <- saywa_map(georef)
saywa_layers(mapa, "lamina_capas.gpkg")   # abrir en QGIS

# cambiar solo el panel principal
paneles <- attr(mapa, "saywa_panels")
paneles$principal + ggplot2::labs(title = "Distrito de Lonya Chico")
} # }
```
