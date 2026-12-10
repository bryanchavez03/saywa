# Changelog

## saywa 0.2.2

### Lámina de ubicación (estilo ArcGIS)

- Mapa del Perú con departamentos, países vecinos y océano; departamento
  y provincia con sus límites y nombres.
- Fondo `"altitud"`: elevación con colores y sombreado dentro del
  distrito.
- Foto del ensayo pegada en el mapa principal (`foto`, `foto_pos`).
- Nombres de distrito, provincia y departamento editables.
- Descarga editable: SVG (Inkscape, Illustrator) y capas en GeoPackage
  ([`saywa_layers()`](https://bryanchavez03.github.io/saywa/reference/saywa_layers.md));
  cada panel queda como `ggplot` en `attr(mapa, "saywa_panels")`.

### Índices satelitales

- [`saywa_indices()`](https://bryanchavez03.github.io/saywa/reference/saywa_indices.md):
  NDVI, NDRE, NDMI y NDWI de Sentinel-2 y VHI de NOAA.
- [`saywa_ndvi()`](https://bryanchavez03.github.io/saywa/reference/saywa_ndvi.md)
  acepta `indice`; la lámina muestra los píxeles clasificados.

### Clima

- Climograma de Walter-Lieth y clasificación de Köppen
  ([`saywa_koppen()`](https://bryanchavez03.github.io/saywa/reference/saywa_koppen.md)).
- Figura de clima de la campaña en cuatro paneles para tesis, con
  balance hídrico (lluvia frente a ET0) y días después de la siembra.

### App

- La lámina se genera en segundo plano (`mirai`): la app no se congela.
- La vista 3D ya no se traba al cambiar de lugar; botón “Foto” de la
  vista 3D.
