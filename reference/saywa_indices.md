# Índices espectrales disponibles

Índices que saywa calcula con imágenes reales: los de Sentinel-2 (10 a
20 m, la escena más reciente con pocas nubes, servicio Sentinel-2 Views
de Esri) y el VHI de sequía de NOAA (4 km, semanal). Cada uno trae su
fórmula, sus clases de interpretación y su fuente, para citarlos en la
tesis.

## Usage

``` r
saywa_indices()
```

## Value

Lista con un elemento por índice.

## Details

- `ndvi`: vigor de la vegetación, (B8 - B4) / (B8 + B4).

- `ndre`: clorofila y nitrógeno del cultivo (borde rojo), (B8A - B5) /
  (B8A + B5); se satura menos que el NDVI en cultivos densos.

- `ndmi`: humedad de la vegetación (estrés hídrico), (B8 - B11) / (B8 +
  B11).

- `ndwi`: agua y encharcamiento (McFeeters), (B3 - B8) / (B3 + B8).

- `vhi`: índice de salud de la vegetación (Kogan), combina la condición
  del NDVI y de la temperatura frente a su historia: menos de 40 es
  sequía.
