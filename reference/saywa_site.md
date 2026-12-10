# Altitud y clima del sitio del ensayo

Consulta dos servicios abiertos, sin clave: la altitud en el punto con
el modelo Copernicus DEM de Open-Meteo (si no responde, los AWS Terrain
Tiles del paquete elevatr) y el clima mensual promedio con NASA POWER
(paquete nasapower). Sirve para describir el área de estudio en la
tesis.

## Usage

``` r
saywa_site(lon, lat, z = 12)
```

## Arguments

- lon, lat:

  Coordenadas del ensayo en grados decimales (WGS84).

- z:

  Nivel de zoom del modelo de elevación de respaldo (AWS). 12 equivale a
  unos 30 m por píxel en la zona andina.

## Value

Una lista con `altitud` (m s.n.m.) y `clima`, un data.frame con una fila
por mes: `mes`, `tmax`, `tmin`, `tmed` (°C) y `pp` (mm/mes). Si un
servicio no responde, su parte es `NA` o `NULL` y se emite un aviso.

## Examples

``` r
if (FALSE) { # \dontrun{
sitio <- saywa_site(lon = -77.8712, lat = -6.2318)
sitio$altitud
saywa_climate_plot(sitio$clima)
} # }
```
