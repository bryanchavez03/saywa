# Clasificación climática de Köppen-Geiger

Clasifica el clima mensual de `saywa_site()$clima` con los criterios de
Peel, Finlayson y McMahon (2007). Sirve para la descripción del área de
estudio; el resultado es tan bueno como los datos de entrada.

## Usage

``` r
saywa_koppen(clima, lat = -10)
```

## Arguments

- clima:

  data.frame con `tmed` (°C) y `pp` (mm/mes), de enero a diciembre.

- lat:

  Latitud, para saber qué meses son verano (por defecto sur).

## Value

Lista con `codigo` (por ejemplo `"BWh"`) y `nombre`.
