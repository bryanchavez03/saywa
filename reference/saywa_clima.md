# Clima del ensayo: tiempo actual, pronóstico y campaña (Open-Meteo)

Consulta Open-Meteo (gratis, sin clave) en la ubicación del ensayo: el
tiempo de ahora, el pronóstico de los próximos días y el clima diario de
toda la campaña (de la siembra a la cosecha, o hasta hoy), con los
grados-día acumulados.

## Usage

``` r
saywa_clima(lat, lon, siembra = NULL, cosecha = NULL, tbase = 10, dias = 7)
```

## Arguments

- lat, lon:

  Coordenadas del ensayo (grados decimales).

- siembra:

  Fecha de siembra (`Date` o texto "AAAA-MM-DD"). `NULL` para consultar
  solo el tiempo actual y el pronóstico.

- cosecha:

  Fecha de cosecha. `NULL` o futura: hasta hoy.

- tbase:

  Temperatura base del cultivo para los grados-día, en °C (10 para arroz
  y maíz, 5 para papa y trigo).

- dias:

  Días de pronóstico (1 a 16).

## Value

Una lista de clase `saywa_clima` con `actual` (una fila), `pronostico` y
`campania` (tablas diarias), y `lugar`.

## Details

Los datos vienen de modelos meteorológicos (pronóstico de 1 a 11 km y
reanálisis ERA5 para el histórico), no de una estación. El histórico
llega con unos 5 días de retraso; los últimos días se completan con el
modelo de pronóstico.

## Examples

``` r
if (FALSE) { # \dontrun{
cl <- saywa_clima(-16.5919, -72.7164, siembra = "2026-09-15")
cl$actual
saywa_clima_plot(cl)
} # }
```
