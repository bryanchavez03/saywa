# Climograma del sitio (Walter-Lieth)

Climograma en la escala de Walter y Lieth, la usada en tesis y estudios
de suelos: 10 °C de temperatura equivalen a 20 mm de precipitación (P =
2T), así que un mes es seco cuando su barra queda por debajo de la línea
de temperatura media; esos meses se pintan en naranja. Sobre 100 mm la
escala de lluvia se comprime (1:10), como en el diagrama original, para
que los meses muy lluviosos de la selva no aplasten el resto. La banda
gris va de la mínima a la máxima media mensual.

## Usage

``` r
saywa_climate_plot(clima, font = "Arial", altitud = NA)
```

## Arguments

- clima:

  data.frame devuelto en `saywa_site()$clima`.

- font:

  Fuente del gráfico.

- altitud:

  Altitud del ensayo (m s.n.m.), para el subtítulo y el aviso de
  representatividad. Opcional.

## Value

Un objeto ggplot.
