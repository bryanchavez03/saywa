# Stakeout table for the field

Table with the position of the four corners of each plot, measured from
the origin corner (upper-left corner of plot in row 1 and column 1). Use
it with a measuring tape: walk `base_m` meters along the baseline
(direction of the columns) and then `perp_m` meters at a right angle
(direction of the rows). This is more precise than a phone GPS, which
has an error of 3 to 5 meters.

## Usage

``` r
saywa_stakeout(plots, lon = NULL, lat = NULL, angulo = 0)
```

## Arguments

- plots:

  `sf` object returned by
  [`saywa_plots()`](https://bryanchavez03.github.io/saywa/reference/saywa_plots.md).

- lon:

  Numeric scalar. Optional longitude of the origin corner. When `lon`,
  `lat` are given, the GPS coordinates of each corner are added.

- lat:

  Numeric scalar. Optional latitude of the origin corner.

- angulo:

  Numeric scalar. Clockwise rotation in degrees (default = 0).

## Value

A data frame with one row per corner: plot, corner, distance along the
baseline (`base_m`), distance at a right angle (`perp_m`) and,
optionally, `lon` and `lat`.

## Examples

``` r

plots <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
saywa_stakeout(plots)
#>    plots   esquina base_m perp_m
#> 1   1001 1 sup-izq      0      0
#> 2   1001 2 sup-der      3      0
#> 3   1001 3 inf-der      3      4
#> 4   1001 4 inf-izq      0      4
#> 5   1002 1 sup-izq      4      0
#> 6   1002 2 sup-der      7      0
#> 7   1002 3 inf-der      7      4
#> 8   1002 4 inf-izq      4      4
#> 9   1003 1 sup-izq      8      0
#> 10  1003 2 sup-der     11      0
#> 11  1003 3 inf-der     11      4
#> 12  1003 4 inf-izq      8      4
#> 13  1004 1 sup-izq     12      0
#> 14  1004 2 sup-der     15      0
#> 15  1004 3 inf-der     15      4
#> 16  1004 4 inf-izq     12      4
#> 17  1005 1 sup-izq     16      0
#> 18  1005 2 sup-der     19      0
#> 19  1005 3 inf-der     19      4
#> 20  1005 4 inf-izq     16      4
#> 21  2001 1 sup-izq      0      5
#> 22  2001 2 sup-der      3      5
#> 23  2001 3 inf-der      3      9
#> 24  2001 4 inf-izq      0      9
#> 25  2002 1 sup-izq      4      5
#> 26  2002 2 sup-der      7      5
#> 27  2002 3 inf-der      7      9
#> 28  2002 4 inf-izq      4      9
#> 29  2003 1 sup-izq      8      5
#> 30  2003 2 sup-der     11      5
#> 31  2003 3 inf-der     11      9
#> 32  2003 4 inf-izq      8      9
#> 33  2004 1 sup-izq     12      5
#> 34  2004 2 sup-der     15      5
#> 35  2004 3 inf-der     15      9
#> 36  2004 4 inf-izq     12      9
#> 37  2005 1 sup-izq     16      5
#> 38  2005 2 sup-der     19      5
#> 39  2005 3 inf-der     19      9
#> 40  2005 4 inf-izq     16      9
#> 41  3001 1 sup-izq      0     10
#> 42  3001 2 sup-der      3     10
#> 43  3001 3 inf-der      3     14
#> 44  3001 4 inf-izq      0     14
#> 45  3002 1 sup-izq      4     10
#> 46  3002 2 sup-der      7     10
#> 47  3002 3 inf-der      7     14
#> 48  3002 4 inf-izq      4     14
#> 49  3003 1 sup-izq      8     10
#> 50  3003 2 sup-der     11     10
#> 51  3003 3 inf-der     11     14
#> 52  3003 4 inf-izq      8     14
#> 53  3004 1 sup-izq     12     10
#> 54  3004 2 sup-der     15     10
#> 55  3004 3 inf-der     15     14
#> 56  3004 4 inf-izq     12     14
#> 57  3005 1 sup-izq     16     10
#> 58  3005 2 sup-der     19     10
#> 59  3005 3 inf-der     19     14
#> 60  3005 4 inf-izq     16     14
```
