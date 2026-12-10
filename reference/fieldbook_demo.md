# Demo fieldbook

Randomized complete block design (RCBD) with five treatments and three
blocks, created with
[`inti::design_repblock()`](https://inkaverse.com/reference/design_repblock.html),
the same function used by TARPUY.

## Usage

``` r
fieldbook_demo
```

## Format

A data frame with 15 rows and 9 columns:

- qrcode:

  Plot code.

- plots:

  Plot number.

- ntreat:

  Treatment number.

- tratamiento:

  Treatment (T1 to T5).

- sort:

  Order inside the block.

- block:

  Block.

- rows:

  Physical row in the field.

- cols:

  Physical column in the field.

- design:

  Experimental design.

## Source

Generated in `data-raw/fieldbook_demo.R`.
