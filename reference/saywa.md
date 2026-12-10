# Saywa app

Open the SAYWA web application: load a fieldbook (TARPUY, Excel or
Google Sheets), place the experiment on the satellite image, edit the
location map sheet (texts, colors, basemap) and download the files for
the field.

## Usage

``` r
saywa(port = 1231, launch.browser = TRUE)
```

## Arguments

- port:

  Numeric scalar. Port used by the app (default = 1231, so it can run
  together with TARPUY, which uses 1221).

- launch.browser:

  Logical. Open the app in the web browser (default = `TRUE`).

## Value

Runs the Shiny application.

## Examples

``` r
if (FALSE) { # \dontrun{

saywa()

} # }
```
