# NDVI of the trial area from Sentinel-2

Downloads the normalized difference vegetation index (NDVI) of the area
around the experiment from the most recent Sentinel-2 scene with few
clouds, through the public Esri "Sentinel-2 Views" image service (ESA
Copernicus data, 10 m pixels, images of the last 14 months). The scene
date and its cloud cover are kept, so they can be cited.

## Usage

``` r
saywa_ndvi(georef, radio = 300, nubes = 0.1, indice = "ndvi")
```

## Arguments

- georef:

  `sf` object returned by
  [`saywa_georef()`](https://bryanchavez03.github.io/saywa/reference/saywa_georef.md).

- radio:

  Numeric scalar. Meters shown around the experiment (default = 300).

- nubes:

  Numeric scalar. Maximum cloud cover of the scene, from 0 to 1 (default
  = 0.1).

- indice:

  Character. Sentinel-2 index: `"ndvi"` (default), `"ndre"`
  (chlorophyll), `"ndmi"` (vegetation moisture) or `"ndwi"` (water). See
  [`saywa_indices()`](https://bryanchavez03.github.io/saywa/reference/saywa_indices.md).

## Value

A list of class `saywa_ndvi` with `ndvi` (`SpatRaster`, UTM), `fecha`
(`Date`), `nubes` (cloud cover, 0 to 1), `escena` (id) and `georef` (the
plots in UTM).

## Details

Sentinel-2 pixels are 10 x 10 m: plots smaller than that are not
resolved. The index shows the vigour of the field and its surroundings,
not of each plot; use drone images for plot-level NDVI.
