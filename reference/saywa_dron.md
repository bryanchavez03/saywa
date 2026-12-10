# Canopy height of the experiment from drone or LiDAR data

Builds the canopy height model (CHM, height of the plants above the
ground) of the experiment from a point cloud (`.las`/`.laz`, LiDAR or
drone photogrammetry such as WebODM, Pix4D or Agisoft) or from a pair of
rasters exported by the photogrammetry software: the surface model (DSM)
and the terrain model (DTM).

## Usage

``` r
saywa_dron(georef, nube = NULL, dsm = NULL, dtm = NULL, res = 0.1, buffer = 3)
```

## Arguments

- georef:

  `sf` object returned by
  [`saywa_georef()`](https://bryanchavez03.github.io/saywa/reference/saywa_georef.md).

- nube:

  Character scalar. Path to a `.las` or `.laz` point cloud.

- dsm, dtm:

  Character scalars or `SpatRaster`. Surface and terrain models
  (GeoTIFF). Used when `nube` is `NULL`.

- res:

  Numeric scalar. Cell size of the CHM in meters (default = 0.10).

- buffer:

  Numeric scalar. Meters read around the experiment (default = 3).

## Value

A list of class `saywa_dron` with `chm` (`SpatRaster`, meters), `nube`
(normalized `LAS` or `NULL`), `georef` (plots in the CRS of the data)
and `fuente`.

## Details

With a point cloud, the ground is classified when the file has no ground
points (cloth simulation with `RCSF`, or progressive morphological
filter), heights are normalized against the ground (TIN) and the canopy
is rasterized with the highest point of each cell. Only the area of the
experiment (plus `buffer` meters) is read, so large flights stay
manageable.

## Examples

``` r
if (FALSE) { # \dontrun{

plots  <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
georef <- saywa_georef(plots, lon = -77.8712, lat = -6.2318)

dron <- saywa_dron(georef, nube = "odm_georeferenced_model.laz")
# or from the WebODM rasters
dron <- saywa_dron(georef, dsm = "dsm.tif", dtm = "dtm.tif")

saywa_dron_metrics(dron)
saywa_dron_plot(dron)
saywa_dron_3d(dron)

} # }
```
