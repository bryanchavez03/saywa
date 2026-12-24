test_that("el indice del distrito toma en cada punto la fecha despejada y no pinta nubes", {
  skip_if_not_installed("terra")
  dir <- tempfile(); dir.create(dir); g <- terra::rast(xmin = 180000, xmax = 184000, ymin = 9306000, ymax = 9310000, resolution = 20, crs = "EPSG:32718")
  tif <- function(r, n) { f <- file.path(dir, paste0(n, ".tif")); terra::writeRaster(r, f, datatype = "INT2U", overwrite = TRUE); list(href = f) }
  x <- terra::init(g, "x"); y <- terra::init(g, "y")
  # NDVI 0.80 on the ground; a cloud (NDVI 0) at the west in the new date and at the east in the old one
  escena <- function(n, dia, nube, ndvi, neblina = NULL) {
    red <- 400; nir <- red * (1 + ndvi) / (1 - ndvi); s <- terra::ifel(nube, 9, 4)
    azul <- terra::ifel(nube, 5000, 300); if(!is.null(neblina)) azul <- terra::ifel(neblina & !nube, 1500, azul)
    list(id = n, properties = list(datetime = paste0(dia, "T15:00:00Z"), "earthsearch:boa_offset_applied" = TRUE),
         assets = list(scl = tif(s, paste0("s", n)), blue = tif(azul, paste0("b", n)), red = tif(terra::ifel(nube, 6000, red), paste0("r", n)), nir = tif(terra::ifel(nube, 6000, round(nir)), paste0("n", n))))
  }
  it <- list(escena("a", "2026-12-10", x < 181500, 0.8, y > 9309500), escena("b", "2026-11-20", x > 183000, 0.7), escena("c", "2026-10-01", x < 0, 0.2))
  e <- sf::st_as_sfc(sf::st_bbox(c(xmin = 180000, ymin = 9306000, xmax = 184000, ymax = 9310000), crs = sf::st_crs(32718)))
  k <- saywa:::saywa_s2_compuesta(e, e, "ndvi", it = it)
  p <- function(a, b) terra::extract(k$r, cbind(a, b))[1, 1]
  expect_equal(p(182500, 9307000), 0.8, tolerance = 0.01)      # clear in the latest
  expect_equal(p(180500, 9307000), 0.7, tolerance = 0.01)      # there was a cloud: the date before
  expect_equal(p(181550, 9307000), 0.7, tolerance = 0.01)      # 50 m from the cloud: not trusted
  expect_equal(p(182500, 9309800), 0.7, tolerance = 0.01)      # haze
  expect_gt(terra::global(k$r, "min", na.rm = TRUE)[1, 1], 0.15)
  expect_gt(k$lleno, 0.97); expect_equal(k$fechas[2], as.Date("2026-12-10"))
  # all with clouds: it does not invent
  expect_null(saywa:::saywa_s2_compuesta(e, e, "ndvi", it = list(escena("d", "2026-12-10", x > 0, 0.8))))
})
