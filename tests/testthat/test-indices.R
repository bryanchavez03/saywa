test_that("saywa_indices describe each index", {
  idx <- saywa_indices()
  expect_true(all(c("ndvi", "ndre", "ndmi", "ndwi", "vhi") %in% names(idx)))
  for(i in idx) {
    expect_true(all(c("sigla", "formula", "clases", "fuente") %in% names(i)))
    # classes are ordered and cover the range of the index
    expect_true(all(diff(i$clases$desde) > 0))
    expect_equal(i$clases$hasta[nrow(i$clases)], i$rango[2])
  }
})

test_that("saywa_koppen classifies desert coast and rainforest", {
  costa <- data.frame(tmed = c(21, 21.6, 21.4, 19.5, 18.2, 17, 16.6, 16.8, 16.9, 17.6, 18.3, 19.5),
                      pp = c(26, 39, 16, 3, 1, 1, 2, 1, 1, 1, 1, 6))
  selva <- data.frame(tmed = c(26.5, 26.5, 26.5, 26.2, 25.5, 24.8, 24.5, 25.5, 26.5, 27, 26.8, 26.5),
                      pp = c(220, 240, 250, 190, 120, 70, 60, 80, 120, 180, 200, 210))
  expect_equal(saywa_koppen(costa, lat = -16.6)$codigo, "BWh")
  expect_equal(saywa_koppen(selva, lat = -8.6)$codigo, "Af")
})

test_that("the index of the field uses the corrected image and its own offset", {
  skip_if_not_installed("terra"); skip_if_not_installed("curl"); skip_if_not_installed("jsonlite")
  dir <- tempfile("s2_"); dir.create(dir)
  g <- terra::rast(xmin = 390000, xmax = 396000, ymin = 8963000, ymax = 8969000, resolution = 10, crs = "EPSG:32718")
  hacer <- function(n, v, suma, res = 10) {
    r <- if(res == 20) terra::aggregate(g, 2) else g
    terra::values(r) <- v * 10000 + suma
    f <- file.path(dir, paste0(n, suma, ".tif")); terra::writeRaster(r, f, datatype = "INT2U"); list(href = f)
  }
  item <- function(fecha, suma, aplicado, nubes = 3) list(id = paste0("S2_", fecha),
    properties = list(datetime = paste0(fecha, "T15:00:00Z"), "eo:cloud_cover" = nubes,
                      "earthsearch:boa_offset_applied" = aplicado, "s2:processing_baseline" = "05.13"),
    assets = list(red = hacer("red", 0.04, suma), nir = hacer("nir", 0.36, suma), green = hacer("green", 0.06, suma),
                  blue = hacer("blue", 0.02, suma), nir08 = hacer("nir08", 0.36, suma, 20),
                  rededge1 = hacer("re", 0.12, suma, 20), swir16 = hacer("swir", 0.18, suma, 20)))
  p <- sf::st_sf(plots = 1, geometry = sf::st_sfc(sf::st_polygon(list(rbind(
    c(393000, 8966000), c(393200, 8966000), c(393200, 8966150), c(393000, 8966150), c(393000, 8966000)))), crs = 32718))
  # already taken off, and still in the numbers: the same answer
  for(it in list(item("2026-11-10", 0, TRUE), item("2026-11-10", 1000, FALSE))) {
    local_mocked_bindings(saywa_stac_buscar = function(...) list(it))
    x <- saywa_ndvi(p, radio = 50)
    expect_equal(x$nivel, "L2A"); expect_equal(x$fecha, as.Date("2026-11-10"))
    expect_equal(unique(round(terra::values(x$ndvi)[, 1], 3)), 0.8)
    m <- function(i) round(mean(terra::values(saywa_ndvi(p, radio = 50, indice = i)$ndvi)), 3)
    expect_equal(m("ndre"), 0.5); expect_equal(m("ndmi"), 0.333)
    expect_equal(m("savi"), round(1.5 * 0.32 / 0.9, 3))
    expect_equal(m("evi"), round(2.5 * 0.32 / (0.36 + 0.24 - 0.15 + 1), 3))
    expect_equal(m("gndvi"), round(0.3 / 0.42, 3)); expect_equal(m("ndwi"), round(-0.3 / 0.42, 3))
  }
  local_mocked_bindings(saywa_stac_buscar = function(...) list())
  expect_error(saywa_ndvi(p, radio = 50), "No hay escenas")
})

test_that("a hazy date is not taken as clear", {
  skip_if_not_installed("terra"); skip_if_not_installed("curl"); skip_if_not_installed("jsonlite")
  dir <- tempfile("scl_"); dir.create(dir)
  g <- terra::rast(xmin = 390000, xmax = 396000, ymin = 8963000, ymax = 8969000, resolution = 20, crs = "EPSG:32718")
  tif <- function(v, n) { f <- file.path(dir, paste0(n, ".tif")); terra::writeRaster(terra::init(g, v), f, datatype = "INT2U"); list(href = f) }
  item <- function(dias, clase, azul, n) list(properties = list(datetime = paste0(Sys.Date() - dias, "T15:00:00Z"),
      "eo:cloud_cover" = 40, "earthsearch:boa_offset_applied" = TRUE),
    assets = list(scl = tif(clase, paste0("s", n)), blue = tif(azul, paste0("b", n))))
  # not classified; vegetation with haze; clear; bright bare soil
  it <- list(item(3, 7, 1755, 1), item(5, 4, 1300, 2), item(8, 4, 462, 3), item(11, 5, 1500, 4))
  local_mocked_bindings(saywa_stac_buscar = function(...) it)
  p <- sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(rbind(c(393000, 8966000), c(393200, 8966000),
    c(393200, 8966150), c(393000, 8966150), c(393000, 8966000)))), crs = 32718))
  x <- saywa_s2_fechas(p, todas = TRUE)
  expect_equal(x$despejada, c(FALSE, FALSE, TRUE, TRUE)); expect_equal(x$azul, c(NA, 0.13, 0.046, NA))
  y <- saywa_s2_fechas(p)
  expect_equal(y$fecha[y$despejada], Sys.Date() - 8)
})
