test_that("the NDVI by date is that of the field, oldest first, with its change", {
  skip_if_not_installed("terra"); skip_if_not_installed("curl"); skip_if_not_installed("jsonlite"); skip_if_not_installed("png")
  dir <- tempfile("fe_"); dir.create(dir)
  g <- terra::rast(xmin = 390000, xmax = 396000, ymin = 8963000, ymax = 8969000, resolution = 10, crs = "EPSG:32718")
  tif <- function(v, n) { f <- file.path(dir, paste0(n, ".tif")); terra::writeRaster(terra::init(g, v), f, datatype = "INT2U"); list(href = f) }
  item <- function(dias, nir, clase = 4) list(id = paste0("d", dias),
    properties = list(datetime = paste0(Sys.Date() - dias, "T15:00:00Z"), "eo:cloud_cover" = 5, "earthsearch:boa_offset_applied" = TRUE),
    assets = list(scl = tif(clase, paste0("s", dias)), blue = tif(300, paste0("b", dias)), red = tif(400, paste0("r", dias)), nir = tif(nir, paste0("n", dias))))
  todo <- list(item(3, 3600), item(8, 3600, 9), item(13, 1200))
  local_mocked_bindings(saywa_stac_buscar = function(q) {
    d <- substr(strsplit(q$datetime, "/")[[1]], 1, 10)
    Filter(function(i) { x <- substr(i$properties$datetime, 1, 10); x >= d[1] && x <= d[2] }, todo)
  })
  p <- sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(rbind(c(393000, 8966000), c(393200, 8966000),
    c(393200, 8966150), c(393000, 8966150), c(393000, 8966000)))), crs = 32718))
  x <- saywa_ndvi_fechas(p, separa = 5)
  # the cloudy one is left out
  expect_equal(vapply(x, `[[`, "", "fecha"), as.character(Sys.Date() - c(13, 3)))
  expect_equal(vapply(x, `[[`, 1, "media"), c(0.5, 0.8)); expect_equal(x[[2]]$cambio, 0.3)
  # dates closer than asked are one: the latest
  expect_length(saywa_ndvi_fechas(p), 1)
  e <- do.call(rbind, x[[1]]$val$esquinas); b <- sf::st_bbox(sf::st_transform(p, 4326))
  # the picture covers the field and little more (40 m around)
  expect_true(min(e[, 1]) <= b[["xmin"]] && max(e[, 2]) >= b[["ymax"]] && max(e[, 1]) - b[["xmax"]] < 0.0006)
  px <- png::readPNG(jsonlite::base64_dec(sub("^data:image/png;base64,", "", x[[2]]$val$url)))
  expect_equal(mean(px[, , 4]), 200 * 150 / (prod(dim(px)[1:2]) * (200 * 150 / sum(px[, , 4]))), tolerance = 0.01)
  # the values come back from the picture as they were, within 16 bits
  # with one step of error in each colour, as Brave does, the value is the same
  k <- function(b, e) (round(px[, , b] * 255) + e) %/% 4
  w <- (k(1, 1) * 4096 + k(2, -1) * 64 + k(3, 1)) / 262143 * 2 - 1
  expect_equal(range(w[px[, , 4] == 1]), c(0.8, 0.8), tolerance = 1e-3)
  # another index, on the same dates and without a new search
  y <- saywa_fechas_indice(attr(x, "pol"), attr(x, "fechas"), attr(x, "items"), "ndvi")
  expect_equal(vapply(y, `[[`, 1, "media"), c(0.5, 0.8))
  expect_error(saywa_ndvi_fechas(sf::st_buffer(sf::st_centroid(sf::st_geometry(p)), 5)), "p.xeles")
})

test_that("zones are against the median of the field, and an even field has one", {
  skip_if_not_installed("terra")
  r <- terra::rast(xmin = 393000, xmax = 393200, ymin = 8966000, ymax = 8966100, resolution = 1, crs = "EPSG:32718")
  v <- terra::init(r, "x"); r <- terra::ifel(v < 393040, 0.5, terra::ifel(v > 393180, 0.9, 0.7))
  z <- saywa_zonas(r)
  expect_equal(z$mediana, 0.7, tolerance = 1e-6)
  expect_setequal(z$zonas$zona, c("Zona baja", "Zona media", "Zona alta"))
  expect_equal(z$zonas$ha[z$zonas$zona == "Zona baja"], 0.4, tolerance = 0.02)
  expect_length(z$puntos, 3)
  f <- tempfile(fileext = ".kml"); saywa_zonas_kml(z, f, "10/11/2026")
  k <- sf::st_read(f, quiet = TRUE); expect_equal(nrow(k), 6)
  expect_equal(nrow(saywa_zonas(terra::ifel(v > 0, 0.9, 0.9))$zonas), 1)
})

test_that("una fecha que no se pudo descargar se cuenta y luego se baja sola", {
  skip_if_not_installed("terra"); skip_if_not_installed("png")
  p <- sf::st_sfc(sf::st_polygon(list(rbind(c(393000, 8966000), c(393100, 8966000), c(393100, 8966100), c(393000, 8966100), c(393000, 8966000)))), crs = 32718)
  g <- terra::rast(xmin = 392970, xmax = 393130, ymin = 8965970, ymax = 8966130, resolution = 10, crs = "EPSG:32718")
  pide <- character(0); corta <- TRUE
  local_mocked_bindings(saywa_ndvi_dia = function(x, ...) {
    pide <<- c(pide, x$d); if(corta && x$d == "2026-09-15") NULL else terra::wrap(terra::init(g, 0.5))
  }, .package = "saywa")
  f <- c("2026-09-15", "2026-10-10")
  a <- saywa_fechas_indice(p, f, list())
  expect_length(a, 1); expect_equal(attr(a, "faltan"), "2026-09-15")
  corta <- FALSE; pide <- character(0)
  b <- saywa_fechas_indice(p, f, list(), bandas = attr(a, "bandas"))
  expect_length(b, 2); expect_length(attr(b, "faltan"), 0); expect_equal(pide, "2026-09-15")
})
