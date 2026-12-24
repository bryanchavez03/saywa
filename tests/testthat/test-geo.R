# errores de geomatica que no se ven en el dibujo
cuad <- function(x, y, w, h, crs = 32718) sf::st_sfc(sf::st_polygon(list(rbind(c(x, y), c(x + w, y), c(x + w, y + h), c(x, y + h), c(x, y)))), crs = crs)

test_that("una escena de la zona UTM vecina no corre el indice", {
  skip_if_not_installed("terra")
  c0 <- round(sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(182376, 9308812)), crs = 32718), 32717)), -1)
  s <- terra::rast(xmin = c0[1] - 500, xmax = c0[1] + 500, ymin = c0[2] - 500, ymax = c0[2] + 500, resolution = 10, crs = "EPSG:32717")
  f <- tempfile(fileext = ".tif"); terra::writeRaster(terra::init(s, "x") - 840000, f, datatype = "FLT4S")
  g <- terra::rast(xmin = 182250, xmax = 182500, ymin = 9308700, ymax = 9308950, resolution = 10, crs = "EPSG:32718")
  v <- terra::values(saywa:::saywa_s2_leer(f, g), mat = FALSE) + 840000
  xy <- sf::st_as_sf(as.data.frame(terra::xyFromCell(g, seq_len(terra::ncell(g)))), coords = 1:2, crs = 32718)
  expect_lt(max(abs(v - sf::st_coordinates(sf::st_transform(xy, 32717))[, 1])), 0.2)
  # en la misma zona las celdas se usan tal cual
  z <- terra::rast(g, vals = runif(terra::ncell(g))); f2 <- tempfile(fileext = ".tif"); terra::writeRaster(z, f2, datatype = "FLT8S")
  expect_equal(terra::values(saywa:::saywa_s2_leer(f2, g), mat = FALSE), terra::values(z, mat = FALSE), tolerance = 1e-6)
})

test_that("si a la imagen le falta medio terreno, no se le inventan hectareas", {
  skip_if_not_installed("terra")
  p <- cuad(393000, 8966000, 200, 100)
  r <- terra::rast(xmin = 392940, xmax = 393260, ymin = 8965940, ymax = 8966160, resolution = 10, crs = "EPSG:32718")
  x <- terra::init(r, "x"); v <- terra::ifel(x > 393100, NA, 0.3 + (x - 392940) / 1000)
  expect_warning(k <- saywa:::saywa_plano_indice(p, "ndvi", 0.1, 30, area_ha = 2, clases = "continuo", hecho = list(ndvi = v, fecha = Sys.Date(), nubes = 0)), "50 %")
  expect_equal(sum(k$zonas$ha), 1, tolerance = 0.03)
  local_mocked_bindings(saywa_ndvi_dia = function(...) terra::wrap(v), .package = "saywa")
  a <- saywa:::saywa_fechas_indice(p, "2026-10-10", list())
  expect_equal(a[[1]]$cubre, 0.5, tolerance = 0.03)
  # area sobre el elipsoide, la misma del plano
  expect_equal(attr(a, "ha"), saywa:::saywa_parcela(p)$area_ha, tolerance = 1e-4)
})

test_that("una parcela a medias en el vuelo se avisa", {
  skip_if_not_installed("terra")
  f <- tempfile(fileext = ".tif"); r <- terra::rast(xmin = 393000, xmax = 393100, ymin = 8966000, ymax = 8966100, resolution = 0.5, crs = "EPSG:32718", nlyrs = 4)
  r <- c(terra::init(r[[1]], 0.1), terra::init(r[[1]], runif), terra::init(r[[1]], 0.3), terra::init(r[[1]], 0.6)); names(r) <- c("G_560", "R_650", "RE_730", "NIR_860"); terra::writeRaster(r, f)
  p <- sf::st_sf(plots = c(101, 102), geometry = c(cuad(393020, 8966020, 10, 10), cuad(393095, 8966020, 10, 10)))
  x <- saywa_dron_indice(p, f, "ndvi")
  expect_warning(saywa_dron_indice_parcelas(x), "102")
})
