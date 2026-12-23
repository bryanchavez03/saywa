# a flight with known canopy: half of the plot are plants of NDVI 0.8
vuelo <- function(dir) {
  r <- terra::rast(nrows = 200, ncols = 200, xmin = 500000, xmax = 500020, ymin = 9000000, ymax = 9000020, crs = "EPSG:32718")
  pl <- (terra::colFromCell(r, seq_len(terra::ncell(r))) %% 2) == 0
  m <- cbind(Blue = ifelse(pl, 0.03, 0.09), Green = ifelse(pl, 0.10, 0.13), Red = ifelse(pl, 0.05, 0.18),
             RedEdge = ifelse(pl, 0.28, 0.20), NIR = ifelse(pl, 0.45, 0.22))
  esc <- function(j, f, nm = NULL, k = 1, tipo = "FLT4S") {
    x <- terra::rast(r, nlyrs = length(j)); terra::values(x) <- round(m[, j] * k, 6); if(!is.null(nm)) names(x) <- nm
    terra::writeRaster(x, file.path(dir, f), overwrite = TRUE, datatype = tipo); file.path(dir, f)
  }
  list(ms = esc(1:5, "ms.tif", colnames(m)),
       bandas = c(esc(3, "result_Red.tif", "x", 1e4, "INT2U"), esc(5, "result_NIR.tif", "x", 1e4, "INT2U")),
       rgb = esc(3:1, "rgb.tif", k = 900, tipo = "INT1U"), nada = esc(1:5, "vuelo1.tif", paste0("capa_", 1:5), 1e4, "INT2U"),
       area = sf::st_sf(plots = 1, geometry = sf::st_buffer(sf::st_sfc(sf::st_point(c(500010, 9000010)), crs = 32718), 5)))
}

test_that("the bands of the photo are recognised or asked for, never guessed", {
  skip_if_not_installed("terra")
  d <- tempfile(); dir.create(d); on.exit(unlink(d, recursive = TRUE)); v <- vuelo(d)
  b <- saywa_dron_bandas(v$ms)
  expect_equal(b$camara, "multiespectral"); expect_true(all(c("ndvi", "ndre", "vari") %in% b$indices))
  expect_equal(saywa_dron_bandas(v$bandas)$capas$banda, c("rojo", "nir"))
  expect_equal(saywa_dron_bandas(v$rgb)$camara, "rgb")
  expect_false("ndvi" %in% saywa_dron_bandas(v$rgb)$indices)
  expect_true(saywa_dron_bandas(v$nada)$faltan)
  expect_equal(saywa_banda_nombre(c("Near Infrared", "Red Edge 717 nm", "band_668nm", "transparent_reflectance_green", "Alpha", "x_RE")),
               c("nir", "borde_rojo", "rojo", "verde", "otra", "borde_rojo"))
})

test_that("index, plants and cover are those of the flight", {
  skip_if_not_installed("terra")
  d <- tempfile(); dir.create(d); on.exit(unlink(d, recursive = TRUE)); v <- vuelo(d)
  m <- saywa_dron_indice_parcelas(saywa_dron_indice(v$area, v$ms, "ndvi"), borde = 0)
  expect_equal(m$ndvi_plantas, 0.8, tolerance = 1e-3)
  expect_equal(m$cobertura_foto, 50, tolerance = 0.03)
  # reflectance or numbers up to 10000: the same NDVI
  expect_equal(saywa_dron_indice_parcelas(saywa_dron_indice(v$area, v$bandas, "ndvi"), 0)$ndvi_plantas, 0.8, tolerance = 1e-3)
  g <- saywa_dron_indice_parcelas(saywa_dron_indice(v$area, v$rgb, "vari"), 0)
  expect_equal(g$cobertura_foto, 50, tolerance = 0.03)
  expect_error(saywa_dron_indice(v$area, v$rgb, "ndvi"), "infrarrojo")
  expect_error(saywa_dron_indice(v$area, v$bandas, "savi"), "reflectancia")
  expect_error(saywa_dron_indice(sf::st_set_geometry(v$area, sf::st_sfc(sf::st_geometry(v$area)[[1]] + c(500, 0), crs = 32718)), v$ms, "ndvi"), "no cubre")
})

test_that("the latest date with the field clear is found", {
  skip_if_not_installed("terra"); skip_if_not_installed("curl"); skip_if_not_installed("jsonlite")
  d <- tempfile(); dir.create(d); on.exit(unlink(d, recursive = TRUE))
  scl <- function(f, clase, falta = FALSE) {
    r <- terra::rast(nrows = 60, ncols = 60, xmin = 499400, xmax = 500600, ymin = 8999400, ymax = 9000600, crs = "EPSG:32718", vals = 9)
    e <- terra::ext(499900, 500100, 8999900, 9000100)
    r[terra::cells(r, e)] <- if(falta) 0 else clase
    terra::writeRaster(r, file.path(d, f), datatype = "INT1U", NAflag = 255, overwrite = TRUE); file.path(d, f)
  }
  it <- function(dia, nub, href) list(properties = list(datetime = paste0(Sys.Date() - dia, "T15:00:00Z"), `eo:cloud_cover` = nub), assets = list(scl = list(href = href)))
  local_mocked_bindings(saywa_stac_buscar = function(cuerpo) list(
    it(20, 5, scl("d.tif", 4)), it(3, 40, scl("a.tif", 9)), it(5, 60, scl("vacio.tif", 4, TRUE)), it(8, 10, scl("b.tif", 3)), it(12, 90, scl("c.tif", 4))))
  p <- sf::st_buffer(sf::st_sfc(sf::st_point(c(500000, 9000000)), crs = 32718), 50)
  x <- saywa_s2_fechas(p)
  # cloud at 3 days, half scene at 5, shadow at 8; at 12 the scene has 90 % but not the field
  expect_equal(x$fecha, Sys.Date() - c(3, 8, 12)); expect_equal(x$despejada, c(FALSE, FALSE, TRUE))
  expect_equal(nrow(saywa_s2_fechas(p, todas = TRUE)), 4)
  local_mocked_bindings(saywa_s2_lista = function(...) data.frame(id = c(7, 8, 9), fecha = Sys.Date() - c(3, 20, 20), nubes = c(.4, .05, .05)))
  y <- saywa_s2_despejada(p)
  expect_equal(y$ids, c(8, 9)); expect_equal(y$fecha, Sys.Date() - 20)
})

test_that("an upload called 0.tif keeps the wavelengths of its bands", {
  skip_if_not_installed("terra")
  r <- terra::rast(nrows = 4, ncols = 4, nlyrs = 4, xmin = 288000, xmax = 288004, ymin = 8664000, ymax = 8664004, crs = "EPSG:32718", vals = 0.3)
  names(r) <- c("G_560", "R_650", "RE_730", "NIR_860")
  d <- tempfile("subida_"); dir.create(d); f <- file.path(d, "0.tif"); terra::writeRaster(r, f)
  b <- saywa_dron_bandas(f, nombres = "vuelo.tif")
  expect_equal(b$capas$banda, c("verde", "rojo", "borde_rojo", "nir")); expect_false(isTRUE(b$faltan))
})
