test_that("corners in degrees, minutes, UTM and Google Earth give the same place", {
  a <- saywa_terreno("393000 8966000\n393200 8966000\n393200 8966150\n393000 8966150", zona = "18S")
  b <- saywa_terreno("18S\n1, 393000, 8966000\n2, 393200, 8966000\n3, 393200, 8966150\n4, 393000, 8966150")
  k <- saywa_terreno("18 L 393000.00 m E 8966000.00 m S\n18 L 393200 m E 8966000 m S\n18 L 393200 m E 8966150 m S\n18 L 393000 m E 8966150 m S")
  expect_equal(sf::st_coordinates(a), sf::st_coordinates(b)); expect_equal(sf::st_coordinates(a), sf::st_coordinates(k))
  p <- saywa_parcela(a)
  expect_equal(p$vertices$este, c(393000, 393200, 393200, 393000)); expect_equal(p$area_ha, 3, tolerance = 0.002)
  d <- sf::st_coordinates(saywa_terreno("9\u00b021'00\"S 75\u00b058'48\"W\n9\u00b021'00\"S 75\u00b058'30\"W\n9\u00b021'10\"S 75\u00b058'30\"W"))
  expect_equal(unname(d[1, 1:2]), c(-75.98, -9.35))
  expect_error(saywa_terreno("393000 8966000\n393200 8966000\n393200 8966150"), "falta la zona")
  expect_error(saywa_terreno("8966000 393000\n8966000 393200\n8966150 393200", zona = "18S"), "primero el este")
})

test_that("holes are taken off, and a file with many polygons says so", {
  o <- sf::st_polygon(list(rbind(c(0, 0), c(200, 0), c(200, 200), c(0, 200), c(0, 0)),
                           rbind(c(50, 50), c(50, 100), c(100, 100), c(100, 50), c(50, 50)))) + c(393000, 8966000)
  g <- sf::st_transform(sf::st_sfc(o, crs = 32718), 4326)
  p <- saywa_parcela(g)
  expect_equal(p$area_ha, 3.75, tolerance = 0.002); expect_equal(p$huecos, 1); expect_equal(nrow(p$vertices), 4)
  f <- tempfile(fileext = ".geojson")
  sf::st_write(sf::st_make_grid(sf::st_transform(g, 32718), n = 4) |> sf::st_transform(4326), f, quiet = TRUE)
  x <- saywa_terreno(f); y <- saywa_terreno(f, poligonos = "todos")
  expect_equal(attr(x, "poligonos"), 16); expect_equal(saywa_parcela(x)$area_ha, 0.25, tolerance = 0.002)
  expect_equal(saywa_parcela(y)$area_ha, 4, tolerance = 0.002)
  expect_warning(z <- saywa_parcela(data.frame(lon = c(0, .002, .002, 0) - 75.98, lat = c(0, .002, 0, .002) - 9.35)), "ordenaron")
  expect_gt(z$area_ha, 4)
})

test_that("the Shapefile keeps names one can read", {
  expect_equal(saywa_nombres_dbf(c("plots", "tratamiento_fertilizacion", "tratamiento_riego", "\u00f1and\u00fa", "Bloque", "bloque")),
               c("plots", "tratamient", "tratamie_2", "nandu", "Bloque", "bloque_2"))
})

test_that("a photo of 0 to 255 with decimals is RGB, and models that do not match are said", {
  skip_if_not_installed("terra")
  r <- terra::rast(nrows = 60, ncols = 60, nlyrs = 3, xmin = 393000, xmax = 393030, ymin = 8966000, ymax = 8966030, crs = "EPSG:32718")
  terra::values(r) <- stats::runif(60 * 60 * 3, 5, 250); f <- tempfile(fileext = ".tif"); terra::writeRaster(r, f)
  expect_equal(saywa_dron_bandas(f)$capas$banda, c("rojo", "verde", "azul"))
  terra::values(r) <- stats::runif(60 * 60 * 3, 0.01, 0.6); terra::writeRaster(r, f, overwrite = TRUE)
  expect_true(saywa_dron_bandas(f)$faltan)
  s <- terra::init(r[[1]], 200); q <- s + 1.2
  p <- sf::st_sf(plots = 1, geometry = sf::st_as_sfc(sf::st_bbox(c(xmin = 393005, ymin = 8966005, xmax = 393020, ymax = 8966020), crs = 32718)))
  expect_warning(saywa_dron(p, dsm = s, dtm = q), "por encima")
  expect_warning(saywa_dron(p, dsm = q, dtm = s), "distinta referencia")
})

test_that("coordinates give the name of the district", {
  skip_if_not_installed("geoperu")
  expect_match(saywa_distrito_de(-75.973494, -9.352079), "Leoncio Prado, Hu")
  expect_equal(saywa_distrito_de(-3.7, 40.4), "")
})

test_that("corners on a line are refused, and thin fields are not", {
  expect_error(saywa_terreno("393000 8966000\n393100 8966000\n393200 8966000", zona = "18S"), "una sola")
  expect_equal(saywa_parcela(saywa_terreno("393000 8966000\n393002 8966000\n393002 8966002\n393000 8966002", zona = "18S"))$area_m2, 4, tolerance = 0.01)
  expect_equal(saywa_parcela(saywa_terreno("393000 8966000\n395000 8966000\n395000 8966002\n393000 8966002", zona = "18S"))$area_ha, 0.4, tolerance = 0.01)
})

test_that("bands named with a letter and the wavelength are recognised", {
  expect_equal(saywa_banda_nombre(c("G_560", "R_650", "RE_730", "NIR_860", "B-475")), c("verde", "rojo", "borde_rojo", "nir", "azul"))
  # a letter that is not of that wavelength, a year, a number of layer
  expect_true(all(is.na(saywa_banda_nombre(c("R_1", "B3", "IMG_560", "ortho_R_2024", "G_860")))))
})

test_that("SAVI is refused when the reflectance has another scale", {
  skip_if_not_installed("terra")
  r <- terra::rast(nrows = 40, ncols = 40, nlyrs = 2, xmin = 393000, xmax = 393020, ymin = 8966000, ymax = 8966020, crs = "EPSG:32718")
  p <- sf::st_sf(plots = 1, geometry = sf::st_as_sfc(sf::st_bbox(c(xmin = 393005, ymin = 8966005, xmax = 393015, ymax = 8966015), crs = 32718)))
  f <- function(k) { terra::values(r) <- cbind(rep(0.05, 1600), rep(0.45, 1600)) * k; names(r) <- c("R_650", "NIR_860")
    z <- tempfile(fileext = ".tif"); terra::writeRaster(r, z); z }
  expect_error(saywa_dron_indice(p, f(0.001), "savi"), "escala de 0 a 1")
  x <- saywa_dron_indice(p, f(1), "savi")
  expect_equal(mean(terra::values(x$indice), na.rm = TRUE), 0.6, tolerance = 1e-4)
  # NDVI is the same in both
  v <- function(k) mean(terra::values(saywa_dron_indice(p, f(k), "ndvi")$indice), na.rm = TRUE)
  expect_equal(v(0.001), v(1), tolerance = 1e-4)
})

test_that("the names of bands of the usual programs and cameras are understood, or asked for", {
  a <- c("azul", "verde", "rojo", "borde_rojo", "nir")
  ok <- function(x, b) expect_equal(saywa_banda_nombre(x), b)
  ok(c("result_Green.tif", "result_Red.tif", "result_RedEdge.tif", "result_NIR.tif"), a[2:5])          # DJI Terra
  ok(paste0("v_transparent_reflectance_", c("blue", "green", "red", "red edge", "nir"), ".tif"), a)      # Pix4D
  ok(c("Blue-475", "Green-560", "Red-668", "Red edge-717", "NIR-842"), a)                                 # MicaSense
  ok(c("IMG_GRE", "IMG_RED", "IMG_REG", "IMG_NIR"), a[2:5])                                                # Sequoia
  ok(paste0("Band ", 1:5, " (", c(475, 560, 668, 717, 840), ".000000 Nanometers)"), a)                    # ENVI
  ok(c("Azul", "Verde", "Rojo", "Borde rojo", "Infrarrojo cercano"), a)
  ok(c("Azul", "Verde", "Vermelho", "Borda do vermelho", "Infravermelho"), a)
  # letters: only as a set
  expect_equal(saywa_banda_letras(c("DJI_1_MS_G.TIF", "DJI_1_MS_R.TIF", "DJI_1_MS_RE.TIF", "DJI_1_MS_NIR.TIF")), a[2:5])
  expect_equal(saywa_banda_letras(c("B", "G", "R", "RE", "N")), a)
  expect_true(all(is.na(saywa_banda_letras(c("B", "G")))) && all(is.na(saywa_banda_letras(c("a_r", "b_r", "c_n")))))
  # no name: it is asked, never guessed
  expect_true(all(is.na(saywa_banda_nombre(paste0("Band_", 1:5)))) && all(is.na(saywa_banda_letras(paste0("Band_", 1:5)))))
})

test_that("one file per band, called with letters, as the DJI camera leaves them", {
  skip_if_not_installed("terra")
  d <- tempfile("dji_"); dir.create(d)
  r <- terra::rast(nrows = 30, ncols = 30, xmin = 393000, xmax = 393030, ymin = 8966000, ymax = 8966030, crs = "EPSG:32718", vals = 0.2)
  f <- file.path(d, paste0("DJI_0001_MS_", c("G", "R", "RE", "NIR"), ".TIF")); for(k in f) terra::writeRaster(r, k)
  b <- saywa_dron_bandas(f)
  expect_equal(b$capas$banda, c("verde", "rojo", "borde_rojo", "nir")); expect_false(b$faltan)
  # as the app gives them: temporary paths and the real names apart
  g <- file.path(d, paste0(0:3, ".tif")); file.copy(f, g)
  expect_equal(saywa_dron_bandas(g, nombres = basename(f))$capas$banda, c("verde", "rojo", "borde_rojo", "nir"))
})

test_that("swapped latitude and longitude are not accepted", {
  expect_error(saywa_terreno("-77.8720, -6.2310\n-77.8700, -6.2310\n-77.8700, -6.2325"), "al rev")
  expect_s3_class(saywa_terreno("-6.2310, -77.8720\n-6.2310, -77.8700\n-6.2325, -77.8700"), "sfc")
})
