test_that("la rampa del terreno no exagera un terreno parejo", {
  df <- data.frame(v = 0.60 + seq(-0.01, 0.01, length.out = 200))
  k <- saywa:::saywa_plano_continuo(df, "ndvi", NULL, 2, 1)
  expect_equal(diff(k$limites), 0.1)
  expect_null(k$cortes)
  expect_equal(k$zonas$ha, c(0, 2, 0))
})

test_that("las zonas suman el area del terreno", {
  df <- data.frame(v = seq(0.2, 0.8, length.out = 1000))
  k <- saywa:::saywa_plano_continuo(df, "ndvi", NULL, 3, 1)
  expect_equal(sum(k$zonas$ha), 3)
  expect_equal(sum(k$zonas$pct), 100)
  expect_equal(k$cortes, c(0.45, 0.55))
})

test_that("afinar no inventa valores fuera del rango y respeta los uniformes", {
  skip_if_not_installed("terra")
  set.seed(1)
  r <- terra::rast(nrows = 8, ncols = 8, xmin = 0, xmax = 80, ymin = 0, ymax = 80, vals = runif(64), crs = "EPSG:32718")
  x <- terra::values(saywa:::saywa_afina(r, 10))
  expect_false(anyNA(x))
  expect_true(min(x) >= min(terra::values(r)) - 1e-6 && max(x) <= max(terra::values(r)) + 1e-6)
  terra::values(r) <- 0.5
  expect_equal(range(terra::values(saywa:::saywa_afina(r, 10))), c(0.5, 0.5), tolerance = 1e-6)
})

test_that("la app y el plano pintan con la misma rampa", {
  js <- system.file("saywa/www/saywa_taller.js", package = "saywa")
  skip_if(!nzchar(js))
  l <- grep("var RLOTE", readLines(js, warn = FALSE, encoding = "UTF-8"), value = TRUE)
  expect_equal(regmatches(l, gregexpr("#[0-9a-f]{6}", l))[[1]], saywa:::saywa_rampa_lote("ndvi"))
  expect_equal(saywa:::saywa_rampa_lote("ndre"), saywa:::saywa_rampa_lote("ndvi"))
})

test_that("el plano usa el NDVI ya calculado, sin descargar", {
  skip_if_not_installed("terra")
  p <- sf::st_sfc(sf::st_polygon(list(rbind(c(393000, 8966000), c(393100, 8966000), c(393100, 8966100), c(393000, 8966000)))), crs = 32718)
  r <- terra::rast(xmin = 392990, xmax = 393110, ymin = 8965990, ymax = 8966110, resolution = 1, crs = "EPSG:32718")
  r <- terra::init(r, "x"); r <- (r - 392990) / 200 + 0.2
  x <- list(list(fecha = "2026-09-15", pack = terra::wrap(r)))
  it <- list(list(id = "S2A", properties = list(datetime = "2026-09-15T15:00:00Z", "eo:cloud_cover" = 7), assets = list(visual = list(href = "u"))))
  h <- saywa:::saywa_fecha_hecha(x, "2026-09-15", it)
  expect_equal(h$nubes, 0.07); expect_equal(h$color, "u")
  expect_null(saywa:::saywa_fecha_hecha(x, "2026-09-16", it))
  k <- saywa:::saywa_plano_indice(p, "ndvi", 0.1, 30, area_ha = 0.5, clases = "continuo", hecho = h)
  v <- terra::values(terra::mask(r, terra::vect(sf::st_sf(geometry = p))), na.rm = TRUE)
  expect_equal(k$media, mean(v), tolerance = 1e-6)
  expect_equal(sum(k$zonas$ha), 0.5)
})
