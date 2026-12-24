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
