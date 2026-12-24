test_that("una descarga fallida no se guarda como si fuera el dato", {
  n <- 0; k <- paste0("prueba", runif(1)); f <- function() { n <<- n + 1; if(n == 1) NULL else "ya" }
  expect_null(saywa:::saywa_memo(k, f())); expect_equal(saywa:::saywa_memo(k, f()), "ya"); saywa:::saywa_memo(k, f()); expect_equal(n, 2)
})

test_that("los datos imposibles se dicen en espanol", {
  expect_error(saywa_plots(fieldbook_demo[0, ], 3, 4), "vac")
  expect_error(saywa_plots(fieldbook_demo, 30000, 4), "50 km")
  expect_true(is.na(saywa_textura(0, 0, 0))); expect_error(saywa_analisis(arena = 400), "arena"); expect_error(saywa_analisis(ph = 65), "pH")
  expect_error(saywa_clima(lat = 95, lon = -77), "latitud")
  f <- tempfile(fileext = ".geojson"); writeLines("{", f); expect_error(saywa_terreno(f), "da.ado")
})

test_that("los nombres mal codificados se arreglan y los buenos no se tocan", {
  expect_equal(saywa:::saywa_sin_mojibake(c("Regi\u00c3\u00b3n", "Regi\u00f3n", "S\u00c3O", "Lima")), c("Regi\u00f3n", "Regi\u00f3n", "S\u00c3O", "Lima"))
  expect_equal(saywa:::saywa_titulo("Regi\u00f3n", "Regi\u00f3n Metropolitana"), "Regi\u00f3n Metropolitana")
  expect_equal(saywa:::saywa_titulo("Departamento", "Amazonas"), "Departamento de Amazonas")
})

test_that("la lamina mide lo que dice su escala", {
  skip_if_not_installed("cowplot")
  p <- saywa:::saywa_ajusta(ggplot2::ggplot() + ggplot2::theme_bw(), c(x = 0, y = 0, w = 0.5, h = 0.5), 15, 9)
  m <- attr(p, "saywa_margen"); attr(p, "saywa_margen") <- NULL
  expect_equal(saywa:::saywa_panel_margins(p), m, tolerance = 1e-3)
  expect_equal(unname(21 - m["left"] - m["right"]), 15, tolerance = 1e-3); expect_equal(unname(14.85 - m["top"] - m["bottom"]), 9, tolerance = 1e-3)
})

test_that("la imagen de Esri se pide una vez por mapa y un fallo no deja esperando", {
  skip_if_not_installed("jpeg"); skip_if_not_installed("httpuv")
  dir <- tempfile("cache"); dir.create(dir); local_mocked_bindings(saywa_cache_dir = function() dir, .package = "saywa")
  mem <- get("saywa_mem", asNamespace("saywa")); mem$esri_fallo <- NULL
  v <- sf::st_as_sfc(sf::st_bbox(c(xmin = 1e5, ymin = 9150000, xmax = 3e5, ymax = 9700000), crs = sf::st_crs(32718)))
  # nobody listens there: it says no at once, and the next map does not try again
  old <- options(saywa.esri = "http://127.0.0.1:9"); on.exit({ options(old); mem$esri_fallo <- NULL })
  t <- system.time(x <- saywa:::saywa_esri_imagen(v, c(satelital = "a", sombra = "b")))[[3]]
  expect_null(x$satelital); expect_lt(t, 19)
  expect_null(saywa:::saywa_esri_imagen(v, c(satelital = "a"))); expect_null(saywa:::saywa_inset_imagen(v))
  # with the images already in the cache there is no download, and the box is that of the server
  mem$esri_fallo <- NULL
  f <- file.path(dir, sprintf("esri_%s_32718_700_%s.jpg", c("satelital", "sombra"), {
    n <- pmax(1, round(700 * c(2e5, 5.5e5) / 5.5e5)); r <- max(2e5 / n[1], 5.5e5 / n[2])
    paste(round(c(2e5 - r * n[1] / 2, 9425000 - r * n[2] / 2, 2e5 + r * n[1] / 2, 9425000 + r * n[2] / 2) / 100), collapse = "_") }))
  jpeg::writeJPEG(array(rep(c(0.05, 0.12, 0.04), each = 700 * 255), c(700, 255, 3)), f[1]); jpeg::writeJPEG(matrix(0.7, 700, 255), f[2])
  y <- saywa:::saywa_esri_imagen(v, c(satelital = "a", sombra = "b"))
  expect_equal(dim(y$satelital), c(700, 255, 3)); expect_equal(dim(y$sombra), c(700, 255, 3))
  k <- vapply(saywa:::saywa_canales(saywa:::saywa_inset_imagen(v)$geom_params$raster), function(m) m[1, 1], 1)
  expect_gt(k[2], 60); expect_gt(k[2], k[1])                # lighter, and still green
})
