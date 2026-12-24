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
