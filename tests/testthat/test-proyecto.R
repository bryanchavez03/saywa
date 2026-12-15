test_that("a project keeps the values, the field and the files", {
  skip_if_not_installed("jsonlite")
  csv <- tempfile(fileext = ".csv"); utils::write.csv(data.frame(a = 1:3, b = c("x", "y", "z")), csv, row.names = FALSE)
  ter <- sf::st_sfc(sf::st_polygon(list(rbind(c(-77.8716, -6.2315), c(-77.8710, -6.2315),
                                               c(-77.8710, -6.2321), c(-77.8716, -6.2321),
                                               c(-77.8716, -6.2315)))), crs = 4326)
  f <- tempfile(fileext = ".saywa")
  saywa_proyecto_guardar(f, inputs = list(title = "Ensayo ñandú", lat = -6.23, lab_ph = NA_real_,
                                          paneles = c("pais", "leyenda"), elementos = character(0),
                                          riego_siembra = as.Date("2026-03-01"), show_labels = TRUE),
                         terreno = ter, archivos = list(file = list(name = "fb.csv", datapath = csv)))
  p <- saywa_proyecto_leer(f)
  expect_equal(p$inputs$title, "Ensayo ñandú")
  expect_equal(p$inputs$lat, -6.23)
  expect_true(is.na(p$inputs$lab_ph))
  expect_equal(p$inputs$paneles, c("pais", "leyenda"))
  expect_length(p$inputs$elementos, 0)
  expect_equal(p$inputs$riego_siembra, "2026-03-01")
  expect_true(p$inputs$show_labels)
  expect_equal(as.numeric(sf::st_area(p$terreno)), as.numeric(sf::st_area(ter)), tolerance = 1e-6)
  expect_equal(utils::read.csv(p$archivos$file$datapath)$b, c("x", "y", "z"))
})

test_that("a file that is not a project is refused, and odd content is dropped", {
  skip_if_not_installed("jsonlite")
  f <- tempfile(fileext = ".saywa"); writeLines("hola", f)
  expect_error(saywa_proyecto_leer(f), "no es un proyecto")
  writeLines(jsonlite::toJSON(list(saywa_proyecto = 1, inputs = list(`bad id;` = "x", ok = "y", lista = list(a = 1)),
                                   archivos = list(file = list(name = "../../x.R", base64 = "aGk="))),
                              auto_unbox = TRUE), f)
  p <- saywa_proyecto_leer(f)
  expect_named(p$inputs, "ok")
  expect_length(p$archivos, 0)
})
