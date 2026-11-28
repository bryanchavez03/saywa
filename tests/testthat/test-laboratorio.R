test_that("el croquis de laboratorio funciona con las tres unidades", {
  for(u in c("maceta", "placa", "bandeja")) {
    lab <- saywa_lab(fieldbook_demo, unidad = u, bloque = "block")
    expect_s3_class(lab, "sf")
    expect_equal(nrow(lab), nrow(fieldbook_demo))
    expect_true(all(c("x_cm", "y_cm") %in% names(lab)))
    p <- saywa_lab_plot(lab, fill = "tratamiento", label = "plots")
    expect_s3_class(p, "ggplot")
  }
})

test_that("las medidas en cm son correctas", {
  lab <- saywa_lab(fieldbook_demo, unidad = "maceta", ancho = 20, separacion = 10)
  first <- sf::st_drop_geometry(lab)[lab$rows == 1 & lab$cols %in% 1:2, ]
  expect_equal(diff(first$x_cm), 30)
  bandeja <- saywa_lab(fieldbook_demo, unidad = "bandeja", ancho = 28, largo = 54)
  expect_equal(as.numeric(sf::st_area(bandeja))[1], 28 * 54)
})

test_that("bloques vacios no rompen el croquis", {
  fb <- fieldbook_demo; fb$block[2] <- NA
  expect_s3_class(saywa_lab(fb, bloque = "block"), "sf")
  expect_error(saywa_lab(fb, bloque = "no_existe"), "no_existe")
})

test_that("guardar en A3 y A4", {
  p <- saywa_lab_plot(saywa_lab(fieldbook_demo))
  for(paper in c("A3", "A4")) {
    for(ext in c("png", "pdf")) {
      f <- tempfile(fileext = paste0(".", ext))
      saywa_save(p, f, paper = paper)
      expect_gt(file.info(f)$size, 1000)
    }
  }
  expect_error(saywa_save(p, tempfile(fileext = ".jpg")), "png")
})
