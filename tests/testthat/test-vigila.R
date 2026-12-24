# cada una atrapa un error que se puso a proposito en el codigo y nada lo veia

test_that("el angulo gira en el sentido del reloj, las filas van al sur y las columnas al este", {
  fb <- data.frame(rows = c(1, 1, 2), cols = c(1, 2, 1), plots = 1:3)
  p <- saywa_plots(fb, 3, 4, 1); m <- t(sapply(sf::st_geometry(p), function(g) colMeans(sf::st_coordinates(g)[1:4, 1:2])))
  expect_equal(unname(m), rbind(c(1.5, -2), c(5.5, -2), c(1.5, -7)))
  u <- function(a) { q <- sf::st_transform(saywa_georef(p, -75, -9, a), 32718); t(sapply(sf::st_geometry(q), function(g) colMeans(sf::st_coordinates(g)[1:4, 1:2]))) }
  v <- u(90)                                       # a 90 grados la columna 2 cae al sur y la fila 2 al oeste
  expect_equal(unname(v[2, ] - v[1, ]), c(0, -4), tolerance = 1e-4); expect_equal(unname(v[3, ] - v[1, ]), c(-5, 0), tolerance = 1e-4)
})

test_that("cada lugar usa su zona y su hemisferio", {
  for(k in list(c(-77.87, -6.24, 32718), c(-79.5, -4, 32717), c(-70, -17, 32719), c(-74, 4.6, 32618), c(-78.5, 0.5, 32617), c(-3.7, 40.4, 32630))) {
    p <- sf::st_buffer(sf::st_transform(sf::st_sfc(sf::st_point(k[1:2]), crs = 4326), k[3]), 50)
    expect_equal(as.numeric(saywa:::saywa_parcela(sf::st_transform(p, 4326))$epsg), k[3])
  }
  g <- saywa_georef(saywa_plots(fieldbook_demo, 3, 4), -74, 1)
  expect_equal(as.numeric(sf::st_area(sf::st_transform(g[1, ], 32618))), 12, tolerance = 1e-3)
  expect_equal(sf::st_bbox(g)[["ymax"]], 1, tolerance = 1e-5)
})

test_that("la escala escrita es la del marco", {
  bb <- c(xmin = 1000, ymin = 2000, xmax = 1300, ymax = 2200); k <- saywa:::saywa_marco_escala(bb, 10, 26, 25)
  expect_equal(unname(k$marco[["xmax"]] - k$marco[["xmin"]]), 0.26 * k$escala); expect_equal(unname(k$marco[["ymax"]] - k$marco[["ymin"]]), 0.25 * k$escala)
  expect_equal(mean(k$marco[c("xmin", "xmax")]), 1150)
})

test_that("los dos CV de parcelas divididas son los de aov()", {
  set.seed(9); d <- expand.grid(b = factor(1:4), A = c("x", "y", "z"), B = c("p", "q")); d$y <- 20 + as.numeric(d$b) + 3 * (d$A == "y") + rnorm(nrow(d))
  s <- summary(stats::aov(y ~ b + A * B + Error(b:A), transform(d, A = factor(A), B = factor(B))))
  ce <- vapply(s, function(e) utils::tail(e[[1]][["Mean Sq"]], 1), 1)
  expect_equal(unname(saywa_anova(d, "y", "A", "B", bloque = "b", diseno = "divididas")$cv), unname(100 * sqrt(ce) / mean(d$y)), tolerance = 1e-6)
})

test_that("la materia organica sale del carbono por 1.724 y un Kc negativo no pasa", {
  x <- saywa_analisis(c_org = 2); expect_true(any(abs(suppressWarnings(as.numeric(unlist(x))) - 3.448) < 0.01, na.rm = TRUE))
  cl <- data.frame(fecha = as.Date("2026-01-01") + 0:9, et0 = 4, lluvia = 0)
  expect_error(saywa_riego(cl, kc = -1), "Kc")
})
