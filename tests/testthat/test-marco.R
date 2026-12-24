# los numeros del marco no se salen del mapa ni se tocan entre ellos
test_that("las coordenadas del marco caben a cualquier escala", {
  set.seed(1)
  for (esc in c(100, 250, 750, 1500, 5000, 25000, 1e5, 5e5, 2.5e6)) for (i in 1:15) {
    w <- 26; h <- 25.8; x0 <- runif(1, 170000, 700000); y0 <- runif(1, 8000000, 9900000)
    bb <- c(xmin = x0, xmax = x0 + w * esc / 100, ymin = y0, ymax = y0 + h * esc / 100)
    k <- saywa:::saywa_cortes_utm(bb, w, h)
    largo <- function(v) 0.504 * nchar(saywa:::saywa_utm_label(v, "N")) * 6.5 * 0.03528
    for (e in list(list(k$x, bb[1:2]), list(k$y, bb[3:4]))) {
      v <- e[[1]]; cm <- (v - e[[2]][1]) / esc * 100; l <- largo(v)
      expect_gte(length(v), 2)
      expect_true(all(cm - l / 2 >= -1e-6 & cm + l / 2 <= 26 + 1e-6))
      expect_true(all(diff(cm) > max(l)))
    }
  }
})

test_that("en un recuadro chico no se enciman los nombres y el elegido siempre sale", {
  g <- sf::st_make_grid(sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 60000, ymax = 60000), crs = sf::st_crs(32718))), n = c(5, 5))
  b <- sf::st_sf(name = paste("Distrito", 1:25), geometry = g)
  xy <- sf::st_coordinates(sf::st_centroid(g))
  lab <- data.frame(i = 1:25, x = xy[, 1], y = xy[, 2], label = b$name, focus = 1:25 == 13)
  r <- saywa:::saywa_nombres_libres(lab, b, xy[13, ], 1.7, 2e6)
  expect_true(any(r$focus)); expect_lt(nrow(r), 25)
  p <- utils::combn(nrow(r), 2)
  expect_false(any(abs(r$x[p[1, ]] - r$x[p[2, ]]) < (r$w[p[1, ]] + r$w[p[2, ]]) / 2 - 1e-6 &
                     abs(r$y[p[1, ]] - r$y[p[2, ]]) < (r$h[p[1, ]] + r$h[p[2, ]]) / 2 - 1e-6))
})
