test_that("la escala escrita es la del marco dibujado", {
  bb <- c(xmin = 0, ymin = 0, xmax = 251, ymax = 96)
  m <- saywa_marco_escala(bb, 60, 26, 25)
  expect_equal(unname(m$marco["xmax"] - m$marco["xmin"]) / 0.26, m$escala)
  expect_equal(unname(m$marco["ymax"] - m$marco["ymin"]) / 0.25, m$escala)
  expect_true(m$escala %in% c(1000, 1250, 1500, 2000))
  expect_equal(saywa_marco_escala(bb, 60, 26, 25, 5000)$escala, 5000)
  expect_message(saywa_marco_escala(bb, 60, 26, 25, 500), "no cabe")
  expect_equal(saywa_leer_escala("1:5 000"), 5000)
  expect_equal(saywa_leer_escala("1/7500"), 7500)
  expect_null(saywa_leer_escala(""))
})

test_that("saywa_parcela mide y usa un solo poligono", {
  pts <- data.frame(lat = c(-6.231512, -6.231498, -6.232105, -6.232120),
                    lon = c(-77.871603, -77.870981, -77.870962, -77.871590))
  p <- saywa_parcela(pts)
  expect_equal(p$area_ha, 0.465, tolerance = 0.01)
  expect_equal(nrow(p$vertices), 4)
  q <- function(x, l) sf::st_polygon(list(rbind(c(x, 9e6), c(x + l, 9e6), c(x + l, 9e6 + l),
                                                c(x, 9e6 + l), c(x, 9e6))))
  dos <- sf::st_union(sf::st_sfc(q(5e5, 10), q(5e5 + 50, 20), crs = 32718))
  expect_warning(r <- saywa_parcela(dos), "m\u00e1s grande")
  expect_equal(r$area_m2, 400, tolerance = 0.02)
})

test_that("cartografia: uso de suelo recortado al limite, con sus hectareas", {
  q <- function(a, b, c, d) sf::st_polygon(list(rbind(c(a, b), c(c, b), c(c, d), c(a, d), c(a, b))))
  uso <- sf::st_sf(USO = c("Bosque", "Palma 2005", "Palma 2008"), geometry = sf::st_sfc(
    q(5e5, 9e6, 5e5 + 200, 9e6 + 100), q(5e5 + 200, 9e6, 5e5 + 300, 9e6 + 100),
    q(5e5 + 300, 9e6, 5e5 + 500, 9e6 + 100), crs = 32718))
  lim <- sf::st_sf(id = 1, geometry = sf::st_sfc(q(5e5, 9e6, 5e5 + 400, 9e6 + 100), crs = 32718))
  u <- .carto_uso(uso, lim, "USO")
  expect_equal(u$tabla$ha[u$tabla$clase == "Bosque"], 2, tolerance = 0.01)
  expect_equal(u$tabla$ha[u$tabla$clase == "Palma 2008"], 1, tolerance = 0.01)
  expect_equal(length(unique(u$tabla$color)), 3)

  d <- tempfile("carto"); dir.create(d)
  sf::st_write(uso, file.path(d, "uso.shp"), quiet = TRUE)
  sf::st_write(lim, file.path(d, "limite.shp"), quiet = TRUE)
  expect_match(saywa_carto_capas(d)$geometria, "Polygon")
  expect_equal(names(saywa_carto_campos(d, "uso", ejemplo = TRUE)), "USO (ej.: Bosque)")
  expect_equal(saywa_carto_valores(d, "uso", "USO"), sort(uso$USO))
  expect_s3_class(saywa_carto(d, limite = "limite", uso = "uso", uso_campo = "USO"), "ggplot")
  unlink(d, recursive = TRUE)
})

test_that("los textos en Latin-1 pasan a UTF-8", {
  x <- .carto_utf8(data.frame(a = "campa\xf1a", b = 1))
  expect_equal(x$a, "campa\u00f1a")
})
