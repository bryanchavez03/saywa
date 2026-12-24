campo <- function() sf::st_sfc(sf::st_polygon(list(rbind(c(393000, 8966000), c(393100, 8966010), c(393080, 8966100), c(393000, 8966000)))), crs = 32718)
foto <- function(f) {
  m <- outer(1:200, 1:200, f); g <- grDevices::rgb(m, m, m, maxColorValue = 255); dim(g) <- c(200, 200)
  ggplot2::annotation_raster(g, 392980, 393120, 8965980, 8966120)
}

test_that("la textura de la foto no lleva sus zonas claras y oscuras", {
  skip_if_not_installed("terra")
  # una foto que solo cambia de a pocos no deja textura
  expect_null(saywa:::saywa_textura_foto(foto(function(i, j) 60 + j * 0.6), campo()))
  # surcos sobre ese cambio: queda el surco, y su promedio es cero a ambos lados
  x <- saywa:::saywa_textura_foto(foto(function(i, j) 60 + j * 0.6 + 12 * (i %% 6 < 3)), campo())
  v <- terra::as.data.frame(x, xy = TRUE, na.rm = TRUE); names(v)[3] <- "v"
  expect_gt(sd(v$v), 0.2)
  expect_lt(abs(mean(v$v[v$x < 393050]) - mean(v$v[v$x > 393060])), 0.08)
})

test_that("con y sin textura el plano da los mismos numeros", {
  skip_if_not_installed("terra")
  r <- terra::rast(xmin = 392970, xmax = 393130, ymin = 8965970, ymax = 8966130, resolution = 10, crs = "EPSG:32718")
  r <- terra::init(r, "x"); r <- (r - 392970) / 400 + 0.3
  a <- saywa:::saywa_plano_indice(campo(), "ndvi", 0.1, 30, area_ha = 0.45, clases = "continuo", hecho = list(ndvi = r, fecha = as.Date("2026-12-03"), nubes = 0))
  col <- saywa:::saywa_color_indice(a)
  expect_equal(col(a$limites), c("#A50026", "#006837"))
  capa <- saywa:::saywa_indice_capa(a$r, campo(), col, lado = 300)
  im <- saywa:::saywa_canales(capa$geom_params$raster)[[4]]
  # fuera del terreno, transparente; adentro, sin huecos junto al borde
  e <- capa$geom_params
  expect_equal(mean(im > 0) * (e$xmax - e$xmin) * (e$ymax - e$ymin), as.numeric(sf::st_area(campo())), tolerance = 0.02)
  b <- saywa:::saywa_plano_indice(campo(), "ndvi", 0.1, 30, suave = FALSE, area_ha = 0.45, clases = "continuo", hecho = list(ndvi = r * 0, pix = r, fecha = as.Date("2026-12-03"), nubes = 0))
  expect_equal(b$media, a$media, tolerance = 0.01)
})

test_that("si el vuelo no cubre el terreno, las hectareas son las que vio", {
  skip_if_not_installed("terra")
  f <- tempfile(fileext = ".tif")
  r <- terra::rast(xmin = 393000, xmax = 393100, ymin = 8966000, ymax = 8966100, resolution = 0.5, crs = "EPSG:32718", nlyrs = 4)
  x <- terra::init(r[[1]], "x"); u <- (x - 393000) / 100
  r <- c(x * 0 + 0.1, 0.05 + 0.1 * (1 - u), x * 0 + 0.3, 0.2 + 0.3 * u); names(r) <- c("G_560", "R_650", "RE_730", "NIR_860")
  terra::writeRaster(r, f)
  # mitad dentro del vuelo y mitad fuera
  p <- sf::st_sfc(sf::st_polygon(list(rbind(c(393050, 8966010), c(393150, 8966010), c(393150, 8966090), c(393050, 8966090), c(393050, 8966010)))), crs = 32718)
  expect_warning(k <- saywa:::saywa_plano_indice_dron(p, list(archivos = f, indice = "ndvi"), 0.8, "continuo"), "50 %")
  expect_equal(k$dron$cubre, 0.5, tolerance = 0.02)
  expect_equal(sum(k$zonas$ha), 0.4, tolerance = 0.02)
  # sin azul no hay foto
  expect_warning(o <- saywa:::saywa_orto_layer(f, p), "azul"); expect_null(o)
})
