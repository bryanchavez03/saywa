test_that("cada marco y cada norte se dibuja dentro del mapa", {
  bb <- c(xmin = 182000, ymin = 9308000, xmax = 182390, ymax = 9308384)
  f <- tempfile(fileext = ".pdf"); grDevices::pdf(f); on.exit(grDevices::dev.off())
  dentro <- function(l) {
    g <- ggplot2::ggplot_build(ggplot2::ggplot() + l)$data
    x <- unlist(lapply(g, function(d) d[names(d) %in% c("x", "xmin", "xmax", "xend")])); y <- unlist(lapply(g, function(d) d[names(d) %in% c("y", "ymin", "ymax", "yend")]))
    all(x >= bb[["xmin"]] - 1e-6 & x <= bb[["xmax"]] + 1e-6) && all(y >= bb[["ymin"]] - 1e-6 & y <= bb[["ymax"]] + 1e-6)
  }
  for(m in setdiff(eval(formals(saywa_style)$marco), "simple")) {
    expect_true(dentro(saywa:::saywa_marco_diseno(bb, 15, m, seq(182050, 182350, 50), seq(9308050, 9308350, 50))), info = m)
    expect_true(dentro(saywa:::saywa_marco_diseno(bb, 15, m)), info = m)
  }
  for(n in eval(formals(saywa_style)$norte)) expect_true(dentro(saywa:::saywa_north(sf::st_as_sfc(sf::st_bbox(bb, crs = 32718)), "", n)), info = n)
  expect_error(saywa_style(marco = "otro"))
})

test_that("la rosa pone el este a la derecha y el oeste a la izquierda", {
  bb <- c(xmin = 0, ymin = 0, xmax = 100, ymax = 100)
  l <- saywa:::saywa_norte_diseno(bb, "", "rosa")
  t <- do.call(rbind, lapply(l, function(k) if(!is.null(k$aes_params$label)) data.frame(l = k$aes_params$label, k$data[c("x", "y")])))
  p <- function(q) t[t$l == q, ]
  expect_gt(p("E")$x, p("O")$x); expect_gt(p("N")$y, p("S")$y)
  expect_equal(p("E")$y, p("O")$y); expect_equal(p("N")$x, p("S")$x)
})

test_that("los rios y lagos del Peru vienen con el paquete", {
  a <- saywa:::saywa_agua_mundo(); s2 <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(s2)))
  expect_true(all(c("Ucayali", "Amazonas", "Huallaga", "Lago Titicaca") %in% a$nombre))
  expect_true(all(sf::st_is_valid(a[a$tipo == "lago", ])))
})
