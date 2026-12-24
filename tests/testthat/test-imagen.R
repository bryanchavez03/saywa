test_that("las imagenes compactas tienen los colores y la posicion de antes", {
  skip_if_not_installed("terra")
  r <- terra::rast(ncols = 3, nrows = 2, xmin = 0, xmax = 3, ymin = 0, ymax = 2, nlyrs = 3, crs = "EPSG:32718")
  terra::values(r) <- cbind(c(255, 0, 0, 10, 200, NA), c(0, 255, 0, 20, 100, NA), c(0, 0, 255, 30, 50, NA))
  l <- saywa:::saywa_raster_layer(r); k <- saywa:::saywa_canales(l$geom_params$raster)
  expect_equal(k[[1]], rbind(c(255, 0, 0), c(10, 200, 255))); expect_equal(k[[3]], rbind(c(0, 0, 255), c(30, 50, 255)))
  expect_equal(saywa:::saywa_canales(saywa:::saywa_raster_layer(r, "transparente")$geom_params$raster)[[4]], rbind(rep(255, 3), c(255, 255, 0)))
  # drawn, the first pixel is above at the left (each system smooths its own way: only the
  # strongest colour of the middle of a cell is looked at)
  skip_if_not_installed("ragg"); skip_if_not_installed("png")
  f <- tempfile(fileext = ".png"); ragg::agg_png(f, 300, 200); on.exit(unlink(f))
  print(ggplot2::ggplot() + l + ggplot2::coord_equal(xlim = c(0, 3), ylim = c(0, 2), expand = FALSE) + ggplot2::theme_void()); grDevices::dev.off()
  p <- png::readPNG(f)[, , 1:3]
  expect_equal(which.max(p[40, 40, ]), 1); expect_equal(which.max(p[40, 150, ]), 2); expect_equal(which.max(p[40, 260, ]), 3); expect_lt(sum(p[160, 40, ]), 0.6)
  z <- saywa:::saywa_canales(saywa:::saywa_paleta(c(1L, NA, 2L, 1L), c("#102030", "#FFFFFF"), 2, 2))
  expect_equal(z[[1]][1, 1], 16); expect_equal(z[[4]], rbind(c(255, 0), c(255, 255)))
})

test_that("una lamina no arrastra lo que hubo donde se hizo", {
  # memory is looked at, not the size of the layers: with ggplot2 installed from its source,
  # that size also counts the code of ggplot2
  libre <- new.env()
  hace <- function(nombre, soltar = saywa:::saywa_suelta) {
    grande <- new.env(); reg.finalizer(grande, function(e) assign(nombre, TRUE, envir = libre)); d <- data.frame(x = 1:2, y = 1:2)
    soltar(ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$y)) + ggplot2::geom_point(ggplot2::aes(colour = factor(.data$x))) + ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1))
  }
  p <- hace("suelta"); q <- hace("sujeta", identity)
  hace("otra"); hace("otra"); for(i in 1:3) gc()   # ggplot2 itself keeps the last one
  expect_true(isTRUE(libre$suelta)); expect_null(libre$sujeta)
  f <- tempfile(fileext = ".png"); expect_no_error(suppressMessages(ggplot2::ggsave(f, p, width = 3, height = 3))); expect_gt(file.size(f), 1000)
  expect_equal(ggplot2::layer_data(p, 1), ggplot2::layer_data(q, 1))
})

test_that("soltar no cambia un aes que usa algo de su funcion", {
  hace <- function() { k <- 10; doble <- function(v) v * k; d <- data.frame(x = 1:2, y = 1:2)
    saywa:::saywa_suelta(ggplot2::ggplot(d, ggplot2::aes(.data$x * k, doble(.data$y))) + ggplot2::geom_point(ggplot2::aes(size = y))) }
  l <- ggplot2::layer_data(hace(), 1)
  expect_equal(l$x, c(10, 20)); expect_equal(l$y, c(10, 20))
})
