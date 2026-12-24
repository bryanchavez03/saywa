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
  hace <- function() { grande <- runif(2e6); d <- data.frame(x = 1, y = 1)
    saywa:::saywa_suelta(ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$y)) + ggplot2::geom_point() + ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1)) }
  p <- hace(); expect_lt(length(serialize(p$layers, NULL)), 5e6)
  f <- tempfile(fileext = ".png"); expect_no_error(suppressMessages(ggplot2::ggsave(f, p, width = 3, height = 3))); expect_gt(file.size(f), 1000)
})
