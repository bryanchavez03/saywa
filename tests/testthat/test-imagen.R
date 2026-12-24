test_that("las imagenes compactas tienen los colores y la posicion de antes", {
  skip_if_not_installed("terra")
  r <- terra::rast(ncols = 3, nrows = 2, xmin = 0, xmax = 3, ymin = 0, ymax = 2, nlyrs = 3, crs = "EPSG:32718")
  terra::values(r) <- cbind(c(255, 0, 0, 10, 200, NA), c(0, 255, 0, 20, 100, NA), c(0, 0, 255, 30, 50, NA))
  l <- saywa:::saywa_raster_layer(r); k <- saywa:::saywa_canales(l$geom_params$raster)
  expect_equal(k[[1]], rbind(c(255, 0, 0), c(10, 200, 255))); expect_equal(k[[3]], rbind(c(0, 0, 255), c(30, 50, 255)))
  expect_equal(saywa:::saywa_canales(saywa:::saywa_raster_layer(r, "transparente")$geom_params$raster)[[4]], rbind(rep(255, 3), c(255, 255, 0)))
  # drawn, the first pixel is above at the left
  f <- tempfile(fileext = ".png"); grDevices::png(f, 300, 200); on.exit(unlink(f))
  print(ggplot2::ggplot() + l + ggplot2::xlim(0, 3) + ggplot2::ylim(0, 2) + ggplot2::coord_equal(expand = FALSE) + ggplot2::theme_void()); grDevices::dev.off()
  p <- png::readPNG(f)[, , 1:3]; expect_equal(p[50, 50, ], c(1, 0, 0), tolerance = 0.03); expect_equal(p[50, 250, ], c(0, 0, 1), tolerance = 0.03); expect_equal(255 * p[150, 50, ], c(10, 20, 30), tolerance = 0.15)
  z <- saywa:::saywa_canales(saywa:::saywa_paleta(c(1L, NA, 2L, 1L), c("#102030", "#FFFFFF"), 2, 2))
  expect_equal(z[[1]][1, 1], 16); expect_equal(z[[4]], rbind(c(255, 0), c(255, 255)))
})

test_that("una lamina no arrastra lo que hubo donde se hizo", {
  hace <- function() { grande <- runif(2e6); d <- data.frame(x = 1, y = 1)
    saywa:::saywa_suelta(ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$y)) + ggplot2::geom_point() + ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1)) }
  p <- hace(); expect_lt(length(serialize(p$layers, NULL)), 5e6)
  f <- tempfile(fileext = ".png"); expect_no_error(suppressMessages(ggplot2::ggsave(f, p, width = 3, height = 3))); expect_gt(file.size(f), 1000)
})
