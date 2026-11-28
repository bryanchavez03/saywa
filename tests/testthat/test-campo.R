fb <- data.frame(plots = c(101, 102, 201, 202), trt = c("A", "B", "B", "A"),
                 rows = c(1, 1, 2, 2), cols = c(1, 2, 1, 2))

test_that("las parcelas miden lo indicado", {
  p <- saywa_plots(fb, ancho = 3, largo = 4, calle = 1)
  expect_s3_class(p, "sf")
  expect_equal(nrow(p), 4)
  expect_equal(as.numeric(sf::st_area(p)), rep(12, 4))
})

test_that("filas y columnas malas dan un error claro", {
  bad <- fb; bad$rows[2] <- NA
  expect_error(saywa_plots(bad, 3, 4), "whole numbers")
  bad <- fb; bad$cols <- c("a", "b", "c", "d")
  expect_error(saywa_plots(bad, 3, 4), "whole numbers")
  expect_error(saywa_plots(fb[, c("plots", "trt")], 3, 4), "rows")
  expect_error(saywa_plots(fb, ancho = -1, largo = 4), "ancho")
})

test_that("posiciones repetidas avisan", {
  dup <- fb; dup$cols[2] <- 1
  expect_warning(saywa_plots(dup, 3, 4), "overlap")
})

test_that("georreferenciar conserva las medidas y gira", {
  p <- saywa_plots(fb, 3, 4, 1)
  for(ang in c(0, 30, -90)) {
    g <- saywa_georef(p, lon = -72.7163945, lat = -16.5919481, angulo = ang)
    expect_equal(sf::st_crs(g)$epsg, 4326L)
    area <- as.numeric(sf::st_area(sf::st_transform(g, 32718)))
    expect_equal(area, rep(12, 4), tolerance = 1e-3)
  }
  expect_error(saywa_georef(p, lon = -72, lat = 95), "lat")
  expect_error(saywa_georef(fb, lon = -72, lat = -16), "sf")
})

test_that("la zona UTM es valida en los extremos", {
  p <- saywa_plots(fb, 3, 4)
  expect_s3_class(saywa_georef(p, lon = 180, lat = 0), "sf")
  expect_s3_class(saywa_georef(p, lon = -180, lat = 10), "sf")
})

test_that("la tabla de replanteo tiene 4 esquinas por parcela", {
  p <- saywa_plots(fb, 3, 4, 1)
  t <- saywa_stakeout(p)
  expect_equal(nrow(t), 16)
  expect_equal(sort(unique(t$base_m)), c(0, 3, 4, 7))
  t2 <- saywa_stakeout(p, lon = -77.87, lat = -6.23)
  expect_true(all(c("lon", "lat") %in% names(t2)))
  expect_error(saywa_stakeout(p, lon = -77.87), "both")
})

test_that("exporta KML, GPX, GeoJSON y Shapefile", {
  g <- saywa_georef(saywa_plots(fb, 3, 4, 1), lon = -77.87, lat = -6.23)
  dir <- tempfile(); dir.create(dir)
  for(f in c("kml", "gpx", "geojson", "shp")) {
    out <- saywa_export(g, file.path(dir, "ensayo"), format = f, info = "trt")
    expect_true(file.exists(out))
    expect_gt(file.info(out)$size, 100)
  }
})

test_that("el KML escapa el texto del libro de campo", {
  evil <- fb; evil$trt <- c("<script>x</script>", "A & B", NA, "A")
  g <- saywa_georef(saywa_plots(evil, 3, 4), lon = -77.87, lat = -6.23)
  out <- saywa_export(g, tempfile(fileext = ".kml"), format = "kml", info = "trt")
  kml <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("<script>", kml, fixed = TRUE))
  expect_true(grepl("&lt;script&gt;", kml, fixed = TRUE))
  expect_false(grepl("NANANA", kml, fixed = TRUE))
  expect_silent(xml2::read_xml(out))
})

test_that("saywa_style rechaza colores invalidos", {
  expect_error(saywa_style(accent = "rojito"))
  expect_type(saywa_style(), "list")
})
