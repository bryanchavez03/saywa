test_that("USDA textural classes", {
  expect_equal(saywa_textura(40, 40, 20), "Franco")
  expect_equal(saywa_textura(92, 5, 3), "Arena")
  expect_equal(saywa_textura(20, 20, 60), "Arcilloso")
  expect_equal(saywa_textura(10, 55, 35), "Franco arcillo limoso")
  expect_true(is.na(saywa_textura(NA, 40, 20)))
})

test_that("Saxton and Rawls (2006) gives their loam values", {
  w <- saywa_agua_suelo(40, 20, 2.5)
  expect_equal(round(w$cc, 2), 0.28)
  expect_equal(round(w$pmp, 2), 0.14)
  expect_gt(w$adt_mm_m, 0)
})

test_that("lab analysis interprets only with published tables", {
  a <- saywa_analisis(arena = 42, limo = 38, arcilla = 20, ph = 5.4, ce = 0.3, mo = 3.1, p = 8)
  expect_equal(a$clase[a$parametro == "pH"], "Fuertemente ácido")
  expect_equal(a$clase[a$parametro == "CE"], "No salino")
  expect_true(is.na(a$clase[a$parametro == "Materia orgánica"]))
  expect_false(is.null(attr(a, "agua")))
})

test_that("summary weights the layers by thickness", {
  x <- data.frame(profundidad = c("0-5cm", "5-15cm", "15-30cm"), desde = c(0, 5, 15),
                  hasta = c(5, 15, 30), sand = c(40, 40, 40), silt = c(40, 40, 40),
                  clay = c(20, 20, 20), phh2o = c(5, 6, 7), soc = c(20, 10, 5), cec = 10,
                  bdod = 1.3, wv0033 = c(30, 30, 30), wv1500 = c(15, 15, 15))
  r <- saywa_suelo_resumen(x, hasta = 30)
  expect_equal(r$phh2o, (5 * 5 + 6 * 10 + 7 * 15) / 30)
  expect_equal(r$cc, 0.30)
  expect_equal(r$textura, "Franco")
})

test_that("lab computations reproduce a Peruvian lab report", {
  a <- saywa_analisis(ph = 4.07, ce = 0.12, mo = 2.94, n = 0.147, p = 3.17, k2o = 91.74,
                      ca = 2.538, mg = 0.423, k_cam = 0.221, na = 0.077, al = 0.75, h = 0.5)
  v <- function(x) a$valor[a$parametro == x]
  expect_equal(round(v("CIC efectiva"), 2), 4.51)
  expect_equal(round(v("Bases cambiables"), 1), 72.3)
  expect_equal(round(v("Acidez cambiable"), 1), 27.7)
  expect_equal(round(v("Saturación de aluminio"), 1), 16.6)
  expect_equal(a$clase[a$parametro == "pH"], "Extremadamente ácido")
})

test_that("LABISAG table reproduces the classes of report LAB25-AS-1736", {
  a <- saywa_analisis(ph = 7.71, ce = 2.19, ce_unidad = "mS/m", n = 1.78, n_unidad = "mg/g",
                      p = 6.05, k = 206.59, c_org = 2.06, mo = 3.56, arena = 50, limo = 12.14,
                      arcilla = 37.86, cic = 17.10, ca = 15.60, mg = 0.83, k_cam = 0.44,
                      na = 0.24, al_h = 0, tabla = "labisag")
  cl <- function(x) a$clase[a$parametro == x]
  expect_equal(cl("pH"), "Ligeramente alcalino")
  expect_equal(cl("Nitrógeno total"), "Medio")
  expect_equal(cl("Fósforo disponible"), "Bajo")
  expect_equal(cl("Potasio disponible (K)"), "Medio")
  expect_equal(cl("Materia orgánica"), "Medio")
  expect_equal(cl("CIC"), "Bajo")
  expect_equal(cl("Mg cambiable"), "Bajo")
  expect_equal(cl("Saturación de bases"), "Alto")
  expect_equal(cl("Clase textural"), "Arcillo arenoso")
})

test_that("saywa_suelo_pixel uses the nearest pixel with soil (cities have no data)", {
  skip_if_not_installed("terra")
  m <- matrix(300, 8, 8); m[4:5, 4:5] <- -32768          # city in the middle
  r <- terra::rast(m, extent = terra::ext(-1000, 1000, -1000, 1000))
  f <- tempfile(fileext = ".tif"); terra::writeRaster(r, f, datatype = "INT2S", overwrite = TRUE)
  v <- saywa:::saywa_suelo_pixel(f, 0, 0, 2000)
  expect_equal(v[1], 300); expect_true(v[2] > 0 && v[2] < 600)
  m[] <- 250; r <- terra::rast(m, extent = terra::ext(-1000, 1000, -1000, 1000))
  terra::writeRaster(r, f, datatype = "INT2S", overwrite = TRUE)
  expect_equal(saywa:::saywa_suelo_pixel(f, 0, 0, 2000), c(250, 0))
  m[] <- -32768; r <- terra::rast(m, extent = terra::ext(-1000, 1000, -1000, 1000))
  terra::writeRaster(r, f, datatype = "INT2S", overwrite = TRUE)
  expect_true(is.na(saywa:::saywa_suelo_pixel(f, 0, 0, 2000)[1]))
  # without georeference (as ISRIC's Homolosine may arrive): centre of the box
  m <- matrix(300, 8, 8); m[4:5, 4:5] <- 0
  r <- terra::rast(m); f2 <- tempfile(fileext = ".tif")
  terra::writeRaster(r, f2, datatype = "INT2S", overwrite = TRUE)
  v <- saywa:::saywa_suelo_pixel(f2, 123456, -654321, 2000)
  expect_equal(v[1], 300); expect_true(v[2] > 0)
})

test_that("aluminium saturation goes over the effective CEC", {
  a <- saywa_analisis(ph = 4.3, cic = 15, ca = 1.2, mg = 0.4, k_cam = 0.1, na = 0.05, al = 3, h = 0.5)
  v <- function(p) a$valor[a$parametro == p]
  expect_equal(v("CIC efectiva"), 5.25)
  expect_equal(v("Saturaci\u00f3n de aluminio"), 100 * 3 / 5.25)
  expect_equal(v("Saturaci\u00f3n de bases"), 100 * 1.75 / 15)
})

test_that("headings with units are read and the rest is told", {
  r <- saywa_analisis_lote(data.frame(`P (ppm)` = "6,1", `Al+3 (meq/100g)` = "<0.1", Color = "rojo", check.names = FALSE))
  expect_equal(r$valores[["F\u00f3sforo disponible"]], 6.1)
  expect_equal(r$valores[["Al cambiable"]], 0.05)
  expect_match(paste(r$avisos, collapse = " "), "Color")
})
