test_that("saywa_riego follows the FAO-56 water balance", {
  clima <- data.frame(fecha = as.Date("2026-09-01") + 0:29, et0 = rep(4.5, 30),
                      lluvia = c(rep(0, 20), 12, rep(0, 9)))
  x <- saywa_riego(clima, siembra = as.Date("2026-09-01"), kc = 1.05, cc = 0.25, pmp = 0.12,
                   zr = 0.5, p = 0.5, eficiencia = 0.9, area_ha = 1, caudal_m3h = 20)
  expect_equal(x$parametros$adt, 65)
  expect_equal(x$parametros$afa, 32.5)
  # first irrigation when depletion passes 32.5 mm: day 7 (7 x 4.725 mm)
  expect_equal(x$calendario$fecha[1], as.Date("2026-09-07"))
  expect_equal(x$calendario$riego_neto[1], 7 * 4.725)
  expect_equal(x$calendario$volumen_m3[1], 7 * 4.725 / 0.9 * 10)
  # water balance closes: ETc = effective rain + net irrigation + change in storage
  d <- x$diario
  expect_equal(sum(d$etc), sum(d$lluvia_efectiva) + sum(d$riego_neto) + d$agotamiento[nrow(d)])
})

test_that("no volume or duration without area and flow", {
  clima <- data.frame(fecha = as.Date("2026-09-01") + 0:9, et0 = 5, lluvia = 0)
  x <- saywa_riego(clima, siembra = as.Date("2026-09-01"), kc = 1, cc = 0.25, pmp = 0.12, zr = 0.3)
  expect_true(all(is.na(x$diario$volumen_m3)))
  expect_true(is.na(x$resumen$volumen_m3))
})

test_that("Kc curve follows the four FAO-56 stages", {
  k <- saywa:::saywa_kc_curve(0:60, c(0.3, 1.2, 0.6), c(10, 20, 20, 10))
  expect_equal(k[c(1, 11, 31, 51, 61)], c(0.3, 0.3, 1.2, 1.2, 0.6))
  expect_equal(k[21], 0.75)
})
