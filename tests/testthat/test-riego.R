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

test_that("past irrigations, growing roots and stress close the balance", {
  f <- as.Date("2026-09-01") + 0:99
  cl <- data.frame(fecha = f, et0 = 5, lluvia = rep(c(0, 0, 0, 8), 25))
  x <- saywa_riego(cl, siembra = f[1], kc = c(0.4, 1.15, 0.5), etapas = c(20, 30, 30, 20), cc = 0.25,
                   pmp = 0.12, zr = 0.6, zr_ini = 0.15, eficiencia = 0.8,
                   riegos = data.frame(fecha = f[30], mm = 20), planificar_desde = f[70], hoy = f[70])
  d <- x$diario
  expect_equal(sum(d$etc_real), sum(d$lluvia_efectiva) + sum(d$riego_neto) + d$agotamiento[100])
  expect_gt(x$resumen$dias_estres, 0)
  expect_equal(d$riego_bruto[30], 20)
  expect_true(all(x$calendario$fecha[x$calendario$riego == "Por hacer"] >= f[70]))
})

test_that("the typical year keeps real days", {
  h <- data.frame(fecha = as.Date("2015-01-01") + 0:4000, et0 = 4)
  h$lluvia <- ifelse(seq_len(4001) %% 10 == 0, 20 + as.integer(format(h$fecha, "%Y")) - 2015, 0)
  a0 <- as.Date(paste0(2024:2016, "-02-01"))
  n <- saywa_normal_series(h, as.Date("2027-02-01"), a0, 50, "tipico")
  expect_equal(n$fecha[1], as.Date("2027-02-01"))
  expect_equal(sum(n$lluvia > 0), 5)
  expect_length(attr(n, "series"), 9)
})

test_that("the last years are asked in short pieces and one failure does not stop it", {
  skip_if_not_installed("curl"); skip_if_not_installed("jsonlite")
  old <- options(saywa.meteo_espera = 0); on.exit(options(old))
  pedidos <- character(0)
  local_mocked_bindings(saywa_meteo_get = function(base, query) {
    pedidos <<- c(pedidos, query$start_date)
    if(length(unique(pedidos)) == 3) stop("limite")
    f <- seq(as.Date(query$start_date), as.Date(query$end_date), "day")
    list(daily = list(time = as.list(format(f)), precipitation_sum = as.list(rep(1, length(f))),
                      et0_fao_evapotranspiration = as.list(rep(4, length(f)))))
  })
  d <- Sys.Date() + 16
  x <- saywa_clima_normal(-6.111, -77.222, d, d + 59)
  expect_equal(nrow(x), 60); expect_length(attr(x, "series"), 9)
  local_mocked_bindings(saywa_meteo_get = function(...) stop("limite por minuto"))
  expect_error(saywa_clima_normal(-7.5, -77.5, d, d + 59), "limite por minuto")
})
