test_that("liming follows Cochrane et al. (1980)", {
  a <- saywa_encalado(3, 1.2, 0.4, ras = 25, da = 1.2)
  expect_equal(a$meq_ca, 1.5 * (3 - 25 * 4.6 / 100))
  expect_equal(a$caco3_t_ha, a$meq_ca * 1.2)
  # over the exchangeable aluminium the factor is 2
  b <- saywa_encalado(3, 1.2, 0.4, ras = 10, da = 1, profundidad = 10, prnt = 80)
  expect_equal(b$factor, 2)
  expect_equal(b$producto_t_ha, 2 * (3 - 0.46) / 2 / 0.8)
  expect_equal(saywa_encalado(0.1, 5, 1, ras = 20, da = 1)$caco3_t_ha, 0)
  expect_error(saywa_encalado(3, 1, 1, ras = NA, da = 1), "tolera")
})
