test_that("saywa_indices describe each index", {
  idx <- saywa_indices()
  expect_true(all(c("ndvi", "ndre", "ndmi", "ndwi", "vhi") %in% names(idx)))
  for(i in idx) {
    expect_true(all(c("sigla", "formula", "clases", "fuente") %in% names(i)))
    # classes are ordered and cover the range of the index
    expect_true(all(diff(i$clases$desde) > 0))
    expect_equal(i$clases$hasta[nrow(i$clases)], i$rango[2])
  }
})

test_that("saywa_koppen classifies desert coast and rainforest", {
  costa <- data.frame(tmed = c(21, 21.6, 21.4, 19.5, 18.2, 17, 16.6, 16.8, 16.9, 17.6, 18.3, 19.5),
                      pp = c(26, 39, 16, 3, 1, 1, 2, 1, 1, 1, 1, 6))
  selva <- data.frame(tmed = c(26.5, 26.5, 26.5, 26.2, 25.5, 24.8, 24.5, 25.5, 26.5, 27, 26.8, 26.5),
                      pp = c(220, 240, 250, 190, 120, 70, 60, 80, 120, 180, 200, 210))
  expect_equal(saywa_koppen(costa, lat = -16.6)$codigo, "BWh")
  expect_equal(saywa_koppen(selva, lat = -8.6)$codigo, "Af")
})
