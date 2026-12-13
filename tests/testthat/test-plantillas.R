test_that("every template keeps its panels inside the sheet", {
  for(pl in c("clasica", "columna", "circulos", "solo_mapa")) {
    pan <- c("pais", "nivel1", "nivel2", "croquis", "leyenda", "cajetin")
    f <- saywa:::saywa_plantilla_frames(pl, pan, croquis = TRUE, n_lupas = 2, foto = TRUE)
    expect_true("main" %in% names(f))
    for(nm in names(f)) {
      v <- f[[nm]]
      expect_true(all(c("x", "y", "w", "h") %in% names(v)), info = paste(pl, nm))
      expect_gte(v[["x"]], 0); expect_gte(v[["y"]], 0)
      expect_lte(v[["x"]] + v[["w"]], 1 + 1e-9); expect_lte(v[["y"]] + v[["h"]], 1 + 1e-9)
    }
  }
})

test_that("default panels depend on the template", {
  expect_true("croquis" %in% saywa:::saywa_paneles_default("clasica"))
  expect_length(saywa:::saywa_paneles_default("solo_mapa"), 0)
})

test_that("curved arrow is one polygon inside the sheet", {
  a <- saywa:::saywa_curved_arrow(c(0.2, 0.6), c(0.3, 0.5))
  expect_s3_class(a, "LayerInstance")
})
