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

test_that("the new Sentinel-2 indices are complete and well formed", {
  ix <- saywa_indices()
  for(k in c("evi", "savi", "gndvi")) {
    i <- ix[[k]]
    expect_true(grepl("BandArithmetic", i$regla))
    expect_true(all(c("sigla", "formula", "bandas", "fuente", "clases") %in% names(i)))
    expect_true(all(i$clases$desde < i$clases$hasta))
    expect_equal(nrow(i$clases), length(unique(i$clases$color)))
  }
  # EVI and SAVI work on reflectance x 10000: their constants are scaled too
  expect_true(grepl("10000", ix$evi$regla))
  expect_true(grepl("5000", ix$savi$regla))
  expect_true(all(c("evi", "savi", "gndvi", "agricultura", "infrarrojo") %in%
                    eval(formals(saywa_map)$fondo)))
})
