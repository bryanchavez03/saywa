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

test_that("the arrows touch no map, no title and no other arrow", {
  caja <- function(x0, x1, y0, y1) matrix(c(x0, x1, y0, y1), 1, dimnames = list(NULL, c("x0", "x1", "y0", "y1")))
  a <- caja(26, 32, 18, 28); b <- caja(35, 41, 18, 28); medio <- caja(33, 34, 20, 29.6)
  for(k in c("curva", "recta", "angulo")) {
    r <- saywa:::saywa_ruta_flecha(a, b, NULL, k)
    expect_equal(r$choca, 0, info = k)
    expect_true(r$p[1, 1] > 32 && r$p[nrow(r$p), 1] < 35, info = k)
  }
  # something in between: it goes around, through the free side
  r <- saywa:::saywa_ruta_flecha(a, b, medio, "curva")
  expect_equal(r$choca, 0)
  expect_false(any(r$p[, 1] > 33 & r$p[, 1] < 34 & r$p[, 2] > 20))
  expect_length(saywa:::saywa_flechas(list(a, b, caja(26, 32, 8, 14))), 2)
  expect_null(saywa:::saywa_flechas(list(a, b), tipo = "ninguna"))
  expect_equal(saywa_style()$arrow_type, "curva"); expect_error(saywa_style(arrow_type = "otra"))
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
