test_that("the fonts of the package are complete and usable", {
  skip_if_not_installed("systemfonts")
  for(f in saywa_letras_incluidas()) {
    expect_length(saywa_letra_archivos(f), 4)
    expect_equal(sub(" saywa$", "", saywa_font(f)), f)
    expect_true(file.exists(system.file("fonts", paste0("OFL-", gsub(" ", "", f), ".txt"), package = "saywa")))
  }
  expect_equal(saywa_font("sans"), "sans")
  expect_equal(saywa_font(""), "sans")
  expect_equal(saywa_font(NULL), "sans")
})
