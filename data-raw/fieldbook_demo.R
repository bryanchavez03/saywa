## code to prepare `fieldbook_demo` dataset goes here

# 1. factores: un factor con 5 tratamientos
factores <- list(tratamiento = paste0("T", 1:5))

# 2. diseño RCBD con inti (es la misma función que usa tarpuy por dentro)
dsg <- inti::design_repblock(
  nfactors = 1,
  factors  = factores,
  type     = "rcbd",
  rep      = 3,
  nrows    = 3,
  zigzag   = FALSE,
  seed     = 123
)

# 3. extraer el libro de campo
fieldbook_demo <- dsg$fieldbook

usethis::use_data(fieldbook_demo, overwrite = TRUE)
