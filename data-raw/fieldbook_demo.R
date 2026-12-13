## code to prepare `fieldbook_demo` dataset goes here

# 1. factores: una lista con nombre (Tratamiento =  T1, T2, T3, T4, T5)

factores <- list(tratamiento = paste0("T", 1:5))

# 2. diseño con inti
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

inti::tarpuy_plotdesign(dsg)

usethis::use_data(fieldbook_demo, overwrite = TRUE)
