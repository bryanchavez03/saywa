# Shared by ui.R and server.R ---------------------------------------------
#
# Shiny runs global.R first, in an environment seen by both ui.R and server.R.
# The texts in two languages are built here, so the server can also use them
# (before, tr() lived in ui.R and the server stopped with
# 'could not find function "tr"').

library(shiny)

# the 3D of the drone goes in the page: rgl must not open windows of its own
options(rgl.useNULL = TRUE)

# drone DSM/DTM GeoTIFFs are large; lift Shiny's 5 MB upload cap (local use).
# On shinyapps.io the platform still imposes its own limit.
options(shiny.maxRequestSize = 1024 * 1024^2)

# text in two languages: both are sent, the ES/EN selector shows one ---------

tr <- function(es, en) {
  tagList(span(class = "lang-es", es), span(class = "lang-en", en))
}

tr_html <- function(es, en) {
  tagList(div(class = "lang-es", HTML(es)), div(class = "lang-en", HTML(en)))
}

# fonts: the ones of the package, others of Google Fonts and the installed ones;
# any other name of Google Fonts can be typed
letra_opciones <- local({
  d <- saywa::saywa_letras_disponibles()
  g <- function(o) { x <- d[d$origen == o, ]; stats::setNames(as.list(x$letra), if(o == "computadora") x$letra else paste0(x$letra, " (", x$uso, ")")) }
  pc <- g("computadora")
  if(!"Arial" %in% unlist(pc)) pc <- c(list(Arial = "Arial"), pc)
  list("De tu computadora" = pc, "Google Fonts (incluidas)" = g("incluida"), "Google Fonts (se descargan)" = g("google"))
})
letra_input <- function(id) {
  selectizeInput(id, tr("Letra", "Font"), choices = letra_opciones, selected = "Arial", width = "100%",
                 options = list(create = TRUE, createOnBlur = TRUE, maxItems = 1))
}
