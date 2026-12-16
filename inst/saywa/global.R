# Shared by ui.R and server.R ---------------------------------------------
#
# Shiny runs global.R first, in an environment seen by both ui.R and server.R.
# The texts in two languages are built here, so the server can also use them
# (before, tr() lived in ui.R and the server stopped with
# 'could not find function "tr"').

library(shiny)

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
