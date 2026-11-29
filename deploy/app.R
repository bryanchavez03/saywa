# Saywa en shinyapps.io
# rsconnect::deployApp("deploy", appName = "saywa")
#
# saywa debe estar instalado desde GitHub (no desde la carpeta local) para que
# shinyapps.io pueda instalarlo: remotes::install_github("bryanchavez03/saywa")

library(saywa)

# paquetes que la app usa por dentro (Suggests de saywa): se listan aqui para que
# shinyapps.io los instale; este bloque nunca se ejecuta
if (FALSE) {
  library(shiny); library(bslib); library(shinydashboard); library(leaflet)
  library(DT); library(readxl); library(colourpicker); library(writexl)
  library(jsonlite); library(curl); library(googlesheets4); library(htmltools)
  library(geoperu); library(maptiles); library(terra); library(osmdata)
  library(xml2); library(elevatr); library(nasapower); library(qrcode)
  library(systemfonts); library(png)
}

shiny::shinyAppDir(system.file("saywa", package = "saywa"))
