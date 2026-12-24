# Saywa en shinyapps.io
# rsconnect::deployApp("deploy", appName = "saywa")
#
# saywa debe estar instalado desde GitHub (no desde la carpeta local) para que
# shinyapps.io pueda instalarlo: remotes::install_github("bryanchavez03/saywa")

library(saywa)

# shinyapps.io: sin limite propio la lamina podia quedarse esperando a un
# servidor de mapas que no responde
options(saywa.sheet_timeout = 360, saywa.osm_budget = 45, saywa.mirai = FALSE,
        # 1 GB de memoria para todos: imagenes con los pixeles justos
        saywa.ligero = TRUE)

# paquetes que la app usa por dentro (Suggests de saywa): se listan aqui para que
# shinyapps.io los instale; este bloque nunca se ejecuta
if (FALSE) {
  library(shiny); library(bslib); library(shinydashboard); library(leaflet)
  library(DT); library(readxl); library(colourpicker); library(writexl)
  library(jsonlite); library(curl); library(googlesheets4); library(htmltools)
  library(geoperu); library(maptiles); library(terra); library(osmdata)
  library(xml2); library(elevatr); library(nasapower); library(qrcode)
  library(systemfonts); library(showtext); library(sysfonts); library(png); library(rgl); library(jpeg); library(ragg)
  library(mirai); library(promises); library(svglite)
  library(inti); library(agricolae); library(ggplot2); library(ggrepel); library(lwgeom)
}

shiny::shinyAppDir(system.file("saywa", package = "saywa"))
