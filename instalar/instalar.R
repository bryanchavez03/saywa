# Instala SAYWA y deja su icono en el escritorio (Mac, Windows y Linux).
# En R o RStudio, pegar:
#   source("https://raw.githubusercontent.com/bryanchavez03/saywa/v030/instalar/instalar.R", encoding = "UTF-8")
local({
  rama <- "v030"
  cat("\n== Instalando SAYWA. La primera vez puede tardar de 5 a 20 minutos ==\n\n")
  if(getRversion() < "4.1.0") stop("SAYWA necesita R 4.1 o mas nuevo; tienes ", getRversion(),
                                   ". Descargalo de https://cran.r-project.org", call. = FALSE)
  if("saywa" %in% loadedNamespaces()) stop("SAYWA esta abierto: reinicia R y pega la linea otra vez.", call. = FALSE)
  # without permission in the library of R (usual on Windows), the one of the user
  if(file.access(.libPaths()[1], 2) != 0) {
    u <- strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep)[[1]][1]
    dir.create(u, recursive = TRUE, showWarnings = FALSE); .libPaths(c(u, .libPaths()))
  }
  viejo <- options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 900,
                   install.packages.compile.from.source = "never")
  on.exit(options(viejo))
  if(!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
  # what the app needs, and what makes it complete
  need <- c("shiny", "bslib", "shinydashboard", "leaflet", "DT", "readxl", "colourpicker", "writexl", "jsonlite", "curl",
            "httpuv", "sf", "ggplot2", "cowplot")
  mas <- c("mirai", "promises", "geoperu", "maptiles", "terra", "elevatr", "osmdata", "lwgeom", "ggrepel", "ragg", "systemfonts",
           "showtext", "sysfonts", "png", "jpeg", "rgl", "qrcode", "xml2", "svglite", "nasapower", "googlesheets4", "htmltools",
           "inti", "agricolae")
  falta <- function(x) x[!vapply(x, requireNamespace, logical(1), quietly = TRUE)]
  if(length(f <- falta(c(need, mas)))) install.packages(f)
  # old versions of these open the app but break it
  for(p in c("shiny", "bslib", "htmltools")) if(requireNamespace(p, quietly = TRUE) &&
      packageVersion(p) < c(shiny = "1.8.1", bslib = "0.7.0", htmltools = "0.5.8")[[p]]) install.packages(p)
  if(length(f <- falta(need))) stop("No se pudieron instalar: ", paste(f, collapse = ", "),
                                    ". Revisa tu internet y pega la linea otra vez.", call. = FALSE)
  remotes::install_github("bryanchavez03/saywa", ref = rama, upgrade = "never", force = TRUE)
  if(!requireNamespace("saywa", quietly = TRUE)) stop("No se pudo instalar SAYWA. Manda una captura de este texto.", call. = FALSE)
  if(length(f <- falta(mas))) cat("\nSAYWA funciona, pero sin estos extras: ", paste(f, collapse = ", "), "\n", sep = "")
  saywa::saywa_acceso()
  cat("\n== Listo. Cierra R y abre SAYWA con doble clic en el icono del escritorio ==\n")
})
