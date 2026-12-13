#' Saywa app
#'
#' Open the SAYWA web application: load a fieldbook (TARPUY, Excel or Google
#' Sheets), place the experiment on the satellite image, edit the location
#' map sheet (texts, colors, basemap) and download the files for the field.
#'
#' @param port Numeric scalar. Port used by the app (default = 1231, so it can
#'   run together with TARPUY, which uses 1221).
#' @param launch.browser Logical. Open the app in the web browser
#'   (default = `TRUE`).
#'
#' @return Runs the Shiny application.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' saywa()
#'
#' }

saywa <- function(port = 1231, launch.browser = TRUE) {

  needed <- c("shiny", "bslib", "shinydashboard", "leaflet", "DT", "readxl",
              "colourpicker", "writexl", "jsonlite", "curl")
  missing <- needed[!vapply(needed, requireNamespace, logical(1),
                            quietly = TRUE)]

  if(length(missing) > 0) {
    stop("The app needs these packages: ", paste(missing, collapse = ", "),
         "\ninstall.packages(c(\"", paste(missing, collapse = "\", \""), "\"))",
         call. = FALSE)
  }

  # minimum versions: older ones open the app but break it (shiny < 1.8.1 has
  # no ExtendedTask and the whole server stops)
  minimum <- c(shiny = "1.8.1", bslib = "0.7.0", htmltools = "0.5.8")
  old <- names(minimum)[vapply(names(minimum), function(p)
    utils::packageVersion(p) < minimum[[p]], logical(1))]
  if(length(old) > 0) {
    stop("SAYWA needs newer versions of: ",
         paste0(old, " (>= ", minimum[old], ", you have ",
                vapply(old, function(p) as.character(utils::packageVersion(p)), ""), ")",
                collapse = ", "),
         "\nUpdate them and restart R:\ninstall.packages(c(\"",
         paste(old, collapse = "\", \""), "\"))", call. = FALSE)
  }

  # optional packages: the app works without them, with less
  optional <- c(mirai = "la l\u00e1mina se arma sin barra de avance y la app espera",
                geoperu = "no hay l\u00e1mina en el Per\u00fa (l\u00edmites del INEI)",
                maptiles = "la l\u00e1mina sale sin imagen de fondo",
                terra = "no hay \u00edndices (NDVI...), altitud ni pendiente",
                elevatr = "no hay fondo de altitud ni de pendiente",
                osmdata = "la l\u00e1mina sale sin r\u00edos ni v\u00edas")
  miss <- names(optional)[!vapply(names(optional), requireNamespace, logical(1), quietly = TRUE)]
  if(length(miss) > 0) {
    message("SAYWA funciona, pero faltan paquetes opcionales:\n",
            paste0("  - ", miss, ": ", optional[miss], collapse = "\n"),
            "\nPara tener todo: install.packages(c(\"", paste(miss, collapse = "\", \""), "\"))")
  }

  app_dir <- system.file("saywa", package = "saywa")

  if(!nzchar(app_dir) || !dir.exists(app_dir)) {
    stop("Could not find the SAYWA app. Try re-installing 'saywa'.",
         call. = FALSE)
  }

  shiny::runApp(app_dir, port = port, launch.browser = launch.browser,
                display.mode = "normal")
}
