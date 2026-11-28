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

  app_dir <- system.file("saywa", package = "saywa")

  if(!nzchar(app_dir) || !dir.exists(app_dir)) {
    stop("Could not find the SAYWA app. Try re-installing 'saywa'.",
         call. = FALSE)
  }

  shiny::runApp(app_dir, port = port, launch.browser = launch.browser,
                display.mode = "normal")
}
