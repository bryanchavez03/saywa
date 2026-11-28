#' Export georeferenced plots
#'
#' Save the plots created by [saywa_georef()] in formats used in the field and
#' in GIS software.
#'
#' @param georef `sf` object returned by [saywa_georef()].
#' @param file Character scalar. Output file path. The extension is added
#'   automatically when it is missing.
#' @param format Character scalar. One of `"kml"` (Google Earth and mobile
#'   apps), `"gpx"` (GPS: one waypoint at the center of each plot), `"shp"`
#'   (QGIS / ArcGIS) or `"geojson"` (web maps).
#' @param label Character scalar. Column used as the plot name
#'   (default = `"plots"`).
#' @param info Character scalar. Column used as the plot description, for
#'   example the treatment. When `NULL` no description is added.
#'
#' @return The output file path, invisibly.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' plots  <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
#' georef <- saywa_georef(plots, lon = -77.8712, lat = -6.2318, angulo = 20)
#'
#' saywa_export(georef, "ensayo", format = "kml", info = "tratamiento")
#' saywa_export(georef, "ensayo", format = "gpx", info = "tratamiento")
#'
#' }

saywa_export <- function(georef,
                         file,
                         format = c("kml", "gpx", "shp", "geojson"),
                         label = "plots",
                         info = NULL) {

  # param -------------------------------------------------------------------

  format <- match.arg(format)

  if(!inherits(georef, "sf") || is.na(sf::st_crs(georef))) {
    stop("'georef' must be an sf object created by saywa_georef().",
         call. = FALSE)
  }

  if(!is.character(file) || length(file) != 1L || !nzchar(file)) {
    stop("'file' must be a single file path.", call. = FALSE)
  }

  for(column in c(label, info)) {
    if(!column %in% names(georef)) {
      stop("Column '", column, "' not found in 'georef'.", call. = FALSE)
    }
  }

  if(!grepl(paste0("\\.", format, "$"), file, ignore.case = TRUE)) {
    file <- paste0(file, ".", format)
  }

  georef <- sf::st_transform(georef, 4326)

  # overwrite previous files --------------------------------------------------

  if(format == "shp") {
    old <- paste0(sub("\\.shp$", "", file), c(".shp", ".shx", ".dbf", ".prj", ".cpg"))
    file.remove(old[file.exists(old)])
  } else if(file.exists(file)) {
    file.remove(file)
  }

  # name and description -----------------------------------------------------

  name <- as.character(georef[[label]])

  description <- if(is.null(info)) {
    rep("", nrow(georef))
  } else {
    paste(info, georef[[info]], sep = ": ")
  }

  # export --------------------------------------------------------------------

  if(format == "kml") {

    out <- sf::st_sf(
      Name = name,
      Description = description,
      geometry = sf::st_geometry(georef)
    )

    sf::st_write(out, file, driver = "KML", quiet = TRUE)

  } else if(format == "gpx") {

    # one waypoint at the center of each plot (computed in meters) -----------

    zone <- floor((mean(sf::st_bbox(georef)[c(1, 3)]) + 180) / 6) + 1
    lat <- mean(sf::st_bbox(georef)[c(2, 4)])
    epsg_utm <- if(lat < 0) 32700 + zone else 32600 + zone

    centers <- georef |>
      sf::st_geometry() |>
      sf::st_transform(epsg_utm) |>
      sf::st_centroid() |>
      sf::st_transform(4326)

    out <- sf::st_sf(name = name, desc = description, geometry = centers)

    sf::st_write(out, file, driver = "GPX", layer = "waypoints",
                 quiet = TRUE)

  } else if(format == "shp") {

    sf::st_write(georef, file, quiet = TRUE)

  } else {

    sf::st_write(georef, file, driver = "GeoJSON",
                 quiet = TRUE)
  }

  invisible(file)
}
