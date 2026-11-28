#' Georeference experimental plots
#'
#' Rotate and place the plots created by [saywa_plots()] on the real world.
#' The origin `(0, 0)`, the upper-left corner of the plot in row 1 and
#' column 1, is placed on the GPS point (`lon`, `lat`). The layout is rotated
#' clockwise by `angulo` degrees: with `angulo = 0` the columns grow to the
#' east and the rows grow to the south.
#'
#' @param plots `sf` object returned by [saywa_plots()].
#' @param lon Numeric scalar. Longitude of the origin corner (decimal degrees).
#' @param lat Numeric scalar. Latitude of the origin corner (decimal degrees).
#' @param angulo Numeric scalar. Clockwise rotation in degrees (default = 0).
#'
#' @details The calculation is done in the UTM zone of the GPS point, where
#'   units are meters, and the result is returned in WGS84 (EPSG:4326), the
#'   system used by GPS, Google Earth and web maps.
#'
#' @return An `sf` object in WGS84 (EPSG:4326).
#'
#' @export
#'
#' @examples
#'
#' plots <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
#' georef <- saywa_georef(plots, lon = -77.8712, lat = -6.2318, angulo = 20)
#'

saywa_georef <- function(plots, lon, lat, angulo = 0) {

  # param -------------------------------------------------------------------

  if(!inherits(plots, "sf")) {
    stop("'plots' must be an sf object created by saywa_plots().", call. = FALSE)
  }

  check_number <- function(value, name, min, max) {
    ok <- is.numeric(value) && length(value) == 1L && !is.na(value) &&
      value >= min && value <= max
    if(!ok) {
      stop("'", name, "' must be a single number between ", min, " and ",
           max, ".", call. = FALSE)
    }
  }

  check_number(lon, "lon", -180, 180)
  check_number(lat, "lat", -90, 90)
  check_number(angulo, "angulo", -360, 360)

  # utm zone of the gps point -----------------------------------------------

  zone <- min(floor((lon + 180) / 6) + 1, 60)
  epsg_utm <- if(lat < 0) 32700 + zone else 32600 + zone

  origin <- sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326) |>
    sf::st_transform(epsg_utm) |>
    sf::st_coordinates()

  # rotation (clockwise) and translation --------------------------------------

  theta <- angulo * pi / 180

  rotation <- matrix(
    c(cos(theta), sin(theta), -sin(theta), cos(theta)),
    nrow = 2
  )

  geometry <- sf::st_geometry(plots) * rotation + c(origin[1], origin[2])

  # back to lon/lat -----------------------------------------------------------

  sf::st_geometry(plots) <- sf::st_set_crs(geometry, epsg_utm)

  sf::st_transform(plots, 4326)
}
