#' Stakeout table for the field
#'
#' Table with the position of the four corners of each plot, measured from
#' the origin corner (upper-left corner of plot in row 1 and column 1). Use it
#' with a measuring tape: walk `base_m` meters along the baseline (direction of
#' the columns) and then `perp_m` meters at a right angle (direction of the
#' rows). This is more precise than a phone GPS, which has an error of
#' 3 to 5 meters.
#'
#' @param plots `sf` object returned by [saywa_plots()].
#' @param lon Numeric scalar. Optional longitude of the origin corner. When
#'   `lon`, `lat` are given, the GPS coordinates of each corner are added.
#' @param lat Numeric scalar. Optional latitude of the origin corner.
#' @param angulo Numeric scalar. Clockwise rotation in degrees (default = 0).
#'
#' @return A data frame with one row per corner: plot, corner, distance along
#'   the baseline (`base_m`), distance at a right angle (`perp_m`) and,
#'   optionally, `lon` and `lat`.
#'
#' @export
#'
#' @examples
#'
#' plots <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
#' saywa_stakeout(plots)
#'

saywa_stakeout <- function(plots, lon = NULL, lat = NULL, angulo = 0) {

  # param -------------------------------------------------------------------

  if(!inherits(plots, "sf") || !is.na(sf::st_crs(plots))) {
    stop("'plots' must be the sf object returned by saywa_plots() ",
         "(in meters, before saywa_georef()).", call. = FALSE)
  }

  if(xor(is.null(lon), is.null(lat))) {
    stop("Indica 'lon' y 'lat' juntos, o ninguno de los dos.", call. = FALSE)
  }

  # corners of each plot ------------------------------------------------------

  corner_names <- c("1 sup-izq", "2 sup-der", "3 inf-der", "4 inf-izq")

  ids <- if("plots" %in% names(plots)) plots$plots else seq_len(nrow(plots))

  table <- do.call(rbind, lapply(seq_len(nrow(plots)), function(i) {

    xy <- sf::st_coordinates(sf::st_geometry(plots)[[i]])[1:4, c("X", "Y")]

    data.frame(
      plots = ids[i],
      esquina = corner_names,
      base_m = round(xy[, "X"], 2),
      perp_m = round(-xy[, "Y"], 2),
      row.names = NULL
    )
  }))

  # optional gps coordinates --------------------------------------------------

  if(!is.null(lon)) {

    points <- sf::st_as_sf(
      data.frame(x = table$base_m, y = -table$perp_m),
      coords = c("x", "y")
    )

    gps <- sf::st_coordinates(
      saywa_georef(points, lon = lon, lat = lat, angulo = angulo)
    )

    table$lon <- round(gps[, "X"], 7)
    table$lat <- round(gps[, "Y"], 7)
  }

  table
}
