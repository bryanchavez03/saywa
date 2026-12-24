#' Experimental plots in real dimensions
#'
#' Convert the fieldbook layout (`rows` and `cols`) into polygons in meters.
#' The upper-left corner of the plot in row 1 and column 1 is the origin
#' `(0, 0)`. Columns grow to the right (x) and rows grow downwards (negative y),
#' the same orientation used by the TARPUY sketch.
#'
#' @param data Fieldbook data frame with `rows` and `cols` columns.
#' @param ancho Numeric scalar. Plot width in meters (x direction).
#' @param largo Numeric scalar. Plot length in meters (y direction).
#' @param calle Numeric scalar. Space between plots in meters (default = 0).
#'
#' @return An `sf` object with one polygon per plot and all fieldbook columns.
#'
#' @export
#'
#' @examples
#'
#' plots <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
#' plot(sf::st_geometry(plots))
#'

saywa_plots <- function(data, ancho, largo, calle = 0) {

  # param -------------------------------------------------------------------

  if(!is.data.frame(data)) {
    stop("'data' debe ser una tabla (data.frame) con el libro de campo.", call. = FALSE)
  }

  if(!all(c("rows", "cols") %in% names(data))) {
    stop("El libro de campo debe tener las columnas 'rows' y 'cols' (fila y columna ",
         "de cada parcela, como las crea tarpuy).", call. = FALSE)
  }

  if(nrow(data) == 0L) stop("El libro de campo est\u00e1 vac\u00edo: no tiene ninguna parcela.", call. = FALSE)

  check_size <- function(value, name, allow_zero = FALSE) {
    ok <- is.numeric(value) && length(value) == 1L && !is.na(value) &&
      (if(allow_zero) value >= 0 else value > 0)
    if(!ok) {
      stop("'", name, "' debe ser un n\u00famero ",
           if(allow_zero) "mayor o igual a 0" else "mayor que 0",
           " (en metros).", call. = FALSE)
    }
  }

  check_size(ancho, "ancho")
  check_size(largo, "largo")
  check_size(calle, "calle", allow_zero = TRUE)

  data <- as.data.frame(data)

  pos <- check_positions(data$rows, data$cols)
  data$rows <- pos$rows
  data$cols <- pos$cols

  # 30 000 instead of 3: the trial left the world and the map could not draw it
  if(max(data$cols) * (ancho + calle) > 50000 || max(data$rows) * (largo + calle) > 50000)
    stop("Con esas medidas el ensayo mide m\u00e1s de 50 km: revisa el ancho, el largo y la calle (en metros).", call. = FALSE)

  # origin of each plot -------------------------------------------------------

  x0 <- (data$cols - 1) * (ancho + calle)
  y0 <- -(data$rows - 1) * (largo + calle)

  # polygons ------------------------------------------------------------------

  polygons <- lapply(seq_len(nrow(data)), function(i) {

    x <- c(x0[i], x0[i] + ancho, x0[i] + ancho, x0[i],         x0[i])
    y <- c(y0[i], y0[i],         y0[i] - largo, y0[i] - largo, y0[i])

    sf::st_polygon(list(cbind(x, y)))
  })

  sf::st_sf(data, geometry = sf::st_sfc(polygons))
}

# rows and cols must be whole numbers >= 1; a repeated position means two
# plots on top of each other, which is almost always a wrong column choice
check_positions <- function(rows, cols) {

  to_int <- function(x, name) {
    v <- suppressWarnings(as.numeric(as.character(x)))
    if(anyNA(v) || any(v < 1) || any(v != round(v))) {
      stop("La columna '", name, "' debe tener n\u00fameros enteros desde 1, sin celdas vac\u00edas.",
           call. = FALSE)
    }
    as.integer(v)
  }

  rows <- to_int(rows, "rows")
  cols <- to_int(cols, "cols")

  dup <- duplicated(paste(rows, cols))
  if(any(dup)) {
    warning(sum(dup), " plot(s) share a row/column position and will overlap. ",
            "Check the 'rows' and 'cols' columns.", call. = FALSE)
  }

  list(rows = rows, cols = cols)
}
