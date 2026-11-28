#' Croquis de laboratorio, invernadero o vivero
#'
#' Ubica cada unidad experimental del libro de campo (el mismo de tarpuy)
#' en una mesa, estante o cama, en centímetros. No usa GPS ni imagen
#' satelital: sirve para macetas en invernadero, placas Petri en
#' incubadora y bandejas de germinación.
#'
#' La conexión con el ecosistema es el libro de campo: las columnas
#' `plots` y `qrcode` son las mismas que huito imprime en las etiquetas,
#' así que cada etiqueta coincide con una posición del croquis.
#'
#' @param data Libro de campo con columnas `rows` y `cols`.
#' @param unidad `"maceta"`, `"placa"` o `"bandeja"`.
#' @param ancho Diámetro (maceta, placa) o ancho (bandeja), en cm.
#' @param largo Largo de la bandeja, en cm. Se ignora en macetas y placas.
#' @param separacion Espacio entre unidades, en cm.
#' @param bloque Nombre de la columna de bloque o repetición (por ejemplo
#'   `"block"`), para dibujar cada bloque como una mesa o repisa. `NULL`
#'   para no separar.
#'
#' @return Un objeto `sf` en centímetros (sin sistema de coordenadas) con
#'   las columnas del libro de campo más `x_cm` y `y_cm`, el centro de cada
#'   unidad medido desde la esquina de la unidad 1.
#'
#' @examples
#' lab <- saywa_lab(fieldbook_demo, unidad = "maceta", bloque = "block")
#' head(sf::st_drop_geometry(lab))
#' @export
saywa_lab <- function(data,
                      unidad = c("maceta", "placa", "bandeja"),
                      ancho = NULL,
                      largo = NULL,
                      separacion = NULL,
                      bloque = NULL) {

  unidad <- match.arg(unidad)
  data <- as.data.frame(data)

  if(!all(c("rows", "cols") %in% names(data))) {
    stop("El libro de campo necesita las columnas 'rows' y 'cols'.", call. = FALSE)
  }
  if(!is.null(bloque) && !bloque %in% names(data)) {
    stop("No existe la columna '", bloque, "'.", call. = FALSE)
  }

  medidas <- list(maceta  = c(ancho = 20, largo = 20, sep = 10),
                  placa   = c(ancho = 9,  largo = 9,  sep = 2),
                  bandeja = c(ancho = 28, largo = 54, sep = 5))[[unidad]]

  w <- if(is.null(ancho)) medidas[["ancho"]] else ancho
  l <- if(unidad == "bandeja") { if(is.null(largo)) medidas[["largo"]] else largo } else w
  s <- if(is.null(separacion)) medidas[["sep"]] else separacion

  stopifnot(w > 0, l > 0, s >= 0)

  pos <- check_positions(data$rows, data$cols)
  rows <- pos$rows
  cols <- pos$cols

  # a gap between blocks, as between two benches or shelves
  gap <- 0
  if(!is.null(bloque)) {
    bl <- as.character(data[[bloque]])
    bl[is.na(bl) | !nzchar(bl)] <- "sin bloque"
    data[[bloque]] <- bl
    b <- as.integer(factor(bl, levels = unique(bl)))
    gap <- (b - 1) * max(2 * s, 0.5 * l)
  }

  x <- (cols - 1) * (w + s) + w / 2
  y <- -((rows - 1) * (l + s) + l / 2) - gap

  centers <- sf::st_as_sf(data.frame(x = x, y = y), coords = c("x", "y"))
  geom <- if(unidad == "bandeja") {
    sf::st_sfc(lapply(seq_along(x), function(i) {
      sf::st_polygon(list(rbind(c(x[i] - w / 2, y[i] - l / 2),
                                c(x[i] + w / 2, y[i] - l / 2),
                                c(x[i] + w / 2, y[i] + l / 2),
                                c(x[i] - w / 2, y[i] + l / 2),
                                c(x[i] - w / 2, y[i] - l / 2))))
    }))
  } else {
    sf::st_buffer(sf::st_geometry(centers), dist = w / 2, nQuadSegs = 16)
  }

  out <- sf::st_sf(data, x_cm = round(x, 1), y_cm = round(-y, 1), geometry = geom)
  attr(out, "saywa_lab") <- list(unidad = unidad, ancho = w, largo = l,
                                 separacion = s, bloque = bloque)
  out
}

#' Dibujar el croquis de laboratorio
#'
#' @param lab Objeto devuelto por `saywa_lab()`.
#' @param fill Columna para el color (tratamiento).
#' @param label Columna para el número de cada unidad (normalmente `plots`,
#'   el mismo número de la etiqueta de huito).
#' @param title Título del croquis.
#' @param lugar Texto libre: mesa, invernadero, incubadora...
#' @param palette Colores para los tratamientos.
#' @param font Fuente; "sans" funciona en cualquier dispositivo. En la app se usa
#'   la que elijas (Arial por defecto).
#'
#' @return Un objeto ggplot. Guárdalo con `saywa_save(..., paper = "A4")`
#'   o con `ggplot2::ggsave()`.
#'
#' @examples
#' lab <- saywa_lab(fieldbook_demo, unidad = "maceta", bloque = "block")
#' saywa_lab_plot(lab, fill = "tratamiento", label = "plots")
#' @export
saywa_lab_plot <- function(lab,
                           fill = NULL,
                           label = "plots",
                           title = NULL,
                           lugar = NULL,
                           palette = c("#86CD80", "#F4CB8C", "#F3BB00",
                                       "#0198CD", "#FE6673"),
                           font = "sans") {

  info <- attr(lab, "saywa_lab")
  if(is.null(info)) stop("Usa un objeto creado con saywa_lab().", call. = FALSE)

  nombres <- c(maceta = "Macetas", placa = "Placas Petri", bandeja = "Bandejas")
  if(is.null(title)) title <- paste("Croquis de", c(maceta = "macetas", placa = "placas Petri", bandeja = "bandejas")[[info$unidad]])

  medida <- if(info$unidad == "bandeja") {
    sprintf("%g x %g cm", info$ancho, info$largo)
  } else {
    sprintf("\u00f8 %g cm", info$ancho)
  }
  subtitle <- paste0(nombres[[info$unidad]], " de ", medida,
                     ", separaci\u00f3n ", info$separacion, " cm",
                     if(!is.null(lugar) && nzchar(lugar)) paste0(" \u2022 ", lugar))

  font <- saywa_font(font)
  lab$.label <- if(label %in% names(lab)) as.character(lab[[label]]) else ""

  p <- ggplot2::ggplot(lab)

  # one dashed frame per block (bench / shelf)
  if(!is.null(info$bloque)) {
    frames <- do.call(rbind, lapply(split(lab, lab[[info$bloque]]), function(d) {
      bb <- sf::st_bbox(d)
      pad <- info$separacion
      data.frame(bloque = as.character(d[[info$bloque]][1]),
                 xmin = bb[["xmin"]] - pad, xmax = bb[["xmax"]] + pad,
                 ymin = bb[["ymin"]] - pad, ymax = bb[["ymax"]] + pad)
    }))
    p <- p +
      ggplot2::geom_rect(data = frames,
                         ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax,
                                      ymin = .data$ymin, ymax = .data$ymax),
                         fill = "grey97", color = "grey55", linetype = "22",
                         linewidth = 0.3, inherit.aes = FALSE) +
      ggplot2::geom_text(data = frames,
                         ggplot2::aes(x = .data$xmin, y = .data$ymax,
                                      label = paste("Bloque", .data$bloque)),
                         hjust = 0, vjust = -0.5, size = 3, family = font,
                         fontface = "bold", color = "grey30", inherit.aes = FALSE)
  }

  if(!is.null(fill) && fill %in% names(lab)) {
    lv <- sort(unique(as.character(lab[[fill]])))
    pal <- grDevices::colorRampPalette(palette)(length(lv))
    lab$.fill <- factor(as.character(lab[[fill]]), levels = lv)
    p <- p +
      ggplot2::geom_sf(data = lab, ggplot2::aes(fill = .data$.fill),
                       color = "grey25", linewidth = 0.3) +
      ggplot2::scale_fill_manual(values = stats::setNames(pal, lv), name = fill)
  } else {
    p <- p + ggplot2::geom_sf(data = lab, fill = "grey90", color = "grey25",
                              linewidth = 0.3)
  }

  # the sheet is scaled to the page, so the label size follows how many
  # units there are across, not their size in cm
  ncols <- length(unique(round(lab$x_cm)))
  size <- max(1.6, min(3.6, 36 / ncols))

  p +
    ggplot2::geom_text(data = sf::st_drop_geometry(lab),
                       ggplot2::aes(x = .data$x_cm, y = -.data$y_cm, label = .data$.label),
                       size = size, family = font, fontface = "bold", color = "grey10") +
    ggplot2::labs(title = title, subtitle = subtitle,
                  caption = "Unidad 1 arriba a la izquierda \u2022 medidas en cm \u2022 saywa") +
    ggplot2::coord_sf(datum = NA, expand = TRUE) +
    ggplot2::theme_void(base_family = font) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 14),
      plot.subtitle = ggplot2::element_text(color = "grey35", size = 10,
                                            margin = ggplot2::margin(b = 8)),
      plot.caption = ggplot2::element_text(color = "grey50", size = 8),
      legend.position = "bottom",
      plot.margin = ggplot2::margin(15, 15, 15, 15),
      plot.background = ggplot2::element_rect(fill = "white", color = NA)
    )
}
