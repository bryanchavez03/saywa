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

  if(!is.numeric(w) || !is.numeric(l) || !is.numeric(s) || w <= 0 || l <= 0 || s < 0) {
    stop("El ancho y el largo deben ser mayores que 0 y la separaci\u00f3n no puede ser negativa.",
         call. = FALSE)
  }

  pos <- check_positions(data$rows, data$cols)
  rows <- pos$rows
  cols <- pos$cols

  # a gap between blocks, as between two benches or shelves
  gap <- 0
  # a block is a bench or shelf: every row must belong to one block only.
  # Columns such as the treatment or the plot number mix blocks in a row and
  # would draw overlapping benches, so they are ignored with a warning
  if(!is.null(bloque)) {
    per_row <- tapply(as.character(data[[bloque]]), rows, function(v) length(unique(v)))
    if(any(per_row > 1)) {
      warning("La columna '", bloque, "' no es de bloques: una misma fila tiene ",
              "varios valores. El croquis se dibuja sin separar por bloque.",
              call. = FALSE)
      bloque <- NULL
    }
  }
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
  if(is.null(title) || !nzchar(title)) {
    title <- paste("Croquis de", c(maceta = "macetas", placa = "placas Petri",
                                   bandeja = "bandejas")[[info$unidad]])
  }

  medida <- if(info$unidad == "bandeja") {
    sprintf("%g \u00d7 %g cm", info$ancho, info$largo)
  } else {
    sprintf("\u00f8 %g cm", info$ancho)
  }
  font <- saywa_font(font)
  w <- info$ancho
  l <- info$largo
  s <- info$separacion
  lab$.label <- if(label %in% names(lab)) as.character(lab[[label]]) else ""

  # colours: the user's palette while it is enough; with more treatments,
  # distinct hues instead of shades of the same few colours
  extra <- c("#4E79A7", "#F28E2B", "#59A14F", "#E15759", "#B07AA1", "#76B7B2",
             "#EDC948", "#FF9DA7", "#9C755F", "#BAB0AC", "#1B9E77", "#D95F02",
             "#7570B3", "#E7298A", "#66A61E", "#E6AB02", "#A6761D", "#1F78B4")
  has_fill <- !is.null(fill) && fill %in% names(lab)
  if(has_fill) {
    lv <- unique(as.character(lab[[fill]]))
    lv <- lv[order(suppressWarnings(as.numeric(lv)), lv)]
    pal <- if(length(lv) <= length(palette)) palette[seq_along(lv)] else
      if(length(lv) <= length(extra)) extra[seq_along(lv)] else
        grDevices::hcl.colors(length(lv), "Dark 3")
    pal <- stats::setNames(pal, lv)
    lab$.fill <- factor(as.character(lab[[fill]]), levels = lv)
    cols <- unname(pal[as.character(lab$.fill)])
  } else {
    cols <- rep("#D9DEE3", nrow(lab))
  }
  rgbm <- grDevices::col2rgb(cols)
  lab$.stroke <- grDevices::rgb(t(rgbm * 0.62), maxColorValue = 255)
  lab$.ink <- ifelse(colSums(rgbm * c(0.299, 0.587, 0.114)) > 150, "#1E2328", "white")

  pts <- sf::st_drop_geometry(lab)
  pts$y <- -pts$y_cm
  bb <- sf::st_bbox(lab)
  pad <- max(s, 0.25 * w)

  p <- ggplot2::ggplot()

  # benches / shelves: one panel per block, with its name on a tab
  if(!is.null(info$bloque)) {
    frames <- do.call(rbind, lapply(split(lab, lab[[info$bloque]]), function(d) {
      b <- sf::st_bbox(d)
      data.frame(bloque = as.character(d[[info$bloque]][1]),
                 xmin = b[["xmin"]] - pad, xmax = b[["xmax"]] + pad,
                 ymin = b[["ymin"]] - pad, ymax = b[["ymax"]] + pad)
    }))
    tab <- 0.55 * pad + 0.18 * l
    p <- p +
      ggplot2::geom_rect(data = frames,
                         ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax,
                                      ymin = .data$ymin, ymax = .data$ymax),
                         fill = "#F2F4F6", color = "#9AA5B1", linewidth = 0.35) +
      ggplot2::geom_rect(data = frames,
                         ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax,
                                      ymin = .data$ymax, ymax = .data$ymax + tab),
                         fill = "#2F3B48", color = "#2F3B48", linewidth = 0.35) +
      ggplot2::geom_text(data = frames,
                         ggplot2::aes(x = .data$xmin + pad * 0.5, y = .data$ymax + tab / 2,
                                      label = paste("Bloque", .data$bloque)),
                         hjust = 0, size = 3.1, family = font, fontface = "bold",
                         color = "white")
  } else {
    p <- p + ggplot2::annotate("rect", xmin = bb[["xmin"]] - pad, xmax = bb[["xmax"]] + pad,
                               ymin = bb[["ymin"]] - pad, ymax = bb[["ymax"]] + pad,
                               fill = "#F2F4F6", color = "#9AA5B1", linewidth = 0.35)
  }

  # soft shadow under each unit, so pots and dishes read as objects
  shadow <- sf::st_geometry(lab) + c(0.06 * w, -0.06 * w)
  p <- p + ggplot2::geom_sf(data = sf::st_sf(geometry = shadow), fill = "grey55",
                            color = NA, alpha = 0.35)

  if(has_fill) {
    p <- p +
      ggplot2::geom_sf(data = lab, ggplot2::aes(fill = .data$.fill),
                       color = lab$.stroke, linewidth = 0.45,
                       key_glyph = if(info$unidad == "bandeja") "rect" else "point") +
      ggplot2::scale_fill_manual(
        values = pal, name = saywa_nice_label(fill),
        guide = ggplot2::guide_legend(
          ncol = if(length(lv) > 6) 2 else 1,
          override.aes = if(info$unidad == "bandeja") list() else
            list(shape = 21, size = 5.5, color = "grey30", stroke = 0.4)))
  } else {
    p <- p + ggplot2::geom_sf(data = lab, fill = "#D9DEE3", color = "#7A8590",
                              linewidth = 0.45)
  }

  # inner ring for Petri dishes (the lid)
  if(info$unidad == "placa") {
    p <- p + ggplot2::geom_sf(data = sf::st_sf(geometry = sf::st_buffer(
      sf::st_centroid(sf::st_geometry(lab)), w * 0.40, nQuadSegs = 16)),
      fill = NA, color = "white", linewidth = 0.3, alpha = 0.7)
  }

  # number of each unit: the same as on its huito label
  ncols <- length(unique(round(pts$x_cm)))
  size <- max(1.8, min(3.8, 38 / ncols))
  p <- p + ggplot2::geom_text(data = pts, ggplot2::aes(x = .data$x_cm, y = .data$y,
                                                      label = .data$.label),
                              size = size, family = font, fontface = "bold",
                              color = pts$.ink)

  # column numbers on top and row numbers on the left, to find a unit fast
  top <- if(!is.null(info$bloque)) max(frames$ymax) + tab else bb[["ymax"]] + pad
  cx <- sort(unique(pts$x_cm))
  ry <- unique(pts[, c("rows", "y")])
  p <- p +
    ggplot2::annotate("text", x = cx, y = top + 0.45 * l, label = seq_along(cx),
                      size = 2.6, family = font, color = "#5B6670") +
    ggplot2::annotate("text", x = bb[["xmin"]] - pad - 0.45 * w, y = ry$y,
                      label = paste0("F", ry$rows), size = 2.6, family = font,
                      color = "#5B6670", hjust = 1)

  # dimension lines (cotas) with the real size of the layout, in cm
  x0 <- bb[["xmin"]] - pad
  x1 <- bb[["xmax"]] + pad
  y0 <- bb[["ymin"]] - pad
  y1 <- top
  cy <- y0 - 0.9 * l
  cxr <- x1 + 0.9 * w
  tk <- 0.18 * l
  dims <- data.frame(x = c(x0, x0, x1, cxr - tk, cxr - tk),
                     xend = c(x1, x0, x1, cxr + tk, cxr + tk),
                     y = c(cy, cy - tk, cy - tk, y0, y1),
                     yend = c(cy, cy + tk, cy + tk, y0, y1))
  p <- p +
    ggplot2::geom_segment(data = dims, ggplot2::aes(x = .data$x, xend = .data$xend,
                                                    y = .data$y, yend = .data$yend),
                          color = "#5B6670", linewidth = 0.3) +
    ggplot2::annotate("segment", x = cxr, xend = cxr, y = y0, yend = y1,
                      color = "#5B6670", linewidth = 0.3) +
    ggplot2::annotate("label", x = (x0 + x1) / 2, y = cy, label = sprintf("%g cm", round(x1 - x0)),
                      size = 2.7, family = font, color = "#2F3B48", fill = "white",
                      label.size = 0, label.padding = ggplot2::unit(0.12, "lines")) +
    ggplot2::annotate("label", x = cxr, y = (y0 + y1) / 2, label = sprintf("%g cm", round(y1 - y0)),
                      size = 2.7, family = font, color = "#2F3B48", fill = "white", angle = 90,
                      label.size = 0, label.padding = ggplot2::unit(0.12, "lines"))

  n_trat <- if(has_fill) length(lv) else NA
  subtitle <- paste0(nrow(lab), " ", c(maceta = "macetas", placa = "placas Petri", bandeja = "bandejas")[[info$unidad]], " de ", medida,
                     " \u2022 separaci\u00f3n ", s, " cm",
                     if(!is.na(n_trat)) paste0(" \u2022 ", n_trat, " tratamientos"),
                     if(!is.null(lugar) && nzchar(lugar)) paste0(" \u2022 ", lugar))

  p +
    ggplot2::labs(title = title, subtitle = subtitle,
                  caption = paste0("Unidad 1 arriba a la izquierda (F1, columna 1). ",
                                   "Los n\u00fameros coinciden con las etiquetas de huito. ",
                                   "Medidas en cm. Elaborado con saywa.")) +
    ggplot2::coord_sf(datum = NA, expand = TRUE, clip = "off") +
    ggplot2::theme_void(base_family = font) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 17, color = "#1E2328"),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(color = "#5B6670", size = 10.5,
                                            margin = ggplot2::margin(t = 3, b = 12)),
      plot.caption = ggplot2::element_text(color = "#8A949E", size = 8, hjust = 0,
                                           margin = ggplot2::margin(t = 10)),
      plot.caption.position = "plot",
      legend.position = "right",
      legend.title = ggplot2::element_text(face = "bold", size = 10.5, color = "#1E2328",
                                           margin = ggplot2::margin(b = 6)),
      legend.text = ggplot2::element_text(size = 9, color = "#2F3B48"),
      legend.key = ggplot2::element_blank(),
      legend.key.height = ggplot2::unit(0.62, "cm"),
      legend.margin = ggplot2::margin(0, 0, 0, 14),
      plot.margin = ggplot2::margin(18, 22, 14, 22),
      plot.background = ggplot2::element_rect(fill = "white", color = NA)
    )
}

# "variedad" -> "Variedad", "dosis_n" -> "Dosis n"
saywa_nice_label <- function(x) {
  x <- gsub("[_.]+", " ", x)
  paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
}
