# Marco de mapa como en ArcGIS: coordenadas UTM en los cuatro bordes (Este
# arriba y abajo, Norte a los lados), grilla fina y marcas hacia adentro.
# Lo comparten la cartografia y el plano del terreno.
saywa_marco_utm <- function(crs, bb, w, h, pt = 6.5) {
  k <- saywa_cortes_utm(bb, w, h, pt)
  list(
    ggplot2::coord_sf(crs = crs, datum = sf::st_crs(crs),
                      xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")],
                      expand = FALSE, label_axes = "ENEN"),
    ggplot2::scale_x_continuous(breaks = k$x, labels = function(x) saywa_utm_label(x, "E")),
    ggplot2::scale_y_continuous(breaks = k$y, labels = function(x) saywa_utm_label(x, "N")),
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(fill = NA, color = "black", linewidth = 0.8),
      panel.ontop = TRUE,
      panel.background = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(color = "black", size = pt),
      axis.text.y = ggplot2::element_text(angle = 90, hjust = 0.5),
      axis.text.y.right = ggplot2::element_text(angle = 90, hjust = 0.5),
      axis.ticks.length = ggplot2::unit(-0.12, "cm"))
  )
}

# coordenadas que se escriben en el marco de un mapa de w x h cm: el mismo paso
# redondo al Este y al Norte (cuadros, no rectangulos) y ningun numero tan cerca
# de la esquina que se salga del marco y choque con el de al lado o con el titulo
saywa_cortes_utm <- function(bb, w, h, pt = 6.5) {
  bb <- stats::setNames(as.numeric(bb[c("xmin", "xmax", "ymin", "ymax")]), c("xmin", "xmax", "ymin", "ymax"))
  cm_m <- w / (bb[["xmax"]] - bb[["xmin"]])
  largo <- function(v) 0.504 * nchar(saywa_utm_label(v, "N")) * pt * 0.03528
  l <- max(largo(round(bb[["ymax"]])), largo(round(bb[["xmax"]])))
  corte <- function(minimo) {
    s <- c(1, 2, 5) %o% 10^(0:7)
    p <- s[which(s * cm_m >= minimo)[1]]
    todos <- function(a, b) { v <- seq(ceiling(a / p), length.out = max(0, floor(b / p) - ceiling(a / p) + 1)) * p; v[v > a & v < b] }
    lejos <- function(v, a, b) v[(v - a) * cm_m >= l / 2 & (b - v) * cm_m >= l / 2]
    x <- todos(bb[["xmin"]], bb[["xmax"]]); y <- todos(bb[["ymin"]], bb[["ymax"]])
    list(x = lejos(x, bb[["xmin"]], bb[["xmax"]]), y = lejos(y, bb[["ymin"]], bb[["ymax"]]), gx = x, gy = y, paso = p)
  }
  k <- corte(max(1.5 * l, min(w, h) / 8))
  if (min(length(k$x), length(k$y)) < 2) k <- corte(1.2 * l)
  k
}

# la cuadricula, como capa del mapa: va debajo de limites, medidas y nombres
# (encima de todo tachaba los numeros)
saywa_cuadricula <- function(bb, w, h, pt = 6.5) {
  k <- saywa_cortes_utm(bb, w, h, pt)
  raya <- function(x, xend, y, yend) if (length(x) && length(y))
    ggplot2::annotate("segment", x = x, xend = xend, y = y, yend = yend, colour = "grey60", linewidth = 0.15)
  list(raya(k$gx, k$gx, bb[["ymin"]], bb[["ymax"]]), raya(bb[["xmin"]], bb[["xmax"]], k$gy, k$gy))
}

# un mapa (ggplot) en su hueco de la hoja con el panel de exactamente w x h cm: lo
# que sobra se va a los margenes, y asi la escala escrita es la que se dibuja
saywa_ajusta <- function(p, frame, w, h, hoja_w = 42, hoja_h = 29.7) {
  if (is.null(p) || is.null(frame)) return(p)
  p <- p + ggplot2::theme(plot.margin = ggplot2::unit(rep(0.14, 4), "cm"))
  m <- saywa_panel_margins(p)
  sobra <- c(frame[["w"]] * hoja_w - m[["left"]] - m[["right"]] - w,
             frame[["h"]] * hoja_h - m[["top"]] - m[["bottom"]] - h)
  sobra <- pmax(0, sobra)
  p <- p + ggplot2::theme(plot.margin = ggplot2::unit(0.14 + c(0, sobra[1] / 2, sobra[2], sobra[1] / 2), "cm"))
  attr(p, "saywa_margen") <- m + c(sobra[1] / 2, sobra[1] / 2, 0, sobra[2])   # left, right, top, bottom
  p
}

# zona UTM (EPSG) de una capa, por su centro
saywa_epsg_utm <- function(x) {
  s2 <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2)))
  c0 <- sf::st_coordinates(suppressMessages(suppressWarnings(sf::st_centroid(sf::st_union(
    sf::st_transform(sf::st_geometry(x), 4326))))))
  zona <- min(floor((c0[1, 1] + 180) / 6) + 1, 60)
  if (c0[1, 2] < 0) 32700 + zona else 32600 + zona
}


# escalas de uso corriente en planos (1:500, 1:750, 1:1 000, 1:1 250...):
# la primera que es igual o mayor que x
saywa_escala_normal <- function(x) {
  s <- c(1, 1.25, 1.5, 2, 2.5, 3, 4, 5, 6, 7.5, 10)
  m <- 10^floor(log10(x))
  s[which(s * m >= x * (1 - 1e-9))[1]] * m
}

# marco del mapa para un panel de w x h cm en la hoja: la escala escrita es
# exactamente la que se dibuja. `escala` fija la escala si el dato cabe en ella.
saywa_marco_escala <- function(bb, margen, w, h, escala = NULL) {
  dx <- bb[["xmax"]] - bb[["xmin"]]
  dy <- bb[["ymax"]] - bb[["ymin"]]
  esc <- saywa_escala_normal(max((dx + 2 * margen) / w, (dy + 2 * margen) / h) * 100)
  if (!is.null(escala)) {
    if (escala >= max(dx / w, dy / h) * 100) esc <- escala else
      message("SAYWA: a escala 1:", saywa_format_scale(escala),
              " la zona no cabe en la hoja A3; se usa 1:", saywa_format_scale(esc), ".")
  }
  cx <- (bb[["xmin"]] + bb[["xmax"]]) / 2
  cy <- (bb[["ymin"]] + bb[["ymax"]]) / 2
  list(escala = esc,
       marco = c(xmin = cx - w * esc / 200, xmax = cx + w * esc / 200,
                 ymin = cy - h * esc / 200, ymax = cy + h * esc / 200))
}

# el mapa con su panel de tamano fijo (cm), para que la escala se cumpla
saywa_panel_fijo <- function(p, w, h) {
  g <- cowplot::as_grob(p)
  k <- g$layout[grepl("^panel", g$layout$name), ][1, ]
  g$widths[k$l] <- grid::unit(w, "cm")
  g$heights[k$t] <- grid::unit(h, "cm")
  # lo que sobra va abajo: el titulo queda a la altura de los paneles de al lado
  g$heights <- grid::unit.c(g$heights, grid::unit(1, "null"))
  g
}

# "1:5 000", "5000" o "1/5000" -> 5000; NULL si no es una escala
saywa_leer_escala <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1])) return(NULL)
  s <- gsub("[^0-9]", "", sub("^\\s*1\\s*[:/]", "", as.character(x[1])))
  v <- suppressWarnings(as.numeric(s))
  if (length(v) && is.finite(v) && v >= 10) v else NULL
}

# caja con borde negro para los paneles de la derecha de la hoja
saywa_caja <- function() {
  list(ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE),
       ggplot2::theme_void(),
       ggplot2::theme(panel.border = ggplot2::element_rect(
         fill = NA, color = "black", linewidth = 0.5)))
}

# st_make_valid() only where it is needed: over a whole country it took seconds
saywa_valido <- function(x) {
  mal <- which(!(suppressWarnings(sf::st_is_valid(x)) %in% TRUE))
  if (!length(mal)) return(x)
  if (inherits(x, "sf")) { g <- sf::st_geometry(x); g[mal] <- sf::st_make_valid(g[mal]); return(sf::st_set_geometry(x, g)) }
  x[mal] <- sf::st_make_valid(x[mal])
  x
}
