# Marco de mapa como en ArcGIS: coordenadas UTM en los cuatro bordes (Este
# arriba y abajo, Norte a los lados), grilla fina y marcas hacia adentro.
# Lo comparten la cartografia y el plano del terreno.
saywa_marco_utm <- function(crs, bb = NULL, cuadricula = TRUE) {
  list(
    ggplot2::coord_sf(crs = crs, datum = sf::st_crs(crs),
                      xlim = if (!is.null(bb)) bb[c("xmin", "xmax")],
                      ylim = if (!is.null(bb)) bb[c("ymin", "ymax")],
                      expand = FALSE, label_axes = "ENEN"),
    ggplot2::scale_x_continuous(labels = function(x) saywa_utm_label(x, "E")),
    ggplot2::scale_y_continuous(labels = function(x) saywa_utm_label(x, "N")),
    ggplot2::theme(
      panel.grid = if (cuadricula)
        ggplot2::element_line(color = "grey55", linewidth = 0.12) else
        ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(fill = NA, color = "black", linewidth = 0.8),
      panel.ontop = TRUE,
      panel.background = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(color = "black", size = 6.5),
      axis.text.y = ggplot2::element_text(angle = 90, hjust = 0.5),
      axis.ticks.length = ggplot2::unit(-0.12, "cm"))
  )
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
