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
  c0 <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_union(
    sf::st_transform(sf::st_geometry(x), 4326)))))
  zona <- min(floor((c0[1, 1] + 180) / 6) + 1, 60)
  if (c0[1, 2] < 0) 32700 + zona else 32600 + zona
}

