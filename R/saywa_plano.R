
# Lamina de un terreno (plano perimetrico): el mapa grande es el terreno, con
# su borde, los vertices, la medida de cada lado, coordenadas UTM, norte y
# escala; al costado el cuadro de coordenadas, el area y el perimetro, la
# ubicacion en el pais y el cajetin. Fondo: el ortomosaico del dron si se da,
# o la imagen satelital de Esri.
saywa_plano <- function(terreno, title = NULL, project = NULL, author = NULL,
                        advisor = NULL, institution = NULL,
                        date = format(Sys.Date(), "%d/%m/%Y"), sheet = "P-01",
                        fondo = c("satelital", "topografico", "ninguno"),
                        ortomosaico = NULL, style = saywa_style()) {

  fondo <- match.arg(fondo)
  font_family <- saywa_font(style$font)
  if (is.null(title) || !nzchar(title)) title <- "Plano del terreno"
  p <- saywa_parcela(terreno)
  epsg <- p$epsg
  saywa_progress(0.15, "Midiendo el terreno")

  pol <- sf::st_transform(p$poligono, epsg)
  bb <- sf::st_bbox(pol)
  w <- bb[["xmax"]] - bb[["xmin"]]
  h <- bb[["ymax"]] - bb[["ymin"]]
  # margen alrededor del terreno: 25 % del lado mayor, al menos 30 m
  m <- max(30, 0.25 * max(w, h))
  marco <- c(xmin = bb[["xmin"]] - m, xmax = bb[["xmax"]] + m,
             ymin = bb[["ymin"]] - m, ymax = bb[["ymax"]] + m)
  # el marco ocupa 0.66 x 0.86 de una hoja A3 apaisada (42 x 29.7 cm):
  # se agranda el lado corto para no deformar el mapa
  asp_panel <- (0.66 * 42) / (0.86 * 29.7)
  mw <- marco[["xmax"]] - marco[["xmin"]]
  mh <- marco[["ymax"]] - marco[["ymin"]]
  if (mw / mh < asp_panel) {
    d <- (mh * asp_panel - mw) / 2
    marco[c("xmin", "xmax")] <- marco[c("xmin", "xmax")] + c(-d, d)
  } else {
    d <- (mw / asp_panel - mh) / 2
    marco[c("ymin", "ymax")] <- marco[c("ymin", "ymax")] + c(-d, d)
  }
  ext <- sf::st_as_sfc(sf::st_bbox(marco, crs = sf::st_crs(epsg)))
  escala <- saywa_round_scale((marco[["xmax"]] - marco[["xmin"]]) / (0.66 * 0.42))

  # fondo: dron, o imagen de Esri
  saywa_progress(0.35, "Descargando el fondo del mapa")
  capa_fondo <- NULL
  fuente_fondo <- NULL
  if (!is.null(ortomosaico)) {
    capa_fondo <- saywa_orto_layer(ortomosaico, ext)
    if (!is.null(capa_fondo)) fuente_fondo <- "Ortomosaico del dron"
  }
  if (is.null(capa_fondo) && fondo != "ninguno") {
    capa_fondo <- suppressWarnings(saywa_tiles(ext, fondo))
    if (!is.null(capa_fondo)) fuente_fondo <- "Imagen: Esri, Maxar, Earthstar Geographics"
  }

  # vertices y lados
  saywa_progress(0.6, "Dibujando el terreno")
  v <- p$vertices
  cen <- sf::st_coordinates(suppressWarnings(sf::st_centroid(pol)))[1, ]
  # etiqueta de cada vertice, empujada hacia afuera del terreno
  dx <- v$este - cen[1]; dy <- v$norte - cen[2]
  r <- sqrt(dx^2 + dy^2); r[r == 0] <- 1
  off <- 0.045 * (marco[["xmax"]] - marco[["xmin"]])
  v$lx <- v$este + dx / r * off
  v$ly <- v$norte + dy / r * off
  sig <- c(2:nrow(v), 1)
  lados <- data.frame(x = (v$este + v$este[sig]) / 2, y = (v$norte + v$norte[sig]) / 2,
                      txt = sprintf("%.2f m", v$distancia_m))

  mapa <- ggplot2::ggplot() +
    capa_fondo +
    ggplot2::geom_sf(data = pol, fill = NA, color = "white", linewidth = 2.2) +
    ggplot2::geom_sf(data = pol, fill = NA, color = style$accent, linewidth = 1) +
    ggplot2::geom_label(data = lados, ggplot2::aes(x = .data$x, y = .data$y,
                                                   label = .data$txt),
                        size = 2.4, family = font_family, fill = "white",
                        label.size = 0, alpha = 0.85) +
    ggplot2::geom_point(data = v, ggplot2::aes(x = .data$este, y = .data$norte),
                        shape = 21, size = 2.6, fill = style$accent, color = "white",
                        stroke = 0.8) +
    ggplot2::geom_label(data = v, ggplot2::aes(x = .data$lx, y = .data$ly,
                                               label = .data$vertice),
                        size = 2.8, family = font_family, fontface = "bold",
                        fill = "white", label.size = 0.25) +
    saywa_scalebar(ext, font_family) +
    saywa_north(ext) +
    ggplot2::labs(title = title,
                  subtitle = paste0("Escala 1:", saywa_format_scale(escala),
                                    "  \u00b7  WGS 84 / UTM zona ", epsg %% 100,
                                    if (epsg > 32700) " Sur" else " Norte"),
                  x = NULL, y = NULL) +
    ggplot2::theme_bw(base_size = 10, base_family = font_family) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 12),
                   plot.subtitle = ggplot2::element_text(size = 8.5, color = "grey30")) +
    saywa_marco_utm(epsg, marco)

  # cuadro de coordenadas, area y perimetro
  saywa_progress(0.75, "Armando el cuadro de coordenadas")
  cuadro <- saywa_cuadro_vertices(p, font_family, style$accent)

  # ubicacion del terreno en el pais
  ubic <- saywa_plano_ubicacion(pol, font_family, style$accent)

  # cajetin (el mismo de la lamina de ubicacion)
  caj <- saywa_cajetin(
    font_family = font_family, accent = style$accent,
    aspect = (0.32 * 42) / (0.24 * 29.7),
    institution = institution, title = title, project = project,
    author = author, advisor = advisor,
    place = sprintf("%s ha \u00b7 %s m de per\u00edmetro",
                    format(p$area_ha, decimal.mark = ","),
                    format(p$perimetro_m, decimal.mark = ",")),
    scale = paste0("1:", saywa_format_scale(escala)), date = date, sheet = sheet,
    zone = paste0(epsg %% 100, if (epsg > 32700) " Sur" else " Norte"))

  saywa_progress(0.88, "Armando la l\u00e1mina")
  pie <- paste(c(fuente_fondo, "Medidas: SAYWA (elipsoide WGS 84)"), collapse = "  \u00b7  ")
  cowplot::ggdraw() +
    cowplot::draw_plot(mapa, x = 0.01, y = 0.04, width = 0.66, height = 0.94) +
    cowplot::draw_plot(ubic, x = 0.68, y = 0.70, width = 0.31, height = 0.28) +
    cowplot::draw_plot(cuadro, x = 0.68, y = 0.27, width = 0.31, height = 0.42) +
    cowplot::draw_plot(caj, x = 0.68, y = 0.02, width = 0.31, height = 0.24) +
    cowplot::draw_label(pie, x = 0.02, y = 0.02, hjust = 0, size = 6.5,
                        fontfamily = font_family, color = "grey35") +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white",
                                                           color = "black",
                                                           linewidth = 1))
}

# cuadro de coordenadas como en un plano perimetrico
saywa_cuadro_vertices <- function(p, font_family = "sans", accent = "#C62828") {
  v <- p$vertices
  n <- nrow(v)
  filas <- n + 1
  y <- rev(seq_len(filas)) / (filas + 2.6) + 0.17
  cols <- c(0.03, 0.17, 0.38, 0.58, 0.80)
  cab <- c("V\u00e9rtice", "Lado", "Dist. (m)", "Este (m)", "Norte (m)")
  tam <- max(1.8, min(2.8, 40 / filas))
  fmt <- function(x) format(round(x, 2), nsmall = 2, big.mark = " ", trim = TRUE)
  datos <- cbind(v$vertice, v$lado, fmt(v$distancia_m), fmt(v$este), fmt(v$norte))
  g <- ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0.03, y = 0.97, label = "CUADRO DE COORDENADAS (UTM)",
                      hjust = 0, fontface = "bold", size = 3, family = font_family,
                      color = accent) +
    ggplot2::annotate("text", x = cols, y = y[1], label = cab, hjust = 0,
                      fontface = "bold", size = tam, family = font_family) +
    ggplot2::annotate("segment", x = 0.02, xend = 0.98, y = y[1] - 0.025,
                      yend = y[1] - 0.025, linewidth = 0.3)
  for (j in seq_along(cols))
    g <- g + ggplot2::annotate("text", x = cols[j], y = y[-1], label = datos[, j],
                               hjust = 0, size = tam, family = font_family)
  g +
    ggplot2::annotate("text", x = 0.03, y = 0.09, hjust = 0, size = 3,
                      family = font_family, fontface = "bold",
                      label = sprintf("\u00c1rea: %s m\u00b2  (%s ha)",
                                      fmt(p$area_m2), format(p$area_ha, nsmall = 4))) +
    ggplot2::annotate("text", x = 0.03, y = 0.03, hjust = 0, size = 3,
                      family = font_family, fontface = "bold",
                      label = sprintf("Per\u00edmetro: %s m", fmt(p$perimetro_m))) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(panel.border = ggplot2::element_rect(fill = NA, color = "black",
                                                        linewidth = 0.5))
}

# el pais donde esta el terreno, con un punto (mapa del mundo incluido en saywa)
saywa_plano_ubicacion <- function(pol, font_family = "sans", accent = "#C62828") {
  pt <- suppressWarnings(sf::st_transform(sf::st_centroid(pol), 4326))
  w <- saywa_countries()
  vacio <- ggplot2::ggplot() + ggplot2::theme_void()
  if (is.null(w)) return(vacio)
  w <- sf::st_make_valid(w)
  dentro <- suppressMessages(lengths(sf::st_intersects(w, pt)) > 0)
  if (!any(dentro)) return(vacio)
  pais <- w[which(dentro)[1], ]
  nombre <- if ("nombre" %in% names(pais) && !is.na(pais$nombre)) pais$nombre else pais$admin
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = pais, fill = "#F4F1E8", color = "grey35", linewidth = 0.3) +
    ggplot2::geom_sf(data = pt, shape = 21, size = 3, fill = accent, color = "white",
                     stroke = 0.8) +
    ggplot2::labs(title = paste("Ubicaci\u00f3n en", nombre)) +
    ggplot2::theme_void(base_family = font_family) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 9,
                                                      hjust = 0.5),
                   panel.border = ggplot2::element_rect(fill = NA, color = "black",
                                                        linewidth = 0.5))
}

# ortomosaico del dron (GeoTIFF RGB) recortado al marco, como capa de fondo
saywa_orto_layer <- function(path, ext) {
  if (!requireNamespace("terra", quietly = TRUE)) return(NULL)
  tryCatch({
    r <- terra::rast(path)
    if (terra::nlyr(r) >= 3) r <- r[[1:3]] else return(NULL)
    # se recorta primero (en su sistema) para no proyectar todo el vuelo
    e_r <- sf::st_bbox(sf::st_transform(ext, terra::crs(r)))
    r <- terra::crop(r, terra::ext(e_r[["xmin"]], e_r[["xmax"]], e_r[["ymin"]], e_r[["ymax"]]))
    # a lo mas 3000 pixeles de ancho: suficiente para una A3 y liviano en memoria
    f <- ceiling(max(dim(r)[1:2]) / 3000)
    if (f > 1) r <- terra::aggregate(r, f, fun = "mean")
    r <- terra::project(r, sf::st_crs(ext)$wkt, method = "bilinear")
    bb <- sf::st_bbox(ext)
    r <- terra::crop(r, terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]]))
    # 16 bits u otros rangos: se llevan a 0-255
    mx <- max(terra::global(r, "max", na.rm = TRUE)[, 1], na.rm = TRUE)
    if (is.finite(mx) && mx > 255) r <- r / mx * 255
    saywa_raster_layer(r)
  }, error = function(e) NULL)
}

