# Sheet templates ---------------------------------------------------------------
#
# Where each panel of the location sheet goes, as fractions of the A3 sheet
# (x, y = lower left corner). Internal names: main (main map), legend,
# country, dep (first level), province (second level), layout (croquis),
# cajetin, and lupa1, lupa2 (circular zoom insets of the "circulos" template).

# names used in the arguments (Spanish) and the internal ones
saywa_panel_names <- c(principal = "main", leyenda = "legend", pais = "country",
                       nivel1 = "dep", nivel2 = "province", croquis = "layout",
                       cajetin = "cajetin", lupa1 = "lupa1", lupa2 = "lupa2",
                       foto = "foto")

saywa_paneles_default <- function(plantilla) {
  switch(plantilla,
         clasica   = c("pais", "nivel1", "nivel2", "croquis", "leyenda", "cajetin"),
         columna   = c("pais", "nivel1", "nivel2", "leyenda", "cajetin"),
         circulos  = c("pais", "nivel1", "leyenda", "cajetin"),
         solo_mapa = character(0))
}

saywa_plantilla_frames <- function(plantilla, paneles, croquis, n_lupas = 1, foto = FALSE) {
  on <- function(p) p %in% paneles
  f <- switch(plantilla,

    # main map left, insets in two columns at the right, title block below
    clasica = list(
      main     = c(x = 0.015, y = 0.240, w = 0.585, h = 0.740),
      legend   = c(x = 0.015, y = 0.025, w = 0.585, h = 0.200),
      country  = c(x = 0.610, y = 0.565, w = 0.185, h = 0.415),
      dep      = c(x = 0.805, y = 0.565, w = 0.180, h = 0.415),
      province = if(croquis && on("croquis")) c(x = 0.610, y = 0.315, w = 0.185, h = 0.240)
                 else c(x = 0.610, y = 0.315, w = 0.375, h = 0.240),
      layout   = c(x = 0.805, y = 0.315, w = 0.180, h = 0.240),
      cajetin  = c(x = 0.610, y = 0.025, w = 0.375, h = 0.275)
    ),

    # big main map; one column at the right: country, first and second level,
    # title block (as the climate maps with a right column)
    columna = list(
      main     = c(x = 0.015, y = 0.240, w = 0.660, h = 0.740),
      legend   = c(x = 0.015, y = 0.025, w = 0.660, h = 0.200),
      country  = c(x = 0.690, y = 0.640, w = 0.295, h = 0.340),
      # the province next to the main map, so its arrow is short
      dep      = c(x = 0.840, y = 0.355, w = 0.145, h = 0.275),
      province = c(x = 0.690, y = 0.355, w = 0.145, h = 0.275),
      cajetin  = c(x = 0.690, y = 0.025, w = 0.295, h = 0.315)
    ),

    # main map; at the right the circular zoom insets (and the photo in a
    # circle), the location maps and the title block
    circulos = {
      fr <- list(
        main     = c(x = 0.015, y = 0.240, w = 0.600, h = 0.740),
        legend   = c(x = 0.015, y = 0.025, w = 0.600, h = 0.200),
        # the first level next to the main map, the country at the right
        country  = c(x = 0.810, y = 0.315, w = 0.175, h = 0.290),
        dep      = c(x = 0.630, y = 0.315, w = 0.175, h = 0.290),
        cajetin  = c(x = 0.630, y = 0.025, w = 0.355, h = 0.275)
      )
      k <- min(2, n_lupas) + isTRUE(foto)
      k <- max(1, min(k, 2))
      slots <- if(k == 1) list(c(x = 0.715, y = 0.625, w = 0.190, h = 0.350))
               else list(c(x = 0.630, y = 0.640, w = 0.175, h = 0.320),
                         c(x = 0.810, y = 0.640, w = 0.175, h = 0.320))
      fr$lupa1 <- slots[[1]]
      if(k == 2) {
        if(n_lupas >= 2) fr$lupa2 <- slots[[2]] else fr$foto <- slots[[2]]
      }
      fr
    },

    # only the main map (e.g. the NDVI alone); legend and title block below
    # if they are turned on, the country as a small inset inside the map
    solo_mapa = {
      band <- on("leyenda") || on("cajetin")
      list(
        main    = if(band) c(x = 0.015, y = 0.240, w = 0.970, h = 0.740)
                  else c(x = 0.015, y = 0.025, w = 0.970, h = 0.955),
        legend  = c(x = 0.015, y = 0.025, w = if(on("cajetin")) 0.585 else 0.970, h = 0.200),
        cajetin = c(x = if(on("leyenda")) 0.610 else 0.015, y = 0.025,
                    w = if(on("leyenda")) 0.375 else 0.970, h = 0.200),
        country = c(x = 0.800, y = if(band) 0.265 else 0.050, w = 0.170, h = 0.300)
      )
    }
  )
  f
}

# space (cm) that a ggplot uses around its panel: title, axes, margins. Read
# from its gtable, so the arrows and zoom lines land on the map itself
saywa_panel_margins <- function(p) {
  # already measured by saywa_ajusta()
  if(!is.null(attr(p, "saywa_margen"))) return(attr(p, "saywa_margen"))
  # measured on an image, as the sheet is drawn: without it R opened a pdf (another
  # letter, and a file Rplots.pdf in the folder of the user)
  antes <- grDevices::dev.cur(); f <- tempfile(fileext = ".png")
  if(requireNamespace("ragg", quietly = TRUE)) ragg::agg_png(f, 42, 29.7, units = "cm", res = 72) else grDevices::pdf(NULL)
  on.exit({ grDevices::dev.off(); unlink(f); if(antes > 1) grDevices::dev.set(antes) })
  m <- tryCatch({
    g <- ggplot2::ggplotGrob(p)
    pan <- g$layout[grepl("^panel", g$layout$name), ][1, ]
    cm <- function(u) vapply(seq_along(u), function(i) {
      if(grid::unitType(u[i]) == "null") 0 else grid::convertUnit(u[i], "cm", valueOnly = TRUE)
    }, numeric(1))
    w <- cm(g$widths); h <- cm(g$heights)
    c(left = sum(w[seq_len(pan$l - 1)]), right = sum(w[-seq_len(pan$r)]),
      top = sum(h[seq_len(pan$t - 1)]), bottom = sum(h[-seq_len(pan$b)]))
  }, error = function(e) NULL)
  if(is.null(m) || any(!is.finite(m))) c(left = 0.45, right = 0.45, top = 1.5, bottom = 0.45) else m
}

# box of a map drawn in a frame (keeps its aspect, centred in the space left
# by `margins`), in sheet fractions; `bb` in metres (UTM)
saywa_img_box <- function(frame, bb, width = 42, height = 29.7, title = 1.1, axes = 0.45,
                          margins = NULL) {
  if(is.null(margins)) margins <- c(left = axes, right = axes, top = title + axes, bottom = axes)
  fw <- frame[["w"]] * width; fh <- frame[["h"]] * height
  aw <- fw - margins[["left"]] - margins[["right"]]
  ah <- fh - margins[["top"]] - margins[["bottom"]]
  asp <- (bb[["xmax"]] - bb[["xmin"]]) / (bb[["ymax"]] - bb[["ymin"]])
  if(aw / ah > asp) { pw <- ah * asp; ph <- ah } else { pw <- aw; ph <- aw / asp }
  cx <- frame[["x"]] * width + margins[["left"]] + aw / 2
  cy <- frame[["y"]] * height + margins[["bottom"]] + ah / 2
  c(x0 = (cx - pw / 2) / width, x1 = (cx + pw / 2) / width,
    y0 = (cy - ph / 2) / height, y1 = (cy + ph / 2) / height)
}

# circular zoom inset: the same layers as the main map around one point, a
# finer satellite image when the background is an image, clipped to a circle
saywa_lupa_panel <- function(center, radio, epsg, layers, fondo_tiles = NULL,
                             title = NULL, col = "#2F5D8A", font_family = "sans") {
  bb <- c(xmin = center[1] - radio, xmax = center[1] + radio,
          ymin = center[2] - radio, ymax = center[2] + radio)
  ext <- sf::st_as_sfc(sf::st_bbox(bb, crs = sf::st_crs(epsg)))
  tiles <- if(!is.null(fondo_tiles)) tryCatch(saywa_tiles(ext, fondo_tiles), error = function(e) NULL)
  circ <- sf::st_buffer(sf::st_sfc(sf::st_point(center), crs = epsg), radio, nQuadSegs = 60)
  outside <- suppressWarnings(sf::st_difference(sf::st_buffer(ext, radio * 0.05), circ))
  # a little more than the circle: the edge of the photo stays under the white
  bb <- bb + c(-1, 1, -1, 1) * radio * 0.02
  ggplot2::ggplot() +
    tiles +
    layers +
    ggplot2::geom_sf(data = outside, fill = "white", colour = NA) +
    ggplot2::geom_sf(data = circ, fill = NA, colour = "white", linewidth = 2.2) +
    ggplot2::geom_sf(data = circ, fill = NA, colour = col, linewidth = 1.1) +
    ggplot2::coord_sf(crs = epsg, datum = NA, xlim = bb[c("xmin", "xmax")],
                      ylim = bb[c("ymin", "ymax")], expand = FALSE) +
    ggplot2::labs(title = title,
                  subtitle = paste0("Radio ", format(round(radio), big.mark = " "), " m")) +
    ggplot2::theme_void(base_family = font_family) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 9, hjust = 0.5),
                   plot.subtitle = ggplot2::element_text(size = 7, colour = "grey35", hjust = 0.5,
                                                          margin = ggplot2::margin(t = 1, b = 4)))
}

# photo in a circle, for the "circulos" template
saywa_foto_circulo <- function(path, col = "#2F5D8A", font_family = "sans") {
  img <- saywa_read_image(path)
  h <- dim(img)[1]; w <- dim(img)[2]; s <- min(h, w)
  img <- img[(h - s) %/% 2 + seq_len(s), (w - s) %/% 2 + seq_len(s), , drop = FALSE]
  th <- seq(0, 2 * pi, length.out = 200)
  ring <- data.frame(x = 0.5 + 0.5 * cos(th), y = 0.5 + 0.5 * sin(th))
  # white outside the circle: a square with a round hole
  hole <- data.frame(x = c(0, 1, 1, 0, 0, ring$x), y = c(0, 0, 1, 1, 0, ring$y),
                     g = c(rep(1, 5), rep(2, nrow(ring))))
  ggplot2::ggplot() +
    ggplot2::annotation_raster(img, 0, 1, 0, 1) +
    ggplot2::geom_polygon(data = hole, ggplot2::aes(.data$x, .data$y, subgroup = .data$g),
                          fill = "white", colour = NA) +
    ggplot2::geom_path(data = ring, ggplot2::aes(.data$x, .data$y), colour = "white", linewidth = 2.2) +
    ggplot2::geom_path(data = ring, ggplot2::aes(.data$x, .data$y), colour = col, linewidth = 1.1) +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::labs(title = "Foto del ensayo") +
    ggplot2::theme_void(base_family = font_family) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 9, hjust = 0.5))
}

# lupas given as data.frame(lat, lon, radio [m], titulo); none = one on the
# study area, wide enough to show the plots
saywa_lupas_prepare <- function(lupas, georef, site_xy, epsg, extent) {
  bb_e <- sf::st_bbox(extent)
  side <- max(bb_e[["xmax"]] - bb_e[["xmin"]], bb_e[["ymax"]] - bb_e[["ymin"]])
  if(is.null(lupas) || !nrow(lupas)) {
    g <- sf::st_bbox(sf::st_transform(georef, epsg))
    # close enough to see the plots: 1.5 times the size of the trial
    r <- max(80, 1.5 * max(g[["xmax"]] - g[["xmin"]], g[["ymax"]] - g[["ymin"]]))
    c0 <- c((g[["xmin"]] + g[["xmax"]]) / 2, (g[["ymin"]] + g[["ymax"]]) / 2)
    return(list(list(center = c0, radio = r, titulo = "\u00c1rea de estudio")))
  }
  pts <- sf::st_coordinates(sf::st_transform(
    sf::st_as_sf(lupas, coords = c("lon", "lat"), crs = 4326), epsg))
  lapply(seq_len(min(2, nrow(lupas))), function(i) {
    r <- if(!is.null(lupas$radio) && is.finite(lupas$radio[i]) && lupas$radio[i] > 0)
      lupas$radio[i] else side / 12
    t <- if(!is.null(lupas$titulo) && !is.na(lupas$titulo[i]) && nzchar(lupas$titulo[i]))
      lupas$titulo[i] else paste("Detalle", i)
    list(center = unname(pts[i, 1:2]), radio = r, titulo = t)
  })
}
