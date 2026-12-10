# Inset maps of the sheet (Peru, department, province) in the style of
# ArcGIS location sheets: neighbouring countries, sea, unit boundaries and
# names, and a photo of the trial pasted on the main map.

# Natural Earth 1:50 m countries of South America (public domain), shipped
# with the package so the sheet needs no download for them
saywa_countries <- function() {
  saywa_memo("paises", {
    f <- system.file("extdata", "sudamerica.gpkg", package = "saywa")
    if(!nzchar(f)) return(NULL)
    x <- tryCatch(sf::st_read(f, quiet = TRUE), error = function(e) NULL)
    if(is.null(x)) return(NULL)
    x$nombre <- enc2utf8(as.character(x$nombre))
    x
  })
}

# one inset: units of `base` with their boundaries, the unit of interest in
# colour, what is around (other units and countries) in grey over a blue sea,
# and the names of the units
saywa_inset <- function(base, focus, title, subtitle, epsg, site,
                        names_col = "name", context = NULL,
                        label_units = TRUE, label_countries = FALSE,
                        sea_label = FALSE, nice = identity,
                        col_focus = "#E8B44A", col_site = "#D7263D",
                        font_family = "sans", pad = 0.06) {

  col_sea <- "#D4E6F1"
  col_land <- "#F4F1E8"
  col_around <- "#E3E1DA"
  col_line <- "grey45"

  base_utm <- sf::st_transform(base, epsg)
  bb <- sf::st_bbox(base_utm)
  dx <- diff(bb[c(1, 3)]); dy <- diff(bb[c(2, 4)])
  xlim <- bb[c("xmin", "xmax")] + c(-1, 1) * dx * pad
  ylim <- bb[c("ymin", "ymax")] + c(-1, 1) * dy * pad

  countries <- saywa_countries()
  if(!is.null(countries)) {
    # Peru itself is drawn with its own (INEI) boundaries
    countries <- countries[countries$admin != "Peru", ]
  }

  # names on a point inside each unit; check_overlap drops the ones that
  # would collide, as the label engine of a GIS does
  unit_labels <- NULL
  if(isTRUE(label_units) && names_col %in% names(base_utm)) {
    pts <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(base_utm)))
    xy <- sf::st_coordinates(pts)
    is_focus <- as.character(base_utm[[names_col]]) %in% as.character(focus[[names_col]])
    lab <- data.frame(x = xy[, 1], y = xy[, 2],
                      label = vapply(as.character(base_utm[[names_col]]), nice, character(1)),
                      focus = is_focus)
    n <- nrow(lab)
    size <- if(n <= 8) 2 else if(n <= 16) 1.7 else 1.4
    # long names on two lines
    lab$label <- ifelse(nchar(lab$label) > 12, sub(" ", "\n", lab$label), lab$label)
    lab <- lab[order(!lab$focus), ]   # the unit of interest is never dropped
    unit_labels <- ggplot2::geom_text(
      data = lab, ggplot2::aes(.data$x, .data$y, label = .data$label,
                               fontface = ifelse(.data$focus, "bold", "plain")),
      size = size, family = font_family, colour = "grey15", lineheight = 0.85,
      check_overlap = TRUE)
  }

  country_labels <- NULL
  if(isTRUE(label_countries) && !is.null(countries)) {
    view <- sf::st_as_sfc(sf::st_bbox(c(xmin = xlim[[1]], xmax = xlim[[2]],
                                        ymin = ylim[[1]], ymax = ylim[[2]]),
                                      crs = sf::st_crs(epsg)))
    cu <- suppressWarnings(sf::st_intersection(
      sf::st_make_valid(sf::st_transform(countries, epsg)), view))
    if(nrow(cu) > 0) {
      cu <- cu[as.numeric(sf::st_area(cu)) > 0.01 * as.numeric(sf::st_area(view)), ]
      pts <- sf::st_coordinates(suppressWarnings(sf::st_point_on_surface(sf::st_geometry(cu))))
      # a name near the frame would be cut: keep only the ones well inside
      inside <- pts[, 1] > xlim[[1]] + 0.12 * diff(xlim) & pts[, 1] < xlim[[2]] - 0.12 * diff(xlim) &
        pts[, 2] > ylim[[1]] + 0.05 * diff(ylim) & pts[, 2] < ylim[[2]] - 0.05 * diff(ylim)
      pts <- pts[inside, , drop = FALSE]; cu <- cu[inside, ]
      country_labels <- ggplot2::annotate("text", x = pts[, 1], y = pts[, 2],
                                          label = toupper(cu$nombre), size = 1.7,
                                          family = font_family, colour = "grey40",
                                          fontface = "italic")
    }
  }

  sea <- if(isTRUE(sea_label)) {
    ggplot2::annotate("text", x = xlim[[1]] + 0.14 * diff(xlim), y = ylim[[1]] + 0.30 * diff(ylim),
                      label = "OC\u00c9ANO\nPAC\u00cdFICO", size = 1.9, colour = "#3E7CB1",
                      fontface = "italic", family = font_family, lineheight = 0.9)
  }

  ggplot2::ggplot() +
    {if(!is.null(countries)) ggplot2::geom_sf(data = countries, fill = col_around,
                                              colour = "grey60", linewidth = 0.15)} +
    {if(!is.null(context)) ggplot2::geom_sf(data = context, fill = col_around,
                                            colour = "grey60", linewidth = 0.15)} +
    ggplot2::geom_sf(data = base, fill = col_land, colour = col_line, linewidth = 0.2) +
    ggplot2::geom_sf(data = focus, fill = col_focus, colour = "grey15", linewidth = 0.45) +
    # outline of the whole inset unit, thicker, as in printed maps
    ggplot2::geom_sf(data = sf::st_union(sf::st_make_valid(base)), fill = NA,
                     colour = "grey20", linewidth = 0.45) +
    unit_labels + country_labels + sea +
    ggplot2::geom_sf(data = site, shape = 21, fill = col_site, colour = "white",
                     size = 1.8, stroke = 0.5) +
    ggplot2::scale_x_continuous(n.breaks = 3) +
    ggplot2::scale_y_continuous(n.breaks = 4) +
    ggplot2::coord_sf(crs = epsg, xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::labs(title = title, subtitle = subtitle) +
    saywa_theme_panel(font_family) +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = col_sea, colour = NA))
}

# photo of the trial (jpg or png) pasted on the main map with a white frame
# and a line to the study area, in the corner farthest from it
saywa_read_image <- function(path) {
  ext <- tolower(tools::file_ext(path))
  img <- if(ext %in% c("jpg", "jpeg")) {
    saywa_need("jpeg")
    jpeg::readJPEG(path)
  } else if(ext == "png") {
    saywa_need("png")
    png::readPNG(path)
  } else {
    stop("La foto debe ser .jpg o .png.", call. = FALSE)
  }
  # a 6000 px phone photo is too heavy for the sheet: keep about 900 px
  step <- max(1, floor(max(dim(img)[1:2]) / 900))
  if(step > 1) img <- img[seq(1, dim(img)[1], by = step), seq(1, dim(img)[2], by = step), , drop = FALSE]
  img
}

saywa_photo_layer <- function(path, bb, site_xy, pos = "auto", size = 0.30) {

  img <- saywa_read_image(path)
  bb <- c(xmin = unname(bb[["xmin"]]), xmax = unname(bb[["xmax"]]),
          ymin = unname(bb[["ymin"]]), ymax = unname(bb[["ymax"]]))
  site_xy <- unname(site_xy[1:2])
  w <- unname(diff(bb[c("xmin", "xmax")])) * size
  h <- w * dim(img)[1] / dim(img)[2]
  # a very tall photo is limited to 40% of the map height
  if(h > 0.4 * (bb[["ymax"]] - bb[["ymin"]])) {
    h <- 0.4 * (bb[["ymax"]] - bb[["ymin"]]); w <- h * dim(img)[2] / dim(img)[1]
  }
  m <- 0.03 * (bb[["xmax"]] - bb[["xmin"]])
  corners <- list(
    arriba_izq = c(bb[["xmin"]] + m, bb[["ymax"]] - m - h),
    arriba_der = c(bb[["xmax"]] - m - w, bb[["ymax"]] - m - h),
    abajo_izq = c(bb[["xmin"]] + m, bb[["ymin"]] + 2.5 * m),
    abajo_der = c(bb[["xmax"]] - m - w, bb[["ymin"]] + 2.5 * m)
  )
  if(identical(pos, "auto") || !pos %in% names(corners)) {
    # the corner farthest from the study area (the bottom left keeps the
    # scale bar, so it is used last)
    d <- vapply(corners, function(o) sum((o + c(w, h) / 2 - site_xy)^2), numeric(1))
    d[["abajo_izq"]] <- d[["abajo_izq"]] * 0.6
    pos <- names(which.max(d))
  }
  o <- corners[[pos]]
  box <- c(xmin = o[1], xmax = o[1] + w, ymin = o[2], ymax = o[2] + h)
  # the line leaves from the side of the photo closest to the study area
  ax <- min(max(site_xy[1], box[["xmin"]]), box[["xmax"]])
  ay <- min(max(site_xy[2], box[["ymin"]]), box[["ymax"]])
  b <- 0.006 * (bb[["xmax"]] - bb[["xmin"]])

  list(
    ggplot2::annotate("segment", x = ax, y = ay, xend = site_xy[1], yend = site_xy[2],
                      colour = "white", linewidth = 1.2),
    ggplot2::annotate("segment", x = ax, y = ay, xend = site_xy[1], yend = site_xy[2],
                      colour = "grey15", linewidth = 0.45),
    ggplot2::annotate("rect", xmin = box[["xmin"]] - b, xmax = box[["xmax"]] + b,
                      ymin = box[["ymin"]] - b, ymax = box[["ymax"]] + b,
                      fill = "white", colour = "grey20", linewidth = 0.4),
    ggplot2::annotation_raster(img, xmin = box[["xmin"]], xmax = box[["xmax"]],
                               ymin = box[["ymin"]], ymax = box[["ymax"]])
  )
}

# Altitude of the district as in ArcGIS location sheets: elevation model
# coloured from low (brown) to high (green) with hill shading, only inside
# the district, and a legend with the highest and lowest altitude.
# Elevation: AWS Terrain Tiles (SRTM / Copernicus) through elevatr.
saywa_dem_fondo <- function(extent, area, font_family = "sans") {

  for(p in c("elevatr", "terra")) {
    if(!requireNamespace(p, quietly = TRUE)) {
      warning("Instala '", p, "' para el fondo de altitud: install.packages(\"", p, "\")",
              call. = FALSE)
      return(NULL)
    }
  }
  bb <- sf::st_bbox(extent)
  epsg <- sf::st_crs(extent)$epsg
  dx <- bb[["xmax"]] - bb[["xmin"]]; dy <- bb[["ymax"]] - bb[["ymin"]]
  # about 30 m pixels for small districts, coarser for big ones
  z <- if(max(dx, dy) < 15000) 12 else if(max(dx, dy) < 60000) 11 else 10

  r <- tryCatch({
    pts <- sf::st_as_sf(sf::st_cast(sf::st_transform(extent, 4326), "POINT"))
    e <- suppressMessages(elevatr::get_elev_raster(pts, z = z, clip = "bbox",
                                                   src = "aws", verbose = FALSE))
    e <- terra::rast(e)
    terra::project(e, paste0("EPSG:", epsg), method = "bilinear")
  }, error = function(e) NULL)
  if(is.null(r)) {
    warning("No se pudo descargar la altitud (AWS Terrain Tiles); el mapa se hizo sin fondo.",
            call. = FALSE)
    return(NULL)
  }

  # hill shading from the north-west, as GIS programs do
  slope <- terra::terrain(r, "slope", unit = "radians")
  aspect <- terra::terrain(r, "aspect", unit = "radians")
  shade <- terra::shade(slope, aspect, angle = 40, direction = 315)

  area_v <- terra::vect(sf::st_union(sf::st_geometry(area)))
  r <- terra::mask(r, area_v)
  shade <- terra::mask(shade, area_v)

  w <- min(2000, terra::ncol(r)); h <- round(w * dy / dx)
  grid <- terra::rast(terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]]),
                      ncols = w, nrows = h, crs = paste0("EPSG:", epsg))
  v <- terra::values(terra::resample(r, grid, method = "bilinear"), mat = FALSE)
  s <- terra::values(terra::resample(shade, grid, method = "bilinear"), mat = FALSE)

  lo <- stats::quantile(v, 0.005, na.rm = TRUE); hi <- stats::quantile(v, 0.995, na.rm = TRUE)
  if(!is.finite(lo) || !is.finite(hi) || hi <= lo) {
    warning("No hay datos de altitud para el distrito.", call. = FALSE)
    return(NULL)
  }
  ramp <- c("#5C3A21", "#8C5A2B", "#C8A267", "#E8DDA0", "#9CC27A", "#4E9A4B", "#1E6B3A", "#0B3D20")
  pal <- grDevices::colorRamp(ramp)
  t <- pmin(pmax((v - lo) / (hi - lo), 0), 1)
  rgb <- pal(ifelse(is.na(t), 0, t)) / 255
  # mix the colour with the shading (multiply), softened so colours stay readable
  sh <- ifelse(is.na(s), 1, 0.55 + 0.45 * pmin(pmax(s, 0), 1))
  col <- grDevices::rgb(rgb[, 1] * sh, rgb[, 2] * sh, rgb[, 3] * sh)
  col[is.na(v)] <- "#FFFFFF00"
  image <- matrix(col, nrow = h, ncol = w, byrow = TRUE)

  # legend: vertical colour bar with the highest and lowest altitude
  lw <- dx * 0.20; lh <- dy * 0.25
  o <- c(bb[["xmax"]] - dx * 0.015 - lw, bb[["ymin"]] + dy * 0.025)
  bar <- matrix(rev(grDevices::colorRampPalette(ramp)(100)), ncol = 1)
  bx <- o[1] + dx * 0.02; by0 <- o[2] + dy * 0.03; bh <- lh - dy * 0.09; bw <- dx * 0.025
  fmt <- function(x) format(round(x), big.mark = " ")

  list(
    ggplot2::annotation_raster(image, xmin = bb[["xmin"]], xmax = bb[["xmax"]],
                               ymin = bb[["ymin"]], ymax = bb[["ymax"]], interpolate = TRUE),
    ggplot2::annotate("rect", xmin = o[1], xmax = o[1] + lw, ymin = o[2], ymax = o[2] + lh,
                      fill = "white", alpha = 0.9, colour = "grey40", linewidth = 0.2),
    ggplot2::annotation_raster(bar, xmin = bx, xmax = bx + bw, ymin = by0, ymax = by0 + bh),
    ggplot2::annotate("rect", xmin = bx, xmax = bx + bw, ymin = by0, ymax = by0 + bh,
                      fill = NA, colour = "grey30", linewidth = 0.2),
    ggplot2::annotate("text", x = bx + bw * 1.6, y = c(by0 + bh, by0),
                      label = c(paste("Alta:", fmt(hi), "m s.n.m."), paste("Baja:", fmt(lo), "m s.n.m.")),
                      hjust = 0, vjust = c(1, 0), size = 2.2, family = font_family),
    ggplot2::annotate("text", x = o[1] + dx * 0.02, y = o[2] + lh - dy * 0.025,
                      label = "Altitud", hjust = 0, size = 2.7, fontface = "bold",
                      family = font_family)
  )
}

# annotate("label") with the border width under the name each ggplot2
# version expects: 'label.size' up to 3.5, 'linewidth' since 4.0
saywa_annotate_label <- function(..., border = 0.25) {
  b <- if(utils::packageVersion("ggplot2") >= "4.0.0") list(linewidth = border) else list(label.size = border)
  do.call(ggplot2::annotate, c(list("label"), list(...), b))
}
