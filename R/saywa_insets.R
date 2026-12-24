# Inset maps of the sheet (Peru, department, province) in the style of
# ArcGIS location sheets: neighbouring countries, sea, unit boundaries and
# names, and a photo of the trial pasted on the main map.

# Natural Earth 1:50 m countries of the world (public domain), shipped with
# the package so the sheet needs no download for them
saywa_countries <- function() {
  saywa_memo("paises", {
    f <- system.file("extdata", "mundo.gpkg", package = "saywa")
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
                        font_family = "sans", pad = 0.06,
                        country_admin = "Peru", estilo = "atlas", marco = NULL,
                        diseno = "simple", accent = "#C0392B") {

  # "atlas": as the printed maps of the Peruvian ministries (green country,
  # lilac neighbours with their names, cyan sea, degrees on the four sides);
  # "gris": the former soft grey style
  atlas <- !identical(estilo, "gris"); sat <- identical(estilo, "satelite")
  col_sea <- if(atlas) "#BDE5F5" else "#D4E6F1"
  col_land <- if(atlas) "#DCEEC4" else "#F4F1E8"
  col_context <- if(atlas) "#F1EEDF" else "#E3E1DA"
  col_around <- if(atlas) "#E3DCEF" else "#E3E1DA"
  col_around_line <- if(atlas) "#8F86AA" else "grey60"
  col_line <- if(atlas) "grey35" else "grey45"

  if(sat) { col_context <- col_around <- NA; col_around_line <- "grey35"; col_line <- "#FFFFFFCC" }

  base_utm <- sf::st_transform(base, epsg)
  # detail smaller than 0.08 mm of the sheet is not seen, and thousands of islets
  # (Chile) came out as a black stain and took half a minute
  if(!is.null(marco)) {
    fino <- function(x) if(is.null(x)) NULL else suppressWarnings({
      y <- sf::st_simplify(sf::st_transform(x, epsg), dTolerance = 0.08 * marco$escala / 1000)
      y[!sf::st_is_empty(y)]
    })
    fino_sf <- function(x) { x <- suppressWarnings(sf::st_simplify(sf::st_transform(x, epsg), dTolerance = 0.08 * marco$escala / 1000)); x[!sf::st_is_empty(x), ] }
    base <- base_utm <- fino_sf(base); focus <- fino_sf(focus)
    if(!is.null(context)) context <- fino(sf::st_geometry(context))
  }
  bb <- sf::st_bbox(base_utm)
  dx <- diff(bb[c(1, 3)]); dy <- diff(bb[c(2, 4)])
  xlim <- bb[c("xmin", "xmax")] + c(-1, 1) * dx * pad
  ylim <- bb[c("ymin", "ymax")] + c(-1, 1) * dy * pad

  # the view that fills its place in the sheet (from saywa_marco_escala)
  if(!is.null(marco)) { xlim <- marco$marco[c("xmin", "xmax")]; ylim <- marco$marco[c("ymin", "ymax")] }

  countries <- saywa_countries()
  if(!is.null(countries)) {
    # the country of the sheet is drawn with its own boundaries
    countries <- countries[countries$admin != country_admin, ]
  }

  # names on a point inside each unit; check_overlap drops the ones that
  # would collide, as the label engine of a GIS does
  unit_labels <- NULL
  if(isTRUE(label_units) && names_col %in% names(base_utm)) {
    pts <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(base_utm)))
    xy <- sf::st_coordinates(pts)
    is_focus <- as.character(base_utm[[names_col]]) %in% as.character(focus[[names_col]])
    lab <- data.frame(i = seq_len(nrow(xy)), x = xy[, 1], y = xy[, 2],
                      label = vapply(as.character(base_utm[[names_col]]), nice, character(1)),
                      focus = is_focus)
    n <- nrow(lab)
    size <- if(n <= 8) 2 else if(n <= 16) 1.7 else 1.4
    # long names on two lines
    lab$label <- ifelse(nchar(lab$label) > 12, sub(" ", "\n", lab$label), lab$label)
    lab <- lab[order(!lab$focus), ]   # the unit of interest is never dropped
    s0 <- sf::st_coordinates(sf::st_transform(sf::st_geometry(site), epsg))[1, 1:2]
    if(!is.null(marco)) lab <- saywa_nombres_libres(lab, base_utm, s0, size + 0.2, marco$escala)
    # white around the letters
    unit_labels <- if(!is.null(marco) && requireNamespace("ggrepel", quietly = TRUE)) ggrepel::geom_text_repel(
      data = lab, ggplot2::aes(.data$x, .data$y, label = .data$label, fontface = ifelse(.data$focus, "bold", "plain")),
      size = size + 0.2, family = font_family, colour = "grey10", lineheight = 0.85, bg.color = "white", bg.r = 0.16,
      force = 0, force_pull = 0, box.padding = 0, point.size = NA, min.segment.length = Inf, max.overlaps = Inf, seed = 1)
    else ggplot2::geom_text(
      data = lab, ggplot2::aes(.data$x, .data$y, label = .data$label,
                               fontface = ifelse(.data$focus, "bold", "plain")),
      size = size, family = font_family, colour = "grey15", lineheight = 0.85,
      check_overlap = TRUE)
  }

  # only the countries around the view: the far ones, projected to this UTM
  # zone, get so distorted that GEOS rejects them (and they slow the map)
  if(!is.null(countries)) {
    view_ll <- sf::st_bbox(sf::st_transform(sf::st_segmentize(sf::st_as_sfc(sf::st_bbox(
      c(xmin = xlim[[1]], xmax = xlim[[2]], ymin = ylim[[1]], ymax = ylim[[2]]),
      crs = sf::st_crs(epsg))), 10000), 4326))
    m <- 3
    countries <- tryCatch(suppressWarnings(suppressMessages(sf::st_crop(countries, c(
      xmin = max(-180, view_ll[["xmin"]] - m), ymin = max(-90, view_ll[["ymin"]] - m),
      xmax = min(180, view_ll[["xmax"]] + m), ymax = min(90, view_ll[["ymax"]] + m))))),
      error = function(e) NULL)
    if(!is.null(countries)) {
      countries <- countries[!sf::st_is_empty(countries), ]
      countries <- tryCatch(saywa_valido(sf::st_transform(countries, epsg)),
                            error = function(e) NULL)
    }
  }

  # degrees on the frame: 3 or 4 round values per side, never crowded
  deg_breaks <- local({
    ll <- sf::st_bbox(sf::st_transform(sf::st_segmentize(sf::st_as_sfc(sf::st_bbox(
      c(xmin = xlim[[1]], xmax = xlim[[2]], ymin = ylim[[1]], ymax = ylim[[2]]),
      crs = sf::st_crs(epsg))), 1000), 4326))
    pick <- function(a, b, n) {
      v <- pretty(c(a, b), n = n); v <- v[v > a + 0.07 * (b - a) & v < b - 0.07 * (b - a)]
      while(length(v) > n) v <- v[seq(1, length(v), by = 2)]
      v
    }
    list(x = pick(ll[["xmin"]], ll[["xmax"]], 3), y = pick(ll[["ymin"]], ll[["ymax"]], 4))
  })

  country_labels <- NULL
  if(isTRUE(label_countries) && !is.null(countries)) {
    view <- sf::st_as_sfc(sf::st_bbox(c(xmin = xlim[[1]], xmax = xlim[[2]],
                                        ymin = ylim[[1]], ymax = ylim[[2]]),
                                      crs = sf::st_crs(epsg)))
    cu <- tryCatch(suppressWarnings(sf::st_intersection(countries, view)),
                   error = function(e) countries[0, ])
    if(nrow(cu) > 0) {
      cu <- cu[as.numeric(sf::st_area(cu)) > 0.01 * as.numeric(sf::st_area(view)), ]
      pts <- sf::st_coordinates(suppressWarnings(sf::st_point_on_surface(sf::st_geometry(cu))))
      # a name near the frame would be cut: keep only the ones well inside
      inside <- pts[, 1] > xlim[[1]] + 0.12 * diff(xlim) & pts[, 1] < xlim[[2]] - 0.12 * diff(xlim) &
        pts[, 2] > ylim[[1]] + 0.05 * diff(ylim) & pts[, 2] < ylim[[2]] - 0.05 * diff(ylim)
      pts <- pts[inside, , drop = FALSE]; cu <- cu[inside, ]
      country_labels <- ggplot2::annotate("text", x = pts[, 1], y = pts[, 2],
                                          label = toupper(cu$nombre),
                                          size = if(atlas) 2.1 else 1.7,
                                          family = font_family,
                                          colour = if(atlas) "grey15" else "grey40",
                                          fontface = if(atlas) "plain" else "italic")
    }
  }

  sea <- if(isTRUE(sea_label)) {
    ggplot2::annotate("text", x = xlim[[1]] + 0.14 * diff(xlim), y = ylim[[1]] + 0.30 * diff(ylim),
                      label = if(atlas) "OC\u00c9ANO PAC\u00cdFICO" else "OC\u00c9ANO\nPAC\u00cdFICO",
                      angle = if(atlas) 62 else 0,
                      size = if(atlas) 2.2 else 1.9, colour = if(atlas) "#1F5F8B" else "#3E7CB1",
                      fontface = "italic", family = font_family, lineheight = 0.9)
  }

  # outline of the whole territory. Its units, simplified one by one, leave gaps of a
  # hair between them: they are closed, or they were drawn as black dashes
  contorno <- sf::st_union(saywa_valido(sf::st_geometry(base_utm)))
  if(!is.null(marco)) contorno <- tryCatch({
    h <- 0.2 * marco$escala / 1000
    sf::st_buffer(sf::st_union(sf::st_buffer(saywa_valido(sf::st_geometry(base_utm)), h)), -h)
  }, error = function(e) contorno)

  # as seen from space: the image, veiled outside the territory of the map
  imagen <- velo <- agua <- NULL
  vista <- sf::st_as_sfc(sf::st_bbox(c(xmin = xlim[[1]], ymin = ylim[[1]], xmax = xlim[[2]], ymax = ylim[[2]]), crs = sf::st_crs(epsg)))
  if(sat) {
    imagen <- saywa_inset_imagen(vista)
    if(is.null(imagen)) {
      warning("Sin la imagen de sat\u00e9lite, los mapas de ubicaci\u00f3n salen con los colores del atlas.", call. = FALSE)
      sat <- FALSE; col_context <- "#F1EEDF"; col_around <- "#E3DCEF"; col_around_line <- "#8F86AA"; col_line <- "grey35"
    } else {
      velo <- tryCatch(suppressWarnings(sf::st_difference(vista, contorno)), error = function(e) NULL)
      if(!length(velo)) velo <- NULL
      col_land <- NA
    }
  }
  # rivers and lakes; at a scale larger than 1:1 000 000 they are not precise enough
  if(atlas && (is.null(marco) || marco$escala >= 1e6)) agua <- tryCatch(suppressWarnings(suppressMessages({
    a <- saywa_agua_mundo(); s2 <- sf::sf_use_s2(FALSE); on.exit(sf::sf_use_s2(s2), add = TRUE)
    a <- a[lengths(sf::st_intersects(a, sf::st_transform(sf::st_segmentize(vista, 20000), 4326))) > 0, ]
    a <- sf::st_intersection(sf::st_transform(a, epsg), vista)
    if(nrow(a)) list(ggplot2::geom_sf(data = a[a$tipo == "rio", ], colour = if(sat) "#5FB4EA" else "#5B9BD0",
                                      linewidth = ifelse(a$rango[a$tipo == "rio"] <= 4, 0.4, 0.25)),
                     ggplot2::geom_sf(data = a[a$tipo == "lago", ], fill = if(sat) "#2E78B5" else "#9ED0EE", colour = "#3E7CB1", linewidth = 0.1))
  })), error = function(e) NULL)

  ggplot2::ggplot() +
    imagen +
    {if(!is.null(countries)) ggplot2::geom_sf(data = countries, fill = col_around,
                                              colour = col_around_line, linewidth = 0.2)} +
    {if(!is.null(context)) ggplot2::geom_sf(data = context, fill = col_context,
                                            colour = "grey60", linewidth = 0.15)} +
    {if(!is.null(velo)) ggplot2::geom_sf(data = velo, fill = "white", alpha = 0.7, colour = NA)} +
    ggplot2::geom_sf(data = base, fill = col_land, colour = col_line, linewidth = 0.2) +
    agua +
    # over a picture the unit of interest lets it be seen
    ggplot2::geom_sf(data = focus, fill = if(sat) grDevices::adjustcolor(col_focus, 0.3) else col_focus,
                     colour = if(sat) col_focus else "grey15", linewidth = if(sat) 0.7 else 0.45) +
    # outline of the whole inset unit, thicker, as in printed maps
    ggplot2::geom_sf(data = contorno, fill = NA,
                     colour = "grey20", linewidth = 0.45) +
    unit_labels + country_labels + sea +
    ggplot2::geom_sf(data = site, shape = 21, fill = col_site, colour = "white",
                     size = 1.8, stroke = 0.5) +
    {if(atlas) list(ggplot2::scale_x_continuous(breaks = deg_breaks$x),
                    ggplot2::scale_y_continuous(breaks = deg_breaks$y))
     else list(ggplot2::scale_x_continuous(n.breaks = 3),
               ggplot2::scale_y_continuous(n.breaks = 4))} +
    {if(atlas) ggplot2::coord_sf(crs = epsg, datum = sf::st_crs(4326), xlim = xlim, ylim = ylim,
                                 expand = FALSE, label_graticule = "NESW")
     else ggplot2::coord_sf(crs = epsg, xlim = xlim, ylim = ylim, expand = FALSE)} +
    {if(!is.null(marco)) saywa_marco_diseno(marco$marco, marco$escala / 100, diseno, grosor = 0.12, accent = accent)} +
    ggplot2::labs(title = title, subtitle = subtitle) +
    saywa_theme_panel(font_family) +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = col_sea, colour = NA)) +
    {if(atlas) ggplot2::theme(
      panel.border = ggplot2::element_rect(fill = NA, colour = "black", linewidth = 0.9),
      panel.grid = if(sat) ggplot2::element_blank() else ggplot2::element_line(colour = "#7FA7C0", linewidth = 0.12),
      panel.ontop = FALSE,
      axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.25),
      axis.ticks.length = grid::unit(1.2, "pt"),
      axis.text = ggplot2::element_text(size = 5.2, colour = "grey15"),
      axis.text.y.right = ggplot2::element_text(angle = 90, hjust = 0.5))}
}

# names of the units that can be read at the scale of the inset: first the unit of
# interest, beside its point, then from the largest to the smallest; a name that
# would touch another, or much wider than its unit, is not written
saywa_nombres_libres <- function(lab, base, sitio, size, escala) {
  mm <- escala / 1000                                   # metres of ground in 1 mm of the sheet
  lin <- strsplit(lab$label, "\n", fixed = TRUE)
  lab$w <- vapply(lin, function(s) max(nchar(s)), 1) * size * 0.56 * mm
  lab$h <- lengths(lin) * size * 1.0 * mm
  g <- sf::st_geometry(base)
  ancho <- vapply(seq_along(g), function(i) { b <- sf::st_bbox(g[i]); b[["xmax"]] - b[["xmin"]] }, 1)[lab$i]
  area <- as.numeric(sf::st_area(g))[lab$i]
  r <- 1.3 * mm
  caja <- function(x, y, w, h) c(x - w / 2, x + w / 2, y - h / 2, y + h / 2)
  puestas <- list(caja(sitio[[1]], sitio[[2]], 2 * r, 2 * r))
  toca <- function(k) any(vapply(puestas, function(p) k[1] < p[2] && k[2] > p[1] && k[3] < p[4] && k[4] > p[3], NA))
  queda <- logical(nrow(lab))
  for(j in order(!lab$focus, -area)) {
    w <- lab$w[j]; h <- lab$h[j]; x <- lab$x[j]; y <- lab$y[j]
    if(!lab$focus[j] && w > 1.6 * ancho[j]) next
    pr <- rbind(c(x, y), c(x, y - h), c(x, y + h))
    if(lab$focus[j]) pr <- rbind(c(x, y), c(sitio[[1]], sitio[[2]] - r - h * 0.6), c(sitio[[1]], sitio[[2]] + r + h * 0.6))
    ok <- which(!apply(pr, 1, function(p) toca(caja(p[1], p[2], w, h))))
    if(!length(ok)) { if(lab$focus[j]) ok <- 2 else next }
    lab$x[j] <- pr[ok[1], 1]; lab$y[j] <- pr[ok[1], 2]
    puestas <- c(puestas, list(caja(lab$x[j], lab$y[j], w, h))); queda[j] <- TRUE
  }
  lab[queda, ]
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
saywa_borde_etiqueta <- function(border) {
  if(utils::packageVersion("ggplot2") < "4.0.0") return(list(label.size = border))
  # a width of 0 can still draw a hairline: no type of line, no line
  if(border > 0) list(linewidth = border) else list(linewidth = 0, linetype = 0)
}
saywa_annotate_label <- function(..., border = 0.25) {
  do.call(ggplot2::annotate, c(list("label"), list(...), saywa_borde_etiqueta(border)))
}

#' Leer una capa propia para la lamina
#'
#' Lee una capa vectorial para agregarla a [saywa_map()] con `capas_extra`:
#' Shapefile (un `.zip` con sus archivos `.shp`, `.shx`, `.dbf` y `.prj`, o el
#' `.shp` mismo), GeoPackage (`.gpkg`), GeoJSON (`.geojson`, `.json`) o KML
#' (`.kml`).
#'
#' @param path Ruta del archivo.
#' @param nombre Nombre de la capa (por defecto, el del archivo).
#' @param ... Estilo de la capa: `color`, `relleno`, `opacidad`, `grosor` y
#'   `etiqueta` (ver [saywa_map()]).
#'
#' @return Lista con `data` (objeto `sf`), `nombre` y el estilo, lista para
#'   `capas_extra`.
#' @export
#'
#' @examples
#' \dontrun{
#' canales <- saywa_read_layer("canales.zip", color = "#1f78b4")
#' saywa_map(georef, capas_extra = list(canales))
#' }
saywa_read_layer <- function(path, nombre = NULL, ...) {
  stopifnot(is.character(path), length(path) == 1, file.exists(path))
  ext <- tolower(tools::file_ext(path))
  src <- path
  if(ext == "zip") {
    dir <- tempfile("capa_")
    utils::unzip(path, exdir = dir)
    shp <- list.files(dir, "\\.shp$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    if(!length(shp)) stop("El .zip no tiene un archivo .shp.", call. = FALSE)
    src <- shp[1]
  } else if(!ext %in% c("shp", "gpkg", "geojson", "json", "kml")) {
    stop("Formato no soportado: usa Shapefile (.zip o .shp), .gpkg, .geojson o .kml.",
         call. = FALSE)
  }
  x <- saywa_leer_capa(src)
  if(is.na(sf::st_crs(x))) {
    stop("La capa no tiene sistema de coordenadas (falta el .prj).", call. = FALSE)
  }
  x <- sf::st_zm(x)
  if(is.null(nombre)) nombre <- tools::file_path_sans_ext(basename(path))
  c(list(data = x, nombre = nombre), list(...))
}

# the user's layers on the main map, in the order given
saywa_extra_layers <- function(capas, epsg, font_family = "sans") {
  if(!length(capas)) return(NULL)
  out <- list()
  for(k in capas) {
    if(is.null(k$data) || !inherits(k$data, "sf") || nrow(k$data) == 0) next
    x <- tryCatch(sf::st_transform(sf::st_zm(k$data), epsg), error = function(e) NULL)
    if(is.null(x)) next
    color <- if(is.null(k$color)) "#1f78b4" else k$color
    fill <- if(is.null(k$relleno)) NA else k$relleno
    alpha <- if(is.null(k$opacidad)) 0.4 else k$opacidad
    lw <- if(is.null(k$grosor)) 0.6 else k$grosor
    pts <- all(sf::st_geometry_type(x) %in% c("POINT", "MULTIPOINT"))
    out <- c(out, list(
      if(pts) {
        ggplot2::geom_sf(data = x, shape = 21, fill = color, colour = "white",
                         size = 2.2, stroke = 0.4)
      } else {
        ggplot2::geom_sf(data = x, colour = color, linewidth = lw,
                         fill = if(is.na(fill)) NA else grDevices::adjustcolor(fill, alpha))
      }))
    if(!is.null(k$etiqueta) && nzchar(k$etiqueta) && k$etiqueta %in% names(x)) {
      pts_l <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(x)))
      xy <- sf::st_coordinates(pts_l)
      out <- c(out, list(ggplot2::annotate(
        "text", x = xy[, 1], y = xy[, 2], label = as.character(x[[k$etiqueta]]),
        size = 2.3, family = font_family, colour = "grey10", check_overlap = TRUE)))
    }
  }
  out
}

# notes written on the main map: lon, lat, texto
saywa_notes_layer <- function(notas, epsg, font_family = "sans") {
  if(is.null(notas) || !is.data.frame(notas) || nrow(notas) == 0) return(NULL)
  if(!all(c("lon", "lat", "texto") %in% names(notas))) return(NULL)
  notas <- notas[is.finite(notas$lon) & is.finite(notas$lat) & nzchar(notas$texto), ]
  if(nrow(notas) == 0) return(NULL)
  p <- sf::st_transform(sf::st_as_sf(notas, coords = c("lon", "lat"), crs = 4326), epsg)
  xy <- sf::st_coordinates(p)
  list(
    ggplot2::annotate("point", x = xy[, 1], y = xy[, 2], shape = 4, size = 1.8,
                      colour = "grey10", stroke = 0.7),
    saywa_annotate_label(x = xy[, 1], y = xy[, 2], label = notas$texto,
                         family = font_family, size = 2.6, hjust = -0.08,
                         fill = "white", border = 0.2)
  )
}

# elevation model of the map extent, in its UTM zone (AWS Terrain Tiles)
saywa_dem_raster <- function(extent) {
  for(p in c("elevatr", "terra")) {
    if(!requireNamespace(p, quietly = TRUE)) {
      warning("Instala '", p, "': install.packages(\"", p, "\")", call. = FALSE)
      return(NULL)
    }
  }
  bb <- sf::st_bbox(extent)
  epsg <- sf::st_crs(extent)$epsg
  side <- max(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]])
  z <- if(side < 15000) 12 else if(side < 60000) 11 else 10
  tryCatch({
    pts <- sf::st_as_sf(sf::st_cast(sf::st_transform(extent, 4326), "POINT"))
    e <- suppressMessages(elevatr::get_elev_raster(pts, z = z, clip = "bbox",
                                                   src = "aws", verbose = FALSE))
    terra::project(terra::rast(e), paste0("EPSG:", epsg), method = "bilinear")
  }, error = function(e) NULL)
}

#' Clases de pendiente
#'
#' Clases de pendiente en porcentaje usadas en los mapas de pendientes de
#' estudios de suelos y de ordenamiento territorial, de "plana o casi a nivel"
#' (0-2 %) a "extremadamente empinada" (mas de 75 %).
#'
#' @return `data.frame` con `desde`, `hasta` (%), `clase` y `color`.
#' @export
#' @examples
#' saywa_pendiente_clases()
saywa_pendiente_clases <- function() {
  data.frame(
    desde = c(0, 2, 4, 8, 15, 25, 50, 75),
    hasta = c(2, 4, 8, 15, 25, 50, 75, Inf),
    clase = c("Plana o casi a nivel", "Ligeramente inclinada", "Moderadamente inclinada",
              "Fuertemente inclinada", "Moderadamente empinada", "Empinada", "Muy empinada",
              "Extremadamente empinada"),
    color = c("#1a7a35", "#4caf50", "#9ccc3c", "#d4e157", "#ffe24a", "#ffa726", "#f4511e", "#c62828")
  )
}

# slope map of the district, as in ArcGIS: slope in % from the elevation model,
# resampled bilinearly and then classed (smooth class borders), only inside the
# district, with its legend of classes and the share of area of each one
saywa_slope_layer <- function(dem, extent, area, font_family = "sans") {

  cl <- saywa_pendiente_clases()
  bb <- sf::st_bbox(extent)
  epsg <- sf::st_crs(extent)$epsg
  dx <- bb[["xmax"]] - bb[["xmin"]]; dy <- bb[["ymax"]] - bb[["ymin"]]

  # slope of the elevation model, in percent
  s <- tan(terra::terrain(dem, "slope", unit = "radians")) * 100
  area_v <- terra::vect(sf::st_union(sf::st_geometry(area)))

  w <- min(1800, max(200, terra::ncol(s) * 4)); h <- max(50, round(w * dy / dx))
  grid <- terra::rast(terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]]),
                      ncols = w, nrows = h, crs = paste0("EPSG:", epsg))
  v <- terra::values(terra::mask(terra::resample(s, grid, method = "bilinear"), area_v), mat = FALSE)
  if(all(is.na(v))) return(NULL)

  k <- pmin(pmax(findInterval(v, cl$desde), 1L), nrow(cl))
  col <- ifelse(is.na(v), "#FFFFFF00", cl$color[k])
  image <- matrix(col, nrow = h, ncol = w, byrow = TRUE)
  pct <- tabulate(k[!is.na(v)], nbins = nrow(cl)) / sum(!is.na(v)) * 100

  # legend box, bottom right
  lw <- dx * 0.31; row <- dy * 0.033; lh <- row * (nrow(cl) + 1.8)
  o <- c(bb[["xmax"]] - dx * 0.015 - lw, bb[["ymin"]] + dy * 0.025)
  ys <- o[2] + lh - row * 1.6 - row * (seq_len(nrow(cl)) - 1)
  sq <- dx * 0.018
  lab <- sprintf("%s %s  %s (%.0f %%)",
                 ifelse(is.finite(cl$hasta), paste0(cl$desde, "-", cl$hasta), paste0("> ", cl$desde)),
                 "%", cl$clase, pct)

  list(
    ggplot2::annotation_raster(image, xmin = bb[["xmin"]], xmax = bb[["xmax"]],
                               ymin = bb[["ymin"]], ymax = bb[["ymax"]], interpolate = FALSE),
    ggplot2::annotate("rect", xmin = o[1], xmax = o[1] + lw, ymin = o[2], ymax = o[2] + lh,
                      fill = "white", alpha = 0.92, colour = "grey40", linewidth = 0.2),
    ggplot2::annotate("text", x = o[1] + dx * 0.012, y = o[2] + lh - row * 0.55,
                      label = "Pendiente (%)", hjust = 0, size = 2.7, fontface = "bold",
                      family = font_family),
    ggplot2::annotate("rect", xmin = o[1] + dx * 0.012, xmax = o[1] + dx * 0.012 + sq,
                      ymin = ys - row * 0.38, ymax = ys + row * 0.38,
                      fill = cl$color, colour = "grey30", linewidth = 0.15),
    ggplot2::annotate("text", x = o[1] + dx * 0.012 + sq * 1.5, y = ys, label = lab,
                      hjust = 0, size = 2.1, family = font_family)
  )
}

saywa_slope_fondo <- function(extent, area, font_family = "sans") {
  dem <- saywa_dem_raster(extent)
  # without elevatr or terra saywa_dem_raster() already said what to install
  if(is.null(dem) && all(vapply(c("elevatr", "terra"), requireNamespace, logical(1), quietly = TRUE))) {
    warning("No se pudo descargar la altitud (AWS Terrain Tiles); el mapa se hizo sin pendientes.",
            call. = FALSE)
    return(NULL)
  }
  if(is.null(dem)) return(NULL)
  saywa_slope_layer(dem, extent, area, font_family)
}
