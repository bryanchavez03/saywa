# Designs that the user chooses for the sheets: the frame of the map, the north and
# the look of the location maps. They change the drawing, never the geography.

# frame of a map of `bb` (metres). `cm`: metres of ground in 1 cm of the sheet;
# `gx`, `gy`: coordinates of the grid, so the black and white blocks measure it
saywa_marco_diseno <- function(bb, cm, tipo = "simple", gx = NULL, gy = NULL, grosor = 0.24, accent = "#C0392B") {
  x0 <- bb[["xmin"]]; x1 <- bb[["xmax"]]; y0 <- bb[["ymin"]]; y1 <- bb[["ymax"]]
  t <- grosor * cm
  rect <- function(a, b, c, d, fill, colour = NA, lw = 0.3)
    ggplot2::annotate("rect", xmin = a, xmax = b, ymin = c, ymax = d, fill = fill, colour = colour, linewidth = lw)
  banda <- function(fill, g = t) rect(c(x0, x0, x0, x1 - g), c(x1, x1, x0 + g, x1), c(y0, y1 - g, y0, y0), c(y0 + g, y1, y1, y1), fill)
  dentro <- function(g, colour = "black", lw = 0.3) rect(x0 + g, x1 - g, y0 + g, y1 - g, NA, colour, lw)
  # ends of the blocks: half a square of the grid each, or about 0.9 cm
  cortes <- function(a, b, g) {
    p <- if(length(g) >= 2) (g[2] - g[1]) / 2 else (b - a) / max(4, round((b - a) / (0.9 * cm)))
    o <- if(length(g) >= 2) g[1] else a
    v <- o + p * (ceiling((a - o) / p):floor((b - o) / p))
    v <- unique(c(a, v[v > a + 1e-6 * p & v < b - 1e-6 * p], b))
    data.frame(a = utils::head(v, -1), b = v[-1], negro = floor((utils::head(v, -1) + v[-1]) / 2 / p - o / p) %% 2 == 0)
  }
  switch(tipo,
    doble = list(banda("white"), dentro(t, lw = 0.3)),
    cebra = {
      cx <- cortes(x0, x1, gx); cy <- cortes(y0, y1, gy)
      cx <- cx[cx$negro, ]; cy <- cy[cy$negro, ]
      list(banda("white"),
           rect(rep(cx$a, 2), rep(cx$b, 2), rep(c(y0, y1 - t), each = nrow(cx)), rep(c(y0 + t, y1), each = nrow(cx)), "black"),
           rect(rep(c(x0, x1 - t), each = nrow(cy)), rep(c(x0 + t, x1), each = nrow(cy)), rep(cy$a, 2), rep(cy$b, 2), "black"),
           # the four corners white, as in printed maps
           rect(c(x0, x1 - t, x0, x1 - t), c(x0 + t, x1, x0 + t, x1), c(y0, y0, y1 - t, y1 - t), c(y0 + t, y0 + t, y1, y1), "white", "black", 0.3),
           dentro(t, lw = 0.3))
    },
    antiguo = {
      g <- 1.7 * t
      list(banda("#F3E6C8", g), dentro(0.28 * g, "#5B3A1E", 0.25), dentro(0.78 * g, "#5B3A1E", 0.25), dentro(g, "#5B3A1E", 0.6),
           rect(c(x0, x1 - g, x0, x1 - g), c(x0 + g, x1, x0 + g, x1), c(y0, y0, y1 - g, y1 - g), c(y0 + g, y0 + g, y1, y1), "#C9A07A", "#5B3A1E", 0.4))
    },
    esquinas = {
      l <- 4.5 * t; g <- 0.45 * t
      list(rect(c(x0, x1 - l, x0, x1 - l), c(x0 + l, x1, x0 + l, x1), c(y0, y0, y1 - g, y1 - g), c(y0 + g, y0 + g, y1, y1), accent),
           rect(c(x0, x0, x1 - g, x1 - g), c(x0 + g, x0 + g, x1, x1), c(y0, y1 - l, y0, y1 - l), c(y0 + l, y1, y0 + l, y1), accent))
    },
    NULL)
}

# north of the map at its upper right corner. The map is always drawn with the grid
# north up, so east is at the right and west (O) at the left
saywa_norte_diseno <- function(bb, font_family = "", tipo = "flecha") {
  w <- bb[["xmax"]] - bb[["xmin"]]; h <- bb[["ymax"]] - bb[["ymin"]]
  s <- max(w, h) * 0.035
  letra <- function(x, y, l, size = 3.5) ggplot2::annotate("text", x = x, y = y, label = l, fontface = "bold", size = size,
                                                          family = font_family, colour = "grey10")
  disco <- function(cx, cy, r, ...) {
    a <- seq(0, 2 * pi, length.out = 121)
    ggplot2::annotate("polygon", x = cx + r * cos(a), y = cy + r * sin(a), ...)
  }
  # half dark, half white point of a compass, towards the angle a (degrees from north)
  punta <- function(cx, cy, a, largo, ancho) {
    a <- a * pi / 180; u <- c(sin(a), cos(a)); v <- c(cos(a), -sin(a)); b <- ancho * (u + v) / sqrt(2); d <- ancho * (u - v) / sqrt(2)
    p <- largo * u
    list(ggplot2::annotate("polygon", x = cx + c(0, p[1], b[1]), y = cy + c(0, p[2], b[2]), fill = "grey15", colour = "grey15", linewidth = 0.25),
         ggplot2::annotate("polygon", x = cx + c(0, p[1], d[1]), y = cy + c(0, p[2], d[2]), fill = "white", colour = "grey15", linewidth = 0.25))
  }
  if(tipo == "rosa") {
    r <- 1.45 * s; cx <- bb[["xmax"]] - 2 * r; cy <- bb[["ymax"]] - 2 * r
    return(c(list(disco(cx, cy, 1.5 * r, fill = "white", alpha = 0.8, colour = NA),
                  disco(cx, cy, 0.62 * r, fill = NA, colour = "grey15", linewidth = 0.4),
                  disco(cx, cy, 0.55 * r, fill = NA, colour = "grey15", linewidth = 0.2)),
             unlist(lapply(c(45, 135, 225, 315), function(a) punta(cx, cy, a, 0.72 * r, 0.17 * r)), recursive = FALSE),
             unlist(lapply(c(0, 90, 180, 270), function(a) punta(cx, cy, a, r, 0.22 * r)), recursive = FALSE),
             list(letra(cx, cy + 1.24 * r, "N", 4), letra(cx + 1.24 * r, cy, "E", 3.2),
                  letra(cx, cy - 1.24 * r, "S", 3.2), letra(cx - 1.24 * r, cy, "O", 3.2))))
  }
  if(tipo == "cruz") {
    r <- 1.2 * s; cx <- bb[["xmax"]] - 2.3 * r; cy <- bb[["ymax"]] - 2.3 * r
    return(list(disco(cx, cy, 1.6 * r, fill = "white", alpha = 0.8, colour = NA),
                ggplot2::annotate("segment", x = c(cx - r, cx), xend = c(cx + r, cx), y = c(cy, cy - r), yend = c(cy, cy + 0.6 * r), colour = "grey15", linewidth = 0.5),
                ggplot2::annotate("polygon", x = cx + c(0, 0.24, 0, -0.24) * r, y = cy + c(1, 0.35, 0.5, 0.35) * r, fill = "grey15"),
                letra(cx, cy + 1.3 * r, "N", 4), letra(cx + 1.28 * r, cy, "E", 3), letra(cx, cy - 1.28 * r, "S", 3), letra(cx - 1.28 * r, cy, "O", 3)))
  }
  if(tipo == "circulo") {
    r <- 1.1 * s; cx <- bb[["xmax"]] - 1.7 * r; cy <- bb[["ymax"]] - 2.1 * r
    return(list(disco(cx, cy, r, fill = "white", alpha = 0.9, colour = "grey15", linewidth = 0.7),
                ggplot2::annotate("polygon", x = cx + c(0, 0.42, 0, -0.42) * r, y = cy + c(0.82, -0.62, -0.3, -0.62) * r, fill = "grey15"),
                saywa_annotate_label(x = cx, y = cy + 1.38 * r, label = "N", fontface = "bold", size = 3.8, family = font_family,
                                     fill = "#FFFFFFCC", border = 0, label.padding = ggplot2::unit(0.12, "lines"))))
  }
  NULL
}

# the land of a location map as it is seen from space: satellite image with the light
# and shade of the relief, small (a location map is a few cm wide). NULL without internet
saywa_inset_imagen <- function(vista) {
  dos <- saywa_esri_imagen(vista, c(satelital = "World_Imagery", sombra = "Elevation/World_Hillshade"))
  p <- dos$satelital; if(is.null(p)) return(NULL)
  e <- attr(dos, "caja")
  # the rain forest is almost black from space: lighter, and its green a little stronger
  lum <- function(p) 0.299 * p[, , 1] + 0.587 * p[, , 2] + 0.114 * p[, , 3]
  m <- stats::quantile(lum(p), 0.4, names = FALSE)
  if(m > 0 && m < 0.36) p <- p^max(0.5, log(0.36) / log(m))
  g <- as.vector(lum(p)); p <- g + 1.35 * (p - g)
  s <- dos$sombra
  if(!is.null(s) && identical(dim(s), dim(p))) {
    # 1 in the plains; slopes in the shade darker, slopes in the light brighter
    v <- lum(s); p <- p * as.vector(pmin(1.35, pmax(0.55, 1 + 1.3 * (v / max(0.05, stats::median(v)) - 1))))
  }
  if(saywa_ligero()) gc()
  saywa_capa_imagen(saywa_pixeles(255 * t(p[, , 1]), 255 * t(p[, , 2]), 255 * t(p[, , 3]), ncol(p), nrow(p)), xmin = e[1], xmax = e[3], ymin = e[2], ymax = e[4], interpolate = TRUE)
}

# whole images of Esri for a small map, one request for each one, already in the UTM zone
# of the map. By tiles they were about 150 downloads one after the other: the server
# of the web app stopped answering and closed the session
saywa_esri_imagen <- function(vista, servicios, px = 700, espera = 15) {
  # after a failure the next maps do not wait again
  if(isTRUE(as.numeric(Sys.time()) - saywa_mem$esri_fallo < 60)) return(NULL)
  bb <- sf::st_bbox(vista); epsg <- sf::st_crs(vista)$epsg
  dx <- bb[["xmax"]] - bb[["xmin"]]; dy <- bb[["ymax"]] - bb[["ymin"]]
  n <- pmax(1, round(px * c(dx, dy) / max(dx, dy)))
  # the box that the server draws: that of the request, grown to whole pixels
  r <- max(dx / n[1], dy / n[2]); cx <- (bb[["xmin"]] + bb[["xmax"]]) / 2; cy <- (bb[["ymin"]] + bb[["ymax"]]) / 2
  e <- c(cx - r * n[1] / 2, cy - r * n[2] / 2, cx + r * n[1] / 2, cy + r * n[2] / 2)
  f <- file.path(saywa_cache_dir(), sprintf("esri_%s_%s_%d_%s.jpg", names(servicios), epsg, px, paste(round(e / 100), collapse = "_")))
  u <- sprintf("%s/%s/MapServer/export?bbox=%s&bboxSR=%s&imageSR=%s&size=%d,%d&format=jpg&f=image",
               getOption("saywa.esri", "https://server.arcgisonline.com/ArcGIS/rest/services"), servicios, paste(sprintf("%.2f", e), collapse = ","), epsg, epsg, n[1], n[2])
  leer <- function(p) tryCatch(jpeg::readJPEG(p), error = function(e) NULL)
  if(!requireNamespace("jpeg", quietly = TRUE) || !requireNamespace("curl", quietly = TRUE)) return(NULL)
  falta <- which(!file.exists(f))
  if(length(falta)) {
    pool <- curl::new_pool()
    for(i in falta) local({
      j <- i
      curl::curl_fetch_multi(u[j], pool = pool, handle = curl::new_handle(connecttimeout = 8, timeout = espera, useragent = "saywa R package"),
                             done = function(x) if(x$status_code == 200 && length(x$content) > 1000 && identical(x$content[1:2], as.raw(c(0xff, 0xd8)))) {
                               p <- paste0(f[j], ".", Sys.getpid()); writeBin(x$content, p); file.rename(p, f[j])   # never half an image
                             }, fail = function(m) NULL)
    })
    tryCatch(curl::multi_run(timeout = espera + 2, pool = pool), error = function(e) NULL)
  }
  out <- stats::setNames(lapply(f, function(p) {
    im <- if(file.exists(p)) leer(p)
    if(!is.null(im) && length(dim(im)) == 2) im <- array(rep(im, 3), c(dim(im), 3))
    im
  }), names(servicios))
  attr(out, "caja") <- e
  if(is.null(out[[1]])) saywa_mem$esri_fallo <- as.numeric(Sys.time())
  out
}

# rivers and lakes of the world (Natural Earth, public domain), shipped with the package
saywa_agua_mundo <- function() saywa_memo("agua_mundo", {
  f <- system.file("extdata", "agua.rds", package = "saywa")
  if(!nzchar(f)) NULL else tryCatch(readRDS(f), error = function(e) NULL)
})
