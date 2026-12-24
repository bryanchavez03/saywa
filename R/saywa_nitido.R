# The index painted over the photo: the colours are of the index; what is seen of the
# photo (rows, trees, paths) is only its texture, without its light and dark areas,
# which would look like values of the index.

# texture of a background layer inside a field: raster around 0, from -1 to 1
saywa_textura_foto <- function(capa, pol, metros = 9) {
  im <- tryCatch(capa$geom_params$raster, error = function(e) NULL)
  if(is.null(im)) return(NULL)
  e <- capa$geom_params; d <- dim(im)
  b <- sf::st_bbox(pol); rx <- (e$xmax - e$xmin) / d[2]; ry <- (e$ymax - e$ymin) / d[1]
  # the field and what the mean around it needs
  j <- c(floor((b[["xmin"]] - e$xmin) / rx), ceiling((b[["xmax"]] - e$xmin) / rx)) + c(-1, 1) * ceiling(2 * metros / rx)
  i <- c(floor((e$ymax - b[["ymax"]]) / ry), ceiling((e$ymax - b[["ymin"]]) / ry)) + c(-1, 1) * ceiling(2 * metros / ry)
  j <- pmin(pmax(j, 1), d[2]); i <- pmin(pmax(i, 1), d[1])
  if(diff(i) < 3 || diff(j) < 3) return(NULL)
  k <- lapply(saywa_canales(im), function(m) m[i[1]:i[2], j[1]:j[2]])
  l <- 0.299 * k[[1]] + 0.587 * k[[2]] + 0.114 * k[[3]]; l[k[[4]] == 0] <- NA
  r <- terra::rast(l)
  terra::ext(r) <- terra::ext(e$xmin + (j[1] - 1) * rx, e$xmin + j[2] * rx, e$ymax - i[2] * ry, e$ymax - (i[1] - 1) * ry)
  terra::crs(r) <- sf::st_crs(pol)$wkt
  # only the field: the trees of its edge would darken what is beside them
  r <- terra::mask(r, terra::vect(sf::st_sf(geometry = sf::st_geometry(pol))))
  # what changes slowly is taken away
  f <- max(1, round(metros / 3 / rx))
  m <- if(f > 1) terra::aggregate(r, f, "mean", na.rm = TRUE) else r
  m <- terra::focal(m, 3, "mean", na.rm = TRUE)
  x <- r - terra::resample(m, r, method = "bilinear")
  s <- terra::global(x, "sd", na.rm = TRUE)[1, 1]
  # a photo with nothing to show is not stretched until its noise is seen
  if(!is.finite(s) || s < 0.8) return(NULL)
  terra::clamp(x / (2 * max(s, 3)), -1, 1)
}

# the index `r` (raster of the field) as a picture of the sheet, `color` gives the colour of
# each value. With `textura`, its cells; without it, cells of `lado` pixels at most
saywa_indice_capa <- function(r, pol, color, textura = NULL, fuerza = 0.5, suave = TRUE,
                              lado = if(saywa_ligero()) 1000 else 2400) {
  v <- terra::vect(sf::st_sf(geometry = sf::st_geometry(pol)))
  g <- terra::crop(if(!is.null(textura)) textura else r, terra::ext(v), snap = "out")
  f <- ceiling(lado / max(dim(g)[1:2])); if(f > 1) g <- terra::disagg(terra::rast(g), f)
  # the values reach a little outside, so the edge is the one of the field and not of the cells
  if(suave) for(i in 1:3) r <- terra::focal(r, 3, "mean", na.policy = "only", na.rm = TRUE)
  x <- terra::mask(terra::resample(r, g, method = if(suave) "bilinear" else "near"), v)
  z <- terra::values(x, mat = FALSE); ok <- is.finite(z)
  cc <- color(z[ok]); u <- unique(cc); id <- match(cc, u); m <- grDevices::col2rgb(u)
  if(!is.null(textura)) {
    t <- terra::values(terra::resample(textura, g, method = "bilinear"), mat = FALSE)[ok]; t[!is.finite(t)] <- 0
  } else t <- 0
  rm(cc, r); if(saywa_ligero()) gc()
  # darker in the shade of the photo, lighter in its light
  canal <- function(i) { k <- m[i, id] * (1 + fuerza * pmin(t, 0)); o <- rep(NA_real_, length(z)); o[ok] <- k + (255 - k) * fuerza * 0.6 * pmax(t, 0); o }
  out <- saywa_pixeles(canal(1), canal(2), canal(3), terra::ncol(x), terra::nrow(x), ok)
  e <- as.vector(terra::ext(g))
  saywa_capa_imagen(out, xmin = e[["xmin"]], xmax = e[["xmax"]], ymin = e[["ymin"]], ymax = e[["ymax"]], interpolate = suave)
}

# colour of each value with the ramp of the field or with the classes of the legend
saywa_color_indice <- function(ind) {
  if(identical(ind$tipo, "continuo")) {
    p <- grDevices::colorRampPalette(ind$rampa)(512); L <- ind$limites
    return(function(v) p[1 + round(511 * pmin(pmax((v - L[1]) / diff(L), 0), 1))])
  }
  t <- ind$tabla
  function(v) t$color[pmin(pmax(findInterval(v, t$desde), 1L), nrow(t))]
}
