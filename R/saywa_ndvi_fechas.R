# NDVI of the field on its last clear dates, for the strip of dates of the map.
# The same path as the sheet (clear date, Level-2A, smooth cells cut to the field),
# so both give the same value. A list, oldest first, of: fecha, media, cambio (against
# the date before), and the pictures "ndvi" and "dif" in Web Mercator with their corners
saywa_ndvi_fechas <- function(terreno, n = 6, dias = 400, segundos = 90, separa = 20) {
  pol <- sf::st_union(sf::st_geometry(sf::st_transform(terreno, 4326)))
  xy <- suppressWarnings(sf::st_coordinates(sf::st_centroid(pol)))
  epsg <- (if(xy[1, 2] < 0) 32700 else 32600) + min(60, floor((xy[1, 1] + 180) / 6) + 1)
  pol <- sf::st_transform(pol, epsg)
  ha <- as.numeric(sf::st_area(pol)) / 1e4
  if(ha > 5000) stop("El terreno pasa de 5000 ha: d\u00edvidelo para ver el NDVI por fechas.", call. = FALSE)
  if(ha < 0.04) stop("El terreno es m\u00e1s chico que cuatro p\u00edxeles de Sentinel-2 (400 m\u00b2).", call. = FALSE)
  f <- tryCatch(saywa_s2_revisar(pol, dias, 0.02, TRUE, 90, segundos, 0.08, hasta = n, max_escena = 0.9, separa = separa), error = function(e) {
    if(grepl("connect|resolve|time|HTTP|SSL|proxy|internet", conditionMessage(e), ignore.case = TRUE))
      stop("No se pudo entrar al cat\u00e1logo de Sentinel-2. Revisa tu internet y prueba otra vez.", call. = FALSE)
    stop(e)
  })
  desde <- attr(f, "desde"); items <- attr(f, "items"); f <- utils::head(f$fecha[f$despejada], n)
  if(!length(f)) stop("No hay fechas sin nubes sobre este terreno desde el ", format(desde, "%d/%m/%Y"), ". En la selva pasa en \u00e9poca de lluvias.", call. = FALSE)
  bb <- as.numeric(sf::st_bbox(pol)); bb <- c(floor(bb[1:2] / 10) - 3, ceiling(bb[3:4] / 10) + 3) * 10
  # cells of 1 m for the edge, larger when the field is
  k <- c(10, 5, 2, 1)[findInterval(ha, c(0, 100, 400, 1600))]
  v <- terra::vect(sf::st_sf(geometry = sf::st_sfc(pol)))
  out <- list(); antes <- NULL
  dd <- sort(as.character(f)); saywa_avisa(paste0(length(dd), "|leer"))
  bandas <- saywa_en_paralelo(lapply(dd, function(d) list(d = d, it = Filter(function(i) substr(i$properties$datetime, 1, 10) == d, items))),
                              saywa_ndvi_dia, bb = bb, epsg = epsg)
  for(j in seq_along(dd)) {
    d <- dd[j]; if(!inherits(bandas[[j]], "PackedSpatRaster")) next
    r <- terra::unwrap(bandas[[j]])
    if(k > 1) r <- terra::disagg(r, k, method = "bilinear")
    r <- terra::mask(r, v)
    m <- terra::global(r, "mean", na.rm = TRUE)[1, 1]
    if(!is.finite(m)) next
    out[[length(out) + 1]] <- list(
      fecha = d, media = round(m, 3), cambio = if(is.null(antes)) NA_real_ else round(round(m, 2) - round(antes$m, 2), 2),
      ndvi = saywa_color_png(r, c("#8c5a3c", "#b8860b", "#e6c800", "#f2e600", "#a8d000", "#4ca600", "#1e6e00"), c(0, 1)),
      dif = if(is.null(antes)) NULL else saywa_color_png(r - antes$r, c("#b2182b", "#f4a582", "#f7f7f7", "#92c5de", "#2166ac"), c(-0.3, 0.3)))
    antes <- list(r = r, m = m)
  }
  if(!length(out)) stop("No se pudieron leer las im\u00e1genes de Sentinel-2. Prueba otra vez en unos minutos.", call. = FALSE)
  attr(out, "desde") <- desde
  out
}

# NDVI of one date, packed to come back from another process
saywa_ndvi_dia <- function(x, bb, epsg) {
  z <- tryCatch(saywa_s2_l2a(bb, epsg, "ndvi", fecha = x$d, it = x$it), error = function(e) NULL)
  if(is.null(z)) NULL else terra::wrap(z$r)
}

# picture of a raster with fixed colours, ready for the map: data URI and corners
saywa_color_png <- function(r, colores, lim, max_px = 1200) {
  saywa_need("png")
  f <- ceiling(max(dim(r)[1:2]) / max_px)
  if(f > 1) r <- terra::aggregate(r, f, "mean", na.rm = TRUE)
  r <- terra::project(r, "EPSG:3857", method = "near")
  v <- terra::as.matrix(r, wide = TRUE)
  s <- pmin(pmax((v - lim[1]) / diff(lim), 0), 1); s0 <- s; s0[is.na(s0)] <- 0
  m <- array(c(grDevices::colorRamp(colores)(s0) / 255, !is.na(v)), c(dim(v), 4))
  e <- terra::ext(r)
  esq <- sf::st_coordinates(sf::st_transform(sf::st_sfc(
    sf::st_point(c(e[1], e[4])), sf::st_point(c(e[2], e[4])), sf::st_point(c(e[2], e[3])), sf::st_point(c(e[1], e[3])), crs = 3857), 4326))
  list(url = paste0("data:image/png;base64,", jsonlite::base64_enc(png::writePNG(m))),
       esquinas = unname(lapply(1:4, function(i) as.numeric(esq[i, 1:2]))))
}
