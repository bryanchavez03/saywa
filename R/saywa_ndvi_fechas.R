# NDVI of the field on its last clear dates, for the strip of dates of the map.
# The same path as the sheet (clear date, Level-2A, smooth cells cut to the field),
# so both give the same value. A list, oldest first, of: fecha, media, cambio (against
# the date before), "val" (the values as a picture, see saywa_valor_png: the page gives
# them their colours) and "pack" (the same values, packed, for the zones). The
# attributes "items" and "fechas" let another index be computed without a new search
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
  out <- saywa_fechas_indice(pol, as.character(f), items, "ndvi")
  attr(out, "desde") <- desde
  out
}

# an index of the field on dates already found. The dates whose image could not be
# downloaded are in the attribute "faltan"; with `bandas`, that attribute of an earlier
# answer, only those are downloaded
saywa_fechas_indice <- function(pol, fechas, items, indice = "ndvi", bandas = NULL) {
  pol <- sf::st_union(sf::st_geometry(pol)); epsg <- sf::st_crs(pol)$epsg
  ha <- sum(.carto_ha(pol))   # on the ellipsoid, as the plan and the panel of the field
  bb <- as.numeric(sf::st_bbox(pol)); bb <- c(floor(bb[1:2] / 10) - 3, ceiling(bb[3:4] / 10) + 3) * 10
  # cells of 1 m for the edge, larger when the field is
  k <- c(10, 5, 2, 1)[findInterval(ha, c(0, 100, 400, 1600))]
  v <- terra::vect(sf::st_sf(geometry = sf::st_sfc(pol)))
  out <- list(); antes <- NULL; todas <- NULL
  dd <- sort(fechas); saywa_avisa(paste0(length(dd), "|leer"))
  hay <- function() vapply(dd, function(d) inherits(bandas[[d]], "PackedSpatRaster"), logical(1))
  pide <- function(d) list(d = d, it = Filter(function(i) substr(i$properties$datetime, 1, 10) == d, items))
  f <- dd[!hay()]
  if(length(f)) bandas[f] <- saywa_en_paralelo(lapply(f, pide), saywa_ndvi_dia, bb = bb, epsg = epsg, indice = indice, segundos = 100)
  # on a slow connection several at once cut each other: what is left, one by one
  t0 <- Sys.time()
  for(d in dd[!hay()]) if(difftime(Sys.time(), t0, units = "secs") < 60) { z <- saywa_ndvi_dia(pide(d), bb = bb, epsg = epsg, indice = indice); if(!is.null(z)) bandas[[d]] <- z }
  faltan <- dd[!hay()]
  for(j in seq_along(dd)) {
    d <- dd[j]; if(d %in% faltan) next
    r <- terra::unwrap(bandas[[d]])
    p <- terra::mask(if(k > 1) terra::disagg(r, k, method = "near") else r, v)
    r <- terra::mask(saywa_afina(r, k), v)
    m <- terra::global(r, "mean", na.rm = TRUE)[1, 1]
    if(!is.finite(m)) next
    # the part of the field that the image has: hectares are only of what was seen
    if(is.null(todas)) todas <- terra::global(terra::mask(terra::init(r, 1), v), "notNA")[1, 1]
    cubre <- min(1, terra::global(r, "notNA")[1, 1] / todas); if(cubre > 0.98) cubre <- 1
    out[[length(out) + 1]] <- list(fecha = d, media = round(m, 3), cubre = round(cubre, 3),
      cambio = if(is.null(antes)) NA_real_ else round(round(m, 2) - round(antes, 2), 2),
      val = c(saywa_valor_png(r), list(pix = saywa_valor_png(p)$url)), pack = terra::wrap(r))
    antes <- m
  }
  if(!length(out)) stop("Hay fechas sin nubes, pero sus im\u00e1genes no se pudieron descargar: tu internet est\u00e1 lento o se cort\u00f3. Prueba otra vez.", call. = FALSE)
  attr(out, "ha") <- ha; attr(out, "items") <- items; attr(out, "fechas") <- dd; attr(out, "pol") <- pol
  attr(out, "faltan") <- faltan; attr(out, "bandas") <- bandas[hay()]
  out
}

# the index of one date, packed to come back from another process
saywa_ndvi_dia <- function(x, bb, epsg, indice = "ndvi") {
  z <- tryCatch(saywa_s2_l2a(bb, epsg, indice, fecha = x$d, it = x$it), error = function(e) NULL)
  if(is.null(z)) NULL else terra::wrap(z$r)
}

# the values of a raster (-1 to 1) as a picture for the map: 16 bits, the high ones in the
# red and the low ones in the green; transparent, no data. Data URI and corners
saywa_valor_png <- function(r, max_px = 1200) {
  saywa_need("png")
  f <- ceiling(max(dim(r)[1:2]) / max_px)
  if(f > 1) r <- terra::aggregate(r, f, "mean", na.rm = TRUE)
  r <- terra::project(r, "EPSG:3857", method = "near")
  v <- terra::as.matrix(r, wide = TRUE); ok <- is.finite(v)
  # 18 bits, 6 in each colour, in the middle of its step of 4: Brave changes by one some
  # of the pixels a page reads (against tracking), and that drew loose dots
  n <- round((pmin(pmax(v, -1), 1) + 1) / 2 * 262143); n[!ok] <- 0
  k <- function(x) (4 * x + 2) / 255
  m <- array(c(k(n %/% 4096), k(n %/% 64 %% 64), k(n %% 64), ok * 1), c(dim(v), 4))
  e <- terra::ext(r)
  esq <- sf::st_coordinates(sf::st_transform(sf::st_sfc(
    sf::st_point(c(e[1], e[4])), sf::st_point(c(e[2], e[4])), sf::st_point(c(e[2], e[3])), sf::st_point(c(e[1], e[3])), crs = 3857), 4326))
  list(url = paste0("data:image/png;base64,", jsonlite::base64_enc(png::writePNG(m))),
       esquinas = unname(lapply(1:4, function(i) as.numeric(esq[i, 1:2]))))
}

# the cells of 10 m made finer, `k` times: cubic, that passes through the value of each
# cell and draws no diamonds between them, as bilinear does
saywa_afina <- function(r, k) {
  if(k < 2) return(r)
  b <- terra::disagg(r, k, method = "bilinear")
  x <- terra::resample(r, b, method = "cubic")
  lim <- terra::minmax(r)
  x <- terra::cover(terra::clamp(x, lim[1], lim[2]), b)
  names(x) <- names(r); x
}

# red, yellow, green: how farm maps show an index inside one field
saywa_rampa_lote <- function(id, clases = NULL) {
  if(id %in% c("ndmi", "ndwi") && !is.null(clases)) return(clases$color)
  c("#a50026", "#d73027", "#f46d43", "#fdae61", "#fee08b", "#d9ef8b", "#a6d96a", "#66bd63", "#1a9850", "#006837")
}

# one date of saywa_ndvi_fechas() or saywa_fechas_indice() as saywa_ndvi() would give it,
# for the sheet: `x` the result with that date, `items` the images of all of them
saywa_fecha_hecha <- function(x, fecha, items) {
  k <- Filter(function(z) identical(as.character(z$fecha), as.character(fecha)), x)
  if(length(k) != 1) return(NULL)
  it <- Filter(function(i) substr(i$properties$datetime, 1, 10) == as.character(fecha), items)
  nb <- unlist(lapply(it, function(i) i$properties[["eo:cloud_cover"]]))
  # "pix": the cells of the satellite as they are
  list(ndvi = k[[1]]$pack, pix = attr(x, "bandas")[[as.character(fecha)]], fecha = as.Date(fecha), nubes = if(length(nb)) max(nb) / 100 else NA_real_, nubes_terreno = NA_real_,
       escena = vapply(it, function(i) if(is.null(i$id)) "" else i$id, ""), color = unlist(lapply(it, function(i) i$assets$visual$href)), nivel = "L2A")
}

# zones of the field on one date: low and high are the cells more than `paso` below or
# above the median of the field itself. An even field gives one zone, and that is the
# answer. sf in degrees with zona, ha and a point inside the largest piece of each
saywa_zonas <- function(r, paso = 0.05) {
  if(inherits(r, "PackedSpatRaster")) r <- terra::unwrap(r)
  me <- stats::median(terra::values(r, mat = FALSE), na.rm = TRUE)
  z <- terra::ifel(r < me - paso, 1, terra::ifel(r > me + paso, 3, 2))
  names(z) <- "k"
  p <- sf::st_make_valid(sf::st_as_sf(terra::as.polygons(z)))
  names(p)[1] <- "k"
  p$zona <- c("Zona baja", "Zona media", "Zona alta")[p$k]
  p$ha <- round(.carto_ha(p), 3)
  pt <- do.call(c, lapply(seq_len(nrow(p)), function(i) {
    u <- suppressWarnings(sf::st_cast(sf::st_sfc(sf::st_geometry(p)[[i]], crs = sf::st_crs(p)), "POLYGON"))
    suppressWarnings(sf::st_point_on_surface(u[which.max(sf::st_area(u))]))
  }))
  list(zonas = sf::st_transform(p[c("zona", "ha")], 4326), puntos = sf::st_transform(pt, 4326), mediana = me)
}

saywa_zonas_kml <- function(z, archivo, fecha = "", sigla = "NDVI") {
  g <- c(sf::st_geometry(z$zonas), z$puntos)
  n <- z$zonas$zona
  x <- sf::st_sf(Name = c(n, paste("Muestreo", tolower(n))),
                 Description = c(sprintf("%.2f ha. %s del %s; mediana del lote %.2f", z$zonas$ha, sigla, fecha, z$mediana),
                                 rep("Punto de referencia: junta submuestras de toda la zona, no solo de aqui", length(n))), geometry = g)
  sf::st_write(x, archivo, driver = "KML", quiet = TRUE, delete_dsn = file.exists(archivo))
  invisible(archivo)
}
