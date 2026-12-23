# The latest Sentinel-2 image with the field itself free of clouds --------------------
#
# The cloud cover of a scene is the one of its 110 x 110 km. A scene with 60 % can
# be clear over the field, and one with 5 % can have its only cloud there. ESA
# classifies each pixel (SCL: cloud, shadow, cirrus...), and Earth Search (Element
# 84, open, no key) serves that map in the cloud, so only the pixels of the field
# are read.

saywa_stac_buscar <- function(cuerpo) {
  h <- curl::new_handle(timeout = 30, connecttimeout = 10, useragent = "saywa R package (github.com/bryanchavez03/saywa)")
  curl::handle_setheaders(h, "Content-Type" = "application/json")
  curl::handle_setopt(h, copypostfields = as.character(jsonlite::toJSON(cuerpo, auto_unbox = TRUE)))
  r <- curl::curl_fetch_memory("https://earth-search.aws.element84.com/v1/search", handle = h)
  if(r$status_code != 200) stop("Earth Search respondi\u00f3 ", r$status_code, call. = FALSE)
  jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE)$features
}

# share of the field (0 to 1) under cloud, shadow or cirrus in one scene; NA if the
# scene does not cover it whole
saywa_scl_nubes <- function(href, pol, borde = 20) {
  r <- terra::rast(if(grepl("^https?://", href)) paste0("/vsicurl/", href) else href)
  p <- terra::vect(sf::st_buffer(sf::st_transform(pol, terra::crs(r)), borde))
  e <- terra::ext(p); m <- terra::ext(r)
  if(e[1] < m[1] || e[2] > m[2] || e[3] < m[3] || e[4] > m[4]) return(NA_real_)
  v <- terra::extract(terra::crop(r, e + 40), p, touches = TRUE, ID = FALSE)[, 1]
  # 0 no data, 1 saturated, 3 shadow of a cloud, 7 not classified (thin cloud and
  # haze end up here), 8 and 9 cloud, 10 cirrus
  if(!length(v) || mean(is.na(v) | v == 0) > 0.02) return(NA_real_)
  mean(v %in% c(1, 3, 7, 8, 9, 10))
}

# blue reflectance of the pixels that the ESA calls vegetation. Leaves are dark in
# blue (0.02 to 0.05): much more is haze that the classification did not see. NA
# if there is hardly any vegetation (bare soil and sand are bright on their own)
saywa_s2_azul <- function(scl, azul, pol, resta = 0) {
  if(is.null(azul) || !nzchar(azul)) return(NA_real_)
  web <- function(h) terra::rast(if(grepl("^https?://", h)) paste0("/vsicurl/", h) else h)
  r <- web(scl); p <- terra::vect(sf::st_transform(pol, terra::crs(r)))
  k <- terra::extract(terra::crop(r, terra::ext(p) + 60), p, xy = TRUE, touches = TRUE, ID = FALSE)
  veg <- k[k[[1]] %in% 4, c("x", "y"), drop = FALSE]
  if(nrow(veg) < 0.3 * nrow(k)) return(NA_real_)
  b <- terra::extract(terra::crop(web(azul), terra::ext(p) + 60), as.matrix(veg))[, 1]
  b <- b[is.finite(b) & b > 0]
  if(!length(b)) return(NA_real_)
  stats::median((b - resta) / 10000)
}

# scenes of the Esri service over the field, latest first: id, date and clouds
saywa_s2_lista <- function(pol, n = 80) {
  bb <- sf::st_bbox(sf::st_transform(pol, 3857))
  env <- jsonlite::toJSON(list(xmin = bb[["xmin"]], ymin = bb[["ymin"]], xmax = bb[["xmax"]], ymax = bb[["ymax"]],
                               spatialReference = list(wkid = 3857)), auto_unbox = TRUE)
  enc <- function(x) utils::URLencode(x, reserved = TRUE)
  q <- paste0("https://sentinel.arcgis.com/arcgis/rest/services/Sentinel2/ImageServer/query?where=", enc("cloudcover <= 1"),
              "&geometry=", enc(env), "&geometryType=esriGeometryEnvelope&spatialRel=esriSpatialRelIntersects&inSR=3857",
              "&outFields=objectid,acquisitiondate,cloudcover&orderByFields=", enc("acquisitiondate DESC"),
              "&returnGeometry=false&resultRecordCount=", n, "&f=json")
  h <- curl::new_handle(timeout = 30, connecttimeout = 10, useragent = "saywa R package (github.com/bryanchavez03/saywa)")
  r <- curl::curl_fetch_memory(q, handle = h)
  if(r$status_code != 200) stop("HTTP ", r$status_code)
  a <- jsonlite::fromJSON(rawToChar(r$content))$features$attributes
  if(!NROW(a)) return(NULL)
  data.frame(id = a$objectid, fecha = as.Date(as.POSIXct(a$acquisitiondate / 1000, origin = "1970-01-01", tz = "UTC")),
             nubes = a$cloudcover)
}

#' Fechas de Sentinel-2 con el terreno despejado
#'
#' Busca, de la mas reciente hacia atras, la imagen de Sentinel-2 en la que
#' *tu terreno* no tiene nubes, sombras de nube ni cirros, aunque el resto de la
#' escena este nublada. Usa la clasificacion por pixel de la ESA (SCL, 20 m) del
#' catalogo abierto Earth Search.
#'
#' La clasificacion no ve toda la neblina, que baja el NDVI. Por eso tampoco se
#' aceptan los pixeles sin clasificar (clase 7) ni las fechas en que la vegetacion
#' sale demasiado clara en la banda azul (reflectancia mayor que `max_azul`; una
#' hoja sana refleja de 0.02 a 0.05).
#'
#' @param terreno `sf` con el terreno o las parcelas.
#' @param dias Cuantos dias hacia atras buscar.
#' @param max_nubes Parte del terreno que puede estar tapada (0 a 1).
#' @param todas `TRUE` revisa todas las fechas (hasta `max_revisar`) en vez de
#'   parar en la primera despejada.
#' @param max_revisar Escenas que se leen a lo mas.
#' @param segundos Tiempo maximo de busqueda.
#' @param max_azul Reflectancia azul de la vegetacion desde la que se considera
#'   que hay neblina.
#'
#' @return `data.frame` con `fecha`, `nubes_terreno` y `nubes_escena` (0 a 1),
#'   `azul` (reflectancia azul de la vegetacion; `NA` si no hizo falta leerla) y
#'   `despejada`, de la mas reciente a la mas antigua.
#' @references ESA, Sentinel-2 Level-2A, Scene Classification Map (SCL).
#' @export
#' @examples
#' \dontrun{
#' p <- saywa_parcela(data.frame(lon = c(-77.8716, -77.8709, -77.8710),
#'                               lat = c(-6.2315, -6.2315, -6.2321)))
#' saywa_s2_fechas(p$poligono)
#' }
saywa_s2_fechas <- function(terreno, dias = 180, max_nubes = 0.02, todas = FALSE, max_revisar = 40, segundos = 75,
                            max_azul = 0.08) {
  saywa_s2_revisar(terreno, dias, max_nubes, todas, max_revisar, segundos, max_azul)
}

# the search itself, from the latest date back. `hasta`: stops with that many clear
# dates; `separa`: days between them (dates of the same week say the same); `max_escena`:
# scenes with more clouds than this are not even opened. The attribute "desde" is the
# oldest date that was looked at: with it nobody says "no more dates" without having looked
saywa_s2_revisar <- function(terreno, dias, max_nubes, todas, max_revisar, segundos, max_azul, hasta = Inf, max_escena = 1, separa = 0) {
  for(p in c("curl", "jsonlite", "terra")) saywa_need(p)
  if(!inherits(terreno, c("sf", "sfc")) || is.na(sf::st_crs(terreno))) stop("El terreno debe tener coordenadas.", call. = FALSE)
  pol <- sf::st_convex_hull(sf::st_union(sf::st_geometry(terreno)))
  bb <- as.numeric(sf::st_bbox(sf::st_transform(pol, 4326)))
  hoy <- Sys.Date()
  out <- data.frame(fecha = as.Date(character(0)), nubes_terreno = numeric(0), nubes_escena = numeric(0),
                    azul = numeric(0), despejada = logical(0))
  gdal <- saywa_gdal_web(); on.exit(gdal(), add = TRUE)
  t0 <- Sys.time(); leidas <- 0; fallas <- 0; desde <- hoy + 1; sigue <- TRUE
  # the catalogue gives 100 scenes at a time: a long search goes in pieces
  tramos <- if(dias <= 200) list(c(0, dias)) else lapply(seq(0, dias - 1, by = 100), function(a) c(a, min(dias, a + 100)))
  for(tr in tramos) {
    if(!sigue) break
    q <- list(collections = I("sentinel-2-l2a"), bbox = bb, limit = 100,
              datetime = paste0(hoy - tr[2], "T00:00:00Z/", hoy + 1 - tr[1], "T23:59:59Z"),
              sortby = list(list(field = "properties.datetime", direction = "desc")))
    if(max_escena < 1) q$query <- list("eo:cloud_cover" = list(lte = 100 * max_escena))
    it <- saywa_stac_buscar(q)
    if(!length(it)) { desde <- hoy - tr[2]; next }
    x <- data.frame(fecha = as.Date(substr(vapply(it, function(i) i$properties$datetime, ""), 1, 10)),
                    nubes = vapply(it, function(i) { v <- i$properties[["eo:cloud_cover"]]; if(is.null(v)) NA_real_ else v / 100 }, numeric(1)),
                    href = vapply(it, function(i) { v <- i$assets$scl$href; if(is.null(v)) "" else v }, ""),
                    blue = vapply(it, function(i) { v <- i$assets$blue$href; if(is.null(v)) "" else v }, ""),
                    resta = vapply(it, function(i) saywa_s2_resta(i$properties), numeric(1)))
    x <- x[nzchar(x$href) & (is.na(x$nubes) | x$nubes <= max_escena), ]
    x <- x[order(-as.numeric(x$fecha), x$nubes), ]
    for(i in seq_len(nrow(x))) {
      if(leidas >= max_revisar || as.numeric(difftime(Sys.time(), t0, units = "secs")) > segundos) { sigue <- FALSE; break }
      # the same day comes in more than one tile: one that covers the field is enough
      if(x$fecha[i] %in% out$fecha) next
      if(any(abs(as.numeric(out$fecha[out$despejada] - x$fecha[i])) < separa)) next
      leidas <- leidas + 1; desde <- min(desde, x$fecha[i])
      n <- tryCatch(suppressWarnings(saywa_scl_nubes(x$href[i], pol)), error = function(e) { fallas <<- fallas + 1; NA_real_ })
      if(fallas >= 4 && !nrow(out)) stop("No se pudo leer el mapa de nubes de Sentinel-2.", call. = FALSE)
      if(is.na(n)) next
      az <- if(n <= max_nubes) tryCatch(suppressWarnings(saywa_s2_azul(x$href[i], x$blue[i], pol, x$resta[i])), error = function(e) NA_real_) else NA_real_
      limpia <- n <= max_nubes && !isTRUE(az > max_azul)
      out <- rbind(out, data.frame(fecha = x$fecha[i], nubes_terreno = round(n, 3), nubes_escena = x$nubes[i],
                                   azul = round(az, 3), despejada = limpia))
      if((!todas && limpia) || sum(out$despejada) >= hasta) { sigue <- FALSE; break }
    }
    if(sigue) desde <- hoy - tr[2]
  }
  attr(out, "desde") <- desde
  out
}

# the scene of the Esri service (where the index is computed) for the latest clear
# date: list(ids, fecha, nubes, nubes_terreno), or NULL
saywa_s2_despejada <- function(terreno, ...) {
  li <- saywa_s2_lista(sf::st_union(sf::st_geometry(terreno)))
  if(is.null(li)) return(NULL)
  # Earth Search can be a day ahead of Esri: dates that Esri lacks do not serve
  f <- saywa_s2_fechas(terreno, ..., todas = FALSE)
  k <- f[f$despejada, ]
  if(!nrow(k)) return(NULL)
  if(!k$fecha[1] %in% li$fecha) {
    f <- saywa_s2_fechas(terreno, ..., todas = TRUE, max_revisar = 25)
    k <- f[f$despejada & f$fecha %in% li$fecha, ]
    if(!nrow(k)) return(NULL)
  }
  z <- li[li$fecha == k$fecha[1], ]
  list(ids = z$id, fecha = k$fecha[1], nubes = z$nubes[1], nubes_terreno = k$nubes_terreno[1])
}

# Sentinel-2 Level-2A (reflectance of the ground) over a box --------------------------
#
# The Esri service gives Level-1C: what the satellite sees through the air. Haze
# lifts the red band, so its NDVI comes out low (0.44 where the corrected image
# gives 0.73, on a forest in Tingo Maria). The indices are computed with Level-2A
# from Earth Search, the same catalogue as the cloud map; only the pixels of the
# box are read.

# bands of each index and how it is computed, with reflectance from 0 to 1
saywa_s2_formula <- function(indice) {
  dn <- function(a, b) (a - b) / (a + b)
  switch(indice,
    ndvi  = list(b = c("nir", "red"), f = function(x) dn(x$nir, x$red)),
    ndre  = list(b = c("nir08", "rededge1"), f = function(x) dn(x$nir08, x$rededge1)),
    ndmi  = list(b = c("nir", "swir16"), f = function(x) dn(x$nir, x$swir16)),
    ndwi  = list(b = c("green", "nir"), f = function(x) dn(x$green, x$nir)),
    gndvi = list(b = c("nir", "green"), f = function(x) dn(x$nir, x$green)),
    savi  = list(b = c("nir", "red"), f = function(x) 1.5 * (x$nir - x$red) / (x$nir + x$red + 0.5)),
    evi   = list(b = c("nir", "red", "blue"),
                 f = function(x) 2.5 * (x$nir - x$red) / (x$nir + 6 * x$red - 7.5 * x$blue + 1)),
    NULL)
}

# what has to be taken from the numbers of the file: since processing baseline 04.00
# ESA adds 1000, and Earth Search takes it off in most of its files and says so
saywa_s2_resta <- function(p) {
  if(isTRUE(p[["earthsearch:boa_offset_applied"]])) return(0)
  b <- suppressWarnings(as.numeric(p[["s2:processing_baseline"]]))
  if(length(b) && is.finite(b) && b >= 4) 1000 else 0
}

# one file of the catalogue on the grid `g`; NULL if it does not touch it
saywa_s2_leer <- function(href, g, metodo = "near") {
  leer <- function() {
    r <- terra::rast(if(grepl("^https?://", href)) paste0("/vsicurl/", href) else href)
    e <- terra::ext(terra::project(terra::as.polygons(terra::ext(g), crs = terra::crs(g)), terra::crs(r))) + 60
    e <- terra::intersect(e, terra::ext(r))
    if(is.null(e) || !isTRUE(terra::xmax(e) > terra::xmin(e) && terra::ymax(e) > terra::ymin(e))) return(NULL)
    terra::project(terra::crop(r, e), g, method = metodo)
  }
  # a cut in the connection is common: once more before giving up
  tryCatch(leer(), error = function(e) { Sys.sleep(1); leer() })
}

saywa_s2_l2a <- function(bb, epsg, indice, fecha = NULL, nubes = 0.1, dias = 420, max_fechas = 4) {
  fo <- saywa_s2_formula(indice)
  if(is.null(fo)) stop("sin f\u00f3rmula")
  g <- terra::rast(xmin = bb[1], xmax = bb[3], ymin = bb[2], ymax = bb[4], resolution = 10, crs = paste0("EPSG:", epsg))
  caja <- sf::st_as_sfc(sf::st_bbox(c(xmin = bb[1], ymin = bb[2], xmax = bb[3], ymax = bb[4]), crs = sf::st_crs(epsg)))
  ll <- as.numeric(sf::st_bbox(sf::st_transform(caja, 4326)))
  hoy <- Sys.Date()
  q <- list(collections = I("sentinel-2-l2a"), bbox = ll, limit = 60,
            datetime = if(is.null(fecha)) paste0(hoy - dias, "T00:00:00Z/", hoy + 1, "T23:59:59Z") else
              paste0(fecha, "T00:00:00Z/", fecha, "T23:59:59Z"),
            sortby = list(list(field = "properties.datetime", direction = "desc")))
  if(is.null(fecha)) q$query <- list("eo:cloud_cover" = list(lt = 100 * nubes))
  it <- saywa_stac_buscar(q)
  it <- Filter(function(i) all(vapply(fo$b, function(k) length(i$assets[[k]]$href) == 1, logical(1))), it)
  if(!length(it)) return(NULL)
  dia <- substr(vapply(it, function(i) i$properties$datetime, ""), 1, 10)
  gdal <- saywa_gdal_web(); on.exit(gdal(), add = TRUE)
  mejor <- NULL
  for(d in utils::head(unique(dia), max_fechas)) {
    r <- NULL; usa <- list()
    for(i in it[dia == d]) {
      bandas <- lapply(fo$b, function(k) saywa_s2_leer(i$assets[[k]]$href, g))
      if(any(vapply(bandas, is.null, logical(1)))) next
      resta <- saywa_s2_resta(i$properties)
      x <- lapply(bandas, function(v) {
        v <- terra::subst(v[[1]], 0, NA)                       # 0: no data
        terra::clamp((v - resta) / 10000, lower = 1e-4)
      })
      names(x) <- fo$b
      v <- fo$f(x)
      if(all(is.na(terra::values(v, mat = FALSE)))) next
      r <- if(is.null(r)) v else terra::cover(r, v)
      usa <- c(usa, list(i))
      if(mean(!is.na(terra::values(r, mat = FALSE))) > 0.98) break
    }
    if(is.null(r)) next
    lleno <- mean(!is.na(terra::values(r, mat = FALSE)))
    if(is.null(mejor) || lleno > mejor$lleno + 0.02) mejor <- list(r = r, lleno = lleno, fecha = as.Date(d), usa = usa)
    if(lleno > 0.98) break
  }
  if(is.null(mejor)) return(NULL)
  nb <- unlist(lapply(mejor$usa, function(i) i$properties[["eo:cloud_cover"]]))
  list(r = mejor$r, fecha = mejor$fecha, nubes = if(length(nb)) max(nb) / 100 else NA_real_,
       escena = vapply(mejor$usa, function(i) if(is.null(i$id)) "" else i$id, ""),
       color = unlist(lapply(mejor$usa, function(i) i$assets$visual$href)))
}

# waiting times of GDAL for files on the web; returns the function that undoes it
saywa_gdal_web <- function() {
  viejo <- Sys.getenv(c("GDAL_DISABLE_READDIR_ON_OPEN", "GDAL_HTTP_TIMEOUT", "GDAL_HTTP_CONNECTTIMEOUT"), unset = NA)
  Sys.setenv(GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR", GDAL_HTTP_TIMEOUT = "20", GDAL_HTTP_CONNECTTIMEOUT = "8")
  function() for(k in names(viejo)) if(is.na(viejo[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, as.list(viejo[k]))
}
