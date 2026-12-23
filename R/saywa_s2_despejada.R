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
  # 0 no data, 1 saturated, 3 shadow of a cloud, 8 and 9 cloud, 10 cirrus
  if(!length(v) || mean(is.na(v) | v == 0) > 0.02) return(NA_real_)
  mean(v %in% c(1, 3, 8, 9, 10))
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
#' @param terreno `sf` con el terreno o las parcelas.
#' @param dias Cuantos dias hacia atras buscar.
#' @param max_nubes Parte del terreno que puede estar tapada (0 a 1).
#' @param todas `TRUE` revisa todas las fechas (hasta `max_revisar`) en vez de
#'   parar en la primera despejada.
#' @param max_revisar Escenas que se leen a lo mas.
#' @param segundos Tiempo maximo de busqueda.
#'
#' @return `data.frame` con `fecha`, `nubes_terreno` y `nubes_escena` (0 a 1) y
#'   `despejada`, de la mas reciente a la mas antigua.
#' @references ESA, Sentinel-2 Level-2A, Scene Classification Map (SCL).
#' @export
#' @examples
#' \dontrun{
#' p <- saywa_parcela(data.frame(lon = c(-77.8716, -77.8709, -77.8710), lat = c(-6.2315, -6.2315, -6.2321)))
#' saywa_s2_fechas(p$poligono)
#' }
saywa_s2_fechas <- function(terreno, dias = 180, max_nubes = 0.02, todas = FALSE, max_revisar = 40, segundos = 75) {
  for(p in c("curl", "jsonlite", "terra")) saywa_need(p)
  if(!inherits(terreno, c("sf", "sfc")) || is.na(sf::st_crs(terreno))) stop("El terreno debe tener coordenadas.", call. = FALSE)
  pol <- sf::st_convex_hull(sf::st_union(sf::st_geometry(terreno)))
  bb <- as.numeric(sf::st_bbox(sf::st_transform(pol, 4326)))
  hoy <- Sys.Date()
  it <- saywa_stac_buscar(list(collections = I("sentinel-2-l2a"), bbox = bb, limit = 100,
                               datetime = paste0(hoy - dias, "T00:00:00Z/", hoy + 1, "T23:59:59Z"),
                               sortby = list(list(field = "properties.datetime", direction = "desc"))))
  vacio <- data.frame(fecha = as.Date(character(0)), nubes_terreno = numeric(0), nubes_escena = numeric(0), despejada = logical(0))
  if(!length(it)) return(vacio)
  x <- data.frame(fecha = as.Date(substr(vapply(it, function(i) i$properties$datetime, ""), 1, 10)),
                  nubes = vapply(it, function(i) { v <- i$properties[["eo:cloud_cover"]]; if(is.null(v)) NA_real_ else v / 100 }, numeric(1)),
                  href = vapply(it, function(i) { v <- i$assets$scl$href; if(is.null(v)) "" else v }, ""))
  x <- x[nzchar(x$href), ]
  x <- x[order(-as.numeric(x$fecha), x$nubes), ]
  viejo <- Sys.getenv(c("GDAL_DISABLE_READDIR_ON_OPEN", "GDAL_HTTP_TIMEOUT", "GDAL_HTTP_CONNECTTIMEOUT"), unset = NA)
  Sys.setenv(GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR", GDAL_HTTP_TIMEOUT = "15", GDAL_HTTP_CONNECTTIMEOUT = "8")
  on.exit(for(k in names(viejo)) if(is.na(viejo[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, as.list(viejo[k])), add = TRUE)
  t0 <- Sys.time(); out <- vacio; leidas <- 0; fallas <- 0
  for(i in seq_len(nrow(x))) {
    if(leidas >= max_revisar || as.numeric(difftime(Sys.time(), t0, units = "secs")) > segundos) break
    # the same day comes in more than one tile: one that covers the field is enough
    if(x$fecha[i] %in% out$fecha) next
    leidas <- leidas + 1
    n <- tryCatch(suppressWarnings(saywa_scl_nubes(x$href[i], pol)), error = function(e) { fallas <<- fallas + 1; NA_real_ })
    if(fallas >= 4 && !nrow(out)) stop("No se pudo leer el mapa de nubes de Sentinel-2.", call. = FALSE)
    if(is.na(n)) next
    out <- rbind(out, data.frame(fecha = x$fecha[i], nubes_terreno = n, nubes_escena = x$nubes[i], despejada = n <= max_nubes))
    if(!todas && n <= max_nubes) break
  }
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
