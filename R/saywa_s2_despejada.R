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
  # the band at 20 m, the size of the map of clouds: a quarter of the download
  medio <- function(h) tryCatch(suppressWarnings(terra::rast(if(grepl("^https?://", h)) paste0("/vsicurl/", h) else h, opts = "OVERVIEW_LEVEL=0")),
                                error = function(e) web(h))
  r <- web(scl); p <- terra::vect(sf::st_transform(pol, terra::crs(r)))
  k <- terra::extract(terra::crop(r, terra::ext(p) + 60), p, xy = TRUE, touches = TRUE, ID = FALSE)
  veg <- k[k[[1]] %in% 4, c("x", "y"), drop = FALSE]
  if(nrow(veg) < 0.3 * nrow(k)) return(NA_real_)
  b <- terra::extract(terra::crop(medio(azul), terra::ext(p) + 60), as.matrix(veg))[, 1]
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
  x <- saywa_s2_revisar(terreno, dias, max_nubes, todas, max_revisar, segundos, max_azul)
  attr(x, "items") <- NULL
  x
}

# share of the field under cloud in one scene, and blue of its vegetation; -1 if the file
# could not be read
saywa_s2_mira <- function(x, pol) {
  gdal <- saywa_gdal_web(); on.exit(gdal(), add = TRUE)
  tryCatch(suppressWarnings(saywa_scl_nubes(x$href, pol)), error = function(e) -1)
}
saywa_s2_mira_azul <- function(x, pol) {
  gdal <- saywa_gdal_web(); on.exit(gdal(), add = TRUE)
  tryCatch(suppressWarnings(saywa_s2_azul(x$href, x$blue, pol, x$resta)), error = function(e) NA_real_)
}
# how the search goes, for whoever waits for it (the app reads that file)
saywa_avisa <- function(texto) {
  f <- getOption("saywa.avisa")
  if(is.character(f) && length(f) == 1) try(writeLines(enc2utf8(texto), f, useBytes = TRUE), silent = TRUE)
  invisible()
}

# Reading a scene is nearly all waiting for the network, so several are read at the
# same time, each in its own R process. options(saywa.hilos = n) sets how many (the
# app does); without it, or without 'mirai', one after the other in this process
saywa_hilos <- function() {
  n <- suppressWarnings(as.integer(getOption("saywa.hilos", 1L)))
  if(length(n) != 1 || is.na(n) || n < 2 || !requireNamespace("mirai", quietly = TRUE)) return(1L)
  # a package opened with load_all() is not the installed one the processes would load
  if(exists(".__DEVTOOLS__", envir = topenv(), inherits = FALSE)) return(1L)
  min(n, 8L)
}
# the processes, started and with their packages loaded, before they are needed
saywa_calienta <- function() {
  n <- saywa_hilos()
  if(n > 1) saywa_en_paralelo(as.list(seq_len(n)), function(i) { loadNamespace("sf"); loadNamespace("terra"); Sys.sleep(0.5); TRUE })
  invisible(n)
}
saywa_en_paralelo <- function(xs, fun, ..., segundos = 60) {
  n <- saywa_hilos()
  uno <- function() lapply(xs, fun, ...)
  mas <- list(...)
  if(n < 2 || length(xs) < 2) return(uno())
  hechos <- tryCatch({
    if(!isTRUE(getOption("saywa.hilos_listos"))) {
      # they load the packages from the same folders as this process
      viejo <- Sys.getenv("R_LIBS", unset = NA); Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
      on.exit(if(is.na(viejo)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = viejo), add = TRUE)
      mirai::daemons(n, .compute = "saywa_s2"); options(saywa.hilos_listos = TRUE)
    }
    m <- lapply(xs, function(x) mirai::mirai(do.call(fun, c(list(x), mas)), fun = fun, x = x, mas = mas, .timeout = segundos * 1000, .compute = "saywa_s2"))
    lapply(m, function(k) mirai::call_mirai(k)$data)
  }, error = function(e) NULL)
  # the processes could not work at all: this one does it
  if(is.null(hechos) || all(vapply(hechos, inherits, logical(1), "errorValue"))) return(uno())
  hechos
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
  t0 <- Sys.time(); leidas <- 0; fallas <- 0; desde <- hoy + 1; sigue <- TRUE; items <- list()
  # the catalogue gives 100 scenes at a time: a long search goes in pieces
  tramos <- if(dias <= 200) list(c(0, dias)) else lapply(seq(0, dias - 1, by = 100), function(a) c(a, min(dias, a + 100)))
  for(tr in tramos) {
    if(!sigue) break
    q <- list(collections = I("sentinel-2-l2a"), bbox = bb, limit = 100,
              datetime = paste0(hoy - tr[2], "T00:00:00Z/", hoy + 1 - tr[1], "T23:59:59Z"),
              sortby = list(list(field = "properties.datetime", direction = "desc")))
    if(max_escena < 1) q$query <- list("eo:cloud_cover" = list(lte = 100 * max_escena))
    it <- saywa_stac_buscar(q); items <- c(items, it)
    if(!length(it)) { desde <- hoy - tr[2]; next }
    x <- data.frame(fecha = as.Date(substr(vapply(it, function(i) i$properties$datetime, ""), 1, 10)),
                    nubes = vapply(it, function(i) { v <- i$properties[["eo:cloud_cover"]]; if(is.null(v)) NA_real_ else v / 100 }, numeric(1)),
                    href = vapply(it, function(i) { v <- i$assets$scl$href; if(is.null(v)) "" else v }, ""),
                    blue = vapply(it, function(i) { v <- i$assets$blue$href; if(is.null(v)) "" else v }, ""),
                    resta = vapply(it, function(i) saywa_s2_resta(i$properties), numeric(1)))
    x <- x[nzchar(x$href) & (is.na(x$nubes) | x$nubes <= max_escena), ]
    x <- x[order(-as.numeric(x$fecha), x$nubes), ]
    pend <- seq_len(nrow(x)); k <- saywa_hilos()
    # the same day comes in more than one tile: one that covers the field is enough
    sobra <- function(d) d %in% out$fecha | vapply(d, function(z) any(abs(as.numeric(out$fecha[out$despejada] - z)) < separa), logical(1))
    fila <- function(i) as.list(x[i, c("href", "blue", "resta")])
    while(sigue) {
      pend <- pend[!sobra(x$fecha[pend])]
      if(!length(pend)) break
      if(leidas >= max_revisar || as.numeric(difftime(Sys.time(), t0, units = "secs")) > segundos) { sigue <- FALSE; break }
      saywa_avisa(sprintf("%d|%s", sum(out$despejada), format(x$fecha[pend[1]], "%d/%m/%Y")))
      # the map of clouds of the next dates, several at a time
      van <- utils::head(pend[!duplicated(x$fecha[pend])], if(k > 1) 2 * k else 1); pend <- setdiff(pend, van)
      leidas <- leidas + length(van)
      n <- vapply(saywa_en_paralelo(lapply(van, fila), saywa_s2_mira, pol = pol), function(z) if(is.numeric(z) && length(z) == 1) as.numeric(z) else -1, numeric(1))
      fallas <- fallas + sum(n %in% -1)
      if(fallas >= 4 && !nrow(out) && !any(n >= 0, na.rm = TRUE)) stop("No se pudo leer el mapa de nubes de Sentinel-2.", call. = FALSE)
      ok <- !is.na(n) & n >= 0; mira <- van[ok]; n <- n[ok]
      nuevo <- function(i, n, az, limpia) data.frame(fecha = x$fecha[i], nubes_terreno = round(n, 3), nubes_escena = x$nubes[i], azul = round(az, 3), despejada = limpia)
      if(any(n > max_nubes)) out <- rbind(out, nuevo(mira[n > max_nubes], n[n > max_nubes], NA_real_, FALSE))
      # haze is looked for only in the dates that will be used: that band is a large download
      cand <- mira[n <= max_nubes]; nc <- n[n <= max_nubes]
      repeat {
        s <- !sobra(x$fecha[cand]); cand <- cand[s]; nc <- nc[s]
        if(!length(cand) || (!todas && any(out$despejada)) || sum(out$despejada) >= hasta) break
        lid <- 1
        if(todas) for(q in seq_along(cand)[-1]) if(as.numeric(x$fecha[cand[lid[length(lid)]]] - x$fecha[cand[q]]) >= separa) lid <- c(lid, q)
        lid <- utils::head(lid, max(1, min(hasta - sum(out$despejada), length(lid))))
        az <- vapply(saywa_en_paralelo(lapply(cand[lid], fila), saywa_s2_mira_azul, pol = pol), function(z) if(is.numeric(z) && length(z) == 1) as.numeric(z) else NA_real_, numeric(1))
        out <- rbind(out, nuevo(cand[lid], nc[lid], az, !(az > max_azul) %in% TRUE))
        cand <- cand[-lid]; nc <- nc[-lid]
      }
      out <- out[order(-as.numeric(out$fecha)), ]; rownames(out) <- NULL
      desde <- min(desde, x$fecha[van])
      if((!todas && any(out$despejada)) || sum(out$despejada) >= hasta) {
        # what is older than the last one needed was read ahead: it is not part of the answer
        out <- out[seq_len(which(out$despejada)[if(todas) hasta else 1]), ]; desde <- min(out$fecha); sigue <- FALSE
      }
    }
    if(sigue) desde <- hoy - tr[2]
  }
  attr(out, "desde") <- desde
  # the scenes of the clear dates: who wants their bands need not ask the catalogue again
  attr(out, "items") <- Filter(function(i) substr(i$properties$datetime, 1, 10) %in% as.character(out$fecha[out$despejada]), items)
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
    r <- terra::crop(r, e)
    # a band of 20 m on a grid of 10 m: smooth, not in steps (0 is no data, not a value).
    # A scene of the UTM zone beside this one: its cells do not fall on ours, and the
    # nearest of them is up to 7 m away
    otra <- !isTRUE(sf::st_crs(terra::crs(r)) == sf::st_crs(terra::crs(g)))
    if(metodo == "near" && (otra || terra::res(r)[1] > 1.5 * terra::res(g)[1])) return(terra::project(terra::subst(r[[1]], 0, NA), g, method = "bilinear"))
    terra::project(r, g, method = metodo)
  }
  # a cut in the connection is common: twice more before giving up. What GDAL says of the
  # cut is not for the user when the next try reads it
  callado <- function() withCallingHandlers(leer(), warning = function(w) if(grepl("GDAL|vsicurl|TIFF", conditionMessage(w))) invokeRestart("muffleWarning"))
  tryCatch(callado(), error = function(e) { Sys.sleep(1); tryCatch(callado(), error = function(e) { Sys.sleep(3); callado() }) })
}

saywa_s2_l2a <- function(bb, epsg, indice, fecha = NULL, nubes = 0.1, dias = 420, max_fechas = 4, it = NULL) {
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
  if(is.null(it)) it <- saywa_stac_buscar(q)
  it <- Filter(function(i) all(vapply(fo$b, function(k) length(i$assets[[k]]$href) == 1, logical(1))), it)
  if(!length(it)) return(NULL)
  dia <- substr(vapply(it, function(i) i$properties$datetime, ""), 1, 10)
  gdal <- saywa_gdal_web(); on.exit(gdal(), add = TRUE)
  mejor <- NULL
  for(d in utils::head(unique(dia), max_fechas)) {
    r <- NULL; usa <- list()
    # first the scenes of the same UTM zone, whose cells are used as they are
    del <- it[dia == d]; zona <- vapply(del, function(i) if(is.null(i$id)) "" else sub("^[^_]*_([0-9]{1,2})[A-Z]{3}_.*$", "\\1", i$id), "")
    for(i in del[order(!suppressWarnings(as.numeric(zona)) %in% (epsg %% 100))]) {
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
  viejo <- Sys.getenv(c("GDAL_HTTP_LOW_SPEED_TIME", "GDAL_HTTP_LOW_SPEED_LIMIT", "GDAL_HTTP_MAX_RETRY", "GDAL_HTTP_RETRY_DELAY",
                        "GDAL_DISABLE_READDIR_ON_OPEN", "GDAL_HTTP_TIMEOUT", "GDAL_HTTP_CONNECTTIMEOUT", "GDAL_INGESTED_BYTES_AT_OPEN"), unset = NA)
  # the whole header of the file in one request
  Sys.setenv(GDAL_INGESTED_BYTES_AT_OPEN = "32768", GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR", GDAL_HTTP_TIMEOUT = "60", GDAL_HTTP_CONNECTTIMEOUT = "8",
             # a slow connection is waited for; one that stops (under 1 KB/s for 15 s) is not
             GDAL_HTTP_LOW_SPEED_TIME = "15", GDAL_HTTP_LOW_SPEED_LIMIT = "1000", GDAL_HTTP_MAX_RETRY = "2", GDAL_HTTP_RETRY_DELAY = "1")
  function() for(k in names(viejo)) if(is.na(viejo[[k]])) Sys.unsetenv(k) else do.call(Sys.setenv, as.list(viejo[k]))
}

# Index of a whole district without clouds --------------------------------------------
#
# One scene of a district nearly always has some cloud, and a cloud has an NDVI near 0:
# on the map it looked like land without plants. Here each cell takes the latest date in
# which the ESA sees ground, water or leaves there (SCL 4, 5 and 6), away from the edge
# of the clouds and without haze. Level-2A. NULL if it cannot be done
saywa_s2_compuesta <- function(extent, area, indice, lado = 1100, dias = 365, max_fechas = 14, segundos = 75, it = NULL) {
  fo <- saywa_s2_formula(indice); if(is.null(fo)) return(NULL)
  t0 <- Sys.time(); bb <- sf::st_bbox(extent); epsg <- sf::st_crs(extent)$epsg
  dx <- bb[["xmax"]] - bb[["xmin"]]; dy <- bb[["ymax"]] - bb[["ymin"]]
  res <- max(20, max(dx, dy) / lado)
  g <- terra::rast(terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]]), crs = paste0("EPSG:", epsg),
                   ncols = max(20, round(dx / res)), nrows = max(20, round(dy / res)))
  dentro <- terra::rasterize(terra::vect(sf::st_sf(geometry = sf::st_union(sf::st_geometry(area)))), g)
  total <- terra::global(dentro, "notNA")[1, 1]; if(!isTRUE(total > 0)) return(NULL)
  if(is.null(it)) {
    hoy <- Sys.Date(); ll <- as.numeric(sf::st_bbox(sf::st_transform(sf::st_as_sfc(sf::st_bbox(area)), 4326)))
    it <- saywa_stac_buscar(list(collections = I("sentinel-2-l2a"), bbox = ll, limit = 100, datetime = paste0(hoy - dias, "T00:00:00Z/", hoy + 1, "T23:59:59Z"),
                                 query = list("eo:cloud_cover" = list(lt = 60)), sortby = list(list(field = "properties.datetime", direction = "desc"))))
  }
  # the blue band tells the haze
  bandas <- unique(c(fo$b, "blue"))
  it <- Filter(function(i) all(vapply(c("scl", bandas), function(k) length(i$assets[[k]]$href) == 1, logical(1))), it)
  if(!length(it)) return(NULL)
  gdal <- saywa_gdal_web(); on.exit(gdal(), add = TRUE)
  web <- function(h) if(grepl("^https?://", h)) paste0("/vsicurl/", h) else h
  leer <- function(h, metodo, medio) tryCatch(suppressWarnings({
    r <- if(medio) tryCatch(terra::rast(web(h), opts = "OVERVIEW_LEVEL=0"), error = function(e) terra::rast(web(h))) else terra::rast(web(h))
    e <- terra::ext(terra::project(terra::as.polygons(terra::ext(g), crs = terra::crs(g)), terra::crs(r))) + 100
    e <- terra::intersect(e, terra::ext(r)); if(is.null(e)) return(NULL)
    terra::project(terra::subst(terra::crop(r[[1]], e), 0, NA), g, method = metodo)
  }), error = function(e) NULL)
  dia <- substr(vapply(it, function(i) i$properties$datetime, ""), 1, 10)
  out <- NULL; usadas <- character(0); falta <- dentro
  for(d in utils::head(unique(dia), max_fechas)) {
    for(i in it[dia == d]) {
      if(as.numeric(difftime(Sys.time(), t0, units = "secs")) > segundos) break
      s <- leer(i$assets$scl$href, "near", FALSE); if(is.null(s)) next
      # 100 m around what the ESA calls cloud or shadow are left out too: its edge is thin cloud
      tapa <- terra::classify(s, cbind(c(1, 3, 7, 8, 9, 10), 1), others = NA)
      n <- 2 * ceiling(100 / res) + 1
      if(isTRUE(terra::global(tapa, "notNA")[1, 1] > 0)) tapa <- terra::focal(tapa, n, "max", na.rm = TRUE)
      ok <- terra::mask(terra::mask(terra::classify(s, cbind(4:6, 1), others = NA), tapa, inverse = TRUE), falta)
      # it is not worth to download the bands for a few cells
      if(!isTRUE(terra::global(ok, "notNA")[1, 1] > 0.02 * total)) next
      resta <- saywa_s2_resta(i$properties)
      x <- lapply(bandas, function(k) leer(i$assets[[k]]$href, "bilinear", k %in% c("red", "green", "blue", "nir")))
      if(any(vapply(x, is.null, logical(1)))) next
      x <- lapply(x, function(v) terra::clamp((v - resta) / 10000, lower = 1e-4)); names(x) <- bandas
      v <- terra::mask(fo$f(x), ok)
      # leaves are dark in blue: more than 0.10 there is haze
      v <- terra::mask(v, terra::ifel(s == 4 & x$blue > 0.10, 1, NA), inverse = TRUE)
      if(!isTRUE(terra::global(v, "notNA")[1, 1] > 0)) next
      out <- if(is.null(out)) v else terra::cover(out, v)
      falta <- terra::mask(falta, out, inverse = TRUE); usadas <- c(usadas, d)
      saywa_progress(0.45, sprintf("Quitando nubes: %.0f %% del distrito listo", 100 * (1 - terra::global(falta, "notNA")[1, 1] / total)))
    }
    if(terra::global(falta, "notNA")[1, 1] < 0.02 * total) break
    if(as.numeric(difftime(Sys.time(), t0, units = "secs")) > segundos) break
  }
  if(is.null(out)) return(NULL)
  list(r = out, lleno = 1 - terra::global(falta, "notNA")[1, 1] / total, fechas = range(as.Date(usadas)), res = res)
}
