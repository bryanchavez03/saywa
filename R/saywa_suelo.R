# Soil --------------------------------------------------------------------------
#
# SoilGrids 2.0 (ISRIC, 250 m, CC BY 4.0) at one point, read from the WCS of
# ISRIC (maps.isric.org): its REST API is paused, the WCS is the access ISRIC
# recommends. Values come as integers and are divided by the conversion
# factor of ISRIC to give conventional units.

saywa_suelo_props <- function() {
  data.frame(
    id = c("sand", "silt", "clay", "phh2o", "soc", "cec", "bdod", "wv0033", "wv1500"),
    nombre = c("Arena", "Limo", "Arcilla", "pH (agua)", "Carbono org\u00e1nico",
               "CIC", "Densidad aparente", "Agua a 33 kPa (CC)", "Agua a 1500 kPa (PMP)"),
    factor = c(10, 10, 10, 10, 10, 10, 100, 10, 10),
    unidad = c("%", "%", "%", "", "g/kg", "cmol(c)/kg", "g/cm3", "% vol", "% vol"),
    stringsAsFactors = FALSE
  )
}

#' Suelo del lugar (SoilGrids)
#'
#' Propiedades del suelo en un punto segun SoilGrids 2.0 (ISRIC, 250 m):
#' arena, limo, arcilla, pH, carbono organico, CIC, densidad aparente y agua a
#' capacidad de campo (33 kPa) y punto de marchitez (1500 kPa), por
#' profundidad. Son estimaciones de un modelo global, no un analisis del
#' campo: para decisiones usa el analisis de laboratorio.
#'
#' @param lat,lon Coordenadas del punto (grados decimales).
#' @param profundidades Profundidades de SoilGrids, por defecto las cuatro
#'   primeras (0-60 cm).
#' @param timeout Segundos de espera por consulta.
#'
#' @return `data.frame` con `profundidad`, `desde`, `hasta` (cm) y una columna
#'   por propiedad en unidades convencionales; atributo `fuente`.
#' @export
#' @examples
#' \dontrun{
#' s <- saywa_suelo(-6.23, -77.87)
#' saywa_suelo_resumen(s)
#' }
saywa_suelo <- function(lat, lon, profundidades = c("0-5cm", "5-15cm", "15-30cm", "30-60cm"),
                        timeout = 25) {
  saywa_need("curl"); saywa_need("terra")
  props <- saywa_suelo_props()
  igh <- "+proj=igh +lat_0=0 +lon_0=0 +datum=WGS84 +units=m +no_defs"
  p <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326), igh))
  x <- p[1, 1]; y <- p[1, 2]; d <- 1000
  grid <- expand.grid(prop = props$id, prof = profundidades, stringsAsFactors = FALSE)
  base <- getOption("saywa.soilgrids_wcs", "https://maps.isric.org/mapserv")
  url <- sprintf(paste0(base, "?map=/map/%s.map&SERVICE=WCS&VERSION=2.0.1",
                        "&REQUEST=GetCoverage&COVERAGEID=%s_%s_mean&FORMAT=GEOTIFF_INT16",
                        "&SUBSET=X(%.0f,%.0f)&SUBSET=Y(%.0f,%.0f)",
                        "&SUBSETTINGCRS=http://www.opengis.net/def/crs/EPSG/0/152160",
                        "&OUTPUTCRS=http://www.opengis.net/def/crs/EPSG/0/152160"),
                 grid$prop, grid$prop, grid$prof, x - d, x + d, y - d, y + d)

  # all the requests at once (36 small GeoTIFFs)
  vals <- rep(NA_real_, nrow(grid)); dist <- rep(NA_real_, nrow(grid))
  failed <- 0L; got_tiff <- 0L; server_msg <- character(0)
  hecho <- rep(FALSE, nrow(grid))
  pide <- function(cuales, juntas, espera) {
  pool <- curl::new_pool(host_con = juntas)
  for(i in cuales) local({
    k <- i
    h <- curl::new_handle(timeout = timeout, connecttimeout = 10, useragent = "saywa R package")
    curl::curl_fetch_multi(url[k], handle = h, pool = pool,
      done = function(res) {
        if(res$status_code != 200) { failed <<- failed + 1L; return(invisible()) }
        # a WCS error comes as XML with status 200: keep its text, it is not a map
        head4 <- res$content[seq_len(min(4, length(res$content)))]
        is_tiff <- length(head4) == 4 && (identical(head4, as.raw(c(0x49, 0x49, 0x2a, 0x00))) ||
                                          identical(head4, as.raw(c(0x4d, 0x4d, 0x00, 0x2a))))
        if(!is_tiff) {
          txt <- tryCatch(rawToChar(res$content[seq_len(min(600, length(res$content)))]),
                          error = function(e) "")
          txt <- gsub("\\s+", " ", gsub("<[^>]+>", " ", txt))
          server_msg <<- c(server_msg, trimws(txt))
          return(invisible())
        }
        got_tiff <<- got_tiff + 1L; hecho[k] <<- TRUE
        f <- tempfile(fileext = ".tif"); writeBin(res$content, f)
        # ISRIC answers in its Homolosine (code 152160, not in every PROJ
        # catalogue): without georeference the point is the centre of the box.
        # Cities, water and rock have no data in SoilGrids: then the nearest
        # pixel with soil inside the box (up to ~1 km) is used, with its distance
        v <- tryCatch(saywa_suelo_pixel(f, x, y, 2 * d), error = function(e) c(NA_real_, NA_real_))
        unlink(f)
        if(is.finite(v[1])) { vals[k] <<- v[1]; dist[k] <<- v[2] }
      },
      fail = function(msg) failed <<- failed + 1L)
  })
  # never more than ~40 s in total, whatever the server does
  curl::multi_run(pool = pool, timeout = espera)
  }
  pide(seq_len(nrow(grid)), 6, timeout + 15)
  # ISRIC leaves some unanswered when many come at once: those again, slower
  for(v in 1:2) if(any(hecho) && !all(hecho)) { Sys.sleep(1); pide(which(!hecho), 2, timeout) }

  # second route of ISRIC: the global maps (VRT) read with GDAL, only the
  # pixel of the point (as in the ISRIC guide "WebDAV: R - Get XY info")
  via <- "WCS"
  if(all(is.na(vals)) && !length(server_msg) && got_tiff == 0L) {
    # the global maps (VRT) are large: one probe with a short GDAL timeout, and
    # the rest only if that one answers
    old <- Sys.getenv(c("GDAL_HTTP_TIMEOUT", "GDAL_HTTP_CONNECTTIMEOUT", "CPL_VSIL_CURL_CHUNK_SIZE"))
    Sys.setenv(GDAL_HTTP_TIMEOUT = "20", GDAL_HTTP_CONNECTTIMEOUT = "10")
    on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
    webdav <- "/vsicurl?max_retry=1&retry_delay=1&list_dir=no&url=https://files.isric.org/soilgrids/latest/data/"
    leer <- function(i) tryCatch({
      r <- suppressWarnings(terra::rast(paste0(webdav, grid$prop[i], "/", grid$prop[i], "_",
                                               grid$prof[i], "_mean.vrt")))
      suppressWarnings(terra::extract(r, matrix(c(x, y), ncol = 2), method = "simple")[1, 1])
    }, error = function(e) NA_real_)
    t0 <- Sys.time()
    v1 <- leer(1)
    if(is.finite(v1) && as.numeric(difftime(Sys.time(), t0, units = "secs")) < 30) {
      vals[1] <- if(v1 > 0 && v1 != -32768) v1 else NA_real_
      dist[1] <- 0
      for(i in seq_len(nrow(grid))[-1]) {
        if(as.numeric(difftime(Sys.time(), t0, units = "secs")) > 120) break
        v <- leer(i)
        if(is.finite(v) && v > 0 && v != -32768) { vals[i] <- v; dist[i] <- 0 }
      }
      via <- "WebDAV"
    }
  }

  if(all(is.na(vals))) {
    msg <- if(length(server_msg)) {
      paste0(": el servidor respondi\u00f3 \"", substr(server_msg[1], 1, 220), "\"")
    } else if(got_tiff > 0) {
      paste0(": en SoilGrids tu punto y lo que lo rodea (1 km) no tienen suelo",
             " (ciudad, agua o roca). Pon el punto en tu campo.")
    } else if(failed > 0) {
      ": revisa tu internet o si tu red bloquea maps.isric.org y files.isric.org."
    } else {
      ": SoilGrids no devolvi\u00f3 valores para ese punto."
    }
    stop("No se pudo consultar SoilGrids", msg, call. = FALSE)
  }

  grid$valor <- vals / props$factor[match(grid$prop, props$id)]
  wide <- stats::reshape(grid, idvar = "prof", timevar = "prop", direction = "wide")
  names(wide) <- sub("^valor\\.", "", names(wide))
  rng <- do.call(rbind, lapply(strsplit(sub("cm$", "", wide$prof), "-"), as.numeric))
  out <- data.frame(profundidad = paste(wide$prof), desde = rng[, 1], hasta = rng[, 2])
  for(id in props$id) out[[id]] <- if(id %in% names(wide)) wide[[id]] else NA_real_
  out <- out[order(out$desde), ]
  rownames(out) <- NULL
  attr(out, "fuente") <- paste0("SoilGrids 2.0 (ISRIC, 250 m, CC BY 4.0; ", via, ")")
  attr(out, "punto") <- c(lat = lat, lon = lon)
  attr(out, "distancia_m") <- if(any(is.finite(dist))) max(dist, na.rm = TRUE) else 0
  out
}

# Value of the pixel at the point, or of the nearest pixel with data (0 and
# -32768 are no data: cities, water, rock). Returns c(value, distance in m).
saywa_suelo_pixel <- function(f, x, y, ancho) {
  r <- suppressWarnings(terra::rast(f))
  m <- suppressWarnings(terra::as.matrix(r, wide = TRUE))
  e <- terra::ext(r)
  geo <- isTRUE(e[1] < -1000 || e[1] > 1000)
  if(geo) {
    fila <- terra::rowFromY(r, y); col <- terra::colFromX(r, x)
    px <- terra::res(r)
  } else fila <- col <- NA
  if(!is.finite(fila) || !is.finite(col)) {
    fila <- ceiling(nrow(m) / 2); col <- ceiling(ncol(m) / 2)
    px <- c(ancho / ncol(m), ancho / nrow(m))
  }
  ok <- is.finite(m) & m > 0 & m != -32768
  if(!any(ok)) return(c(NA_real_, NA_real_))
  idx <- which(ok, arr.ind = TRUE)
  dd <- sqrt(((idx[, 2] - col) * px[1])^2 + ((idx[, 1] - fila) * px[2])^2)
  b <- which.min(dd)
  c(m[idx[b, 1], idx[b, 2]], round(dd[b]))
}

#' Resumen del suelo en la zona de raices
#'
#' Promedio de las capas de [saywa_suelo()] hasta una profundidad, pesado por
#' el espesor de cada capa, con la clase textural USDA y el agua del suelo.
#' Si SoilGrids no da el agua a 33 y 1500 kPa, se estima con Saxton y Rawls
#' (2006) a partir de arena, arcilla y materia organica.
#'
#' @param x Resultado de [saywa_suelo()].
#' @param hasta Profundidad en cm (por defecto 30).
#'
#' @return Lista con los valores promedio, `textura`, `cc`, `pmp` (m3/m3),
#'   `adt_mm_m` (agua disponible total, mm por m de suelo) y `fuente_agua`.
#' @export
saywa_suelo_resumen <- function(x, hasta = 30) {
  top <- pmin(x$hasta, hasta) - pmin(x$desde, hasta)
  w <- top / sum(top)
  wm <- function(v) if(all(is.na(v[w > 0]))) NA_real_ else sum(v[w > 0] * w[w > 0], na.rm = TRUE) / sum(w[w > 0 & !is.na(v)])
  r <- lapply(saywa_suelo_props()$id, function(id) wm(x[[id]]))
  names(r) <- saywa_suelo_props()$id
  r$textura <- saywa_textura(r$sand, r$silt, r$clay)
  if(is.finite(r$wv0033) && is.finite(r$wv1500)) {
    r$cc <- r$wv0033 / 100; r$pmp <- r$wv1500 / 100
    r$fuente_agua <- "SoilGrids (agua a 33 y 1500 kPa)"
  } else {
    mo <- if(is.finite(r$soc)) r$soc / 10 * 1.724 else NA_real_
    a <- saywa_agua_suelo(r$sand, r$clay, mo)
    r$cc <- a$cc; r$pmp <- a$pmp
    r$fuente_agua <- "Saxton y Rawls (2006), con arena, arcilla y materia org\u00e1nica de SoilGrids"
  }
  r$adt_mm_m <- (r$cc - r$pmp) * 1000
  r$hasta <- hasta
  r
}

#' Clase textural USDA
#'
#' Clase textural del triangulo del USDA (Soil Survey Manual, 2017) a partir
#' de los porcentajes de arena, limo y arcilla.
#'
#' @param arena,limo,arcilla Porcentajes (se normalizan para sumar 100).
#'
#' @return Nombre de la clase en espanol.
#' @export
#' @examples
#' saywa_textura(40, 40, 20)   # Franco
saywa_textura <- function(arena, limo, arcilla) {
  if(any(!is.finite(c(arena, limo, arcilla)))) return(NA_character_)
  s <- arena + limo + arcilla
  if(s <= 0 || any(c(arena, limo, arcilla) < 0)) return(NA_character_)   # 0, 0, 0 is an empty form
  sa <- 100 * arena / s; si <- 100 * limo / s; cl <- 100 * arcilla / s
  if(si + 1.5 * cl < 15) "Arena"
  else if(si + 1.5 * cl >= 15 && si + 2 * cl < 30) "Arena franca"
  else if((cl >= 7 && cl < 20 && sa > 52 && si + 2 * cl >= 30) ||
          (cl < 7 && si < 50 && si + 2 * cl >= 30)) "Franco arenoso"
  else if(cl >= 7 && cl < 27 && si >= 28 && si < 50 && sa <= 52) "Franco"
  else if((si >= 50 && cl >= 12 && cl < 27) || (si >= 50 && si < 80 && cl < 12)) "Franco limoso"
  else if(si >= 80 && cl < 12) "Limoso"
  else if(cl >= 20 && cl < 35 && si < 28 && sa > 45) "Franco arcillo arenoso"
  else if(cl >= 27 && cl < 40 && sa > 20 && sa <= 45) "Franco arcilloso"
  else if(cl >= 27 && cl < 40 && sa <= 20) "Franco arcillo limoso"
  else if(cl >= 35 && sa > 45) "Arcillo arenoso"
  else if(cl >= 40 && si >= 40) "Arcillo limoso"
  else "Arcilloso"
}

#' Agua del suelo con Saxton y Rawls (2006)
#'
#' Contenido de agua a capacidad de campo (33 kPa) y punto de marchitez
#' permanente (1500 kPa) estimados con las ecuaciones de Saxton y Rawls (2006,
#' Soil Sci. Soc. Am. J. 70:1569-1578) a partir de la textura y la materia
#' organica.
#'
#' @param arena,arcilla Porcentajes.
#' @param mo Materia organica (%). Si falta se usa 2,5 %, como sugieren los
#'   autores, y se avisa.
#'
#' @return Lista con `cc`, `pmp` (m3/m3) y `adt_mm_m` (mm por m).
#' @export
#' @examples
#' saywa_agua_suelo(40, 20, 2.5)
saywa_agua_suelo <- function(arena, arcilla, mo = NA) {
  if(!is.finite(mo)) {
    warning("Sin materia org\u00e1nica: se usa 2,5 % (Saxton y Rawls, 2006).", call. = FALSE)
    mo <- 2.5
  }
  S <- arena / 100; C <- arcilla / 100; OM <- min(mo, 8)
  t1500 <- -0.024 * S + 0.487 * C + 0.006 * OM + 0.005 * S * OM - 0.013 * C * OM +
    0.068 * S * C + 0.031
  pmp <- t1500 + (0.14 * t1500 - 0.02)
  t33 <- -0.251 * S + 0.195 * C + 0.011 * OM + 0.006 * S * OM - 0.027 * C * OM +
    0.452 * S * C + 0.299
  cc <- t33 + (1.283 * t33^2 - 0.374 * t33 - 0.015)
  list(cc = cc, pmp = pmp, adt_mm_m = (cc - pmp) * 1000)
}

#' Tabla de interpretacion del laboratorio LABISAG - UNTRM
#'
#' Rangos de la "Tabla de interpretacion" del Laboratorio de Investigacion de
#' Suelos y Aguas (LABISAG) de la Universidad Nacional Toribio Rodriguez de
#' Mendoza de Amazonas, tal como vienen en sus informes de ensayo (formato
#' CCFT-036-II, version 02, 04/2024). Cada fila: parametro, cortes y clases.
#'
#' @return Lista con un elemento por parametro: `cortes`, `clases` y `unidad`.
#' @export
saywa_tabla_labisag <- function() {
  list(
    ph   = list(cortes = c(5.55, 6.05, 6.55, 7.05, 7.85, 8.45), unidad = "",
                clases = c("Fuertemente \u00e1cido", "Moderadamente \u00e1cido", "Ligeramente \u00e1cido",
                           "Neutro", "Ligeramente alcalino", "Moderadamente alcalino", "Fuertemente alcalino")),
    ce   = list(cortes = c(200, 400, 800), unidad = "mS/m",
                clases = c("Muy ligeramente salino", "Ligeramente salino", "Moderadamente salino",
                           "Fuertemente salino")),
    n    = list(cortes = c(0.5, 1, 2, 4), unidad = "mg/g",
                clases = c("Muy bajo", "Bajo", "Medio", "Alto", "Muy alto")),
    p    = list(cortes = c(7, 14), unidad = "ppm", clases = c("Bajo", "Medio", "Alto")),
    k    = list(cortes = c(100, 240), unidad = "ppm", clases = c("Bajo", "Medio", "Alto")),
    c    = list(cortes = c(0.75, 1.25, 1.5, 2, 3), unidad = "%",
                clases = c("Muy bajo", "Bajo", "Medio bajo", "Moderado", "Bueno", "Muy bueno")),
    mo   = list(cortes = c(2, 4), unidad = "%", clases = c("Bajo", "Medio", "Alto")),
    cic  = list(cortes = c(10, 20, 35, 45), unidad = "meq/100 g",
                clases = c("Muy bajo", "Bajo", "Medio", "Moderado", "Alto")),
    ca   = list(cortes = c(3, 6), unidad = "meq/100 g", clases = c("Bajo", "Medio", "Alto")),
    mg   = list(cortes = c(1.5, 2.5), unidad = "meq/100 g", clases = c("Bajo", "Medio", "Alto")),
    kc   = list(cortes = c(0.2, 0.4), unidad = "meq/100 g", clases = c("Bajo", "Medio", "Alto")),
    na   = list(cortes = c(0.2, 0.3), unidad = "meq/100 g", clases = c("Bajo", "Medio", "Alto")),
    alh  = list(cortes = c(0.1, 0.5), unidad = "meq/100 g", clases = c("Bajo", "Medio", "Alto")),
    sb   = list(cortes = c(35, 50), unidad = "%", clases = c("Bajo", "Medio", "Alto")),
    mg_k = list(cortes = c(1, 3, 18), unidad = "",
                clases = c("Deficiencia en magnesio", "Aceptable", "Aceptable", "Deficiencia en potasio")),
    ca_k = list(cortes = c(30), unidad = "", clases = c("Adecuado", "Deficiencia en potasio")),
    camg_k = list(cortes = c(40), unidad = "", clases = c("Adecuado en potasio", "Deficiencia en potasio")),
    bases_al = list(cortes = c(1), unidad = "",
                    clases = c("Necesidad de encalar", "Adecuado, no hay necesidad de encalar"))
  )
}

# class of a value with the ranges of a table: the lower limit of a range is in
# it ("Medio 7.0 - 14.0": 7 and 14 are Medio, 14.1 is Alto)
saywa_rango <- function(v, t) {
  if(is.null(t) || length(v) != 1 || !is.finite(v)) return(NA_character_)
  b <- t$cortes
  k <- if(length(b) == 1) as.integer(v > b) else
    sum(v >= b[-length(b)]) + as.integer(v > b[length(b)])
  t$clases[k + 1]
}

#' Interpretacion del analisis de suelo
#'
#' Lee los resultados de un analisis de laboratorio (con los campos de los
#' informes de los laboratorios del Peru) y los interpreta solo con tablas
#' publicadas: con `tabla = "usda"`, la clase textural y la reaccion del suelo
#' por pH y la salinidad (USDA, Soil Survey Manual, 2017); con `tabla =
#' "labisag"`, la tabla de interpretacion del laboratorio LABISAG - UNTRM para
#' todos sus parametros ([saywa_tabla_labisag()]). Calcula lo que calcula el
#' laboratorio: CIC efectiva (suma de cationes), porcentaje de bases, de acidez
#' cambiable, de saturacion de aluminio y de saturacion de bases, materia
#' organica desde el carbono organico (x 1,724) y K desde K2O (x 0,830).
#'
#' @param arena,limo,arcilla Porcentajes (opcionales).
#' @param ph pH.
#' @param ce Conductividad electrica, en `ce_unidad`.
#' @param ce_unidad `"dS/m"` (por defecto) o `"mS/m"`.
#' @param mo Materia organica (%). Si falta y hay `c_org`, MO = C x 1,724.
#' @param c_org Carbono organico (%).
#' @param n Nitrogeno total, en `n_unidad`.
#' @param n_unidad `"%"` (por defecto) o `"mg/g"` (1 mg/g = 0,1 %).
#' @param p Fosforo disponible (ppm).
#' @param k2o Potasio disponible como K2O (ppm).
#' @param k Potasio disponible como K (ppm). Si solo se da `k2o`, K = K2O x 0,830.
#' @param ca,mg,k_cam,na,al,h Cationes cambiables (meq/100 g = cmol(c)/kg).
#' @param al_h Al + H juntos, si el informe los da asi.
#' @param cice CIC efectiva (meq/100 g). Si falta y hay cationes, es su suma.
#' @param cic CIC (meq/100 g), por ejemplo con acetato de amonio.
#' @param da Densidad aparente (g/cm3), opcional.
#' @param tabla `"usda"` (solo tablas internacionales) o `"labisag"`.
#'
#' @return `data.frame` con `parametro`, `valor`, `unidad`, `clase` y `fuente`;
#'   atributos `agua` (con textura) y `mo`.
#' @export
#' @examples
#' saywa_analisis(ph = 4.07, ce = 0.12, mo = 2.94, n = 0.147, p = 3.17, k2o = 91.74,
#'                ca = 2.538, mg = 0.423, k_cam = 0.221, na = 0.077, al = 0.75, h = 0.5)
#' saywa_analisis(ph = 7.71, ce = 2.19, ce_unidad = "mS/m", n = 1.78, n_unidad = "mg/g",
#'                p = 6.05, k = 206.59, c_org = 2.06, mo = 3.56, arena = 50, limo = 12.14,
#'                arcilla = 37.86, cic = 17.10, ca = 15.60, mg = 0.83, k_cam = 0.44,
#'                na = 0.24, al_h = 0, tabla = "labisag")
saywa_analisis <- function(arena = NA, limo = NA, arcilla = NA, ph = NA, ce = NA,
                           ce_unidad = c("dS/m", "mS/m"), mo = NA, c_org = NA, n = NA,
                           n_unidad = c("%", "mg/g"), p = NA, k2o = NA, k = NA, ca = NA, mg = NA,
                           k_cam = NA, na = NA, al = NA, h = NA, al_h = NA, cice = NA, cic = NA,
                           da = NA, tabla = c("usda", "labisag")) {
  ce_unidad <- match.arg(ce_unidad); n_unidad <- match.arg(n_unidad); tabla <- match.arg(tabla)
  ok <- function(x) length(x) == 1 && is.finite(x)
  # one digit too many gave a soil that holds more water than its volume
  tope <- c(arena = 100, limo = 100, arcilla = 100, ph = 14, mo = 100, c_org = 58, da = 3)
  for(i in names(tope)) { v <- get(i); if(ok(v) && (v < 0 || v > tope[[i]]))
    stop("Revisa ", c(arena = "la arena", limo = "el limo", arcilla = "la arcilla", ph = "el pH", mo = "la materia org\u00e1nica",
                      c_org = "el carbono org\u00e1nico", da = "la densidad aparente")[[i]], ": debe estar entre 0 y ", tope[[i]], ".", call. = FALSE) }
  usda <- "USDA, Soil Survey Manual (2017)"
  lab_src <- "LABISAG - UNTRM, tabla de interpretaci\u00f3n"
  sin <- "Seg\u00fan el m\u00e9todo y el cultivo: usa la interpretaci\u00f3n de tu laboratorio"
  L <- if(tabla == "labisag") saywa_tabla_labisag() else NULL
  clase_lab <- function(v, id) if(is.null(L)) NA_character_ else saywa_rango(v, L[[id]])
  src_lab <- function(v, id) if(!ok(v)) NA_character_ else if(!is.null(L)) lab_src else sin

  ph_usda <- function(v) {
    if(!ok(v)) return(NA_character_)
    as.character(cut(v, c(-Inf, 3.5, 4.5, 5.1, 5.6, 6.1, 6.6, 7.4, 7.9, 8.5, 9.1, Inf), right = FALSE,
        labels = c("Ultra \u00e1cido", "Extremadamente \u00e1cido", "Muy fuertemente \u00e1cido",
                   "Fuertemente \u00e1cido", "Moderadamente \u00e1cido", "Ligeramente \u00e1cido",
                   "Neutro", "Ligeramente alcalino", "Moderadamente alcalino",
                   "Fuertemente alcalino", "Muy fuertemente alcalino")))
  }
  ce_ds <- if(ok(ce)) (if(ce_unidad == "mS/m") ce / 100 else ce) else NA_real_
  ce_usda <- function(v) {
    if(!ok(v)) return(NA_character_)
    as.character(cut(v, c(-Inf, 2, 4, 8, 16, Inf), right = FALSE,
                     labels = c("No salino", "Muy ligeramente salino", "Ligeramente salino",
                                "Moderadamente salino", "Fuertemente salino")))
  }

  # what the lab computes
  mo_calc <- !ok(mo) && ok(c_org)
  if(mo_calc) mo <- c_org * 1.724
  n_pct <- if(ok(n)) (if(n_unidad == "mg/g") n / 10 else n) else NA_real_
  k_calc <- !ok(k) && ok(k2o)
  if(k_calc) k <- k2o * 0.830
  if(!ok(al_h) && (ok(al) || ok(h))) al_h <- sum(c(al, h), na.rm = TRUE)
  cat_vals <- c(ca, mg, k_cam, na)
  acid <- if(ok(al) || ok(h)) c(al, h) else al_h
  suma <- if(any(is.finite(c(cat_vals, acid)))) sum(c(cat_vals, acid), na.rm = TRUE) else NA_real_
  sum_bases <- if(any(is.finite(cat_vals))) sum(cat_vals, na.rm = TRUE) else NA_real_
  # base saturation goes over the CEC of the report (at pH 7) if it has one; the
  # acidity and the aluminium always go over the EFFECTIVE CEC (the cations the
  # soil holds at its own pH): over the CEC at pH 7 the saturation of aluminium
  # of an acid soil comes out several times lower
  sobre_cice <- ok(cice) || !ok(cic)
  cice_calc <- !ok(cice) && is.finite(suma) && ok(ca) && ok(mg) && (!ok(cic) || any(is.finite(acid)))
  if(cice_calc) cice <- suma
  pct <- function(x, b) if(ok(b) && b > 0 && is.finite(x)) 100 * x / b else NA_real_
  p_bases <- pct(sum_bases, if(sobre_cice) cice else cic)
  p_acidez <- if(any(is.finite(acid))) pct(sum(acid, na.rm = TRUE), cice) else NA_real_
  sat_al <- if(ok(al)) pct(al, cice) else NA_real_
  ratio <- function(a, b) if(ok(a) && ok(b) && b > 0) a / b else NA_real_
  r_ca_mg <- ratio(ca, mg); r_mg_k <- ratio(mg, k_cam); r_ca_k <- ratio(ca, k_cam)
  r_camg_k <- ratio(sum(c(ca, mg)), k_cam)
  r_bases_al <- ratio(sum(c(ca, mg, k_cam)), al)

  tex <- saywa_textura(arena, limo, arcilla)
  row <- function(par, val, uni, cl = NA_character_, src = NA_character_)
    data.frame(parametro = par, valor = val, unidad = uni, clase = cl, fuente = src,
               stringsAsFactors = FALSE)
  calc <- function(txt, v) if(is.finite(v)) paste("C\u00e1lculo:", txt) else NA_character_
  ph_cl <- if(!is.null(L)) clase_lab(ph, "ph") else ph_usda(ph)
  ce_cl <- if(!is.null(L)) clase_lab(ce_ds * 100, "ce") else ce_usda(ce_ds)
  out <- rbind(
    row("Arena", arena, "%"), row("Limo", limo, "%"), row("Arcilla", arcilla, "%"),
    row("Clase textural", NA, "", tex, if(!is.na(tex)) "Tri\u00e1ngulo textural USDA" else NA),
    row("pH", ph, "", ph_cl, if(ok(ph)) (if(!is.null(L)) lab_src else usda) else NA),
    row("CE", ce, ce_unidad, ce_cl,
        if(ok(ce)) (if(!is.null(L)) lab_src else paste0(usda, "; clases para el extracto de saturaci\u00f3n")) else NA),
    row("Carbono org\u00e1nico", c_org, "%", clase_lab(c_org, "c"), src_lab(c_org, "c")),
    row("Materia org\u00e1nica", mo, "%", clase_lab(mo, "mo"),
        if(mo_calc) "C\u00e1lculo: MO = C \u00d7 1,724" else src_lab(mo, "mo")),
    row("Nitr\u00f3geno total", n_pct, "%", clase_lab(n_pct * 10, "n"), src_lab(n_pct, "n")),
    row("F\u00f3sforo disponible", p, "ppm", clase_lab(p, "p"), src_lab(p, "p")),
    row("Potasio disponible (K2O)", k2o, "ppm"),
    row("Potasio disponible (K)", k, "ppm", clase_lab(k, "k"),
        if(k_calc) paste0("C\u00e1lculo: K = K2O \u00d7 0,830", if(!is.null(L)) paste0("; ", lab_src) else "")
        else src_lab(k, "k")),
    row("CIC", cic, "meq/100 g", clase_lab(cic, "cic"), src_lab(cic, "cic")),
    row("Ca cambiable", ca, "meq/100 g", clase_lab(ca, "ca"), if(ok(ca) && !is.null(L)) lab_src else NA),
    row("Mg cambiable", mg, "meq/100 g", clase_lab(mg, "mg"), if(ok(mg) && !is.null(L)) lab_src else NA),
    row("K cambiable", k_cam, "meq/100 g", clase_lab(k_cam, "kc"), if(ok(k_cam) && !is.null(L)) lab_src else NA),
    row("Na cambiable", na, "meq/100 g", clase_lab(na, "na"), if(ok(na) && !is.null(L)) lab_src else NA),
    row("Al cambiable", al, "meq/100 g"), row("H cambiable", h, "meq/100 g"),
    row("Al + H", if(ok(al) || ok(h) || ok(al_h)) al_h else NA, "meq/100 g", clase_lab(al_h, "alh"),
        if(ok(al_h) && !is.null(L)) lab_src else NA),
    row("CIC efectiva", cice, "meq/100 g",
        src = if(cice_calc) "C\u00e1lculo: Ca + Mg + K + Na + Al + H" else NA),
    row("Suma de bases", sum_bases, "meq/100 g", src = calc("Ca + Mg + K + Na", sum_bases)),
    row(if(sobre_cice) "Bases cambiables" else "Saturaci\u00f3n de bases", p_bases, "%",
        clase_lab(p_bases, "sb"),
        if(is.finite(p_bases)) paste0("C\u00e1lculo: suma de bases / ", if(sobre_cice) "CICe" else "CIC", " \u00d7 100",
                                      if(!is.null(L)) paste0("; ", lab_src) else "") else NA),
    row("Acidez cambiable", p_acidez, "%", src = calc("(Al + H) / CICe \u00d7 100", p_acidez)),
    row("Saturaci\u00f3n de aluminio", sat_al, "%",
        src = if(is.finite(sat_al)) "C\u00e1lculo: Al / CICe \u00d7 100. La tolerancia depende del cultivo" else NA),
    row("Ca/Mg", r_ca_mg, "", src = calc("Ca / Mg", r_ca_mg)),
    row("Mg/K", r_mg_k, "", clase_lab(r_mg_k, "mg_k"),
        if(is.finite(r_mg_k)) paste0("C\u00e1lculo: Mg / K", if(!is.null(L)) paste0("; ", lab_src) else "") else NA),
    row("Ca/K", r_ca_k, "", clase_lab(r_ca_k, "ca_k"),
        if(is.finite(r_ca_k)) paste0("C\u00e1lculo: Ca / K", if(!is.null(L)) paste0("; ", lab_src) else "") else NA),
    row("(Ca+Mg)/K", r_camg_k, "", clase_lab(r_camg_k, "camg_k"),
        if(is.finite(r_camg_k)) paste0("C\u00e1lculo: (Ca + Mg) / K", if(!is.null(L)) paste0("; ", lab_src) else "") else NA),
    row("(Ca+Mg+K)/Al", r_bases_al, "", clase_lab(r_bases_al, "bases_al"),
        if(is.finite(r_bases_al)) paste0("C\u00e1lculo: (Ca + Mg + K) / Al", if(!is.null(L)) paste0("; ", lab_src) else "") else NA),
    row("Densidad aparente", da, "g/cm3")
  )
  out <- out[!(is.na(out$valor) & is.na(out$clase)), ]
  rownames(out) <- NULL
  if(ok(arena) && ok(arcilla)) {
    attr(out, "agua") <- suppressWarnings(saywa_agua_suelo(arena, arcilla, mo))
  }
  attr(out, "mo") <- mo
  attr(out, "tabla") <- tabla
  out
}

#' Analisis de varias muestras de suelo
#'
#' Interpreta varias muestras a la vez (una por fila, como en los informes con
#' varias zonas o parcelas) con [saywa_analisis()] y las junta en una tabla:
#' una fila por muestra, con el valor y la clase de cada parametro.
#'
#' @param x `data.frame` (por ejemplo leido de Excel) con una fila por muestra.
#'   Columnas reconocidas (mayusculas, tildes y espacios dan igual): `muestra`,
#'   `arena`, `limo`, `arcilla`, `ph`, `ce`, `mo`, `c_org`, `n`, `p`, `k2o`, `k`,
#'   `ca`, `mg`, `k_cam`, `na`, `al`, `h`, `al_h`, `cic`, `cice`, `da`. Ver
#'   [saywa_plantilla_suelo()].
#' @param ... Opciones de [saywa_analisis()]: `tabla`, `ce_unidad`, `n_unidad`.
#'
#' @details Los encabezados pueden llevar la unidad ("P (ppm)", "Ca (meq/100g)",
#'   "K cambiable (cmol/kg)"): con "K", la unidad decide si es disponible o
#'   cambiable. "<0.1" (bajo el limite de deteccion) entra como la mitad del
#'   limite. Lo que no se reconoce o no se lee como numero se avisa.
#'
#' @return Lista con `valores` (una fila por muestra), `clases` (la clase de
#'   cada parametro interpretado) y `avisos` (texto; vacio si todo se leyo).
#' @export
#' @examples
#' x <- data.frame(muestra = c("Z2", "Z3"), ph = c(4.07, 4.04), ce = c(0.12, 0.07),
#'                 mo = c(2.94, 3.75), ca = c(2.538, 1.978), mg = c(0.423, 0.33),
#'                 k_cam = c(0.221, 0.195), na = c(0.077, 0.068), al = c(0.75, 0.75),
#'                 h = c(0.5, 1))
#' saywa_analisis_lote(x)$valores
saywa_analisis_lote <- function(x, ...) {
  x <- as.data.frame(x)
  norm <- function(s) {
    s <- tolower(iconv(s, to = "ASCII//TRANSLIT"))
    gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", trimws(s)))
  }
  nm <- norm(names(x))
  alias <- c(muestra = "muestra", codigo = "muestra", referencia = "muestra", zona = "muestra",
             parcela = "muestra", id = "muestra", arena = "arena", limo = "limo", arcilla = "arcilla",
             ph = "ph", ce = "ce", mo = "mo", m_o = "mo", materia_organica = "mo", c = "c_org",
             c_org = "c_org", carbono = "c_org", carbono_organico = "c_org", n = "n", nitrogeno = "n",
             p = "p", fosforo = "p", k2o = "k2o", k = "k", k_ppm = "k", potasio = "k",
             ca = "ca", calcio = "ca", mg = "mg", magnesio = "mg", k_cam = "k_cam",
             k_cambiable = "k_cam", na = "na", sodio = "na", al = "al", aluminio = "al",
             h = "h", hidrogeno = "h", al_h = "al_h", cic = "cic", cice = "cice", da = "da")
  alias <- c(alias, k_cambiable = "k_cam", k_intercambiable = "k_cam", ca_cambiable = "ca",
             mg_cambiable = "mg", na_cambiable = "na", al_cambiable = "al", h_cambiable = "h",
             fosforo_disponible = "p", potasio_disponible = "k", nitrogeno_total = "n", n_total = "n",
             conductividad = "ce", conductividad_electrica = "ce", c_e = "ce", ph_agua = "ph", ph_h2o = "ph",
             c_o = "c_org", co = "c_org", c_organico = "c_org", c_i_c = "cic", cic_total = "cic",
             cic_efectiva = "cice", acidez = "al_h", acidez_cambiable = "al_h", acidez_intercambiable = "al_h",
             densidad_aparente = "da", arcillas = "arcilla", nombre = "muestra", lote = "muestra", ca_2 = "ca",
             mg_2 = "mg", al_3 = "al", al_3_h = "al_h", al_h_1 = "al_h")
  alias <- alias[!duplicated(names(alias))]
  # name without what goes in brackets nor the unit, and without the charge (Ca+2)
  crudo <- tolower(iconv(names(x), to = "ASCII//TRANSLIT"))
  sin_u <- gsub("\\([^)]*\\)|\\[[^]]*\\]", " ", crudo)
  sin_u <- gsub("(%|ppm|mg/kg|mg/g|g/kg|cmol[^ ]*|meq[^ ]*( */? *100 *g)?|ds/m|ms/m|g/cm3)", " ", sin_u)
  nm2 <- norm(sin_u)
  nm3 <- sub("_(1|2|3)$", "", norm(gsub("[0-9]*[+][0-9]*(?= *$)", " ", sin_u, perl = TRUE)))
  key <- unname(alias[nm])
  key <- ifelse(is.na(key), unname(alias[nm2]), key); key <- ifelse(is.na(key), unname(alias[nm3]), key)
  key[!is.na(key) & key == "k" & grepl("meq|cmol", crudo)] <- "k_cam"
  avisos <- character(0)
  # the unit written in the heading wins over the one chosen
  op <- list(...)
  uni <- function(k, pat) any(!is.na(key) & key == k & grepl(pat, crudo))
  if(uni("ce", "ms/m")) op$ce_unidad <- "mS/m" else if(uni("ce", "ds/m")) op$ce_unidad <- "dS/m"
  if(uni("n", "mg/g|g/kg")) op$n_unidad <- "mg/g" else if(uni("n", "%")) op$n_unidad <- "%"
  ajena <- is.na(key)
  if(any(ajena)) avisos <- c(avisos, paste0("Columnas que no se reconocieron: ", paste(names(x)[ajena], collapse = ", "), "."))
  if(any(dup <- duplicated(key) & !ajena)) {
    avisos <- c(avisos, paste0("Columnas repetidas (se us\u00f3 la primera): ", paste(names(x)[dup], collapse = ", "), "."))
  }
  key[ajena] <- paste0("x_", seq_along(key))[ajena]; key[dup] <- paste0("rep_", seq_along(key))[dup]
  names(x) <- key
  if(!"muestra" %in% names(x)) x$muestra <- paste("Muestra", seq_len(nrow(x)))
  args <- c("arena", "limo", "arcilla", "ph", "ce", "mo", "c_org", "n", "p", "k2o", "k", "ca",
            "mg", "k_cam", "na", "al", "h", "al_h", "cic", "cice", "da")
  num <- function(v) {
    s <- trimws(as.character(v)); bajo <- grepl("^<", s)
    n <- saywa_num(sub("^<\\s*", "", s))
    ifelse(bajo, n / 2, n)
  }
  usadas <- intersect(args, names(x))
  if(!length(usadas)) stop("No se reconoci\u00f3 ninguna columna del an\u00e1lisis: usa los encabezados de la plantilla.", call. = FALSE)
  bajo <- usadas[vapply(usadas, function(k) any(grepl("^\\s*<", x[[k]])), logical(1))]
  if(length(bajo)) avisos <- c(avisos, paste0("Valores con \"<\" (bajo el l\u00edmite de detecci\u00f3n) en ",
                                              paste(bajo, collapse = ", "), ": se us\u00f3 la mitad del l\u00edmite."))
  mal <- unique(unlist(lapply(usadas, function(k) {
    v <- as.character(x[[k]]); w <- v[!saywa_vacio(v) & is.na(num(v))]
    if(length(w)) paste0(k, " = ", w)
  })))
  if(length(mal)) avisos <- c(avisos, paste0("No se leyeron como n\u00famero: ", paste(utils::head(mal, 6), collapse = "; "), "."))
  res <- lapply(seq_len(nrow(x)), function(i) {
    a <- lapply(args, function(k) if(k %in% names(x)) num(x[[k]][i]) else NA_real_)
    names(a) <- args
    do.call(saywa_analisis, c(a, op))
  })
  pars <- unique(unlist(lapply(res, `[[`, "parametro")))
  pick <- function(col) {
    d <- as.data.frame(lapply(pars, function(p) vapply(res, function(a) {
      v <- a[[col]][a$parametro == p]; if(length(v)) as.character(v) else NA_character_
    }, character(1))), stringsAsFactors = FALSE)
    names(d) <- pars
    cbind(muestra = as.character(x$muestra), d, stringsAsFactors = FALSE)
  }
  valores <- pick("valor")
  for(p in setdiff(names(valores), c("muestra", "Clase textural"))) valores[[p]] <- num(valores[[p]])
  if("Clase textural" %in% names(valores)) valores[["Clase textural"]] <- pick("clase")[["Clase textural"]]
  clases <- pick("clase")
  keep <- vapply(clases, function(v) any(!is.na(v)), logical(1)); keep[["muestra"]] <- TRUE
  list(valores = valores, clases = clases[, keep, drop = FALSE], avisos = avisos)
}

#' Plantilla de Excel para el analisis de suelo
#'
#' Columnas que entiende [saywa_analisis_lote()], con las unidades en la
#' segunda fila de la hoja "unidades". Llenala con una muestra por fila.
#'
#' @param archivo Ruta del .xlsx (necesita `writexl`).
#' @return La ruta, invisible.
#' @export
saywa_plantilla_suelo <- function(archivo = "plantilla_suelo.xlsx") {
  saywa_need("writexl")
  cols <- c("muestra", "arena", "limo", "arcilla", "ph", "ce", "mo", "c_org", "n", "p", "k2o",
            "k", "ca", "mg", "k_cam", "na", "al", "h", "cic", "cice")
  unid <- c("c\u00f3digo o zona", "%", "%", "%", "", "dS/m", "%", "%", "%", "ppm", "ppm", "ppm",
            "meq/100 g", "meq/100 g", "meq/100 g", "meq/100 g", "meq/100 g", "meq/100 g",
            "meq/100 g", "meq/100 g (vac\u00edo = suma)")
  datos <- as.data.frame(stats::setNames(rep(list(NA), length(cols)), cols))
  datos$muestra <- "Z1"
  writexl::write_xlsx(list(muestras = datos,
                           unidades = data.frame(columna = cols, unidad = unid)), archivo)
  invisible(archivo)
}
