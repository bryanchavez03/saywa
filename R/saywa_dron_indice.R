# Indices from the orthomosaic of a drone ------------------------------------------
#
# A normal camera (RGB) sees blue, green and red; a multispectral one also sees
# red edge and near infrared. Each index needs its own bands, so what can be
# computed depends on the photo: nothing is estimated for a band that is missing.

#' Indices que se pueden calcular con la foto del dron
#'
#' Con una camara normal (RGB): VARI, GLI, ExG y NGRDI, que miden que tan verde
#' se ve el cultivo. Con una multiespectral: NDVI, NDRE, GNDVI, SAVI y NDWI, que
#' usan el infrarrojo o el borde rojo. Un NDVI verdadero no se puede sacar de una
#' foto RGB: falta la banda infrarroja.
#'
#' @return `data.frame` con `id`, `sigla`, `camara`, `bandas`, `que`, `formula` y
#'   `fuente`.
#' @references Gitelson et al. (2002), Remote Sensing of Environment 80: 76-87
#'   (VARI). Louhaichi et al. (2001), Geocarto International 16: 65-70 (GLI).
#'   Woebbecke et al. (1995), Transactions of the ASAE 38: 259-269 (ExG).
#'   Tucker (1979), Remote Sensing of Environment 8: 127-150 (NGRDI).
#' @export
#' @examples
#' saywa_dron_indices()
saywa_dron_indices <- function() {
  data.frame(
    id = c("vari", "gli", "exg", "ngrdi", "ndvi", "ndre", "gndvi", "savi", "ndwi"),
    sigla = c("VARI", "GLI", "ExG", "NGRDI", "NDVI", "NDRE", "GNDVI", "SAVI", "NDWI"),
    camara = c(rep("rgb", 4), rep("multiespectral", 5)),
    bandas = c("rojo,verde,azul", "rojo,verde,azul", "rojo,verde,azul", "rojo,verde",
               "rojo,nir", "borde_rojo,nir", "verde,nir", "rojo,nir", "verde,nir"),
    que = c("verdor del cultivo", "verdor de las hojas", "plantas frente a suelo", "verdor y cobertura",
            "vigor de la vegetaci\u00f3n", "clorofila y nitr\u00f3geno", "clorofila", "vigor con suelo visible",
            "agua y encharcamiento"),
    formula = c("(Verde \u2212 Rojo) / (Verde + Rojo \u2212 Azul)", "(2 Verde \u2212 Rojo \u2212 Azul) / (2 Verde + Rojo + Azul)",
                "2v \u2212 r \u2212 a (proporciones)", "(Verde \u2212 Rojo) / (Verde + Rojo)",
                "(NIR \u2212 Rojo) / (NIR + Rojo)", "(NIR \u2212 Borde rojo) / (NIR + Borde rojo)",
                "(NIR \u2212 Verde) / (NIR + Verde)", "1.5 (NIR \u2212 Rojo) / (NIR + Rojo + 0.5)",
                "(Verde \u2212 NIR) / (Verde + NIR)"),
    fuente = c("Gitelson et al. (2002)", "Louhaichi et al. (2001)", "Woebbecke et al. (1995)", "Tucker (1979)",
               "Rouse et al. (1974)", "Gitelson y Merzlyak (1994)", "Gitelson et al. (1996)", "Huete (1988)",
               "McFeeters (1996)"),
    stringsAsFactors = FALSE)
}

# band of a name ("result_RedEdge.tif", "NIR", "Banda 3 (Rojo 650 nm)")
saywa_banda_nombre <- function(x) {
  s <- tolower(iconv(x, to = "ASCII//TRANSLIT", sub = ""))
  s <- sub("\\.tiff?$", "", s)
  # the wavelength decides when it is written
  nm <- suppressWarnings(as.numeric(sub(".*?([4-9][0-9]{2})(\\.[0-9]+)? *(nm|nanomet).*", "\\1", s, perl = TRUE)))
  # "G_560", "R650", "RE_730", "NIR_860": the letter of the band and its wavelength,
  # without "nm"; both have to agree
  corto <- regmatches(s, regexec("(^|[^a-z0-9])(b|g|r|re|rededge|nir|n)[ _.-]?([4-9][0-9]{2})([^0-9]|$)", s))
  onda <- vapply(corto, function(m) if(length(m)) as.numeric(m[4]) else NA_real_, numeric(1))
  letra <- vapply(corto, function(m) if(length(m)) unname(c(b = "azul", g = "verde", r = "rojo", re = "borde_rojo", rededge = "borde_rojo",
                                                            nir = "nir", n = "nir")[m[3]]) else NA_character_, "")
  por_onda <- function(w) as.character(cut(w, c(420, 500, 600, 690, 760, 960), c("azul", "verde", "rojo", "borde_rojo", "nir")))
  corta <- ifelse(!is.na(letra) & por_onda(onda) %in% letra & por_onda(onda) == letra, letra, NA_character_)
  ifelse(!is.na(corta), corta,
  ifelse(grepl("alpha|alfa|mask|thermal|termic|lwir|swir|panchro", s), "otra",
  ifelse(grepl("nir|infrar|infra_r|infra r|infraverm", s), "nir",
  ifelse(grepl("red[ _-]*edge|edge|borde|borda|(^|[^a-z])reg([^a-z]|$)|(^|[^a-z])re([^a-z]|$)", s), "borde_rojo",
  ifelse(grepl("red|rojo|vermelh", s), "rojo",
  ifelse(grepl("green|verde|(^|[^a-z])gre([^a-z]|$)", s), "verde",
  ifelse(grepl("blue|azul", s), "azul",
  ifelse(is.na(nm), NA_character_, por_onda(nm)))))))))
}

# bands called only with a letter ("MS_G", "MS_R", "B, G, R, N"): one alone can be
# anything, so the whole set has to be letters of bands, without repeats, and make
# a camera (red, green and blue, or red and infrared)
saywa_banda_letras <- function(x) {
  s <- tolower(sub("\\.tiff?$", "", trimws(x), ignore.case = TRUE))
  fin <- sub("^.*[^a-z]", "", s)
  b <- unname(c(b = "azul", g = "verde", r = "rojo", re = "borde_rojo", nir = "nir", n = "nir")[fin])
  if(length(b) < 2 || anyNA(b) || anyDuplicated(b)) return(rep(NA_character_, length(x)))
  if(all(c("rojo", "verde", "azul") %in% b) || all(c("rojo", "nir") %in% b)) b else rep(NA_character_, length(x))
}

#' Bandas de la foto del dron
#'
#' Reconoce que bandas trae un ortomosaico, en un solo GeoTIFF o en uno por banda
#' (como los exportan DJI Terra y Pix4D), por el nombre de cada banda o archivo.
#' Si el archivo no lo dice, no lo adivina: hay que indicarlo en `bandas`.
#'
#' @param archivos Rutas de los GeoTIFF.
#' @param nombres Nombres originales de los archivos (si las rutas son
#'   temporales).
#' @param bandas Opcional: la banda de cada capa, en orden (`"azul"`, `"verde"`,
#'   `"rojo"`, `"borde_rojo"`, `"nir"` u `"otra"`).
#'
#' @return Lista con `capas` (`data.frame` con `archivo`, `capa`, `nombre` y
#'   `banda`), `camara` (`"rgb"`, `"multiespectral"` o `NA`), `faltan` (`TRUE` si
#'   hay que indicar las bandas) e `indices` (los que se pueden calcular).
#' @export
saywa_dron_bandas <- function(archivos, nombres = basename(archivos), bandas = NULL) {
  saywa_need("terra")
  if(!length(archivos) || !all(file.exists(archivos))) stop("No se encontr\u00f3 la foto del dron.", call. = FALSE)
  capas <- do.call(rbind, lapply(seq_along(archivos), function(i) {
    r <- tryCatch(terra::rast(archivos[i]), error = function(e)
      stop("No se pudo leer ", nombres[i], ": tiene que ser un GeoTIFF.", call. = FALSE))
    if(!nzchar(terra::crs(r))) stop(nombres[i], " no tiene coordenadas: exp\u00f3rtalo georreferenciado (UTM).", call. = FALSE)
    n <- terra::nlyr(r)
    b0 <- tools::file_path_sans_ext(basename(archivos[i]))
    # a layer without a name of its own is called as the file
    # only at the start: an upload is called "0.tif", and taking any "0" out left
    # "G_56" in place of "G_560"
    propio <- names(r); k <- propio == b0 | startsWith(propio, paste0(b0, "_"))
    propio[k] <- sub("^_", "", substring(propio[k], nchar(b0) + 1))
    propio <- ifelse(grepl("^[0-9]*$", propio), "", propio)
    b <- if(n == 1) { z <- saywa_banda_nombre(propio); if(is.na(z)) saywa_banda_nombre(nombres[i]) else z } else saywa_banda_nombre(propio)
    rgb <- tryCatch(if(isTRUE(terra::has.RGB(r))) terra::RGB(r) else NULL, error = function(e) NULL)
    ocho <- all(terra::datatype(r) == "INT1U")
    if(n %in% 3:4 && all(is.na(b) | b == "otra")) {
      if(length(rgb) >= 3) b[rgb[1:3]] <- c("rojo", "verde", "azul")
      # 8 bits and three bands (or a fourth that is a mask) is a common photo
      else if(n == 3 && (ocho || saywa_es_0_255(r))) b <- c("rojo", "verde", "azul")
      else if(ocho && n == 4) {
        m <- terra::spatSample(r[[4]], 2000, "regular", na.rm = TRUE)[, 1]
        m <- m[is.finite(m)]
        if(all(m %in% c(0, 255))) b <- c("rojo", "verde", "azul", "otra")
      }
      if(n == 4 && !anyNA(b[1:3]) && is.na(b[4])) b[4] <- "otra"
    }
    data.frame(archivo = archivos[i], capa = seq_len(n),
               nombre = if(n == 1) nombres[i] else paste0(nombres[i], " \u00b7 capa ", seq_len(n), ifelse(nzchar(propio), paste0(" (", propio, ")"), "")),
               banda = b, propio = if(n == 1) ifelse(nzchar(propio), propio, nombres[i]) else propio, stringsAsFactors = FALSE)
  }))
  if(anyNA(capas$banda)) {
    # by the set of names: of the layers, or of the files (one band in each)
    z <- capas$banda %in% "otra"
    for(nom in list(capas$propio, if(length(archivos) > 1 && !anyDuplicated(capas$archivo)) nombres)) {
      if(is.null(nom) || !anyNA(capas$banda)) next
      l <- saywa_banda_letras(nom[!z])
      if(!anyNA(l)) capas$banda[!z] <- l
    }
  }
  capas$propio <- NULL
  if(!is.null(bandas)) {
    if(length(bandas) != nrow(capas)) stop("Indica una banda por capa: hay ", nrow(capas), ".", call. = FALSE)
    if(!all(bandas %in% c("azul", "verde", "rojo", "borde_rojo", "nir", "otra"))) stop("Banda desconocida.", call. = FALSE)
    capas$banda <- bandas
  }
  uso <- capas$banda[!is.na(capas$banda) & capas$banda != "otra"]
  # the same band twice means that the names were not telling
  faltan <- anyNA(capas$banda) || anyDuplicated(uso) > 0 || length(uso) < 2
  hay <- unique(uso)
  x <- saywa_dron_indices()
  ok <- vapply(strsplit(x$bandas, ","), function(b) all(b %in% hay), logical(1))
  list(capas = capas, camara = if(faltan) NA_character_ else if(any(c("nir", "borde_rojo") %in% hay)) "multiespectral" else "rgb",
       faltan = faltan, indices = if(faltan) character(0) else x$id[ok])
}

# a common photo saved with decimals (as some programs do after cropping): from 0
# to 255, and not reflectance (0 to 1) nor the 16 bits of a multispectral camera
saywa_es_0_255 <- function(r) {
  v <- terra::spatSample(r, 5000, "regular", na.rm = TRUE)
  if(!nrow(v)) return(FALSE)
  mx <- vapply(v, max, numeric(1))
  min(v) >= 0 && all(mx <= 255) && all(mx > 30)
}

# the bands over an area, on one grid of cells of about `res` meters
saywa_dron_leer <- function(b, bandas, area, res = NULL, max_celdas = 4e6) {
  cp <- b$capas[match(bandas, b$capas$banda), ]
  out <- NULL
  for(i in seq_len(nrow(cp))) {
    r <- terra::rast(cp$archivo[i])
    capas <- cp$capa[i]
    # the mask of the photo, if it has one
    otras <- b$capas[b$capas$archivo == cp$archivo[i], ]
    masc <- if(nrow(otras) %in% c(4, 2) && identical(otras$banda[nrow(otras)], "otra")) otras$capa[nrow(otras)]
    r <- r[[c(capas, masc)]]
    a <- terra::vect(sf::st_transform(area, terra::crs(r)))
    if(terra::is.lonlat(r)) stop("La foto est\u00e1 en grados: exp\u00f3rtala en UTM.", call. = FALSE)
    e <- terra::intersect(terra::ext(r), terra::ext(a))
    if(is.null(e) || !isTRUE(terra::xmax(e) > terra::xmin(e) && terra::ymax(e) > terra::ymin(e)))
      stop("La foto del dron no cubre tu terreno. Revisa las coordenadas.", call. = FALSE)
    r <- terra::crop(r, e)
    px <- terra::res(r)[1]
    quiere <- max(if(is.null(res)) px else res, sqrt(as.numeric(prod(dim(r)[1:2])) * px^2 / max_celdas))
    f <- max(1, round(quiere / px))
    v <- r[[1]]
    if(!is.null(masc)) v <- terra::mask(v, r[[2]], maskvalues = 0)
    if(f > 1) v <- terra::aggregate(v, f, fun = "mean", na.rm = TRUE)
    out <- if(is.null(out)) v else c(out, if(terra::compareGeom(out, v, stopOnError = FALSE)) v else terra::resample(v, out[[1]], method = "bilinear"))
  }
  names(out) <- bandas
  # black (or white, in a photo) around the flight is not ground
  s <- sum(out)
  cero <- s == 0
  if(all(terra::datatype(terra::rast(cp$archivo[1])) == "INT1U")) cero <- cero | s == 255 * length(bandas)
  terra::mask(out, cero, maskvalues = 1)
}

# threshold between two groups (Otsu, 1979)
saywa_otsu <- function(v, n = 256) {
  v <- v[is.finite(v)]
  if(length(v) < 10 || diff(range(v)) == 0) return(NA_real_)
  q <- stats::quantile(v, c(0.001, 0.999), names = FALSE)
  if(diff(q) == 0) return(NA_real_)
  h <- graphics::hist(pmin(pmax(v, q[1]), q[2]), breaks = seq(q[1], q[2], length.out = n + 1), plot = FALSE)
  p <- h$counts / sum(h$counts); w <- cumsum(p); m <- cumsum(p * h$mids)
  s <- (m[n] * w - m)^2 / (w * (1 - w))
  s[!is.finite(s)] <- 0
  # a flat top (nothing between the two groups): its middle
  mean(h$breaks[-1][s >= max(s) * (1 - 1e-9)])
}

#' Indice de vegetacion con la foto del dron
#'
#' Calcula un indice sobre el ortomosaico, por parcela o en todo el terreno, y
#' separa las plantas del suelo, de modo que se puede leer el valor de las
#' plantas solas y el porcentaje de suelo cubierto.
#'
#' El limite entre plantas y suelo sale solo de los datos (metodo de Otsu), sobre
#' el NDVI si hay infrarrojo o el ExG si la camara es RGB, y se mantiene en un
#' rango razonable (NDVI 0.2 a 0.5; ExG 0.05 a 0.10) para que un campo cerrado o
#' uno desnudo no se partan en dos. Se puede fijar con `umbral`.
#'
#' Los indices RGB cambian con la luz y con los ajustes de la camara: sirven para
#' comparar parcelas dentro de un mismo vuelo, no fechas ni drones distintos.
#' Para comparar fechas hace falta una multiespectral calibrada con panel o
#' sensor de luz.
#'
#' @param area `sf` con las parcelas de [saywa_georef()] o con el terreno.
#' @param archivos Rutas de los GeoTIFF, o el resultado de [saywa_dron_bandas()].
#' @param indice Uno de [saywa_dron_indices()].
#' @param res Tamano de celda en metros. `NULL`: el de la foto, o mayor si el
#'   terreno es grande.
#' @param umbral Limite plantas/suelo (opcional).
#' @param buffer Metros alrededor del area.
#'
#' @return Objeto `saywa_dron_indice`: `indice` y `plantas` (`SpatRaster`),
#'   `info`, `umbral`, `umbral_de`, `area`, `camara` y `avisos`.
#' @export
saywa_dron_indice <- function(area, archivos, indice = "vari", res = NULL, umbral = NULL, buffer = 2) {
  saywa_need("terra")
  if(!inherits(area, c("sf", "sfc")) || is.na(sf::st_crs(area))) stop("El \u00e1rea debe tener coordenadas.", call. = FALSE)
  if(inherits(area, "sfc")) area <- sf::st_sf(geometry = area)
  b <- if(is.list(archivos)) archivos else saywa_dron_bandas(archivos)
  if(isTRUE(b$faltan)) stop("No se reconocen las bandas de la foto: indica cu\u00e1l es cada una.", call. = FALSE)
  indice <- tolower(indice)
  info <- saywa_dron_indices(); info <- info[info$id == indice, ]
  if(!nrow(info)) stop("\u00cdndice desconocido: ", indice, call. = FALSE)
  if(!indice %in% b$indices)
    stop("Con esta c\u00e1mara no se puede calcular ", info$sigla, ": necesita ",
         paste(sub("nir", "infrarrojo", sub("borde_rojo", "borde rojo", strsplit(info$bandas, ",")[[1]])), collapse = " + "), ".", call. = FALSE)
  crs <- terra::crs(terra::rast(b$capas$archivo[1]))
  geo <- sf::st_transform(area, crs)
  hay <- b$capas$banda
  por <- if(all(c("nir", "rojo") %in% hay)) "ndvi" else if(all(c("rojo", "verde", "azul") %in% hay)) "exg" else indice
  usa <- unique(c(strsplit(info$bandas, ",")[[1]], strsplit(saywa_dron_indices()$bandas[saywa_dron_indices()$id == por], ",")[[1]]))
  zona <- sf::st_buffer(sf::st_as_sfc(sf::st_bbox(geo)), buffer)
  x <- saywa_dron_leer(b, usa, zona, res)
  avisos <- character(0)
  mx <- suppressWarnings(max(terra::global(x, "max", na.rm = TRUE)[, 1], na.rm = TRUE))
  if(!is.finite(mx)) stop("La foto no tiene datos sobre tu terreno.", call. = FALSE)
  if(b$camara == "multiespectral" && all(terra::datatype(terra::rast(b$capas$archivo[1])) == "INT1U"))
    avisos <- c(avisos, "La foto multiespectral est\u00e1 en 8 bits: no parece reflectancia calibrada. Sirve para comparar dentro del vuelo, no con otras fechas.")
  if(indice == "savi" && mx > 2)
    stop("El SAVI necesita reflectancia de 0 a 1 y esta foto llega a ", format(round(mx), big.mark = " "), ". Usa NDVI, que no depende de la escala.", call. = FALSE)
  # SAVI adds a constant to the reflectance: leaves reflect 0.3 to 0.6 in infrared
  if(indice == "savi" && isTRUE(stats::quantile(terra::spatSample(x[["nir"]], 20000, "regular", na.rm = TRUE)[, 1], 0.95, names = FALSE) < 0.05))
    stop("La reflectancia de esta foto no est\u00e1 en la escala de 0 a 1 (el infrarrojo no llega a 0.05): el SAVI saldr\u00eda cerca de cero. ",
         "Usa NDVI, que no depende de la escala, o calibra el vuelo con el panel.", call. = FALSE)
  calc <- function(k) {
    R <- if("rojo" %in% usa) x[["rojo"]]; G <- if("verde" %in% usa) x[["verde"]]; B <- if("azul" %in% usa) x[["azul"]]
    N <- if("nir" %in% usa) x[["nir"]]; E <- if("borde_rojo" %in% usa) x[["borde_rojo"]]
    div <- function(a, d) { d[d == 0] <- NA; a / d }
    r <- switch(k, vari = div(G - R, G + R - B), gli = div(2 * G - R - B, 2 * G + R + B),
                exg = div(2 * G - R - B, R + G + B), ngrdi = div(G - R, G + R), ndvi = div(N - R, N + R),
                ndre = div(N - E, N + E), gndvi = div(N - G, N + G), savi = 1.5 * (N - R) / (N + R + 0.5),
                ndwi = div(G - N, G + N))
    # VARI has no bounds (its divisor can be close to 0): out of -1..1 is noise
    r[r < -1 | r > if(k == "savi") 1.5 else if(k == "exg") 2 else 1] <- NA
    names(r) <- k
    r
  }
  ind <- calc(indice); base <- if(por == indice) ind else calc(por)
  auto <- is.null(umbral) || !is.finite(umbral)
  if(auto) {
    lim <- switch(por, ndvi = c(0.2, 0.5), exg = c(0.05, 0.10), c(-Inf, Inf))
    umbral <- saywa_otsu(terra::spatSample(base, 2e5, "regular", na.rm = TRUE)[, 1])
    if(is.na(umbral)) umbral <- mean(lim)
    umbral <- min(max(umbral, lim[1]), lim[2])
  }
  pl <- base > umbral; names(pl) <- "plantas"
  if(b$camara == "rgb")
    avisos <- c(avisos, "Foto RGB: compara parcelas de este mismo vuelo. No la compares con otra fecha ni con el NDVI de sat\u00e9lite.")
  structure(list(indice = ind, plantas = pl, info = info, umbral = umbral, umbral_de = toupper(por), automatico = auto,
                 area = geo, camara = b$camara, avisos = avisos, res = terra::res(ind)[1]), class = "saywa_dron_indice")
}

#' Indice de cada parcela
#'
#' @param x Resultado de [saywa_dron_indice()].
#' @param borde Metros que se quitan del borde de cada parcela, para no medir a
#'   las vecinas.
#'
#' @return `data.frame` con `plots`, `<indice>_media` (toda la parcela),
#'   `<indice>_plantas` (solo donde hay plantas), `<indice>_cv` (variacion dentro
#'   de la parcela, solo plantas: desviacion estandar) y `cobertura_foto` (%).
#' @export
saywa_dron_indice_parcelas <- function(x, borde = 0.25) {
  if(!inherits(x, "saywa_dron_indice")) stop("'x' debe venir de saywa_dron_indice().", call. = FALSE)
  p <- x$area
  id <- if("plots" %in% names(p)) p$plots else seq_len(nrow(p))
  d <- if(borde > 0) suppressWarnings(sf::st_buffer(p, -borde)) else p
  v <- sf::st_is_empty(d); sf::st_geometry(d)[v] <- sf::st_geometry(p)[v]
  e <- terra::extract(c(x$indice, x$plantas), terra::vect(d), ID = TRUE)
  names(e) <- c("ID", "v", "pl")
  k <- factor(e$ID, levels = seq_len(nrow(p))); ok <- is.finite(e$v); hoja <- ok & e$pl %in% 1
  f <- function(v, g, fun) as.numeric(tapply(v, g, fun))
  out <- data.frame(plots = id, media = round(f(e$v[ok], k[ok], mean), 4), plantas = round(f(e$v[hoja], k[hoja], mean), 4),
                    de = round(f(e$v[hoja], k[hoja], stats::sd), 4),
                    cobertura_foto = round(100 * f(as.numeric(e$pl %in% 1)[ok], k[ok], mean), 1))
  names(out)[2:4] <- paste0(x$info$id, c("_media", "_plantas", "_de"))
  # a plot half out of the flight has a mean, but not of the plot
  visto <- f(ok * prod(terra::res(x$indice)), k, sum) / as.numeric(sf::st_area(sf::st_transform(d, sf::st_crs(terra::crs(x$indice)))))
  if(any(h <- !is.na(out[[2]]) & visto %in% visto[which(visto < 0.9)]))
    warning(sum(h), " parcela(s) salen solo en parte en la foto y su promedio es de esa parte: ", paste(utils::head(id[h], 8), collapse = ", "), ".", call. = FALSE)
  if(any(n <- is.na(out[[2]]))) warning(sum(n), " parcela(s) quedan fuera de la foto.", call. = FALSE)
  out
}

#' Mapa del indice del dron
#'
#' @param x Resultado de [saywa_dron_indice()].
#' @param vista `"mapa"` (celda por celda), `"plantas"` (solo plantas; el suelo
#'   en gris) o `"parcelas"` (el promedio de cada parcela).
#' @param label Columna para rotular las parcelas.
#' @param font Letra.
#' @return Un objeto ggplot.
#' @export
saywa_dron_indice_plot <- function(x, vista = c("mapa", "plantas", "parcelas"), label = "plots", font = "sans") {
  vista <- match.arg(vista); font <- saywa_font(font)
  p <- x$area; pal <- c("#a50026", "#f46d43", "#fee08b", "#a6d96a", "#1a9850", "#00572b")
  if(x$info$id == "ndwi") pal <- c("#8c510a", "#dfc27d", "#f5f5f5", "#80cdc1", "#2166ac")
  g <- ggplot2::ggplot()
  if(vista == "parcelas") {
    m <- suppressWarnings(saywa_dron_indice_parcelas(x)); p$valor <- m[[2]]
    lim <- range(p$valor, na.rm = TRUE)
    g <- g + ggplot2::geom_sf(data = p, ggplot2::aes(fill = .data$valor), colour = "white", linewidth = 0.4)
  } else {
    r <- c(x$indice, x$plantas)
    f <- ceiling(sqrt(terra::ncell(r) / (if(saywa_ligero()) 1.5e6 else 4e6)))
    if(f > 1) r <- c(terra::aggregate(r[[1]], f, "mean", na.rm = TRUE), terra::aggregate(r[[2]], f, "modal", na.rm = TRUE))
    d <- terra::as.data.frame(r, xy = TRUE, na.rm = TRUE); names(d) <- c("x", "y", "v", "pl")
    lim <- stats::quantile(d$v, c(0.02, 0.98), names = FALSE)
    if(vista == "plantas") {
      if(any(d$pl == 1)) lim <- stats::quantile(d$v[d$pl == 1], c(0.02, 0.98), names = FALSE)
      d$v[d$pl == 0] <- NA
    }
    d$v <- pmin(pmax(d$v, lim[1]), lim[2])
    # as a picture: every cell of the flight is drawn and it takes a few seconds
    k <- r[[1]]; if(vista == "plantas") k <- terra::mask(k, r[[2]], maskvalues = 0)
    z <- terra::values(k, mat = FALSE); n <- rep(NA_integer_, length(z))
    n[!is.na(terra::values(r[[1]], mat = FALSE))] <- 513L; ok <- is.finite(z); L <- if(diff(lim) == 0) lim + c(-0.01, 0.01) else lim
    n[ok] <- as.integer(1.5 + 511 * pmin(pmax((z[ok] - L[1]) / diff(L), 0), 1))
    im <- saywa_paleta(n, c(grDevices::colorRampPalette(pal)(512), "#D1D1D1"), terra::ncol(k), terra::nrow(k))
    e <- as.vector(terra::ext(k))
    g <- g + ggplot2::geom_point(data = data.frame(x = mean(e[1:2]), y = mean(e[3:4]), v = L), ggplot2::aes(.data$x, .data$y, fill = .data$v), shape = 21, alpha = 0, stroke = 0) +
      saywa_capa_imagen(im, xmin = e[[1]], xmax = e[[2]], ymin = e[[3]], ymax = e[[4]], interpolate = FALSE) +
      ggplot2::expand_limits(x = e[1:2], y = e[3:4]) +
      ggplot2::geom_sf(data = p, fill = NA, colour = "white", linewidth = 0.4)
  }
  if(diff(lim) == 0) lim <- lim + c(-0.01, 0.01)
  if(!is.null(label) && label %in% names(p) && nrow(p) <= 300) {
    xy <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_geometry(p))))
    g <- g + ggplot2::annotate("text", x = xy[, 1], y = xy[, 2], label = as.character(p[[label]]), size = 2.6,
                               family = font, fontface = "bold", colour = if(vista == "parcelas") "black" else "white")
  }
  cm <- x$res * 100
  g + ggplot2::scale_fill_gradientn(name = x$info$sigla, colours = pal, limits = lim, na.value = "grey82") +
    ggplot2::coord_sf(datum = sf::st_crs(p), expand = FALSE) +
    ggplot2::labs(x = NULL, y = NULL, title = paste0(x$info$sigla, " con dron: ", x$info$que),
                  subtitle = paste0(x$info$sigla, " = ", x$info$formula, "  \u00b7  c\u00e1mara ", if(x$camara == "rgb") "RGB" else x$camara,
                                    "  \u00b7  celda ", if(cm < 100) paste(signif(cm, 2), "cm") else paste(signif(cm / 100, 2), "m")),
                  caption = paste0(if(vista == "plantas") sprintf("Gris: suelo (%s \u2264 %.2f). ", x$umbral_de, x$umbral) else "",
                                   x$info$fuente, ". Elaborado con saywa")) +
    ggplot2::theme_bw(base_family = font, base_size = 10) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"), plot.subtitle = ggplot2::element_text(size = 8),
                   axis.text = ggplot2::element_text(size = 6.5), panel.grid = ggplot2::element_line(colour = "grey80", linewidth = 0.15))
}

# picture of the flight for a web map: PNG with transparent borders in Web
# Mercator, and its four corners in degrees
saywa_dron_imagen <- function(archivo, area = NULL, max_px = 2000, x = NULL, buffer = 15) {
  if(is.null(x)) {
    b <- if(is.list(archivo)) archivo else saywa_dron_bandas(archivo)
    if(!all(c("rojo", "verde", "azul") %in% b$capas$banda)) stop("La foto necesita rojo, verde y azul.", call. = FALSE)
    r0 <- terra::rast(b$capas$archivo[1])
    z <- if(is.null(area)) sf::st_as_sfc(sf::st_bbox(c(xmin = terra::xmin(r0), ymin = terra::ymin(r0), xmax = terra::xmax(r0), ymax = terra::ymax(r0)),
                                                     crs = sf::st_crs(terra::crs(r0)))) else
      sf::st_buffer(sf::st_as_sfc(sf::st_bbox(sf::st_transform(area, terra::crs(r0)))), buffer)
    r <- saywa_dron_leer(b, c("rojo", "verde", "azul"), z, max_celdas = max_px^2)
    r <- terra::project(r, "EPSG:3857", method = "bilinear")
    m <- terra::as.array(r)
    # more than 8 bits: stretched to what the photo really uses
    if(max(m, na.rm = TRUE) > 255 || max(m, na.rm = TRUE) <= 2) {
      q <- stats::quantile(m, c(0.01, 0.99), na.rm = TRUE, names = FALSE)
      m <- 255 * (m - q[1]) / max(diff(q), 1e-9)
    }
    m <- pmin(pmax(m / 255, 0), 1)
  } else {
    r <- x$indice
    f <- ceiling(max(dim(r)[1:2]) / max_px); if(f > 1) r <- terra::aggregate(r, f, "mean", na.rm = TRUE)
    r <- terra::project(r, "EPSG:3857", method = "bilinear")
    v <- terra::as.matrix(r, wide = TRUE); q <- stats::quantile(v, c(0.02, 0.98), na.rm = TRUE, names = FALSE)
    k <- grDevices::colorRamp(c("#a50026", "#f46d43", "#fee08b", "#a6d96a", "#1a9850", "#00572b"))
    s <- pmin(pmax((v - q[1]) / max(diff(q), 1e-9), 0), 1); s0 <- s; s0[is.na(s0)] <- 0
    m <- array(k(s0) / 255, c(dim(v), 3)); m[rep(is.na(v), 3)] <- NA
  }
  alfa <- (!is.na(m[, , 1])) * 1; m[is.na(m)] <- 0
  saywa_need("png")
  f <- tempfile("dron_", fileext = ".png")
  png::writePNG(array(c(m, alfa), c(dim(m)[1:2], 4)), f)
  e <- terra::ext(r)
  esq <- sf::st_coordinates(sf::st_transform(sf::st_sfc(
    sf::st_point(c(e[1], e[4])), sf::st_point(c(e[2], e[4])), sf::st_point(c(e[2], e[3])), sf::st_point(c(e[1], e[3])), crs = 3857), 4326))
  list(archivo = f, esquinas = unname(lapply(1:4, function(i) as.numeric(esq[i, 1:2]))))
}

#' Terreno en 3D con la foto del dron
#'
#' Superficie en relieve hecha con el DSM del vuelo, con la foto encima: se ven
#' las plantas, los surcos y los desniveles reales, que el relieve de satelite
#' (30 m) no muestra.
#'
#' @param dsm Ruta del modelo de superficie (GeoTIFF).
#' @param foto Ruta o resultado de [saywa_dron_bandas()] de la foto RGB. `NULL`:
#'   se colorea por altura.
#' @param area `sf` del terreno o las parcelas, para recortar. `NULL`: todo.
#' @param exageracion Veces que se exagera la altura.
#' @param web `TRUE` devuelve un `rglwidget`; `FALSE` abre una ventana.
#' @param max_celdas Lado maximo de la malla.
#' @return Un `rglwidget`, o nada.
#' @export
saywa_dron_superficie <- function(dsm, foto = NULL, area = NULL, exageracion = 1, web = TRUE, max_celdas = 320) {
  # without a window: a computer without X11 (a Mac without XQuartz) needs it set
  # before 'rgl' is loaded
  if(!"rgl" %in% loadedNamespaces() && isTRUE(web)) options(rgl.useNULL = TRUE)
  saywa_need("terra"); saywa_need("rgl")
  r <- if(inherits(dsm, "SpatRaster")) dsm[[1]] else terra::rast(dsm)[[1]]
  if(!nzchar(terra::crs(r))) stop("El DSM no tiene coordenadas.", call. = FALSE)
  if(!is.null(area)) {
    z <- terra::intersect(terra::ext(r), terra::ext(terra::vect(sf::st_buffer(sf::st_as_sfc(sf::st_bbox(sf::st_transform(area, terra::crs(r)))), 3))))
    if(is.null(z)) stop("El DSM no cubre tu terreno.", call. = FALSE)
    r <- terra::crop(r, z)
  }
  f <- ceiling(max(dim(r)[1:2]) / max_celdas); if(f > 1) r <- terra::aggregate(r, f, "mean", na.rm = TRUE)
  h <- terra::as.matrix(r, wide = TRUE); h[h < -500 | h > 9000] <- NA
  if(all(is.na(h))) stop("El DSM no tiene datos en tu terreno.", call. = FALSE)
  x <- terra::xFromCol(r) - terra::xmin(r); y <- terra::yFromRow(r) - terra::ymin(r)
  h <- (h - min(h, na.rm = TRUE)) * exageracion
  z <- t(h)[, rev(seq_along(y)), drop = FALSE]; y <- rev(y)
  if(isTRUE(web)) { old <- options(rgl.useNULL = TRUE); on.exit(options(old), add = TRUE) }
  rgl::open3d(); id <- rgl::cur3d(); if(isTRUE(web)) on.exit(try(rgl::close3d(id), silent = TRUE), add = TRUE)
  rgl::bg3d("white")
  if(is.null(foto)) {
    k <- cut(z, 60, labels = FALSE); col <- grDevices::hcl.colors(60, "viridis")[k]; col[is.na(col)] <- "#ffffff"
    rgl::surface3d(x, y, z, color = col, specular = "black", smooth = TRUE)
  } else {
    b <- if(is.list(foto)) foto else saywa_dron_bandas(foto)
    zona <- sf::st_as_sfc(sf::st_bbox(c(xmin = terra::xmin(r), ymin = terra::ymin(r), xmax = terra::xmax(r), ymax = terra::ymax(r)), crs = sf::st_crs(terra::crs(r))))
    p <- saywa_dron_leer(b, c("rojo", "verde", "azul"), zona, max_celdas = 2.5e6)
    # the photo on the exact rectangle of the relief
    px <- max(1, ceiling(max(dim(p)[1:2]) / 1600))
    lado <- c(round(dim(p)[1] / px), round(dim(p)[2] / px))
    p <- terra::project(p, terra::rast(terra::ext(r), nrows = lado[1], ncols = lado[2], crs = terra::crs(r)), method = "bilinear")
    m <- terra::as.array(p); mx <- max(m, na.rm = TRUE)
    m <- if(mx > 255) m / mx else m / 255
    m[is.na(m)] <- 1
    saywa_need("png")
    t1 <- tempfile(fileext = ".png"); png::writePNG(pmin(pmax(m, 0), 1), t1)
    w <- terra::xmax(r) - terra::xmin(r); a <- terra::ymax(r) - terra::ymin(r)
    rgl::surface3d(x, y, z, color = "white", texture = t1, texture_s = matrix(x / w, length(x), length(y)),
                   texture_t = matrix(y / a, length(x), length(y), byrow = TRUE), specular = "black", lit = FALSE)
  }
  rgl::aspect3d("iso"); rgl::view3d(theta = 0, phi = -50, zoom = 0.65)
  if(isTRUE(web)) return(rgl::rglwidget())
  invisible(NULL)
}
