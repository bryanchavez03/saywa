# Administrative boundaries outside Peru ----------------------------------------
#
# In Peru the sheet uses the official INEI boundaries (geoperu). Anywhere else
# saywa finds the country of the point (Natural Earth, inst/extdata/mundo.gpkg)
# and downloads its administrative units from geoBoundaries (gbOpen, CC BY 4.0,
# https://www.geoboundaries.org): first, second and, when the country has it,
# third level. They are arranged in the same three columns used for Peru.

# names of the three levels in some countries (the rest: generic names)
saywa_admin_levels <- function(iso3) {
  x <- list(
    PER = c("Departamento", "Provincia", "Distrito"),
    BOL = c("Departamento", "Provincia", "Municipio"),
    ECU = c("Provincia", "Cant\u00f3n", "Parroquia"),
    COL = c("Departamento", "Municipio", "Municipio"),
    CHL = c("Regi\u00f3n", "Provincia", "Comuna"),
    ARG = c("Provincia", "Departamento", "Municipio"),
    BRA = c("Estado", "Munic\u00edpio", "Distrito"),
    MEX = c("Estado", "Municipio", "Municipio"),
    ESP = c("Comunidad", "Provincia", "Municipio"),
    USA = c("Estado", "Condado", "Condado"),
    VEN = c("Estado", "Municipio", "Parroquia"),
    PRY = c("Departamento", "Distrito", "Distrito"),
    URY = c("Departamento", "Municipio", "Municipio"),
    GTM = c("Departamento", "Municipio", "Municipio"),
    HND = c("Departamento", "Municipio", "Municipio"),
    NIC = c("Departamento", "Municipio", "Municipio"),
    CRI = c("Provincia", "Cant\u00f3n", "Distrito"),
    PAN = c("Provincia", "Distrito", "Corregimiento"),
    CUB = c("Provincia", "Municipio", "Municipio"),
    DOM = c("Provincia", "Municipio", "Distrito municipal")
  )
  if(!is.null(x[[iso3]])) x[[iso3]] else c("Regi\u00f3n", "Provincia", "Municipio")
}

# country of a point: admin name, Spanish name and ISO3 code
saywa_country_at <- function(lon, lat) {
  w <- saywa_countries()
  if(is.null(w) || !"iso3" %in% names(w)) return(NULL)
  s2 <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2)), add = TRUE)
  p <- sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326)
  hit <- suppressMessages(sf::st_intersects(p, w)[[1]])
  if(!length(hit)) {
    # on the coast the generalised outline can miss the point: nearest country
    d <- suppressMessages(as.numeric(sf::st_distance(p, w)))
    if(min(d) > 0.2) return(NULL)
    hit <- which.min(d)
  }
  sf::st_drop_geometry(w)[hit[1], c("admin", "nombre", "iso3")]
}

# names that the source wrote twice in UTF-8 ("Regi\u00c3\u00b3n" is "Regi\u00f3n")
saywa_sin_mojibake <- function(x) {
  k <- which(grepl("[\u00c2\u00c3\u00c4\u00c5][\u0080-\u00bf]", x))
  for(i in k) {
    y <- iconv(x[i], "UTF-8", "latin1"); if(is.na(y)) next
    Encoding(y) <- "UTF-8"; if(validUTF8(y)) x[i] <- y
  }
  x
}

saywa_geoboundaries <- function(iso3, level) {
  saywa_memo(c("gb", iso3, level), {
    f <- sprintf("geoBoundaries-%s-ADM%d_simplified.geojson", iso3, level)
    urls <- c(
      sprintf("https://media.githubusercontent.com/media/wmgeolab/geoBoundaries/main/releaseData/gbOpen/%s/ADM%d/%s",
              iso3, level, f),
      sprintf("https://github.com/wmgeolab/geoBoundaries/raw/main/releaseData/gbOpen/%s/ADM%d/%s",
              iso3, level, f)
    )
    out <- NULL
    for(u in urls) {
      out <- tryCatch({
        h <- curl::new_handle(timeout = 90, connecttimeout = 15,
                              useragent = "saywa R package")
        r <- curl::curl_fetch_memory(u, handle = h)
        if(r$status_code != 200) stop("HTTP ", r$status_code)
        txt <- rawToChar(r$content)
        Encoding(txt) <- "UTF-8"
        if(!grepl("FeatureCollection", substr(txt, 1, 300), fixed = TRUE)) stop("not geojson")
        tmp <- tempfile(fileext = ".geojson")
        writeLines(txt, tmp, useBytes = TRUE)
        x <- sf::st_read(tmp, quiet = TRUE)
        unlink(tmp)
        x <- sf::st_sf(name = saywa_sin_mojibake(enc2utf8(as.character(x$shapeName))),
                       geometry = saywa_valido(sf::st_geometry(x)))
        sf::st_transform(x, 4326)
      }, error = function(e) NULL)
      if(!is.null(out)) break
    }
    out
  })
}

#' Limites administrativos de cualquier pais
#'
#' Limites administrativos con las mismas columnas que los del INEI
#' (`departamento`, `provincia`, `distrito`), para hacer la lamina de
#' ubicacion fuera del Peru. Se descargan de geoBoundaries (gbOpen, licencia
#' CC BY 4.0): primer, segundo y, si el pais lo tiene, tercer nivel
#' administrativo. Si el pais tiene solo dos niveles, el segundo se usa como
#' `provincia` y como `distrito`.
#'
#' @param iso3 Codigo ISO 3166-1 alfa-3 del pais (por ejemplo `"ESP"`).
#'   Con `lon` y `lat`, se busca el pais del punto.
#' @param lon,lat Coordenadas de un punto del pais (opcional).
#' @param nivel3 Logico. Descargar el tercer nivel (mas detalle, mas lento).
#'
#' @return Objeto `sf` con `departamento`, `provincia`, `distrito`, y los
#'   atributos `pais`, `iso3`, `niveles` y `fuente`; `NULL` si no se pudo
#'   descargar.
#' @export
#' @examples
#' \dontrun{
#' esp <- saywa_limites(lon = -3.70, lat = 40.42)
#' attr(esp, "niveles")
#' }
saywa_limites <- function(iso3 = NULL, lon = NULL, lat = NULL, nivel3 = TRUE) {

  pais <- NULL
  if(is.null(iso3)) {
    if(is.null(lon) || is.null(lat)) stop("Give 'iso3' or 'lon' and 'lat'.", call. = FALSE)
    pais <- saywa_country_at(lon, lat)
    if(is.null(pais)) stop("No country found at that point.", call. = FALSE)
    iso3 <- pais$iso3
  } else {
    w <- saywa_countries()
    if(!is.null(w) && "iso3" %in% names(w)) {
      k <- match(toupper(iso3), w$iso3)
      if(!is.na(k)) pais <- sf::st_drop_geometry(w)[k, c("admin", "nombre", "iso3")]
    }
  }
  iso3 <- toupper(iso3)

  s2 <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2)), add = TRUE)

  a1 <- saywa_geoboundaries(iso3, 1)
  a2 <- saywa_geoboundaries(iso3, 2)
  if(is.null(a1) || is.null(a2)) return(NULL)
  a3 <- if(isTRUE(nivel3)) saywa_geoboundaries(iso3, 3) else NULL

  # the unit of the upper level that contains each unit (a point inside it)
  parent <- function(child, up) {
    pts <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(child)))
    k <- vapply(suppressMessages(sf::st_intersects(pts, up)),
                function(i) if(length(i)) i[1] else NA_integer_, integer(1))
    if(anyNA(k)) {
      miss <- which(is.na(k))
      k[miss] <- suppressMessages(sf::st_nearest_feature(pts[miss], up))
    }
    up$name[k]
  }

  low <- if(!is.null(a3) && nrow(a3) > nrow(a2)) a3 else a2
  out <- sf::st_sf(
    departamento = NA_character_, provincia = NA_character_,
    distrito = low$name, geometry = sf::st_geometry(low))
  if(identical(low, a3)) {
    out$provincia <- parent(low, a2)
    out$departamento <- parent(low, a1)
  } else {
    out$provincia <- low$name
    out$departamento <- parent(low, a1)
  }

  niv <- saywa_admin_levels(iso3)
  if(!identical(low, a3)) niv[3] <- niv[2]
  attr(out, "pais") <- if(!is.null(pais)) enc2utf8(pais$nombre) else iso3
  attr(out, "iso3") <- iso3
  attr(out, "niveles") <- niv
  attr(out, "fuente") <- "geoBoundaries (gbOpen, CC BY 4.0)"
  out
}

#' Terreno desde puntos o un archivo
#'
#' Arma el poligono del terreno a partir de las esquinas tomadas en el campo
#' (por ejemplo con el GPS del celular o copiadas de Google Maps) o de un
#' archivo KML, GPX, GeoJSON, GeoPackage o Shapefile en .zip. Con puntos, se
#' unen en el orden dado; si asi los lados se cruzan (puntos tomados en
#' desorden), se ordenan alrededor del centro.
#'
#' Las esquinas pueden venir en grados decimales (`"-9.35, -75.98"`), en grados,
#' minutos y segundos, o en UTM (`"393012 8966200"`). En UTM hace falta
#' la zona: en `zona`, en una primera linea (`"18S"`) o en cada linea, como las
#' copia Google Earth (`"18 L 393012 m E 8966200 m S"`). `"18S"` es la zona 18
#' del hemisferio sur.
#'
#' @param x Texto con una esquina por linea (`"lat, lon"`, como copia Google
#'   Maps, o `"este norte"` en UTM), `data.frame` con `lat` y `lon` (o `este` y
#'   `norte`), o ruta de un archivo.
#' @param zona Zona UTM de las esquinas, como `"18S"` o `"17N"`. Solo si vienen
#'   en UTM (WGS 84).
#' @param poligonos Si el archivo trae varios poligonos: `"mayor"` usa el mas
#'   grande; `"todos"` los junta en un solo contorno (por ejemplo, las parcelas de
#'   un ensayo).
#'
#' @return `sfc` con un poligono en WGS 84; atributos `ordenado` (`TRUE` si los
#'   puntos se reordenaron), `origen` y `poligonos` (cuantos traia el archivo).
#' @export
#' @examples
#' saywa_terreno("-6.2315, -77.8716\n-6.2315, -77.8710\n-6.2321, -77.8710\n-6.2321, -77.8716")
#' saywa_terreno("393000 8966000\n393200 8966000\n393200 8966150\n393000 8966150", zona = "18S")
saywa_terreno <- function(x, zona = NULL, poligonos = c("mayor", "todos")) {
  poligonos <- match.arg(poligonos)
  origen <- "puntos"
  pts <- NULL
  if(is.character(x) && length(x) == 1 && !grepl("\n", x, fixed = TRUE) && file.exists(x)) {
    origen <- basename(x)
    ext <- tolower(tools::file_ext(x))
    geoms <- if(ext == "gpx") {
      g <- NULL
      for(ly in c("tracks", "routes", "waypoints", "track_points")) {
        g <- tryCatch(sf::st_read(x, layer = ly, quiet = TRUE), error = function(e) NULL)
        if(!is.null(g) && nrow(g) > 0) break
      }
      if(is.null(g) || !nrow(g)) stop("El GPX no tiene puntos ni recorridos.", call. = FALSE)
      sf::st_geometry(sf::st_transform(sf::st_zm(g), 4326))
    } else {
      sf::st_geometry(sf::st_transform(saywa_read_layer(x)$data, 4326))
    }
    geoms <- geoms[!sf::st_is_empty(geoms)]
    if(!length(geoms)) stop("El archivo no tiene formas dibujadas.", call. = FALSE)
    types <- as.character(sf::st_geometry_type(geoms))
    if(any(types %in% c("POLYGON", "MULTIPOLYGON"))) {
      p <- geoms[types %in% c("POLYGON", "MULTIPOLYGON")]
      # by way of MULTIPOLYGON: a direct cast keeps only the first piece
      p <- suppressWarnings(sf::st_cast(sf::st_cast(p, "MULTIPOLYGON"), "POLYGON"))
      s2 <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(s2)), add = TRUE)
      n <- length(p)
      out <- if(n > 1 && poligonos == "todos") {
        u <- suppressMessages(sf::st_union(saywa_valido(p)))
        if(as.character(sf::st_geometry_type(u)) == "POLYGON") u else sf::st_convex_hull(u)
      } else p[which.max(suppressMessages(as.numeric(sf::st_area(p))))]
      attr(out, "ordenado") <- FALSE; attr(out, "origen") <- origen; attr(out, "poligonos") <- n
      return(out)
    }
    pts <- sf::st_coordinates(geoms)[, 1:2, drop = FALSE]
  } else if(is.data.frame(x)) {
    nm <- tolower(names(x)); names(x) <- nm
    if(all(c("lon", "lat") %in% nm)) pts <- cbind(as.numeric(x$lon), as.numeric(x$lat))
    else if(all(c("este", "norte") %in% nm)) pts <- saywa_utm_grados(cbind(as.numeric(x$este), as.numeric(x$norte)), zona)
    else stop("La tabla necesita las columnas 'lat' y 'lon', o 'este' y 'norte'.", call. = FALSE)
  } else if(is.character(x)) {
    pts <- saywa_esquinas_texto(x, zona)
  }
  if(is.null(pts)) stop("No se reconoci\u00f3 el terreno.", call. = FALSE)
  pts <- pts[stats::complete.cases(pts), , drop = FALSE]
  pts <- pts[!duplicated(round(pts, 7)), , drop = FALSE]
  if(nrow(pts) < 3) stop("Se necesitan al menos 3 esquinas.", call. = FALSE)
  if(any(abs(pts[, 2]) > 90) || any(abs(pts[, 1]) > 180)) {
    stop("Hay coordenadas fuera de rango: revisa que cada l\u00ednea sea 'latitud, longitud'.", call. = FALSE)
  }
  # nobody farms south of 60: it is a longitude written in place of the latitude
  # (all of Peru and most of America fall here when they are swapped)
  if(all(pts[, 2] < -60)) {
    stop("Parece que la latitud y la longitud est\u00e1n al rev\u00e9s: esas esquinas caen en la Ant\u00e1rtida. Escribe primero la latitud, por ejemplo -6.2310, -77.8720.", call. = FALSE)
  }
  # in metres, near enough: less than half a metre wide is a line, not a field
  km <- cbind((pts[, 1] - pts[1, 1]) * cos(mean(pts[, 2]) * pi / 180), pts[, 2] - pts[1, 2]) * 111320
  if(min(stats::prcomp(km)$sdev) < 0.15)
    stop("Las esquinas est\u00e1n en una sola l\u00ednea: falta al menos una que le d\u00e9 ancho al terreno.", call. = FALSE)
  make <- function(m) sf::st_sfc(sf::st_polygon(list(rbind(m, m[1, ]))), crs = 4326)
  poly <- make(pts); ordenado <- FALSE
  if(!saywa_pol_valido(poly)) {
    poly <- make(saywa_ordenar_esquinas(pts)); ordenado <- TRUE
    if(!saywa_pol_valido(poly)) poly <- saywa_valido(poly)
  }
  attr(poly, "ordenado") <- ordenado; attr(poly, "origen") <- origen; attr(poly, "poligonos") <- 1L
  poly
}

# "18S", "18 L", "zona 17N": EPSG code of WGS 84 / UTM. S is south here, as it is
# written in Latin America; the other letters are the latitude bands
saywa_zona_epsg <- function(z) {
  z <- toupper(gsub("ZONA|UTM|WGS ?84|[[:space:]]", "", toupper(paste(z, collapse = ""))))
  m <- regmatches(z, regexec("^([0-9]{1,2})([A-Z]?)[A-Z]*$", z))[[1]]
  n <- if(length(m)) as.integer(m[2]) else NA
  if(is.na(n) || n < 1 || n > 60 || !nzchar(m[3]))
    stop("No entend\u00ed la zona UTM: escr\u00edbela como 18S o 17N.", call. = FALSE)
  (if(m[3] %in% c("S", LETTERS[3:13])) 32700L else 32600L) + n
}

saywa_utm_grados <- function(en, zona) {
  if(is.null(zona) || !any(nzchar(zona)))
    stop("Esas coordenadas parecen UTM: falta la zona. Escr\u00edbela en la primera l\u00ednea, por ejemplo 18S ",
         "(Per\u00fa tiene 17S, 18S y 19S).", call. = FALSE)
  epsg <- vapply(zona, saywa_zona_epsg, numeric(1)); epsg <- rep_len(epsg, nrow(en))
  if(any(en[, 1] < 1e5 | en[, 1] > 9e5 | en[, 2] < 0 | en[, 2] > 1e7, na.rm = TRUE))
    stop("En UTM el este va de 100 000 a 900 000 y el norte de 0 a 10 000 000: escribe primero el este y despu\u00e9s el norte.", call. = FALSE)
  out <- en
  for(e in unique(epsg)) out[epsg == e, ] <- sf::sf_project(paste0("EPSG:", e), "EPSG:4326", en[epsg == e, , drop = FALSE], authority_compliant = FALSE)
  out
}

# one corner per line: decimal degrees, degrees-minutes-seconds or UTM
saywa_esquinas_texto <- function(x, zona = NULL) {
  l <- trimws(unlist(strsplit(paste(x, collapse = "\n"), "\r?\n")))
  l <- l[nzchar(l)]
  # a line with only the zone
  solo <- grepl("^(zona|utm|wgs ?84|[[:space:]:])*[0-9]{1,2} ?[A-Za-z]$", l, ignore.case = TRUE)
  if(any(solo)) { if(is.null(zona) || !any(nzchar(zona))) zona <- gsub(":", "", l[solo][1]); l <- l[!solo] }
  num <- function(s) suppressWarnings(as.numeric(regmatches(s, gregexpr("[-+]?[0-9]+(\\.[0-9]+)?", s))[[1]]))
  m <- matrix(NA_real_, length(l), 2); utm <- logical(length(l)); zl <- rep(NA_character_, length(l))
  for(i in seq_along(l)) {
    s <- gsub("\u2212|\u2013", "-", l[i])
    # decimal comma: "-9,35; -75,98" or "-9,35 -75,98"
    if(!grepl(".", s, fixed = TRUE) && length(gregexpr("[0-9],[0-9]", s)[[1]]) == 2 && grepl("[0-9],[0-9]+[; \t]+[-+]?[0-9]+,[0-9]", s))
      s <- gsub("([0-9]),([0-9])", "\\1.\\2", s)
    if(grepl("[0-9] *\u00b0", s)) {
      # 9\u00b021'00.0"S 75\u00b058'48.0"W: each half ends in its letter
      h <- regmatches(s, gregexpr("[-+]?[0-9][^NSEWOnsewo]*[NSEWOnsewo]?", s))[[1]]
      if(length(h) != 2) next
      v <- vapply(h, function(p) {
        n <- num(gsub("([0-9]) *-", "\\1 ", p)); k <- toupper(substr(trimws(p), nchar(trimws(p)), nchar(trimws(p))))
        if(!length(n) || length(n) > 3 || any(abs(n[-1]) >= 60)) return(NA_real_)
        g <- sum(abs(n) / c(1, 60, 3600)[seq_along(n)])
        if(k %in% c("S", "W", "O") || grepl("^ *-", p)) -g else g
      }, numeric(1), USE.NAMES = FALSE)
      k <- toupper(gsub("[^NSEWOnsewo]", "", h))
      m[i, ] <- if(grepl("^[EWO]", k[1])) v else rev(v)      # lon, lat
      next
    }
    # "18 L 393012.00 m E 8966200.00 m S", "18S 393012 8966200"
    z <- regmatches(s, regexec("^ *([0-9]{1,2}) *([A-Za-z])[ ,;]+(.*)$", s))[[1]]
    if(length(z)) {
      s <- z[4]; hem <- toupper(z[3])
      if(grepl("m *S *$", s)) hem <- "S" else if(grepl("m *N *$", s)) hem <- "N"
      zl[i] <- paste0(z[2], hem)
    }
    v <- num(s)
    # a point number in front: "1, 393012, 8966200" or "V1 393012 8966200"
    if(length(v) >= 3 && all(v[2:3] > 1000)) v <- v[2:3]
    if(length(v) < 2) next
    v <- v[1:2]
    if(all(abs(v) > 1000)) { utm[i] <- TRUE; m[i, ] <- v } else m[i, ] <- rev(v)   # lat, lon -> lon, lat
  }
  bad <- !stats::complete.cases(m)
  if(any(bad)) stop("No entend\u00ed estas l\u00edneas: ", paste(l[bad], collapse = " | "),
                    ". Usa 'lat, lon' en cada l\u00ednea, o 'este norte' con la zona UTM.", call. = FALSE)
  if(any(utm)) {
    if(!all(utm)) stop("Hay l\u00edneas en grados y otras en UTM: usa un solo sistema.", call. = FALSE)
    if(any(is.na(zl)) && !is.null(zona) && any(nzchar(zona))) zl[is.na(zl)] <- zona[1]
    m <- saywa_utm_grados(m, if(anyNA(zl)) NULL else zl)
  }
  m
}
