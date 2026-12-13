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
        x <- sf::st_sf(name = enc2utf8(as.character(x$shapeName)),
                       geometry = sf::st_make_valid(sf::st_geometry(x)))
        sf::st_transform(x, 4326)
      }, error = function(e) NULL)
      if(!is.null(out)) break
    }
    out
  })
}

#' Límites administrativos de cualquier país
#'
#' Límites administrativos con las mismas columnas que los del INEI
#' (`departamento`, `provincia`, `distrito`), para hacer la lámina de
#' ubicación fuera del Perú. Se descargan de geoBoundaries (gbOpen, licencia
#' CC BY 4.0): primer, segundo y, si el país lo tiene, tercer nivel
#' administrativo. Si el país tiene solo dos niveles, el segundo se usa como
#' `provincia` y como `distrito`.
#'
#' @param iso3 Código ISO 3166-1 alfa-3 del país (por ejemplo `"ESP"`).
#'   Con `lon` y `lat`, se busca el país del punto.
#' @param lon,lat Coordenadas de un punto del país (opcional).
#' @param nivel3 Lógico. Descargar el tercer nivel (más detalle, más lento).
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
#' Arma el polígono del terreno a partir de las esquinas tomadas en el campo
#' (por ejemplo con el GPS del celular o copiadas de Google Maps) o de un
#' archivo KML, GPX, GeoJSON, GeoPackage o Shapefile en .zip. Con puntos, se
#' unen en el orden dado; si así los lados se cruzan (puntos tomados en
#' desorden), se ordenan alrededor del centro.
#'
#' @param x Texto con una esquina por línea (`"lat, lon"`, como copia Google
#'   Maps), `data.frame` con `lat` y `lon`, o ruta de un archivo.
#'
#' @return `sfc` con un polígono en WGS 84; atributo `ordenado` (`TRUE` si los
#'   puntos se reordenaron) y `origen`.
#' @export
#' @examples
#' saywa_terreno("-6.2315, -77.8716\n-6.2315, -77.8710\n-6.2321, -77.8710\n-6.2321, -77.8716")
saywa_terreno <- function(x) {
  origen <- "puntos"
  pts <- NULL
  if(is.character(x) && length(x) == 1 && file.exists(x)) {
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
    types <- as.character(sf::st_geometry_type(geoms))
    if(any(types %in% c("POLYGON", "MULTIPOLYGON"))) {
      p <- suppressWarnings(sf::st_cast(geoms[types %in% c("POLYGON", "MULTIPOLYGON")], "POLYGON"))
      s2 <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(s2)), add = TRUE)
      out <- p[which.max(as.numeric(sf::st_area(p)))]
      attr(out, "ordenado") <- FALSE; attr(out, "origen") <- origen
      return(out)
    }
    pts <- sf::st_coordinates(geoms)[, 1:2, drop = FALSE]
  } else if(is.data.frame(x)) {
    pts <- cbind(as.numeric(x$lon), as.numeric(x$lat))
  } else if(is.character(x)) {
    lines <- trimws(unlist(strsplit(paste(x, collapse = "\n"), "\n")))
    lines <- lines[nzchar(lines)]
    num <- lapply(lines, function(l) {
      v <- suppressWarnings(as.numeric(regmatches(l, gregexpr("-?[0-9]+(\\.[0-9]+)?", l))[[1]]))
      if(length(v) >= 2) v[1:2] else c(NA, NA)
    })
    m <- do.call(rbind, num)
    bad <- !stats::complete.cases(m)
    if(any(bad)) stop("No entend\u00ed estas l\u00edneas: ", paste(lines[bad], collapse = " | "),
                      ". Usa 'lat, lon' en cada l\u00ednea.", call. = FALSE)
    pts <- cbind(m[, 2], m[, 1])            # lat, lon -> lon, lat
  }
  if(is.null(pts)) stop("No se reconoci\u00f3 el terreno.", call. = FALSE)
  pts <- pts[!duplicated(round(pts, 7)), , drop = FALSE]
  if(nrow(pts) < 3) stop("Se necesitan al menos 3 esquinas.", call. = FALSE)
  if(any(abs(pts[, 2]) > 90) || any(abs(pts[, 1]) > 180)) {
    stop("Hay coordenadas fuera de rango: revisa que cada l\u00ednea sea 'latitud, longitud'.", call. = FALSE)
  }
  make <- function(m) sf::st_sfc(sf::st_polygon(list(rbind(m, m[1, ]))), crs = 4326)
  poly <- make(pts); ordenado <- FALSE
  if(!sf::st_is_valid(poly)) {
    c0 <- colMeans(pts)
    ang <- atan2(pts[, 2] - c0[2], (pts[, 1] - c0[1]) * cos(c0[2] * pi / 180))
    poly <- make(pts[order(ang), , drop = FALSE]); ordenado <- TRUE
    if(!sf::st_is_valid(poly)) poly <- sf::st_make_valid(poly)
  }
  attr(poly, "ordenado") <- ordenado; attr(poly, "origen") <- origen
  poly
}
