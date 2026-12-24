saywa_lugar_valido <- function(lon, lat) {
  if (!is.numeric(lat) || length(lat) != 1 || !is.finite(lat) || abs(lat) > 90)
    stop("La latitud debe ser un n\u00famero entre -90 y 90.", call. = FALSE)
  if (!is.numeric(lon) || length(lon) != 1 || !is.finite(lon) || abs(lon) > 180)
    stop("La longitud debe ser un n\u00famero entre -180 y 180.", call. = FALSE)
  invisible(TRUE)
}

# a file of the user read with sf: its errors ("Cannot open ... st_drivers()") say
# nothing to who chose the file
saywa_leer_capa <- function(ruta) {
  x <- tryCatch(suppressWarnings(sf::st_read(ruta, quiet = TRUE)), error = function(e)
    stop("No se pudo leer \"", basename(ruta), "\": el archivo est\u00e1 da\u00f1ado o no es un ",
         toupper(tools::file_ext(ruta)), " de verdad. Vuelve a exportarlo.", call. = FALSE))
  if (!nrow(x)) stop("\"", basename(ruta), "\" no tiene ning\u00fan dibujo adentro.", call. = FALSE)
  x
}

# Terreno a partir de puntos GPS (esquinas): poligono, area, perimetro y
# cuadro de coordenadas UTM, como en un plano perimetrico
saywa_parcela <- function(puntos, lon = "lon", lat = "lat") {
  huecos <- NULL
  # 1. leer: tabla en R, CSV, o archivo GPS (KML, GPX, GeoJSON, SHP)
  if (is.character(puntos) && length(puntos) == 1) {
    ext <- tolower(tools::file_ext(puntos))
    puntos <- if (ext %in% c("csv", "txt")) utils::read.csv(puntos) else
      saywa_leer_capa(puntos)
  }
  if (inherits(puntos, "sfc")) puntos <- sf::st_sf(geometry = puntos)
  # un archivo o dibujo con varios poligonos: se usa el mas grande (antes se
  # juntaban todas las esquinas en un solo poligono cruzado)
  if (inherits(puntos, "sf") &&
      any(as.character(sf::st_geometry_type(puntos)) %in%
          c("POLYGON", "MULTIPOLYGON", "GEOMETRYCOLLECTION"))) {
    g <- sf::st_geometry(sf::st_zm(puntos))
    g <- suppressWarnings(sf::st_collection_extract(g, "POLYGON"))
    g <- suppressWarnings(sf::st_cast(sf::st_cast(g, "MULTIPOLYGON"), "POLYGON"))
    if (length(g) > 1) {
      warning("Hay ", length(g), " pol\u00edgonos: se usa el m\u00e1s grande.", call. = FALSE)
      g <- g[which.max(as.numeric(sf::st_area(g)))]
    }
    # el borde de afuera da los vertices; los huecos (laguna, casa, franja que
    # no es tuya) se descuentan del area
    g4 <- sf::st_transform(g, 4326)[[1]]
    if (length(g4) > 1) huecos <- lapply(g4[-1], function(h) unname(h[, 1:2, drop = FALSE]))
    puntos <- sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(g[[1]][1]), crs = sf::st_crs(g)))
  }
  if (inherits(puntos, "sf")) {
    xy <- sf::st_coordinates(sf::st_transform(sf::st_zm(puntos), 4326))[, 1:2, drop = FALSE]
  } else {
    xy <- cbind(as.numeric(puntos[[lon]]), as.numeric(puntos[[lat]]))
  }
  xy <- xy[stats::complete.cases(xy), , drop = FALSE]
  if (nrow(xy) && (any(abs(xy[, 1]) > 180) || any(abs(xy[, 2]) > 90)))
    stop("Las coordenadas no est\u00e1n en grados. Si son UTM, usa saywa_terreno() con la zona: ",
         "saywa_terreno(puntos, zona = \"18S\").", call. = FALSE)
  # 2. cerrar el poligono (el ultimo punto vuelve al primero)
  if (any(xy[1, ] != xy[nrow(xy), ])) xy <- rbind(xy, xy[1, ])
  if (nrow(xy) < 4) stop("Se necesitan al menos 3 esquinas.", call. = FALSE)
  pol <- sf::st_sfc(sf::st_polygon(list(unname(xy))), crs = 4326)
  if (!saywa_pol_valido(pol)) {
    xy <- saywa_ordenar_esquinas(xy[-nrow(xy), , drop = FALSE])
    xy <- rbind(xy, xy[1, ])
    pol <- sf::st_sfc(sf::st_polygon(list(unname(xy))), crs = 4326)
    warning("Los lados se cruzaban: se ordenaron las esquinas alrededor del centro. ",
            "Revisa que el dibujo sea el de tu terreno.", call. = FALSE)
  }
  if (!is.null(huecos)) pol <- sf::st_sfc(sf::st_polygon(c(list(unname(xy)), huecos)), crs = 4326)
  # 3. zona UTM del terreno
  zona <- floor((mean(xy[, 1]) + 180) / 6) + 1
  epsg <- if (mean(xy[, 2]) < 0) 32700 + zona else 32600 + zona
  utm <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_polygon(list(unname(xy))), crs = 4326), epsg))[, 1:2]
  n <- nrow(utm) - 1
  # lados sobre el elipsoide WGS 84 (distancia real), igual que el area
  s2 <- suppressMessages(sf::sf_use_s2(!requireNamespace("lwgeom", quietly = TRUE)))
  on.exit(suppressMessages(sf::sf_use_s2(s2)))
  esq <- sf::st_cast(sf::st_sfc(sf::st_multipoint(unname(xy)), crs = 4326), "POINT")
  lado <- as.numeric(sf::st_distance(esq[-length(esq)], esq[-1], by_element = TRUE))
  # 4. cuadro de coordenadas (vertice, lado, distancia, este, norte)
  vertices <- data.frame(
    vertice = paste0("V", 1:n),
    lado = paste0("V", 1:n, "-V", c(2:n, 1)),
    distancia_m = round(lado, 2),
    este = round(utm[1:n, 1], 2),
    norte = round(utm[1:n, 2], 2))
  # 5. area sobre el elipsoide WGS 84 (como ArcGIS) si hay lwgeom
  area <- as.numeric(sf::st_area(pol))
  list(poligono = pol, vertices = vertices, area_m2 = round(area, 2),
       area_ha = round(area / 1e4, 4), perimetro_m = round(sum(lado), 2),
       epsg = epsg, huecos = length(huecos))
}

# TRUE only when the outline is certainly valid (s2 can answer NA)
saywa_pol_valido <- function(p) {
  s2 <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2)))
  isTRUE(sf::st_is_valid(p)[1])
}

# corners taken in disorder: around their centre
saywa_ordenar_esquinas <- function(pts) {
  c0 <- colMeans(pts)
  pts[order(atan2(pts[, 2] - c0[2], (pts[, 1] - c0[1]) * cos(c0[2] * pi / 180))), , drop = FALSE]
}

