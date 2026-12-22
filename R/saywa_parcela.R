# Terreno a partir de puntos GPS (esquinas): poligono, area, perimetro y
# cuadro de coordenadas UTM, como en un plano perimetrico
saywa_parcela <- function(puntos, lon = "lon", lat = "lat") {
  # 1. leer: tabla en R, CSV, o archivo GPS (KML, GPX, GeoJSON, SHP)
  if (is.character(puntos) && length(puntos) == 1) {
    ext <- tolower(tools::file_ext(puntos))
    puntos <- if (ext %in% c("csv", "txt")) utils::read.csv(puntos) else
      sf::st_read(puntos, quiet = TRUE)
  }
  if (inherits(puntos, "sfc")) puntos <- sf::st_sf(geometry = puntos)
  if (inherits(puntos, "sf")) {
    xy <- sf::st_coordinates(sf::st_transform(sf::st_zm(puntos), 4326))[, 1:2, drop = FALSE]
  } else {
    xy <- cbind(as.numeric(puntos[[lon]]), as.numeric(puntos[[lat]]))
  }
  xy <- xy[stats::complete.cases(xy), , drop = FALSE]
  # 2. cerrar el poligono (el ultimo punto vuelve al primero)
  if (any(xy[1, ] != xy[nrow(xy), ])) xy <- rbind(xy, xy[1, ])
  if (nrow(xy) < 4) stop("Se necesitan al menos 3 esquinas.", call. = FALSE)
  pol <- sf::st_sfc(sf::st_polygon(list(unname(xy))), crs = 4326)
  if (!sf::st_is_valid(pol))
    warning("Los lados se cruzan: pon las esquinas en orden alrededor del terreno.",
            call. = FALSE)
  # 3. zona UTM del terreno
  zona <- floor((mean(xy[, 1]) + 180) / 6) + 1
  epsg <- if (mean(xy[, 2]) < 0) 32700 + zona else 32600 + zona
  utm <- sf::st_coordinates(sf::st_transform(pol, epsg))[, 1:2]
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
       epsg = epsg)
}

