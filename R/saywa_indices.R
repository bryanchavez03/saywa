#' Indices espectrales disponibles
#'
#' Indices que saywa calcula con imagenes reales: los de Sentinel-2 (10 a
#' 20 m) y el VHI de sequia de NOAA (4 km, semanal). Cada uno trae su formula,
#' sus clases de interpretacion y su fuente, para citarlos en la tesis.
#'
#' En el terreno y en el area del ensayo ([saywa_ndvi()] y el plano de la app) se
#' calculan con imagenes corregidas por la atmosfera (nivel 2A). Como fondo del
#' mapa de un distrito se usa el servicio Sentinel-2 Views de Esri (nivel 1C, sin
#' corregir): sirve para ver el patron, no para comparar valores.
#'
#' * `ndvi`: vigor de la vegetacion, (B8 - B4) / (B8 + B4).
#' * `ndre`: clorofila y nitrogeno del cultivo (borde rojo), (B8A - B5) / (B8A + B5);
#'   se satura menos que el NDVI en cultivos densos.
#' * `ndmi`: humedad de la vegetacion (estres hidrico), (B8 - B11) / (B8 + B11).
#' * `ndwi`: agua y encharcamiento (McFeeters), (B3 - B8) / (B3 + B8).
#' * `evi`: vegetacion mejorada (Huete et al. 2002), 2.5 (B8 - B4) / (B8 + 6 B4 - 7.5 B2 + 1);
#'   no se satura en cultivos densos (palma, cacao, bosque).
#' * `savi`: vegetacion ajustada al suelo (Huete 1988), 1.5 (B8 - B4) / (B8 + B4 + 0.5);
#'   para cultivos jovenes o con poca cobertura, donde el suelo se ve.
#' * `gndvi`: NDVI verde (Gitelson et al. 1996), (B8 - B3) / (B8 + B3); sigue la
#'   clorofila y el nitrogeno del cultivo.
#' * `vhi`: indice de salud de la vegetacion (Kogan), combina la condicion
#'   del NDVI y de la temperatura frente a su historia: menos de 40 es sequia.
#'
#' @return Lista con un elemento por indice.
#' @export
saywa_indices <- function() {
  # BandArithmetic counts the 13 bands of the service by position:
  # 1 B1, 2 B2, 3 B3, 4 B4, 5 B5, 6 B6, 7 B7, 8 B8, 9 B8A, 10 B9, 11 B10, 12 B11, 13 B12
  arith <- function(expr) {
    paste0('{"rasterFunction":"BandArithmetic","rasterFunctionArguments":',
           '{"Method":0,"BandIndexes":"', expr, '"},"outputPixelType":"F32"}')
  }
  cls <- function(desde, hasta, clase, color) {
    data.frame(desde = desde, hasta = hasta, clase = clase, color = color)
  }
  s2 <- "Sentinel-2 L1C (ESA Copernicus), servicio Sentinel-2 Views de Esri"
  list(
    ndvi = list(
      sigla = "NDVI", nombre = "\u00cdndice de vegetaci\u00f3n de diferencia normalizada",
      que = "vigor de la vegetaci\u00f3n",
      formula = "NDVI = (NIR \u2212 Rojo) / (NIR + Rojo)", bandas = "B8 y B4", res = "10 m",
      regla = '{"rasterFunction":"NDVI Raw"}', rango = c(-1, 1), limites = c(-0.1, 0.9),
      fuente = s2,
      clases = cls(c(-1, 0, 0.2, 0.4, 0.6), c(0, 0.2, 0.4, 0.6, 1),
                   c("Agua o sin vegetaci\u00f3n", "Suelo desnudo", "Vegetaci\u00f3n escasa",
                     "Vegetaci\u00f3n moderada", "Vegetaci\u00f3n densa"),
                   c("#a50026", "#f46d43", "#fee08b", "#a6d96a", "#1a9850"))),
    ndre = list(
      sigla = "NDRE", nombre = "\u00cdndice de borde rojo",
      que = "clorofila y nitr\u00f3geno del cultivo",
      formula = "NDRE = (NIR\u2082 \u2212 Borde rojo) / (NIR\u2082 + Borde rojo)",
      bandas = "B8A y B5", res = "20 m",
      regla = arith("(B9-B5)/(B9+B5)"), rango = c(-1, 1), limites = c(0, 0.6),
      fuente = s2,
      clases = cls(c(-1, 0.15, 0.25, 0.35, 0.45), c(0.15, 0.25, 0.35, 0.45, 1),
                   c("Sin cultivo o muy bajo", "Clorofila baja", "Clorofila media",
                     "Clorofila alta", "Clorofila muy alta"),
                   c("#8c510a", "#d8b365", "#f6e8c3", "#5ab4ac", "#01665e"))),
    ndmi = list(
      sigla = "NDMI", nombre = "\u00cdndice de humedad de la vegetaci\u00f3n",
      que = "humedad de la vegetaci\u00f3n (estr\u00e9s h\u00eddrico)",
      formula = "NDMI = (NIR \u2212 SWIR) / (NIR + SWIR)", bandas = "B8 y B11", res = "20 m",
      regla = arith("(B8-B12)/(B8+B12)"), rango = c(-1, 1), limites = c(-0.4, 0.6),
      fuente = s2,
      clases = cls(c(-1, -0.2, 0, 0.2, 0.4), c(-0.2, 0, 0.2, 0.4, 1),
                   c("Suelo seco o sin vegetaci\u00f3n", "Estr\u00e9s h\u00eddrico alto",
                     "Humedad media", "Humedad alta", "Sin estr\u00e9s h\u00eddrico"),
                   c("#8c510a", "#dfc27d", "#c7eae5", "#5ab4ac", "#2166ac"))),
    ndwi = list(
      sigla = "NDWI", nombre = "\u00cdndice de agua (McFeeters)",
      que = "agua libre y encharcamiento",
      formula = "NDWI = (Verde \u2212 NIR) / (Verde + NIR)", bandas = "B3 y B8", res = "10 m",
      regla = '{"rasterFunction":"NDWI Raw"}', rango = c(-1, 1), limites = c(-0.7, 0.5),
      fuente = s2,
      clases = cls(c(-1, -0.3, 0, 0.2), c(-0.3, 0, 0.2, 1),
                   c("Vegetaci\u00f3n", "Suelo o vegetaci\u00f3n rala", "Suelo h\u00famedo o encharcado",
                     "Agua libre"),
                   c("#1a9850", "#d9ef8b", "#92c5de", "#2166ac"))),
    # EVI and SAVI add constants to the reflectance: the service gives it times
    # 10000, so 1 is 10000 and 0.5 is 5000
    evi = list(
      sigla = "EVI", nombre = "\u00cdndice de vegetaci\u00f3n mejorado",
      que = "vigor de la vegetaci\u00f3n densa (no se satura)",
      formula = "EVI = 2.5 (NIR \u2212 Rojo) / (NIR + 6 Rojo \u2212 7.5 Azul + 1)",
      bandas = "B8, B4 y B2", res = "10 m",
      regla = arith("2.5*(B8-B4)/(B8+6*B4-7.5*B2+10000)"), rango = c(-1, 1), limites = c(-0.1, 0.8),
      fuente = paste0(s2, "; Huete et al. (2002)"),
      clases = cls(c(-1, 0.1, 0.2, 0.35, 0.5), c(0.1, 0.2, 0.35, 0.5, 1),
                   c("Agua o sin vegetaci\u00f3n", "Vegetaci\u00f3n escasa", "Vegetaci\u00f3n moderada",
                     "Vegetaci\u00f3n densa", "Vegetaci\u00f3n muy densa"),
                   c("#a50026", "#f46d43", "#fee08b", "#a6d96a", "#1a9850"))),
    savi = list(
      sigla = "SAVI", nombre = "\u00cdndice de vegetaci\u00f3n ajustado al suelo",
      que = "vigor de la vegetaci\u00f3n con suelo visible",
      formula = "SAVI = 1.5 (NIR \u2212 Rojo) / (NIR + Rojo + 0.5)",
      bandas = "B8 y B4", res = "10 m",
      regla = arith("1.5*(B8-B4)/(B8+B4+5000)"), rango = c(-1, 1.5), limites = c(-0.1, 0.8),
      fuente = paste0(s2, "; Huete (1988)"),
      clases = cls(c(-1, 0.1, 0.2, 0.35, 0.5), c(0.1, 0.2, 0.35, 0.5, 1.5),
                   c("Agua o sin vegetaci\u00f3n", "Suelo con poca vegetaci\u00f3n", "Vegetaci\u00f3n escasa",
                     "Vegetaci\u00f3n moderada", "Vegetaci\u00f3n densa"),
                   c("#a50026", "#f46d43", "#fee08b", "#a6d96a", "#1a9850"))),
    gndvi = list(
      sigla = "GNDVI", nombre = "\u00cdndice de vegetaci\u00f3n verde",
      que = "clorofila y nitr\u00f3geno del cultivo",
      formula = "GNDVI = (NIR \u2212 Verde) / (NIR + Verde)", bandas = "B8 y B3", res = "10 m",
      regla = arith("(B8-B3)/(B8+B3)"), rango = c(-1, 1), limites = c(0, 0.8),
      fuente = paste0(s2, "; Gitelson et al. (1996)"),
      clases = cls(c(-1, 0.2, 0.4, 0.55, 0.7), c(0.2, 0.4, 0.55, 0.7, 1),
                   c("Sin cultivo", "Clorofila baja", "Clorofila media", "Clorofila alta",
                     "Clorofila muy alta"),
                   c("#8c510a", "#d8b365", "#f6e8c3", "#5ab4ac", "#01665e"))),
    vhi = list(
      sigla = "VHI", nombre = "\u00cdndice de salud de la vegetaci\u00f3n",
      que = "sequ\u00eda agr\u00edcola",
      formula = "VHI = 0.5 VCI + 0.5 TCI (NDVI y temperatura frente a su historia)",
      bandas = "VIIRS", res = "4 km", regla = NULL, rango = c(0, 100), limites = c(0, 100),
      fuente = "NOAA STAR, Blended VHP 4 km (Kogan)",
      clases = cls(c(0, 10, 20, 30, 40), c(10, 20, 30, 40, 100),
                   c("Sequ\u00eda extrema", "Sequ\u00eda severa", "Sequ\u00eda moderada",
                     "Sequ\u00eda leve", "Sin sequ\u00eda"),
                   c("#7f0000", "#d7301f", "#fc8d59", "#fdcc8a", "#1a9850")))
  )
}

saywa_index_info <- function(indice) {
  indice <- tolower(indice)
  info <- saywa_indices()[[indice]]
  if(is.null(info)) {
    stop("\u00cdndice desconocido: '", indice, "'. Usa: ",
         paste(names(saywa_indices()), collapse = ", "), ".", call. = FALSE)
  }
  info$id <- indice
  info
}

# one Sentinel-2 index from the Esri service, on an exact grid
saywa_s2_download <- function(bb, epsg, w, h, info, mosaic, interp = "RSP_BilinearInterpolation") {
  enc <- function(x) utils::URLencode(x, reserved = TRUE)
  url <- paste0(
    "https://sentinel.arcgis.com/arcgis/rest/services/Sentinel2/ImageServer/exportImage?",
    "bbox=", paste(round(bb, 1), collapse = ","),
    "&bboxSR=", epsg, "&imageSR=", epsg, "&size=", w, ",", h,
    "&format=tiff&pixelType=F32&noData=-9999&interpolation=", interp,
    "&mosaicRule=", enc(mosaic),
    "&renderingRule=", enc(info$regla), "&f=image")
  file <- tempfile(fileext = ".tif")
  on.exit(unlink(file), add = TRUE)
  h0 <- curl::new_handle(timeout = 120, connecttimeout = 15,
                         useragent = "saywa R package (github.com/bryanchavez03/saywa)")
  curl::curl_download(url, file, handle = h0, quiet = TRUE)
  r <- terra::rast(file)[[1]]
  v <- matrix(terra::values(r, mat = FALSE), nrow = h, ncol = w, byrow = TRUE)
  r <- terra::rast(v, extent = terra::ext(bb[1], bb[3], bb[2], bb[4]),
                   crs = paste0("EPSG:", epsg))
  r[r < info$rango[1] | r > info$rango[2]] <- NA
  if(all(is.na(terra::values(r)))) stop("la imagen lleg\u00f3 vac\u00eda")
  r
}

# VHI of NOAA (blended VIIRS, 4 km, weekly), only the window that is needed
saywa_vhi_raster <- function(extent) {
  for(p in c("curl", "terra")) saywa_need(p)
  base <- "https://www.star.nesdis.noaa.gov/pub/corp/scsb/wguo/data/Blended_VH_4km/geo_TIFF/"
  h <- curl::new_handle(timeout = 60, connecttimeout = 15)
  html <- rawToChar(curl::curl_fetch_memory(base, handle = h)$content)
  files <- unique(regmatches(html, gregexpr("VHP\\.G04\\.C07\\.[A-Za-z0-9]+\\.P[0-9]{7}\\.VH\\.VHI\\.tif", html))[[1]])
  if(!length(files)) stop("no se encontr\u00f3 el VHI de NOAA")
  per <- sub(".*\\.P([0-9]{7})\\..*", "\\1", files)
  f <- files[which.max(as.numeric(per))]
  p <- max(as.numeric(per))
  year <- p %/% 1000; week <- p %% 1000

  bb <- sf::st_bbox(sf::st_transform(extent, 4326))
  pad <- 0.1
  r <- terra::rast(paste0("/vsicurl/", base, f))
  r <- terra::crop(r, terra::ext(bb[["xmin"]] - pad, bb[["xmax"]] + pad,
                                 bb[["ymin"]] - pad, bb[["ymax"]] + pad))
  r[r < 0 | r > 100] <- NA
  r <- terra::project(r, paste0("EPSG:", sf::st_crs(extent)$epsg), method = "near")
  attr(r, "fecha") <- as.Date(paste0(year, "-01-01")) + (week - 1) * 7
  attr(r, "archivo") <- f
  r
}
