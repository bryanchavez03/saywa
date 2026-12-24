#' NDVI of the trial area from Sentinel-2
#'
#' Downloads the normalized difference vegetation index (NDVI) of the area
#' around the experiment from the most recent Sentinel-2 scene with few clouds.
#' It uses Level-2A images (reflectance of the ground, corrected for the
#' atmosphere) of the open catalogue Earth Search, so values of different dates
#' can be compared. The scene date and its cloud cover are kept, so they can be
#' cited.
#'
#' If the catalogue does not answer, the public Esri "Sentinel-2 Views" service is
#' used, with a warning: its images are Level-1C, not corrected, and the NDVI comes
#' out lower than the real one.
#'
#' Sentinel-2 pixels are 10 x 10 m: plots smaller than that are not resolved.
#' The index shows the vigour of the field and its surroundings, not of each
#' plot; use drone images for plot-level NDVI.
#'
#' @param georef `sf` object returned by [saywa_georef()].
#' @param radio Numeric scalar. Meters shown around the experiment
#'   (default = 300).
#' @param nubes Numeric scalar. Maximum cloud cover of the scene, from 0 to 1
#'   (default = 0.1).
#' @param indice Character. Sentinel-2 index: `"ndvi"` (default), `"ndre"`
#'   (chlorophyll), `"ndmi"` (vegetation moisture) or `"ndwi"` (water). See
#'   [saywa_indices()].
#'
#' @param despejado Logical. Look for the latest scene in which the field itself is
#'   free of clouds (see [saywa_s2_fechas()]), whatever the clouds of the rest of
#'   the scene. If that map cannot be read, `nubes` decides, with a warning.
#' @param fecha `Date` or `"YYYY-MM-DD"`. Use the image of this day instead of the
#'   latest one. If it cannot be read there is an error: another day is never used
#'   in its place.
#'
#' @return A list of class `saywa_ndvi` with `ndvi` (`SpatRaster`, UTM),
#'   `fecha` (`Date`), `nubes` (cloud cover, 0 to 1), `escena` (id), `nivel`
#'   (`"L2A"`, corrected, or `"L1C"`) and `georef` (the plots in UTM).
#'
#' @export

saywa_ndvi <- function(georef, radio = 300, nubes = 0.1, indice = "ndvi", despejado = FALSE, fecha = NULL) {

  info <- saywa_index_info(indice)
  if(is.null(info$regla)) {
    stop("El ", info$sigla, " (", info$res, ") no sirve para el \u00e1rea del ensayo; ",
         "\u00fasalo como fondo del mapa de ubicaci\u00f3n (fondo = \"vhi\").", call. = FALSE)
  }

  if(!inherits(georef, "sf") || is.na(sf::st_crs(georef))) {
    stop("'georef' must be an sf object created by saywa_georef().", call. = FALSE)
  }
  for(p in c("curl", "jsonlite", "terra")) saywa_need(p)

  # utm of the trial
  ll <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_union(
    sf::st_transform(georef, 4326)))))
  zone <- min(floor((ll[1] + 180) / 6) + 1, 60)
  epsg <- if(ll[2] < 0) 32700 + zone else 32600 + zone
  plots <- sf::st_transform(georef, epsg)
  bb <- sf::st_bbox(plots)
  # whole 10 m pixels around the trial
  bb <- c(floor((bb[["xmin"]] - radio) / 10) * 10, floor((bb[["ymin"]] - radio) / 10) * 10,
          ceiling((bb[["xmax"]] + radio) / 10) * 10, ceiling((bb[["ymax"]] + radio) / 10) * 10)
  nx <- (bb[3] - bb[1]) / 10
  ny <- (bb[4] - bb[2]) / 10

  base <- "https://sentinel.arcgis.com/arcgis/rest/services/Sentinel2/ImageServer"
  get <- function(url, file = NULL) {
    h <- curl::new_handle(timeout = 60, connecttimeout = 10,
                          useragent = "saywa R package (github.com/bryanchavez03/saywa)")
    if(is.null(file)) {
      r <- curl::curl_fetch_memory(url, handle = h)
      if(r$status_code != 200) stop("HTTP ", r$status_code)
      rawToChar(r$content)
    } else {
      curl::curl_download(url, file, handle = h, quiet = TRUE)
    }
  }
  enc <- function(x) utils::URLencode(x, reserved = TRUE)

  # corrected image (Level-2A), from the catalogue of the cloud map
  dia <- NULL; aviso <- NULL
  if(!is.null(fecha)) dia <- list(fecha = as.Date(fecha), nubes_terreno = NA_real_) else if(isTRUE(despejado)) {
    f <- tryCatch(saywa_s2_fechas(plots), error = function(e) NULL)
    k <- f[f$despejada, ]
    if(NROW(k)) dia <- k[1, ] else
      aviso <- paste0(if(is.null(f)) "No se pudo leer el mapa de nubes de tu terreno" else
        "No hay una fecha reciente con tu terreno del todo despejado",
        "; se us\u00f3 la escena m\u00e1s reciente con menos de ", round(nubes * 100),
        " % de nubes. Revisa que no haya una nube encima.")
  }
  l2a <- tryCatch(saywa_s2_l2a(bb, epsg, info$id, fecha = if(!is.null(dia)) dia$fecha, nubes = nubes),
                  error = function(e) e)
  if(is.list(l2a) && !inherits(l2a, "error")) {
    if(!is.null(aviso)) warning(aviso, call. = FALSE)
    r <- l2a$r
    r[r < info$rango[1] | r > info$rango[2]] <- NA
    names(r) <- "ndvi"
    return(structure(list(ndvi = r, indice = info$id, fecha = l2a$fecha, nubes = l2a$nubes, escena = l2a$escena,
                          color = l2a$color, nivel = "L2A",
                          nubes_terreno = if(is.null(dia)) NA_real_ else dia$nubes_terreno, georef = plots),
                     class = "saywa_ndvi"))
  }
  # a date that was asked for is never changed for another one
  if(!is.null(fecha)) stop("No se pudo leer la imagen de Sentinel-2 del ", format(as.Date(fecha), "%d/%m/%Y"),
                           ". Prueba de nuevo en unos minutos o elige otra fecha.", call. = FALSE)
  # no image with so few clouds is an answer; a failed reading is not
  if(is.null(l2a)) stop("No hay escenas de Sentinel-2 con menos de ", round(nubes * 100),
                        "% de nubes en el \u00e1rea. Prueba con 'nubes' m\u00e1s alto.", call. = FALSE)
  warning("No se pudo leer la imagen de Sentinel-2 corregida; se us\u00f3 la de Esri, sin correcci\u00f3n atmosf\u00e9rica: ",
          "el ", info$sigla, " puede salir m\u00e1s bajo que el real. No lo compares con otras fechas ni con tablas; ",
          "intenta de nuevo en unos minutos.", call. = FALSE)

  # latest scene with the field itself clear
  limpia <- NULL
  if(isTRUE(despejado)) {
    limpia <- tryCatch(saywa_s2_despejada(plots), error = function(e) e)
    if(inherits(limpia, "error") || is.null(limpia)) {
      warning(if(is.null(limpia)) "No hay una fecha reciente con tu terreno del todo despejado" else
        "No se pudo leer el mapa de nubes de tu terreno",
        "; se us\u00f3 la escena m\u00e1s reciente con menos de ", round(nubes * 100), " % de nubes. Revisa que no haya una nube encima.", call. = FALSE)
      limpia <- NULL
    }
  }

  # most recent scene with few clouds over the area
  env <- jsonlite::toJSON(list(xmin = bb[1], ymin = bb[2], xmax = bb[3], ymax = bb[4],
                               spatialReference = list(wkid = epsg)), auto_unbox = TRUE)
  q <- paste0(base, "/query?where=", enc(paste("cloudcover <", nubes)),
              "&geometry=", enc(env), "&geometryType=esriGeometryEnvelope",
              "&spatialRel=esriSpatialRelIntersects&inSR=", epsg,
              "&outFields=objectid,acquisitiondate,cloudcover",
              "&orderByFields=", enc("acquisitiondate DESC"),
              "&returnGeometry=false&resultRecordCount=1&f=json")
  res <- if(is.null(limpia)) tryCatch(jsonlite::fromJSON(get(q)), error = function(e) e) else
    list(features = list(attributes = data.frame(objectid = limpia$ids, cloudcover = limpia$nubes,
                                                 acquisitiondate = as.numeric(as.POSIXct(limpia$fecha, tz = "UTC")) * 1000)))
  if(inherits(res, "error")) {
    stop("No se pudo conectar con el servicio Sentinel-2 de Esri. Revisa tu conexi\u00f3n ",
         "a internet o intenta en unos minutos.", call. = FALSE)
  }
  if(length(res$features) == 0 || NROW(res$features$attributes) == 0) {
    stop("No hay escenas de Sentinel-2 con menos de ", round(nubes * 100),
         "% de nubes en el \u00e1rea. Prueba con 'nubes' m\u00e1s alto.", call. = FALSE)
  }
  # the same date can come in two tiles, and one may cover the field only in part:
  # the most complete one is used
  mejor <- NULL
  for(k in seq_len(nrow(res$features$attributes))) {
  at <- res$features$attributes[k, ]

  mosaic <- jsonlite::toJSON(list(mosaicMethod = "esriMosaicLockRaster",
                                  lockRasterIds = list(at$objectid)), auto_unbox = TRUE)
  url <- paste0(base, "/exportImage?bbox=", paste(bb, collapse = ","),
                "&bboxSR=", epsg, "&imageSR=", epsg, "&size=", nx, ",", ny,
                "&format=tiff&pixelType=F32&noData=-9999&interpolation=RSP_NearestNeighbor",
                "&mosaicRule=", enc(mosaic),
                "&renderingRule=", enc(info$regla), "&f=image")
  file <- tempfile(fileext = ".tif")
  ok <- tryCatch({ get(url, file); TRUE }, error = function(e) FALSE)
  if(!ok && k < nrow(res$features$attributes)) next
  if(!ok && !is.null(mejor)) break
  if(!ok) stop("No se pudo descargar el ", info$sigla, " de Sentinel-2. Intenta de nuevo ",
               "o con un radio menor.", call. = FALSE)

  r <- terra::rast(file)[[1]]
  # place the grid exactly on the requested box, whatever the tiff header says
  r <- terra::rast(terra::values(r, mat = FALSE) |> matrix(nrow = ny, ncol = nx, byrow = TRUE),
                   extent = terra::ext(bb[1], bb[3], bb[2], bb[4]),
                   crs = paste0("EPSG:", epsg))
  r[r < info$rango[1] | r > info$rango[2]] <- NA
  lleno <- mean(!is.na(terra::values(r)))
  if(is.null(mejor) || lleno > mejor$lleno) mejor <- list(r = r, at = at, lleno = lleno)
  if(lleno > 0.98) break
  }
  r <- mejor$r; at <- mejor$at
  if(all(is.na(terra::values(r)))) {
    stop("La imagen de ", info$sigla, " lleg\u00f3 vac\u00eda. Prueba con m\u00e1s nubes o m\u00e1s tarde.",
         call. = FALSE)
  }
  names(r) <- "ndvi"   # the slot keeps its name for old code; the index is in $indice

  structure(list(ndvi = r, indice = info$id,
                 fecha = as.Date(as.POSIXct(at$acquisitiondate / 1000, origin = "1970-01-01",
                                            tz = "UTC")),
                 nubes = at$cloudcover, escena = at$objectid, nivel = "L1C",
                 nubes_terreno = if(is.null(limpia)) NA_real_ else limpia$nubes_terreno, georef = plots),
            class = "saywa_ndvi")
}

#' Map sheet of NDVI
#'
#' Sheet with the NDVI of [saywa_ndvi()] in five classes, the plots on top, the
#' share of each class, the scene date and the source, ready for a thesis
#' (save it with [saywa_save()] in A3 or A4).
#'
#' @param x Object returned by [saywa_ndvi()].
#' @param title,project,author,advisor,institution Character scalars. Texts of
#'   the sheet (optional). `title = NULL` uses "Indice de vegetacion (NDVI) del
#'   area de estudio".
#' @param suave Logical. As ArcGIS draws a classified index (default =
#'   `TRUE`): the Sentinel-2 pixels are resampled bilinearly to a finer grid
#'   (1/4 of the pixel) and classed afterwards, so the borders of each class
#'   are smooth curves instead of 10-20 m steps. It adds no detail the
#'   satellite did not see. `FALSE` shows each pixel as it is.
#' @param imagen Logical. High resolution Esri imagery under the index
#'   (default = `TRUE`; needs `maptiles` and internet).
#' @param opacidad Numeric scalar. Opacity of the index over the imagery
#'   (default = 0.85).
#' @param style Output of [saywa_style()].
#'
#' @return A `ggplot` object.
#'
#' @export

saywa_ndvi_map <- function(x, title = NULL,
                           project = NULL, author = NULL, advisor = NULL,
                           institution = NULL, suave = TRUE, imagen = TRUE,
                           opacidad = 0.85, style = saywa_style()) {

  if(!inherits(x, "saywa_ndvi")) stop("'x' must be created by saywa_ndvi().", call. = FALSE)
  info <- saywa_index_info(if(is.null(x$indice)) "ndvi" else x$indice)
  if(is.null(title)) title <- paste0(info$nombre, " (", info$sigla, ") del \u00e1rea de estudio")

  font <- saywa_font(style$font)
  cl <- info$clases
  raw <- terra::as.data.frame(x$ndvi, xy = TRUE, na.rm = TRUE)
  cls <- cut(raw$ndvi, breaks = c(cl$desde, 1.0001), include.lowest = TRUE, right = FALSE)
  pct <- round(100 * as.numeric(table(cls)) / nrow(raw), 1)
  plots <- x$georef

  inside <- terra::extract(x$ndvi, terra::vect(sf::st_union(plots)), touches = TRUE)$ndvi
  inside <- inside[is.finite(inside)]

  # display as ArcGIS does with a classified index: every Sentinel-2 pixel in
  # the colour of its class, sharp, no smoothing (smoothing made it look
  # painted), over the satellite image
  r <- x$ndvi
  # bilinear first, classes after: smooth class borders, as in ArcGIS
  if(isTRUE(suave)) r <- terra::disagg(r, fact = 4, method = "bilinear")
  df <- terra::as.data.frame(r, xy = TRUE, na.rm = TRUE)
  k <- pmin(pmax(findInterval(df$ndvi, cl$desde), 1L), nrow(cl))
  df$clase <- factor(cl$clase[k], levels = cl$clase)
  res <- terra::res(r)

  e <- as.vector(terra::ext(x$ndvi))
  extent <- sf::st_as_sfc(sf::st_bbox(c(xmin = e[["xmin"]], ymin = e[["ymin"]],
                                        xmax = e[["xmax"]], ymax = e[["ymax"]]),
                                      crs = sf::st_crs(plots)))
  under <- if(isTRUE(imagen)) suppressWarnings(saywa_tiles(extent, "satelital")) else NULL
  ext_sf <- sf::st_as_sf(extent)

  main <- ggplot2::ggplot() +
    under +
    # geom_raster: one image, no thin seams between pixels as with tiles
    ggplot2::geom_raster(data = df, ggplot2::aes(.data$x, .data$y, fill = .data$clase),
                         alpha = if(is.null(under)) 1 else opacidad, interpolate = FALSE) +
    ggplot2::scale_fill_manual(values = stats::setNames(cl$color, cl$clase),
                               drop = FALSE, guide = "none") +
    ggplot2::geom_sf(data = plots, fill = NA, color = "black", linewidth = 1.1) +
    ggplot2::geom_sf(data = plots, fill = NA, color = "white", linewidth = 0.5) +
    saywa_scalebar(ext_sf, font) +
    saywa_north(ext_sf, font, style$norte) +
    saywa_marco_diseno(e, diff(e[c("xmin", "xmax")])[[1]] / 24, style$marco, accent = style$accent) +
    ggplot2::coord_sf(crs = sf::st_crs(plots), datum = sf::st_crs(plots), expand = FALSE,
                      xlim = e[c("xmin", "xmax")], ylim = e[c("ymin", "ymax")],
                      label_axes = "ENEN") +
    ggplot2::scale_x_continuous(labels = function(v) saywa_utm_label(v, "E")) +
    ggplot2::scale_y_continuous(labels = function(v) saywa_utm_label(v, "N")) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_bw(base_family = font, base_size = 9) +
    ggplot2::theme(panel.grid = ggplot2::element_line(color = "grey40", linewidth = 0.15),
                   panel.ontop = TRUE,
                   panel.background = ggplot2::element_blank(),
                   panel.border = ggplot2::element_rect(fill = NA, colour = "black", linewidth = 0.8),
                   axis.text = ggplot2::element_text(size = 7.5, colour = "black"),
                   axis.text.y = ggplot2::element_text(angle = 90, hjust = 0.5),
                   axis.text.y.right = ggplot2::element_text(angle = 90, hjust = 0.5),
                   axis.ticks.length = ggplot2::unit(-0.12, "cm"))

  legend <- ggplot2::ggplot(cbind(cl, pct = pct, y = rev(seq_len(nrow(cl))))) +
    ggplot2::geom_tile(ggplot2::aes(x = 0, y = .data$y, fill = .data$color),
                       width = 0.6, height = 0.8, color = "grey30", linewidth = 0.2) +
    ggplot2::scale_fill_identity() +
    ggplot2::geom_text(ggplot2::aes(x = 0.5, y = .data$y,
                                    label = paste0(.data$clase, "\n", format(.data$desde),
                                                   " a ", format(.data$hasta), "  \u00b7  ",
                                                   .data$pct, "% del \u00e1rea")),
                       hjust = 0, family = font, size = 3, lineheight = 0.95) +
    ggplot2::annotate("text", x = -0.3, y = nrow(cl) + 0.9, label = paste("Clases de", info$sigla),
                      hjust = 0, family = font, fontface = "bold", size = 3.6) +
    ggplot2::coord_cartesian(xlim = c(-0.4, 4), ylim = c(0.4, nrow(cl) + 1.2), clip = "off") +
    ggplot2::theme_void(base_family = font)

  info_txt <- c(
    paste0("Sat\u00e9lite: Sentinel-2 (ESA Copernicus)",
           if(identical(x$nivel, "L2A")) ", nivel 2A" else if(identical(x$nivel, "L1C")) ", nivel 1C"),
    if(identical(x$nivel, "L1C")) "Sin correcci\u00f3n atmosf\u00e9rica: valores orientativos",
    paste0("Fecha de la escena: ", format(x$fecha, "%d/%m/%Y")),
    paste0("Nubosidad de la escena: ", round(100 * x$nubes, 1), "%"),
    paste0("Resoluci\u00f3n: ", info$res, " (bandas ", info$bandas, ")"),
    info$formula,
    paste0("Mide: ", info$que),
    if(length(inside)) paste0(info$sigla, " medio en el ensayo: ", sprintf("%.2f", mean(inside)),
                              " (", length(inside), " p\u00edxeles)"),
    paste0("Proyecci\u00f3n: UTM WGS 84 (EPSG:", sf::st_crs(plots)$epsg, ")")
  )
  people <- c(if(!is.null(institution) && nzchar(institution)) toupper(institution),
              if(!is.null(project) && nzchar(project)) paste("Proyecto:", project),
              if(!is.null(author) && nzchar(author)) paste("Tesista:", author),
              if(!is.null(advisor) && nzchar(advisor)) paste("Asesor:", advisor))

  side_text <- function(lines, size, face = "plain") {
    ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0, y = rev(seq_along(lines)), label = lines,
                        hjust = 0, family = font, size = size, fontface = face) +
      ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0.3, max(1, length(lines)) + 0.5),
                               clip = "off") +
      ggplot2::theme_void()
  }

  note <- paste0("Con p\u00edxeles de ", info$res, ", el ", info$sigla,
                 " describe el campo y su entorno, no cada parcela.")

  hoja <- cowplot::ggdraw() +
    cowplot::draw_label(title, x = 0.02, y = 0.965, hjust = 0, fontfamily = font,
                        fontface = "bold", size = 18, colour = style$accent) +
    cowplot::draw_plot(main, x = 0.01, y = 0.05, width = 0.66, height = 0.88) +
    cowplot::draw_plot(legend, x = 0.69, y = 0.55, width = 0.29, height = 0.36) +
    cowplot::draw_plot(side_text(info_txt, 3.1), x = 0.69, y = 0.27, width = 0.29, height = 0.25) +
    cowplot::draw_plot(side_text(people, 3.3, "bold"), x = 0.69, y = 0.09, width = 0.29, height = 0.16) +
    cowplot::draw_label(paste(if(identical(x$nivel, "L2A")) "Fuente: ESA Copernicus Sentinel-2 nivel 2A (reflectancia del suelo), cat\u00e1logo Earth Search." else
                                "Fuente: ESA Copernicus Sentinel-2, servicio Sentinel-2 Views de Esri.",
                              "Elaborado con saywa (R).", note),
                        x = 0.02, y = 0.022, hjust = 0, fontfamily = font, size = 7.5,
                        colour = "grey35") +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA))
  attr(hoja, "saywa_letra") <- font
  hoja
}

# Most recent Sentinel-2 scene with few clouds over a point, for the 3D map:
# list(id, fecha = "dd/mm/aaaa", nubes) or NULL. Same query as saywa_ndvi().
saywa_s2_escena <- function(lon, lat, nubes = c(0.1, 0.3)) {
  if(!requireNamespace("curl", quietly = TRUE) ||
     !requireNamespace("jsonlite", quietly = TRUE)) return(NULL)
  zone <- min(floor((lon + 180) / 6) + 1, 60)
  epsg <- if(lat < 0) 32700 + zone else 32600 + zone
  xy <- sf::st_coordinates(sf::st_transform(
    sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326), epsg))
  env <- jsonlite::toJSON(list(xmin = xy[1, 1] - 50, ymin = xy[1, 2] - 50,
                               xmax = xy[1, 1] + 50, ymax = xy[1, 2] + 50,
                               spatialReference = list(wkid = epsg)), auto_unbox = TRUE)
  enc <- function(x) utils::URLencode(x, reserved = TRUE)
  base <- "https://sentinel.arcgis.com/arcgis/rest/services/Sentinel2/ImageServer"
  for(nb in nubes) {
    q <- paste0(base, "/query?where=", enc(paste("cloudcover <", nb)),
                "&geometry=", enc(env), "&geometryType=esriGeometryEnvelope",
                "&spatialRel=esriSpatialRelIntersects&inSR=", epsg,
                "&outFields=objectid,acquisitiondate,cloudcover",
                "&orderByFields=", enc("acquisitiondate DESC"),
                "&returnGeometry=false&resultRecordCount=1&f=json")
    res <- tryCatch({
      r <- curl::curl_fetch_memory(q, handle = curl::new_handle(
        timeout = 20, connecttimeout = 10,
        useragent = "saywa R package (github.com/bryanchavez03/saywa)"))
      if(r$status_code != 200) NULL else jsonlite::fromJSON(rawToChar(r$content))
    }, error = function(e) NULL)
    at <- res$features$attributes
    if(NROW(at)) {
      return(list(id = at$objectid[1],
                  fecha = format(as.Date(as.POSIXct(at$acquisitiondate[1] / 1000,
                                                    origin = "1970-01-01", tz = "UTC")),
                                 "%d/%m/%Y"),
                  nubes = at$cloudcover[1]))
    }
  }
  NULL
}
