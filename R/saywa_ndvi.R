#' NDVI of the trial area from Sentinel-2
#'
#' Downloads the normalized difference vegetation index (NDVI) of the area
#' around the experiment from the most recent Sentinel-2 scene with few clouds,
#' through the public Esri "Sentinel-2 Views" image service (ESA Copernicus
#' data, 10 m pixels, images of the last 14 months). The scene date and its
#' cloud cover are kept, so they can be cited.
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
#'
#' @return A list of class `saywa_ndvi` with `ndvi` (`SpatRaster`, UTM),
#'   `fecha` (`Date`), `nubes` (cloud cover, 0 to 1), `escena` (id) and
#'   `georef` (the plots in UTM).
#'
#' @export

saywa_ndvi <- function(georef, radio = 300, nubes = 0.1) {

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

  # most recent scene with few clouds over the area
  env <- jsonlite::toJSON(list(xmin = bb[1], ymin = bb[2], xmax = bb[3], ymax = bb[4],
                               spatialReference = list(wkid = epsg)), auto_unbox = TRUE)
  q <- paste0(base, "/query?where=", enc(paste("cloudcover <", nubes)),
              "&geometry=", enc(env), "&geometryType=esriGeometryEnvelope",
              "&spatialRel=esriSpatialRelIntersects&inSR=", epsg,
              "&outFields=objectid,acquisitiondate,cloudcover",
              "&orderByFields=", enc("acquisitiondate DESC"),
              "&returnGeometry=false&resultRecordCount=1&f=json")
  res <- tryCatch(jsonlite::fromJSON(get(q)), error = function(e) e)
  if(inherits(res, "error")) {
    stop("No se pudo conectar con el servicio Sentinel-2 de Esri. Revisa tu conexi\u00f3n ",
         "a internet o intenta en unos minutos.", call. = FALSE)
  }
  if(length(res$features) == 0 || NROW(res$features$attributes) == 0) {
    stop("No hay escenas de Sentinel-2 con menos de ", round(nubes * 100),
         "% de nubes en el \u00e1rea. Prueba con 'nubes' m\u00e1s alto.", call. = FALSE)
  }
  at <- res$features$attributes[1, ]

  mosaic <- jsonlite::toJSON(list(mosaicMethod = "esriMosaicLockRaster",
                                  lockRasterIds = list(at$objectid)), auto_unbox = TRUE)
  url <- paste0(base, "/exportImage?bbox=", paste(bb, collapse = ","),
                "&bboxSR=", epsg, "&imageSR=", epsg, "&size=", nx, ",", ny,
                "&format=tiff&pixelType=F32&noData=-9999&interpolation=RSP_NearestNeighbor",
                "&mosaicRule=", enc(mosaic),
                "&renderingRule=", enc('{"rasterFunction":"NDVI Raw"}'), "&f=image")
  file <- tempfile(fileext = ".tif")
  ok <- tryCatch({ get(url, file); TRUE }, error = function(e) FALSE)
  if(!ok) stop("No se pudo descargar la imagen NDVI de Sentinel-2. Intenta de nuevo ",
               "o con un radio menor.", call. = FALSE)

  r <- terra::rast(file)[[1]]
  # place the grid exactly on the requested box, whatever the tiff header says
  r <- terra::rast(terra::values(r, mat = FALSE) |> matrix(nrow = ny, ncol = nx, byrow = TRUE),
                   extent = terra::ext(bb[1], bb[3], bb[2], bb[4]),
                   crs = paste0("EPSG:", epsg))
  r[r < -1 | r > 1] <- NA
  names(r) <- "ndvi"

  structure(list(ndvi = r,
                 fecha = as.Date(as.POSIXct(at$acquisitiondate / 1000, origin = "1970-01-01",
                                            tz = "UTC")),
                 nubes = at$cloudcover, escena = at$objectid, georef = plots),
            class = "saywa_ndvi")
}

# classes used by most agronomic NDVI maps
saywa_ndvi_classes <- function() {
  data.frame(
    desde = c(-1, 0, 0.2, 0.4, 0.6),
    hasta = c(0, 0.2, 0.4, 0.6, 1),
    clase = c("Agua o sin vegetaci\u00f3n", "Suelo desnudo", "Vegetaci\u00f3n escasa",
              "Vegetaci\u00f3n moderada", "Vegetaci\u00f3n densa"),
    color = c("#a50026", "#f46d43", "#fee08b", "#a6d96a", "#1a9850")
  )
}

#' Map sheet of NDVI
#'
#' Sheet with the NDVI of [saywa_ndvi()] in five classes, the plots on top, the
#' share of each class, the scene date and the source, ready for a thesis
#' (save it with [saywa_save()] in A3 or A4).
#'
#' @param x Object returned by [saywa_ndvi()].
#' @param title,project,author,advisor,institution Character scalars. Texts of
#'   the sheet (optional). `title = NULL` uses "Índice de vegetación (NDVI) del
#'   área de estudio".
#' @param suave Logical. Bilinear resampling of the 10 m pixels for display, as
#'   ArcGIS does (default = `TRUE`). It removes the blocks; it adds no detail.
#' @param imagen Logical. High resolution Esri imagery under the index
#'   (default = `TRUE`; needs `maptiles` and internet).
#' @param opacidad Numeric scalar. Opacity of the index over the imagery
#'   (default = 0.75).
#' @param style Output of [saywa_style()].
#'
#' @return A `ggplot` object.
#'
#' @export

saywa_ndvi_map <- function(x, title = NULL,
                           project = NULL, author = NULL, advisor = NULL,
                           institution = NULL, suave = TRUE, imagen = TRUE,
                           opacidad = 0.75, style = saywa_style()) {

  if(is.null(title)) title <- "\u00cdndice de vegetaci\u00f3n (NDVI) del \u00e1rea de estudio"
  if(!inherits(x, "saywa_ndvi")) stop("'x' must be created by saywa_ndvi().", call. = FALSE)

  font <- saywa_font(style$font)
  cl <- saywa_ndvi_classes()
  raw <- terra::as.data.frame(x$ndvi, xy = TRUE, na.rm = TRUE)
  cls <- cut(raw$ndvi, breaks = c(cl$desde, 1.0001), include.lowest = TRUE, right = FALSE)
  pct <- round(100 * as.numeric(table(cls)) / nrow(raw), 1)
  plots <- x$georef

  inside <- terra::extract(x$ndvi, terra::vect(sf::st_union(plots)), touches = TRUE)$ndvi
  inside <- inside[is.finite(inside)]

  # display as ArcGIS does: bilinear resampling of the 10 m pixels (it removes
  # the blocks, it does not add detail) and a continuous colour ramp
  r <- x$ndvi
  if(isTRUE(suave)) r <- terra::disagg(r, fact = 5, method = "bilinear")
  df <- terra::as.data.frame(r, xy = TRUE, na.rm = TRUE)
  df$ndvi <- pmin(pmax(df$ndvi, -0.1), 0.9)   # colours saturate at the ends

  # high resolution imagery under the index, so roads and canals show through
  e <- as.vector(terra::ext(x$ndvi))
  extent <- sf::st_as_sfc(sf::st_bbox(c(xmin = e[["xmin"]], ymin = e[["ymin"]],
                                        xmax = e[["xmax"]], ymax = e[["ymax"]]),
                                      crs = sf::st_crs(plots)))
  under <- if(isTRUE(imagen)) suppressWarnings(saywa_tiles(extent, "satelital")) else NULL

  ramp <- c("#a50026", "#d73027", "#f46d43", "#fdae61", "#fee08b",
            "#d9ef8b", "#a6d96a", "#66bd63", "#1a9850", "#006837")

  main <- ggplot2::ggplot() +
    under +
    ggplot2::geom_raster(data = df, ggplot2::aes(.data$x, .data$y, fill = .data$ndvi),
                         alpha = if(is.null(under)) 1 else opacidad, interpolate = TRUE) +
    ggplot2::scale_fill_gradientn(colours = ramp, limits = c(-0.1, 0.9),
                                  name = "NDVI",
                                  breaks = c(0, 0.2, 0.4, 0.6, 0.8)) +
    ggplot2::geom_sf(data = plots, fill = NA, color = "black", linewidth = 0.9) +
    ggplot2::geom_sf(data = plots, fill = NA, color = "white", linewidth = 0.4) +
    saywa_scalebar(plots |> sf::st_bbox() |> sf::st_as_sfc() |>
                     sf::st_buffer(max(diff(range(df$x)), diff(range(df$y))) / 2.2),
                   font) +
    saywa_north(sf::st_as_sf(extent)) +
    ggplot2::coord_sf(crs = sf::st_crs(plots), datum = sf::st_crs(plots), expand = FALSE) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::guides(fill = ggplot2::guide_colourbar(barheight = ggplot2::unit(5, "cm"),
                                                    barwidth = ggplot2::unit(0.5, "cm"))) +
    ggplot2::theme_bw(base_family = font, base_size = 9) +
    ggplot2::theme(legend.position = c(0.985, 0.02),
                   legend.justification = c(1, 0),
                   legend.background = ggplot2::element_rect(fill = grDevices::adjustcolor("white", 0.85),
                                                            colour = "grey60"),
                   panel.grid = ggplot2::element_line(color = "grey85", linewidth = 0.2),
                   axis.text = ggplot2::element_text(size = 6.5))

  legend <- ggplot2::ggplot(cbind(cl, pct = pct, y = rev(seq_len(nrow(cl))))) +
    ggplot2::geom_tile(ggplot2::aes(x = 0, y = .data$y, fill = .data$color),
                       width = 0.6, height = 0.8, color = "grey30", linewidth = 0.2) +
    ggplot2::scale_fill_identity() +
    ggplot2::geom_text(ggplot2::aes(x = 0.5, y = .data$y,
                                    label = paste0(.data$clase, "\n", format(.data$desde),
                                                   " a ", format(.data$hasta), "  \u00b7  ",
                                                   .data$pct, "% del \u00e1rea")),
                       hjust = 0, family = font, size = 3, lineheight = 0.95) +
    ggplot2::annotate("text", x = -0.3, y = nrow(cl) + 0.9, label = "Clases de NDVI",
                      hjust = 0, family = font, fontface = "bold", size = 3.6) +
    ggplot2::coord_cartesian(xlim = c(-0.4, 4), ylim = c(0.4, nrow(cl) + 1.2), clip = "off") +
    ggplot2::theme_void(base_family = font)

  info_txt <- c(
    paste0("Sat\u00e9lite: Sentinel-2 (ESA Copernicus)"),
    paste0("Fecha de la escena: ", format(x$fecha, "%d/%m/%Y")),
    paste0("Nubosidad de la escena: ", round(100 * x$nubes, 1), "%"),
    "Resoluci\u00f3n: 10 m (bandas B8 y B4)",
    "NDVI = (NIR \u2212 Rojo) / (NIR + Rojo)",
    if(length(inside)) paste0("NDVI medio en el ensayo: ", sprintf("%.2f", mean(inside)),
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

  note <- paste("Con p\u00edxeles de 10 m, el NDVI muestra el vigor del campo y su entorno,",
                "no el de cada parcela.")

  cowplot::ggdraw() +
    cowplot::draw_label(title, x = 0.02, y = 0.965, hjust = 0, fontfamily = font,
                        fontface = "bold", size = 18, colour = style$accent) +
    cowplot::draw_plot(main, x = 0.01, y = 0.05, width = 0.66, height = 0.88) +
    cowplot::draw_plot(legend, x = 0.69, y = 0.55, width = 0.29, height = 0.36) +
    cowplot::draw_plot(side_text(info_txt, 3.1), x = 0.69, y = 0.27, width = 0.29, height = 0.25) +
    cowplot::draw_plot(side_text(people, 3.3, "bold"), x = 0.69, y = 0.09, width = 0.29, height = 0.16) +
    cowplot::draw_label(paste("Fuente: ESA Copernicus Sentinel-2, servicio Sentinel-2 Views de Esri.",
                              "Elaborado con saywa (R).", note),
                        x = 0.02, y = 0.022, hjust = 0, fontfamily = font, size = 7.5,
                        colour = "grey35") +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA))
}
