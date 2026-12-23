#' Export georeferenced plots
#'
#' Save the plots created by [saywa_georef()] in formats used in the field and
#' in GIS software.
#'
#' @param georef `sf` object returned by [saywa_georef()].
#' @param file Character scalar. Output file path. The extension is added
#'   automatically when it is missing.
#' @param format Character scalar. One of `"kml"` (Google Earth and mobile
#'   apps), `"gpx"` (GPS: one waypoint at the center of each plot), `"shp"`
#'   (QGIS / ArcGIS) or `"geojson"` (web maps).
#' @param label Character scalar. Column used as the plot name
#'   (default = `"plots"`).
#' @param info Character scalar. Column used as the plot description, for
#'   example the treatment. When `NULL` no description is added.
#' @param fill Character scalar. Column used to color the plots in the KML
#'   file, for example the treatment. Colors follow the TARPUY palette. When
#'   `NULL` the plots are drawn with a red border only.
#' @param palette Character vector. Colors of the `fill` levels (default =
#'   TARPUY palette), the same used by [saywa_style()].
#'
#' @return The output file path, invisibly.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' plots  <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
#' georef <- saywa_georef(plots, lon = -77.8712, lat = -6.2318, angulo = 20)
#'
#' saywa_export(georef, "ensayo", format = "kml", info = "tratamiento",
#'              fill = "tratamiento")
#' saywa_export(georef, "ensayo", format = "gpx", info = "tratamiento")
#'
#' }

saywa_export <- function(georef,
                         file,
                         format = c("kml", "gpx", "shp", "geojson"),
                         label = "plots",
                         info = NULL,
                         fill = info,
                         palette = c("#86CD80", "#F4CB8C", "#F3BB00",
                                     "#0198CD", "#FE6673")) {

  # param -------------------------------------------------------------------

  format <- match.arg(format)

  if(!inherits(georef, "sf") || is.na(sf::st_crs(georef))) {
    stop("'georef' must be an sf object created by saywa_georef().",
         call. = FALSE)
  }

  if(!is.character(file) || length(file) != 1L || !nzchar(file)) {
    stop("'file' must be a single file path.", call. = FALSE)
  }

  for(column in c(label, info, fill)) {
    if(!column %in% names(georef)) {
      stop("Column '", column, "' not found in 'georef'.", call. = FALSE)
    }
  }

  if(!grepl(paste0("\\.", format, "$"), file, ignore.case = TRUE)) {
    file <- paste0(file, ".", format)
  }

  georef <- sf::st_transform(georef, 4326)

  # overwrite previous files --------------------------------------------------

  if(format == "shp") {
    old <- paste0(sub("\\.shp$", "", file), c(".shp", ".shx", ".dbf", ".prj", ".cpg"))
    file.remove(old[file.exists(old)])
  } else if(file.exists(file)) {
    file.remove(file)
  }

  # name and description -----------------------------------------------------

  name <- as.character(georef[[label]])
  name[is.na(name)] <- ""

  description <- if(is.null(info)) {
    rep("", nrow(georef))
  } else {
    paste(info, georef[[info]], sep = ": ")
  }

  # export --------------------------------------------------------------------

  if(format == "kml") {

    write_kml(
      georef = georef,
      file = file,
      name = name,
      description = description,
      fill = if(is.null(fill)) NULL else georef[[fill]],
      palette = palette
    )

  } else if(format == "gpx") {

    # one waypoint at the center of each plot (computed in meters) -----------

    zone <- floor((mean(sf::st_bbox(georef)[c(1, 3)]) + 180) / 6) + 1
    lat <- mean(sf::st_bbox(georef)[c(2, 4)])
    epsg_utm <- if(lat < 0) 32700 + zone else 32600 + zone

    centers <- georef |>
      sf::st_geometry() |>
      sf::st_transform(epsg_utm) |>
      sf::st_centroid() |>
      sf::st_transform(4326)

    out <- sf::st_sf(name = name, desc = description, geometry = centers)

    sf::st_write(out, file, driver = "GPX", layer = "waypoints",
                 quiet = TRUE)

  } else if(format == "shp") {

    # a Shapefile holds names of 10 characters: they are cut here, without
    # repeats, and a table next to it says which column each one is
    old <- names(sf::st_drop_geometry(georef))
    new <- saywa_nombres_dbf(old)
    names(georef)[match(old, names(georef))] <- new
    sf::st_write(georef, file, quiet = TRUE, layer_options = "ENCODING=UTF-8")
    campos <- paste0(sub("\\.shp$", "", file), "_campos.csv")
    if(file.exists(campos)) file.remove(campos)
    if(any(old != new))
      utils::write.csv(data.frame(campo_shp = new, columna = old), campos, row.names = FALSE, fileEncoding = "UTF-8")

  } else {

    sf::st_write(georef, file, driver = "GeoJSON",
                 quiet = TRUE)
  }

  invisible(file)
}

# kml writer ------------------------------------------------------------------

write_kml <- function(georef, file, name, description, fill = NULL,
                      palette = c("#86CD80", "#F4CB8C", "#F3BB00", "#0198CD",
                                  "#FE6673")) {

  escape <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }

  # kml colors are written as aabbggrr --------------------------------------

  to_kml_color <- function(hex, alpha = "cc") {
    hex <- sub("^#", "", toupper(hex))
    paste0(alpha, substr(hex, 5, 6), substr(hex, 3, 4), substr(hex, 1, 2))
  }

  if(is.null(fill)) {
    fill_color <- rep("00FFFFFF", length(name))
    line_color <- "ff0000ff"
  } else {
    levels <- sort(unique(as.character(fill)))
    palette <- grDevices::colorRampPalette(palette)(length(levels))
    palette <- grDevices::rgb(t(grDevices::col2rgb(palette)), maxColorValue = 255)
    fill_color <- to_kml_color(palette[match(as.character(fill), levels)])
    fill_color[is.na(fill)] <- "cc9a9a9a"   # empty cells in grey
    line_color <- "ff404040"
  }

  coords <- lapply(sf::st_geometry(georef), function(polygon) {
    xy <- sf::st_coordinates(polygon)
    paste(sprintf("%.8f,%.8f,0", xy[, "X"], xy[, "Y"]), collapse = " ")
  })

  placemarks <- vapply(seq_along(name), function(i) {
    paste0(
      "  <Placemark>\n",
      "    <name>", escape(name[i]), "</name>\n",
      "    <description>", escape(description[i]), "</description>\n",
      "    <Style>",
      "<LineStyle><color>", line_color, "</color><width>2</width></LineStyle>",
      "<PolyStyle><color>", fill_color[i], "</color></PolyStyle>",
      "</Style>\n",
      "    <Polygon><outerBoundaryIs><LinearRing><coordinates>",
      coords[[i]],
      "</coordinates></LinearRing></outerBoundaryIs></Polygon>\n",
      "  </Placemark>"
    )
  }, character(1))

  kml <- c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<kml xmlns="http://www.opengis.net/kml/2.2">',
    "<Document>",
    paste0("  <name>", escape(tools::file_path_sans_ext(basename(file))),
           "</name>"),
    placemarks,
    "</Document>",
    "</kml>"
  )

  writeLines(kml, file, useBytes = TRUE)
}

# names that fit in a .dbf: ASCII, 10 characters, no repeats
saywa_nombres_dbf <- function(x) {
  s <- iconv(x, to = "ASCII//TRANSLIT", sub = "")
  s <- gsub("[^A-Za-z0-9]+", "_", gsub("['`^~\"]", "", s))
  s <- gsub("^_+|_+$", "", s)
  s[!nzchar(s)] <- "campo"
  out <- character(0)
  for(k in s) {
    n <- sub("_+$", "", substr(k, 1, 10)); i <- 1
    while(tolower(n) %in% tolower(out)) {
      i <- i + 1; fin <- paste0("_", i)
      n <- paste0(sub("_+$", "", substr(k, 1, 10 - nchar(fin))), fin)
    }
    out <- c(out, n)
  }
  out
}
