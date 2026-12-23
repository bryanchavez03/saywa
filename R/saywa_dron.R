#' Canopy height of the experiment from drone or LiDAR data
#'
#' Builds the canopy height model (CHM, height of the plants above the ground)
#' of the experiment from a point cloud (`.las`/`.laz`, LiDAR or drone
#' photogrammetry such as WebODM, Pix4D or Agisoft) or from a pair of rasters
#' exported by the photogrammetry software: the surface model (DSM) and the
#' terrain model (DTM).
#'
#' With a point cloud, the ground is classified when the file has no ground
#' points (cloth simulation with `RCSF`, or progressive morphological filter),
#' heights are normalized against the ground (TIN) and the canopy is rasterized
#' with the highest point of each cell. Only the area of the experiment (plus
#' `buffer` meters) is read, so large flights stay manageable.
#'
#' @param georef `sf` object returned by [saywa_georef()].
#' @param nube Character scalar. Path to a `.las` or `.laz` point cloud.
#' @param dsm,dtm Character scalars or `SpatRaster`. Surface and terrain
#'   models (GeoTIFF). Used when `nube` is `NULL`.
#' @param res Numeric scalar. Cell size of the CHM in meters (default = 0.10).
#' @param buffer Numeric scalar. Meters read around the experiment
#'   (default = 3).
#'
#' @return A list of class `saywa_dron` with `chm` (`SpatRaster`, meters),
#'   `nube` (normalized `LAS` or `NULL`), `georef` (plots in the CRS of the
#'   data) and `fuente`.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' plots  <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
#' georef <- saywa_georef(plots, lon = -77.8712, lat = -6.2318)
#'
#' dron <- saywa_dron(georef, nube = "odm_georeferenced_model.laz")
#' # or from the WebODM rasters
#' dron <- saywa_dron(georef, dsm = "dsm.tif", dtm = "dtm.tif")
#'
#' saywa_dron_metrics(dron)
#' saywa_dron_plot(dron)
#' saywa_dron_3d(dron)
#'
#' }

saywa_dron <- function(georef,
                       nube = NULL,
                       dsm = NULL,
                       dtm = NULL,
                       res = 0.10,
                       buffer = 3) {

  if(!inherits(georef, "sf") || is.na(sf::st_crs(georef))) {
    stop("'georef' must be an sf object created by saywa_georef().",
         call. = FALSE)
  }

  if(!is.numeric(res) || length(res) != 1 || is.na(res) || res <= 0) {
    stop("'res' must be a positive number (meters).", call. = FALSE)
  }

  saywa_need("terra")

  if(!is.null(nube)) {
    saywa_dron_nube(georef, nube, res, buffer)
  } else if(!is.null(dsm) && !is.null(dtm)) {
    saywa_dron_raster(georef, dsm, dtm, res, buffer)
  } else {
    stop("Give a point cloud ('nube') or both 'dsm' and 'dtm'.", call. = FALSE)
  }
}

saywa_dron_nube <- function(georef, nube, res, buffer) {

  saywa_need("lidR")

  if(!is.character(nube) || length(nube) != 1 || !file.exists(nube)) {
    stop("Point cloud not found: ", nube, call. = FALSE)
  }

  header <- lidR::readLASheader(nube)
  crs <- sf::st_crs(header)

  if(is.na(crs)) {
    stop("The point cloud has no coordinate system. Export it georeferenced ",
         "(UTM) from the photogrammetry software.", call. = FALSE)
  }

  plots <- sf::st_transform(georef, crs)
  bb <- sf::st_bbox(plots)

  las <- lidR::readLAS(
    nube, select = "xyzc",
    filter = sprintf("-keep_xy %.3f %.3f %.3f %.3f",
                     bb[["xmin"]] - buffer, bb[["ymin"]] - buffer,
                     bb[["xmax"]] + buffer, bb[["ymax"]] + buffer)
  )

  if(lidR::is.empty(las)) {
    stop("The point cloud does not cover the experiment. Check the ",
         "coordinates of the plots and of the flight.", call. = FALSE)
  }

  # drone photogrammetry rarely comes with ground points ----------------------

  if(!any(las$Classification == 2L)) {
    algorithm <- if(requireNamespace("RCSF", quietly = TRUE)) {
      lidR::csf(sloop_smooth = FALSE, class_threshold = 0.1,
                cloth_resolution = 0.5)
    } else {
      lidR::pmf(ws = c(1, 3, 5), th = c(0.1, 0.3, 0.5))
    }
    las <- lidR::classify_ground(las, algorithm, last_returns = FALSE)
  }

  if(sum(las$Classification == 2L) < 3) {
    stop("Could not find the ground in the point cloud.", call. = FALSE)
  }

  las <- lidR::normalize_height(las, lidR::tin())
  # small negative heights are noise of the ground interpolation
  las <- lidR::filter_poi(las, Z > -0.5)
  las$Z[las$Z < 0] <- 0

  chm <- lidR::rasterize_canopy(las, res = res, algorithm = lidR::p2r())
  names(chm) <- "altura"

  structure(list(chm = chm, nube = las, georef = plots, fuente = "nube"),
            class = "saywa_dron")
}

saywa_dron_raster <- function(georef, dsm, dtm, res, buffer) {

  read <- function(x, name) {
    if(inherits(x, "SpatRaster")) return(x[[1]])
    if(!is.character(x) || length(x) != 1 || !file.exists(x)) {
      stop(name, " not found: ", x, call. = FALSE)
    }
    terra::rast(x)[[1]]
  }

  dsm <- read(dsm, "DSM")
  dtm <- read(dtm, "DTM")

  if(!nzchar(terra::crs(dsm))) {
    stop("El DSM no tiene coordenadas: exp\u00f3rtalo georreferenciado (UTM).", call. = FALSE)
  }
  if(!nzchar(terra::crs(dtm))) {
    stop("El DTM no tiene coordenadas: exp\u00f3rtalo georreferenciado (UTM).", call. = FALSE)
  }
  if(terra::is.lonlat(dsm)) {
    stop("El DSM est\u00e1 en grados: exp\u00f3rtalo en UTM, para medir en metros.", call. = FALSE)
  }

  plots <- sf::st_transform(georef, sf::st_crs(terra::crs(dsm)))
  area <- terra::ext(terra::vect(plots)) + buffer

  if(is.null(terra::intersect(terra::ext(dsm), area))) {
    stop("El DSM no cubre tu ensayo. Revisa las coordenadas.", call. = FALSE)
  }

  dsm <- terra::crop(dsm, area)

  if(terra::res(dsm)[1] < res) {
    dsm <- terra::aggregate(dsm, fact = max(1, round(res / terra::res(dsm)[1])),
                            fun = "max", na.rm = TRUE)
  }

  # the DTM is smoother and usually coarser: bring it to the DSM grid
  dtm <- terra::project(dtm, dsm, method = "bilinear")

  chm <- dsm - dtm
  # plants cannot be under the ground: many cells below it mean that the two models
  # are not of the same flight or have another height reference
  q <- terra::spatSample(chm, 20000, "regular", na.rm = TRUE)[, 1]
  if(!length(q)) stop("El DSM y el DTM no se cruzan sobre tu ensayo.", call. = FALSE)
  if(mean(q < -0.1) > 0.2) {
    warning(sprintf("El suelo (DTM) queda por encima de la superficie (DSM) en el %.0f %% del \u00e1rea: ", 100 * mean(q < -0.1)),
            "revisa que los dos sean del mismo vuelo y con la misma referencia de altura, y que no est\u00e9n cambiados.", call. = FALSE)
  } else if(stats::quantile(q, 0.05, names = FALSE) > 0.5) {
    warning(sprintf("Hasta el suelo m\u00e1s bajo sale a %.1f m de altura: ", stats::quantile(q, 0.05, names = FALSE)),
            "o el cultivo cubre todo, o el DSM y el DTM tienen distinta referencia de altura.", call. = FALSE)
  }
  chm <- terra::clamp(chm, lower = 0, values = TRUE)
  names(chm) <- "altura"

  structure(list(chm = chm, nube = NULL, georef = plots, fuente = "raster"),
            class = "saywa_dron")
}

#' Canopy metrics of each plot
#'
#' Summarizes the canopy height model inside each plot. The result has the
#' `plots` column, so it can be joined to the field book of tarpuy and
#' analyzed with yupana.
#'
#' @param dron Object returned by [saywa_dron()].
#' @param min_altura Numeric scalar. Height (m) above which a cell counts as
#'   covered by plants (default = 0.05).
#' @param borde Numeric scalar. Meters removed from the border of each plot
#'   to avoid the effect of the neighbor plots (default = 0.25).
#'
#' @return A data frame with one row per plot: `plots`, `altura_media`,
#'   `altura_p95`, `altura_max`, `cobertura` (percent) and `n` (cells).
#'
#' @export

saywa_dron_metrics <- function(dron, min_altura = 0.05, borde = 0.25) {

  if(!inherits(dron, "saywa_dron")) {
    stop("'dron' must be created by saywa_dron().", call. = FALSE)
  }

  plots <- dron$georef
  id <- if("plots" %in% names(plots)) plots$plots else seq_len(nrow(plots))

  inner <- plots
  if(borde > 0) {
    inner <- suppressWarnings(sf::st_buffer(plots, -borde))
    empty <- sf::st_is_empty(inner)
    sf::st_geometry(inner)[empty] <- sf::st_geometry(plots)[empty]
  }

  values <- terra::extract(dron$chm, terra::vect(inner), ID = TRUE)
  names(values) <- c("ID", "altura")

  stats <- lapply(seq_len(nrow(plots)), function(i) {
    v <- values$altura[values$ID == i]
    v <- v[!is.na(v)]
    if(length(v) == 0) {
      return(data.frame(altura_media = NA_real_, altura_p95 = NA_real_,
                        altura_max = NA_real_, cobertura = NA_real_, n = 0L))
    }
    data.frame(
      altura_media = round(mean(v), 3),
      altura_p95 = round(unname(stats::quantile(v, 0.95)), 3),
      altura_max = round(max(v), 3),
      cobertura = round(100 * mean(v > min_altura), 1),
      n = length(v)
    )
  })

  out <- cbind(data.frame(plots = id), do.call(rbind, stats))

  if(any(out$n == 0)) {
    warning(sum(out$n == 0), " plots have no data (outside the flight).",
            call. = FALSE)
  }

  out
}

#' Map of canopy height of the experiment
#'
#' Figure of the canopy height model with the plots on top, ready for a thesis
#' or an article.
#'
#' @param dron Object returned by [saywa_dron()].
#' @param label Column of the plots used as label (default = `"plots"`).
#' @param title Character scalar. Title of the figure.
#' @param font Character scalar. Font family (default = `"sans"`).
#'
#' @return A `ggplot` object.
#'
#' @export

saywa_dron_plot <- function(dron,
                            label = "plots",
                            title = "Altura del dosel",
                            font = "sans") {

  if(!inherits(dron, "saywa_dron")) {
    stop("'dron' must be created by saywa_dron().", call. = FALSE)
  }

  chm <- dron$chm
  # keep the figure light: about one million cells at most
  cells <- terra::ncell(chm)
  if(cells > 1e6) chm <- terra::aggregate(chm, fact = ceiling(sqrt(cells / 1e6)),
                                          fun = "max", na.rm = TRUE)

  df <- terra::as.data.frame(chm, xy = TRUE, na.rm = TRUE)
  names(df) <- c("x", "y", "altura")

  plots <- dron$georef

  labels <- if(!is.null(label) && label %in% names(plots)) {
    xy <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_geometry(plots))))
    ggplot2::annotate("text", x = xy[, 1], y = xy[, 2],
                      label = as.character(plots[[label]]),
                      family = font, size = 2.6, color = "white",
                      fontface = "bold")
  }

  ggplot2::ggplot() +
    ggplot2::geom_raster(data = df, ggplot2::aes(.data$x, .data$y,
                                                 fill = .data$altura)) +
    ggplot2::geom_sf(data = plots, fill = NA, color = "white", linewidth = 0.4) +
    labels +
    ggplot2::scale_fill_viridis_c(name = "Altura (m)", option = "viridis") +
    ggplot2::coord_sf(datum = sf::st_crs(plots), expand = FALSE) +
    ggplot2::labs(
      title = title,
      subtitle = paste0("Modelo de altura del dosel (",
                        if(dron$fuente == "nube") "nube de puntos" else "DSM \u2212 DTM",
                        ") \u2022 celda ", signif(terra::res(dron$chm)[1], 2), " m"),
      caption = "saywa",
      x = NULL, y = NULL
    ) +
    ggplot2::theme_bw(base_family = font, base_size = 10) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid = ggplot2::element_line(color = "grey80", linewidth = 0.15),
      legend.position = "right"
    )
}

#' Interactive 3D view of the point cloud
#'
#' Opens the normalized point cloud of the experiment in 3D (rotate and zoom
#' with the mouse), colored by height, with the `lidR` viewer.
#'
#' @param dron Object returned by [saywa_dron()] from a point cloud.
#' @param max_puntos Numeric scalar. Points drawn at most; the cloud is thinned
#'   at random above this number (default = 500 000).
#' @param web Logical. When `TRUE`, return an `rglwidget` for web pages and
#'   Shiny instead of opening a window.
#'
#' @return Invisibly, the drawn `LAS`, or an `rglwidget` when `web = TRUE`.
#'
#' @export

saywa_dron_3d <- function(dron, max_puntos = 5e5, web = FALSE) {

  if(!inherits(dron, "saywa_dron") || is.null(dron$nube)) {
    stop("The 3D view needs a point cloud: saywa_dron(georef, nube = ...).",
         call. = FALSE)
  }

  saywa_need("lidR")
  if(!"rgl" %in% loadedNamespaces() && isTRUE(web)) options(rgl.useNULL = TRUE)
  saywa_need("rgl")

  las <- dron$nube
  n <- lidR::npoints(las)

  if(n > max_puntos) {
    keep <- sort(sample.int(n, max_puntos))
    las <- lidR::filter_poi(las, seq_along(Z) %in% keep)
  }

  if(isTRUE(web)) {
    old <- options(rgl.useNULL = TRUE)
    on.exit(options(old), add = TRUE)
  }

  lidR::plot(las, color = "Z", bg = "white", legend = TRUE)

  if(isTRUE(web)) return(rgl::rglwidget())

  invisible(las)
}

saywa_need <- function(pkg) {
  if(!requireNamespace(pkg, quietly = TRUE)) {
    stop("Install '", pkg, "': install.packages(\"", pkg, "\")", call. = FALSE)
  }
}

# column of the point cloud used inside lidR::filter_poi()
utils::globalVariables("Z")
