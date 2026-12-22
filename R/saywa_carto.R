#' Cartographic (land-use / base cartography) map from shapefiles or a geodatabase
#'
#' Reads the vector layers the user provides (an ESRI geodatabase `.gdb`, a
#' shapefile `.shp` or a folder with several shapefiles) and assembles a
#' cartographic lamina in the style of an official ArcGIS base map: a study
#' boundary, internal divisions with labels, water bodies, rivers, roads
#' classified by type, and populated places. Everything is editable from the
#' app (which layer plays each role, colors, labels and the text of the
#' cajetin), so the same tool serves any region of Peru or the world.
#'
#' Curved geometries exported by ArcGIS (which plain `sf` cannot read) are
#' linearized through `terra` when it is available.
#'
#' @param fuente Character scalar. Path to a `.gdb`, a `.shp`, or a folder that
#'   contains them (usually the folder where the uploaded `.zip` was expanded).
#' @param limite Character scalar. Name of the layer used as the study
#'   boundary / ambito. Required.
#' @param divisiones,agua,rios,vias,poblados Character scalars or `NULL`. Names
#'   of the layers for internal divisions (provinces, districts), water bodies,
#'   rivers, roads and populated places. `NULL` skips that role.
#' @param div_campo,pob_campo Character scalars or `NULL`. Attribute field with
#'   the label for the divisions and for the populated places.
#' @param pob_cat,pob_valores Field of the populated places and the values of
#'   that field to show (for example, only capitals). `NULL` shows them all.
#' @param pob_etiquetar Logical. Write the names of the populated places (only
#'   when there are 60 or fewer).
#' @param vias_campo Character scalar or `NULL`. Attribute field used to color
#'   the roads by type (for example `NIVVIA`). `NULL` draws them in one color.
#' @param titulo,subtitulo Character scalars. Title and subtitle of the map.
#' @param institucion,fuente_txt,escala Character scalars. Text shown in the
#'   cajetin: institution, data source and scale.
#' @param fecha Character scalar. Date for the cajetin (default = today).
#' @param colores Named character vector with the colors. Recognized names:
#'   `limite`, `relleno`, `division`, `agua`, `rio`, `via`, `poblado`.
#'
#' @return A `ggplot` object (printable and saved with [ggplot2::ggsave()]).
#' @export
#'
#' @examples
#' \dontrun{
#' m <- saywa_carto("mi_zona.gdb", limite = "AmbitosZF",
#'                  divisiones = "Distrito", div_campo = "NOMPROV",
#'                  agua = "MasaAgua", rios = "DrenajeS",
#'                  vias = "ViaTerr", vias_campo = "NIVVIA",
#'                  poblados = "CenPoblado", pob_campo = "NOMBCP",
#'                  titulo = "Mapa base - Mi zona")
#' ggplot2::ggsave("mapa.png", m, width = 12, height = 9, dpi = 300)
#' }
saywa_carto <- function(fuente,
                        limite,
                        divisiones = NULL, div_campo = NULL,
                        agua = NULL,
                        rios = NULL,
                        vias = NULL, vias_campo = NULL,
                        poblados = NULL, pob_campo = NULL,
                        pob_cat = NULL, pob_valores = NULL,
                        pob_etiquetar = FALSE,
                        titulo = "Mapa de cartograf\u00eda b\u00e1sica",
                        subtitulo = "",
                        institucion = "",
                        fuente_txt = "",
                        escala = "",
                        fecha = format(Sys.Date(), "%d/%m/%Y"),
                        colores = NULL) {

  if (missing(limite) || is.null(limite) || !nzchar(limite))
    stop("Indica la capa del l\u00edmite / \u00e1mbito en 'limite'.")

  col <- c(limite = "#d35400", relleno = "#fbfbf7", division = "#9a9a9a",
           agua = "#9ecae1", rio = "#4a78c2", via = "#cc2222",
           poblado = "#333333")
  if (!is.null(colores)) col[names(colores)] <- colores

  # --- read the boundary and set the working CRS ---------------------------
  lim <- .carto_leer(fuente, limite)
  # en grados (lon/lat) se pasa a su zona UTM, para medir en metros
  if (isTRUE(sf::st_is_longlat(lim))) lim <- sf::st_transform(lim, saywa_epsg_utm(lim))
  crs0 <- sf::st_crs(lim)
  rp <- function(x) if (is.null(x)) NULL else sf::st_transform(x, crs0)

  bb <- sf::st_bbox(lim)

  # read, reproject and crop each layer to the boundary (also drops the
  # degenerate vertices ArcGIS exports sometimes carry, which otherwise flood
  # the whole frame)
  rc <- function(x) if (is.null(x)) NULL else .carto_recorte(rp(x), bb)
  div <- if (!is.null(divisiones)) rc(.carto_leer(fuente, divisiones)) else NULL
  ag  <- if (!is.null(agua))       rc(.carto_leer(fuente, agua))       else NULL
  ri  <- if (!is.null(rios))       rc(.carto_leer(fuente, rios))       else NULL
  vi  <- if (!is.null(vias))       rc(.carto_leer(fuente, vias))       else NULL
  po  <- if (!is.null(poblados))   rc(.carto_leer(fuente, poblados))   else NULL

  # --- build the plot, back to front ---------------------------------------
  g <- ggplot2::ggplot()

  # boundary fill (so inner layers sit on a clean background)
  g <- g + ggplot2::geom_sf(data = lim, fill = col[["relleno"]],
                            color = NA)

  if (!is.null(ag))
    g <- g + ggplot2::geom_sf(data = ag, fill = col[["agua"]],
                              color = col[["agua"]], linewidth = 0.1)

  if (!is.null(div))
    g <- g + ggplot2::geom_sf(data = div, fill = NA,
                              color = col[["division"]], linewidth = 0.25)

  if (!is.null(ri))
    g <- g + ggplot2::geom_sf(data = ri, color = col[["rio"]],
                              linewidth = 0.3)

  # roads, optionally classified by type
  if (!is.null(vi)) {
    if (!is.null(vias_campo) && vias_campo %in% names(vi)) {
      tipo <- .carto_via_tipo(vi[[vias_campo]])
      if (all(tipo == "Otra v\u00eda") &&
          length(unique(vi[[vias_campo]])) <= 12) {
        # not the Peruvian 1/2/3 levels: one color per value of the field
        vi$.via <- factor(vi[[vias_campo]])
        esc <- ggplot2::scale_color_discrete(name = "V\u00edas")
      } else {
        vi$.via <- droplevels(tipo)
        esc <- ggplot2::scale_color_manual(
          values = c("V\u00eda nacional" = "#cc2222",
                     "V\u00eda departamental" = "#e8820e",
                     "V\u00eda vecinal" = "#b59a6a",
                     "Otra v\u00eda" = "#9a9a9a"),
          name = "V\u00edas", drop = TRUE)
      }
      g <- g + ggplot2::geom_sf(data = vi, ggplot2::aes(color = .data[[".via"]]),
                                linewidth = 0.35, key_glyph = "path") + esc
    } else {
      g <- g + ggplot2::geom_sf(data = vi, color = col[["via"]],
                                linewidth = 0.3)
    }
  }

  # boundary outline on top
  g <- g + ggplot2::geom_sf(data = sf::st_geometry(lim), fill = NA,
                            color = col[["limite"]], linewidth = 0.9)

  # populated places (optionally filtered to a few categories, e.g. capitals)
  if (!is.null(po) && nrow(po) > 0) {
    if (!is.null(pob_cat) && pob_cat %in% names(po) && !is.null(pob_valores)) {
      keep <- as.character(po[[pob_cat]]) %in% as.character(pob_valores)
      po <- po[keep, ]
    }
    if (nrow(po) > 0) {
      po_pt <- suppressWarnings(sf::st_point_on_surface(po))
      muchos <- nrow(po_pt) > 500
      if (muchos)
        message("SAYWA: hay ", nrow(po_pt), " poblados y el mapa se satura; ",
                "filtra por una categor\u00eda (por ejemplo, capitales).")
      g <- g + ggplot2::geom_sf(data = po_pt, color = col[["poblado"]],
                                size = if (muchos) 0.25 else 0.7,
                                alpha = if (muchos) 0.4 else 1)
      if (isTRUE(pob_etiquetar) && nrow(po_pt) > 60)
        message("SAYWA: hay ", nrow(po_pt), " poblados; los nombres se escriben ",
                "solo hasta 60. Filtra por una categor\u00eda (por ejemplo, capitales).")
      if (isTRUE(pob_etiquetar) && !is.null(pob_campo) &&
          pob_campo %in% names(po_pt) && nrow(po_pt) <= 60) {
        if (requireNamespace("ggrepel", quietly = TRUE)) {
          g <- g + ggrepel::geom_text_repel(
            data = po_pt, ggplot2::aes(label = .data[[pob_campo]],
                                       geometry = .data[["geometry"]]),
            stat = "sf_coordinates", size = 2.6, color = "#222222",
            min.segment.length = 0.2, seed = 2)
        } else {
          g <- g + ggplot2::geom_sf_text(
            data = po_pt, ggplot2::aes(label = .data[[pob_campo]]),
            size = 2.6, color = "#222222")
        }
      }
    }
  }

  # division labels (one per division)
  if (!is.null(div) && !is.null(div_campo) && div_campo %in% names(div)) {
    lab <- .carto_etiquetas(div, div_campo)
    if (!is.null(lab)) {
      if (requireNamespace("ggrepel", quietly = TRUE)) {
        g <- g + ggrepel::geom_text_repel(
          data = lab, ggplot2::aes(label = .data[[div_campo]],
                                   geometry = .data[["geometry"]]),
          stat = "sf_coordinates", size = 3, fontface = "italic",
          color = "#2a2a2a", min.segment.length = 0.3, seed = 1)
      } else {
        g <- g + ggplot2::geom_sf_text(
          data = lab, ggplot2::aes(label = .data[[div_campo]]),
          size = 3, fontface = "italic", color = "#2a2a2a")
      }
    }
  }

  # --- frame, grid and cajetin ---------------------------------------------
  zona <- .carto_zona(crs0)
  cap <- paste(c(if (nzchar(institucion)) institucion,
                 if (nzchar(zona)) zona,
                 if (nzchar(escala)) paste("Escala", escala),
                 if (nzchar(fuente_txt)) paste("Fuente:", fuente_txt),
                 paste("Fecha:", fecha),
                 "SAYWA"),
               collapse = "  |  ")

  pad <- 0.03 * max(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]])
  marco <- c(xmin = bb[["xmin"]] - pad, xmax = bb[["xmax"]] + pad,
             ymin = bb[["ymin"]] - pad, ymax = bb[["ymax"]] + pad)

  marco_sf <- sf::st_as_sfc(sf::st_bbox(marco, crs = crs0))
  g <- g +
    saywa_scalebar(marco_sf, "sans") +
    saywa_north(marco_sf) +
    ggplot2::labs(title = titulo,
                  subtitle = if (nzchar(subtitulo)) subtitulo else NULL,
                  caption = cap, x = NULL, y = NULL) +
    ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 16),
      plot.caption = ggplot2::element_text(hjust = 0, color = "#555555"),
      legend.position = "bottom",
      legend.key = ggplot2::element_rect(fill = "white")) +
    saywa_marco_utm(crs0, marco)

  g
}

# ---------------------------------------------------------------------------
# helpers (not exported)
# ---------------------------------------------------------------------------

# resolve what kind of source we were handed
.carto_source <- function(x) {
  x <- x[1]
  if (grepl("\\.gdb/?$", x, ignore.case = TRUE) &&
      (dir.exists(x) || file.exists(x)))
    return(list(tipo = "gdb", path = sub("/$", "", x)))
  if (grepl("\\.shp$", x, ignore.case = TRUE) && file.exists(x))
    return(list(tipo = "shp", path = x))
  if (dir.exists(x)) {
    gdb <- list.files(x, pattern = "\\.gdb$", full.names = TRUE,
                      include.dirs = TRUE, recursive = TRUE)
    gdb <- gdb[dir.exists(gdb) | file.exists(gdb)]
    if (length(gdb)) return(list(tipo = "gdb", path = gdb[1]))
    shp <- list.files(x, pattern = "\\.shp$", full.names = TRUE,
                      recursive = TRUE)
    if (length(shp)) return(list(tipo = "shpdir", path = x, shps = shp))
  }
  stop("No se encontr\u00f3 una fuente v\u00e1lida (.gdb, .shp o carpeta con ellos).")
}

#' @rdname saywa_carto
#' @param fuente Path to the source (see [saywa_carto()]).
#' @return `saywa_carto_capas()` returns a `data.frame` with the available
#'   layers (name, geometry type and number of records).
#' @export
saywa_carto_capas <- function(fuente) {
  src <- .carto_source(fuente)
  if (src$tipo %in% c("gdb", "shp")) {
    ly <- sf::st_layers(src$path)
    geom <- vapply(seq_along(ly$name), function(i) {
      g <- ly$geomtype[[i]]; if (length(g)) g[1] else NA_character_
    }, character(1))
    out <- data.frame(capa = ly$name, geometria = geom,
                      registros = as.integer(ly$features),
                      stringsAsFactors = FALSE)
  } else {
    out <- data.frame(
      capa = tools::file_path_sans_ext(basename(src$shps)),
      geometria = NA_character_, registros = NA_integer_,
      stringsAsFactors = FALSE)
  }
  out
}

# where a layer lives: file path and layer name (NULL for a shapefile)
.carto_path <- function(fuente, capa) {
  src <- .carto_source(fuente)
  path <- src$path
  layer <- capa
  if (src$tipo == "shpdir") {
    hit <- src$shps[tools::file_path_sans_ext(basename(src$shps)) == capa]
    if (!length(hit)) stop("No existe la capa '", capa, "'.")
    path <- hit[1]; layer <- NULL
  } else if (src$tipo == "shp") {
    layer <- NULL
  }
  list(path = path, layer = layer)
}

#' @rdname saywa_carto
#' @param capa Character scalar. Name of one layer of `fuente`.
#' @return `saywa_carto_campos()` returns the names of the attribute fields of
#'   `capa` (read without its geometry, so it is fast with big layers).
#' @export
saywa_carto_campos <- function(fuente, capa) {
  pl <- .carto_path(fuente, capa)
  if (requireNamespace("terra", quietly = TRUE)) {
    v <- try(suppressWarnings(
      if (is.null(pl$layer)) terra::vect(pl$path, proxy = TRUE)
      else terra::vect(pl$path, layer = pl$layer, proxy = TRUE)), silent = TRUE)
    if (!inherits(v, "try-error")) return(names(v))
  }
  x <- sf::st_read(pl$path, layer = pl$layer, quiet = TRUE)
  setdiff(names(x), attr(x, "sf_column"))
}

#' @rdname saywa_carto
#' @param campo Character scalar. Name of an attribute field of `capa`.
#' @return `saywa_carto_valores()` returns the distinct values of `campo`
#'   (sorted), to choose which places to show.
#' @export
saywa_carto_valores <- function(fuente, capa, campo) {
  x <- .carto_leer(fuente, capa)
  if (!campo %in% names(x)) stop("La capa no tiene el campo '", campo, "'.")
  sort(unique(as.character(sf::st_drop_geometry(x)[[campo]])))
}

# read one layer, linearizing ArcGIS curves via terra when possible
.carto_leer <- function(fuente, capa) {
  pl <- .carto_path(fuente, capa)
  path <- pl$path
  layer <- pl$layer
  x <- NULL
  if (requireNamespace("terra", quietly = TRUE)) {
    v <- try(suppressWarnings(
      if (is.null(layer)) terra::vect(path) else terra::vect(path, layer = layer)),
      silent = TRUE)
    if (!inherits(v, "try-error"))
      x <- try(sf::st_as_sf(v), silent = TRUE)
  }
  if (is.null(x) || inherits(x, "try-error"))
    x <- sf::st_read(path, layer = layer, quiet = TRUE)
  x <- suppressWarnings(sf::st_zm(x, drop = TRUE, what = "ZM"))
  suppressWarnings(sf::st_make_valid(x))
}

# crop a layer to the boundary bbox; drops empty and runaway geometries
.carto_recorte <- function(x, bb) {
  if (is.null(x) || nrow(x) == 0) return(x)
  x <- x[!sf::st_is_empty(x), ]
  if (nrow(x) == 0) return(x)
  x <- tryCatch(suppressWarnings(sf::st_crop(x, bb)),
                error = function(e) x)
  x[!sf::st_is_empty(x), ]
}

# classify Peruvian road levels (NIVVIA 1/2/3) into readable labels
.carto_via_tipo <- function(v) {
  s <- toupper(trimws(as.character(v)))
  out <- rep("Otra v\u00eda", length(s))
  out[s %in% c("1", "NACIONAL", "VIA NACIONAL")]       <- "V\u00eda nacional"
  out[s %in% c("2", "DEPARTAMENTAL", "REGIONAL")]      <- "V\u00eda departamental"
  out[s %in% c("3", "VECINAL", "LOCAL")]               <- "V\u00eda vecinal"
  factor(out, levels = c("V\u00eda nacional", "V\u00eda departamental",
                         "V\u00eda vecinal", "Otra v\u00eda"))
}

# one label point per division (dissolve by the label field)
.carto_etiquetas <- function(div, campo) {
  if (!campo %in% names(div)) return(NULL)
  g <- tryCatch({
    d <- stats::aggregate(div[campo], by = stats::setNames(
      list(div[[campo]]), campo), FUN = function(z) z[1],
      do_union = TRUE)
    suppressWarnings(sf::st_point_on_surface(d))
  }, error = function(e) NULL)
  g
}

# human label for the UTM zone from the CRS
.carto_zona <- function(crs) {
  if (is.na(crs$epsg) && is.null(crs$wkt)) return("")
  wkt <- tryCatch(crs$wkt, error = function(e) "")
  z <- regmatches(wkt, regexpr("UTM zone [0-9]+[A-Z]?", wkt))
  if (length(z) && nzchar(z[1]))
    return(paste("WGS 84 / UTM zona", sub("UTM zone ", "", z[1])))
  if (!is.na(crs$epsg)) return(paste("EPSG:", crs$epsg))
  ""
}
