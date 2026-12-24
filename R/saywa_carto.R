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
#' @param uso,uso_campo Character scalars or `NULL`. Polygon layer with the land
#'   use (or the plots of a farm) and its attribute field with the class
#'   (forest, crop, fallow...). Each class gets its color, hectares and
#'   percentage in the legend, clipped to the boundary.
#' @param uso_etiquetar Logical. Write the class and hectares of each land-use
#'   polygon on the map (only when there are 40 or fewer).
#' @param autor,lamina Character scalars. Author and sheet code of the title
#'   block.
#' @param font Character scalar. Font family of the sheet; see
#'   [saywa_letras_disponibles()].
#' @param norte,diseno Character scalar. North and frame of the map: the values of
#'   `norte` and `marco` in [saywa_style()].
#' @param nombres_oficiales Logical. When the label field of the divisions holds
#'   Peruvian UBIGEO codes (2, 4 or 6 digits), write the official name of the
#'   department, province or district instead (needs the `geoperu` package).
#' @param titulo,subtitulo Character scalars. Title and subtitle of the map.
#' @param institucion,fuente_txt Character scalars. Institution and data source
#'   shown in the sheet.
#' @param escala Scale of the map, such as `"1:500 000"` or `500000`. Empty (the
#'   default) uses the largest usual scale at which the area fits; the printed
#'   scale is always the drawn one, on an A3 sheet (42 x 29.7 cm).
#' @param fecha Character scalar. Date for the cajetin (default = today).
#' @param colores Named character vector with the colors. Recognized names:
#'   `limite`, `relleno`, `division`, `agua`, `rio`, `via`, `poblado`.
#'
#' @return A `ggplot` object laid out for an A3 sheet; save it with
#'   [saywa_save()].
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
#' saywa_save(m, "mapa.png", paper = "A3")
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
                        uso = NULL, uso_campo = NULL, uso_etiquetar = TRUE,
                        titulo = "Mapa de cartograf\u00eda b\u00e1sica",
                        subtitulo = "",
                        institucion = "",
                        fuente_txt = "",
                        escala = "",
                        fecha = format(Sys.Date(), "%d/%m/%Y"),
                        autor = "", lamina = "C-01",
                        nombres_oficiales = TRUE, colores = NULL,
                        font = "sans", norte = "flecha", diseno = "simple") {
  norte <- match.arg(norte, eval(formals(saywa_style)$norte)); diseno <- match.arg(diseno, eval(formals(saywa_style)$marco))
  fam <- saywa_font(font)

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
  us  <- if (!is.null(uso)) .carto_uso(rp(.carto_leer(fuente, uso)), lim, uso_campo) else NULL

  # hoja A3: el mapa mide 26 x 25.6 cm y su marco sale de una escala redonda
  mapa_w <- 26; mapa_h <- 25.6
  me <- saywa_marco_escala(bb, 0.02 * max(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]]),
                           mapa_w, mapa_h, saywa_leer_escala(escala))
  marco <- me$marco
  ley <- list()  # filas de la leyenda, en el orden en que se dibujan

  # --- build the plot, back to front ---------------------------------------
  g <- ggplot2::ggplot()

  # boundary fill (so inner layers sit on a clean background)
  g <- g + ggplot2::geom_sf(data = lim, fill = col[["relleno"]],
                            color = NA)

  if (!is.null(us)) {
    g <- g + ggplot2::geom_sf(data = us$sf, fill = us$sf$.color, color = "grey25",
                              linewidth = 0.2)
    pts <- .carto_puntos_palma(us, me$escala)
    if (!is.null(pts))
      g <- g + ggplot2::geom_sf(data = pts, color = "#2e9e1f", size = 0.55, shape = 16)
  }

  if (!is.null(ag) && nrow(ag)) {
    g <- g + ggplot2::geom_sf(data = ag, fill = col[["agua"]],
                              color = col[["agua"]], linewidth = 0.1)
    ley$agua <- list(tipo = "area", texto = "Masa de agua", color = col[["agua"]])
  }

  if (!is.null(div) && nrow(div)) {
    g <- g + ggplot2::geom_sf(data = div, fill = NA,
                              color = col[["division"]], linewidth = 0.25)
    ley$div <- list(tipo = "borde", texto = "Divisi\u00f3n interna", color = col[["division"]])
  }

  if (!is.null(ri) && nrow(ri)) {
    g <- g + ggplot2::geom_sf(data = ri, color = col[["rio"]], fill = col[["rio"]],
                              linewidth = 0.3)
    ley$rio <- list(tipo = "linea", texto = "R\u00edo / quebrada", color = col[["rio"]])
  }

  # roads, optionally classified by type
  if (!is.null(vi) && nrow(vi)) {
    if (!is.null(vias_campo) && vias_campo %in% names(vi)) {
      tipo <- .carto_via_tipo(vi[[vias_campo]])
      if (all(tipo == "Otra v\u00eda") &&
          length(unique(vi[[vias_campo]])) <= 12) {
        # not the Peruvian 1/2/3 levels: one color per value of the field
        niv <- sort(unique(as.character(vi[[vias_campo]])))
        pal <- stats::setNames(grDevices::hcl.colors(max(3, length(niv)), "Dark 3")[seq_along(niv)], niv)
        vi$.via <- as.character(vi[[vias_campo]])
      } else {
        pal <- c("V\u00eda nacional" = "#cc2222", "V\u00eda departamental" = "#e8820e",
                 "V\u00eda vecinal" = "#b59a6a", "Otra v\u00eda" = "#9a9a9a")
        vi$.via <- as.character(tipo)
        pal <- pal[names(pal) %in% vi$.via]
      }
      vi$.via[is.na(vi$.via)] <- "Sin dato"
      if ("Sin dato" %in% vi$.via) pal <- c(pal, "Sin dato" = "#9a9a9a")
      g <- g + ggplot2::geom_sf(data = vi, color = unname(pal[vi$.via]), linewidth = 0.35)
      for (k in names(pal)) ley[[paste0("via", k)]] <-
        list(tipo = "linea", texto = k, color = pal[[k]])
    } else {
      g <- g + ggplot2::geom_sf(data = vi, color = col[["via"]], linewidth = 0.3)
      ley$via <- list(tipo = "linea", texto = "V\u00eda", color = col[["via"]])
    }
  }

  g <- g + saywa_cuadricula(marco, mapa_w, mapa_h)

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
      ley$pob <- list(tipo = "punto", texto = "Centro poblado", color = col[["poblado"]])
      if (isTRUE(pob_etiquetar) && nrow(po_pt) > 60)
        message("SAYWA: hay ", nrow(po_pt), " poblados; los nombres se escriben ",
                "solo hasta 60. Filtra por una categor\u00eda (por ejemplo, capitales).")
      if (isTRUE(pob_etiquetar) && !is.null(pob_campo) &&
          pob_campo %in% names(po_pt) && nrow(po_pt) <= 60) {
        if (requireNamespace("ggrepel", quietly = TRUE)) {
          g <- g + ggrepel::geom_text_repel(family = fam,
            data = po_pt, ggplot2::aes(label = .data[[pob_campo]],
                                       geometry = .data[["geometry"]]),
            stat = "sf_coordinates", size = 2.6, color = "#222222",
            bg.color = "white", bg.r = 0.18, min.segment.length = 0.2,
            max.overlaps = Inf, seed = 2)
        } else {
          g <- g + ggplot2::geom_sf_text(family = fam,
            data = po_pt, ggplot2::aes(label = .data[[pob_campo]]),
            size = 2.6, color = "#222222")
        }
      }
    }
  }

  # division labels (one per division)
  if (!is.null(div) && nrow(div) && !is.null(div_campo) && div_campo %in% names(div)) {
    if (isTRUE(nombres_oficiales)) div[[div_campo]] <- .carto_ubigeo(div, div[[div_campo]])
    lab <- .carto_etiquetas(div, div_campo)
    centro <- if (!is.null(lab)) .carto_centradas(div, div_campo, me$escala)
    if (!is.null(centro)) {
      # they fit inside (plots of a trial): in the middle, not moved to a border
      g <- g + ggplot2::geom_text(family = fam, data = centro,
        ggplot2::aes(x = .data$x, y = .data$y, label = .data$txt),
        size = centro$tam[1], fontface = "bold", color = "#2a2a2a")
    } else if (!is.null(lab)) {
      if (requireNamespace("ggrepel", quietly = TRUE)) {
        g <- g + ggrepel::geom_text_repel(family = fam,
          data = lab, ggplot2::aes(label = .data[[div_campo]],
                                   geometry = .data[["geometry"]]),
          stat = "sf_coordinates", size = 3.2, fontface = "bold.italic",
          color = "#2a2a2a", bg.color = "white", bg.r = 0.18,
          min.segment.length = 0.3, max.overlaps = Inf, seed = 1)
      } else {
        g <- g + ggplot2::geom_sf_text(family = fam,
          data = lab, ggplot2::aes(label = .data[[div_campo]]),
          size = 3, fontface = "italic", color = "#2a2a2a")
      }
    }
  }

  # land-use labels: class and hectares, as in a farm sheet
  if (!is.null(us) && isTRUE(uso_etiquetar) && nrow(us$sf) <= 40) {
    lab <- suppressWarnings(sf::st_point_on_surface(us$sf))
    lab$.txt <- sprintf("%s\n%s ha", us$sf$.uso, .carto_num(us$sf$.ha, 2))
    if (requireNamespace("ggrepel", quietly = TRUE)) {
      g <- g + ggrepel::geom_label_repel(family = fam,
        data = lab, ggplot2::aes(label = .data[[".txt"]], geometry = .data[["geometry"]]),
        stat = "sf_coordinates", size = 2.5, lineheight = 0.9, fill = "#ffffffd9",
        label.size = 0.2, label.padding = 0.15, box.padding = 0.1,
        point.size = NA, min.segment.length = 0.6,
        max.overlaps = Inf, seed = 3)
    } else {
      g <- g + ggplot2::geom_sf_label(family = fam, data = lab, ggplot2::aes(label = .data[[".txt"]]), size = 2.5)
    }
  }

  # --- A3 sheet: map, information, legend, location and title block ---------
  zona <- .carto_zona(crs0)
  marco_sf <- sf::st_as_sfc(sf::st_bbox(marco, crs = crs0))
  esc_txt <- paste0("1:", saywa_format_scale(me$escala))
  cortes <- saywa_cortes_utm(marco, mapa_w, mapa_h)
  mapa <- g +
    saywa_scalebar(marco_sf, fam) +
    saywa_north(marco_sf, fam, norte) +
    saywa_marco_diseno(marco, me$escala / 100, diseno, cortes$gx, cortes$gy, accent = "#C62828") +
    ggplot2::labs(title = titulo,
                  subtitle = paste(c(if (nzchar(subtitulo)) subtitulo,
                                     paste("Escala", esc_txt, "(hoja A3)")),
                                   collapse = "  \u00b7  "), x = NULL, y = NULL) +
    ggplot2::theme_bw(base_size = 10, base_family = fam) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14),
                   plot.subtitle = ggplot2::element_text(size = 8.5, color = "grey30")) +
    saywa_marco_utm(crs0, marco, mapa_w, mapa_h)

  area <- sum(.carto_ha(lim))
  cen <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_union(sf::st_geometry(lim)))))[1, ]
  filas <- c("Centroide" = sprintf("%s mE ; %s mN", .carto_num(cen[1], 0), .carto_num(cen[2], 0)),
             "Referencia espacial" = zona,
             "\u00c1rea total" = paste(.carto_num(area, if (area < 1000) 2 else 0), "ha"),
             "Escala" = paste(esc_txt, "(hoja A3)"))
  if (nzchar(fuente_txt)) filas <- c(filas, "Fuente" = fuente_txt)
  info_p <- saywa_panel_tabla("Informaci\u00f3n", names(filas), unname(filas), fam)
  ley <- c(list(list(tipo = "borde", texto = "L\u00edmite / \u00e1mbito", color = col[["limite"]])), ley)
  # sin uso de suelo la leyenda es corta: la caja se ajusta a sus filas
  ley_h <- if (is.null(us)) min(0.52, 0.055 + 0.032 * ceiling(length(ley) / 2)) else 0.52
  ley_p <- .carto_leyenda(ley, us, area, ley_h, fam)
  ubic <- .carto_ubicacion(lim, col[["limite"]], fam)
  caj <- saywa_cajetin(
    font_family = fam, accent = "#C62828", aspect = (0.31 * 42) / (0.24 * 29.7),
    institution = institucion, title = titulo, project = subtitulo, author = autor,
    advisor = NULL, place = paste(.carto_num(area, if (area < 1000) 2 else 0), "ha"),
    scale = esc_txt, date = fecha, sheet = lamina,
    zone = sub(".*zona ", "", zona), roles = c("Elaborado por:", "Revisado por:"))

  hoja <- cowplot::ggdraw() +
    cowplot::draw_grob(saywa_panel_fijo(mapa, mapa_w, mapa_h),
                       x = 0.005, y = 0.02, width = 0.67, height = 0.967) +
    cowplot::draw_plot(info_p, x = 0.68, y = 0.80, width = 0.205, height = 0.18) +
    cowplot::draw_plot(ubic, x = 0.89, y = 0.80, width = 0.10, height = 0.18) +
    cowplot::draw_plot(ley_p, x = 0.68, y = 0.79 - ley_h, width = 0.31, height = ley_h) +
    cowplot::draw_plot(caj, x = 0.68, y = 0.02, width = 0.31, height = 0.24) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", color = "black",
                                                           linewidth = 1))
  attr(hoja, "saywa_letra") <- fam
  hoja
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
    # tipo y registros de cada shapefile (sin esto la app no podia ofrecerlos)
    ly <- lapply(src$shps, function(f) tryCatch(suppressWarnings(sf::st_layers(f)),
                                                error = function(e) NULL))
    out <- data.frame(
      capa = tools::file_path_sans_ext(basename(src$shps)),
      geometria = vapply(ly, function(l) {
        g <- if (is.null(l)) NULL else l$geomtype[[1]]
        if (length(g)) as.character(g[1]) else NA_character_
      }, ""),
      registros = vapply(ly, function(l) if (is.null(l)) NA_integer_ else
        as.integer(l$features[1]), 1L),
      stringsAsFactors = FALSE)
    out <- out[!duplicated(out$capa), ]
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
#' @param ejemplo Logical. Name each field with an example of its content, such as
#'   `NOMDIS (ej.: 100701)`, to choose without knowing the table.
#' @return `saywa_carto_campos()` returns the names of the attribute fields of
#'   `capa` (read without its geometry, so it is fast with big layers).
#' @export
saywa_carto_campos <- function(fuente, capa, ejemplo = FALSE) {
  a <- .carto_tabla(fuente, capa)
  f <- names(a)
  if (!isTRUE(ejemplo) || !length(f)) return(f)
  ej <- vapply(a, function(x) {
    x <- trimws(as.character(x))
    x <- x[!is.na(x) & nzchar(x)]
    if (!length(x)) return("vac\u00edo")
    v <- x[1]
    if (nchar(v) > 22) paste0(substr(v, 1, 21), "\u2026") else v
  }, "")
  stats::setNames(f, sprintf("%s (ej.: %s)", f, ej))
}

# solo la tabla de atributos de una capa, sin su geometria
.carto_tabla <- function(fuente, capa) {
  pl <- .carto_path(fuente, capa)
  if (requireNamespace("terra", quietly = TRUE)) {
    a <- try(suppressWarnings(
      if (is.null(pl$layer)) terra::vect(pl$path, what = "attributes")
      else terra::vect(pl$path, layer = pl$layer, what = "attributes")), silent = TRUE)
    if (is.data.frame(a)) return(.carto_utf8(a))
  }
  x <- if (is.null(pl$layer)) sf::st_read(pl$path, quiet = TRUE) else
    sf::st_read(pl$path, layer = pl$layer, quiet = TRUE)
  .carto_utf8(sf::st_drop_geometry(x))
}

# textos de shapefiles viejos en Latin-1 ("campana" con enie, tildes) a UTF-8
.carto_utf8 <- function(x) {
  for (k in names(x)) if (is.character(x[[k]])) {
    malo <- !is.na(x[[k]]) & !validUTF8(x[[k]])
    if (any(malo)) x[[k]][malo] <- iconv(x[[k]][malo], "latin1", "UTF-8", sub = "?")
  }
  x
}

#' @rdname saywa_carto
#' @param campo Character scalar. Name of an attribute field of `capa`.
#' @return `saywa_carto_valores()` returns the distinct values of `campo`
#'   (sorted), to choose which places to show.
#' @export
saywa_carto_valores <- function(fuente, capa, campo) {
  x <- .carto_tabla(fuente, capa)
  if (!campo %in% names(x)) stop("La capa no tiene el campo '", campo, "'.")
  sort(unique(as.character(x[[campo]])))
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
  x <- .carto_utf8(suppressWarnings(sf::st_zm(x, drop = TRUE, what = "ZM")))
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

# names in the middle of their polygon, when all of them fit there at a size that
# can be read: data.frame(x, y, txt, tam), or NULL
.carto_centradas <- function(div, campo, escala) {
  g <- sf::st_geometry(div); txt <- as.character(div[[campo]])
  if (!length(g) || length(g) > 1500 || anyDuplicated(txt) || anyNA(txt)) return(NULL)
  tryCatch({
    pto <- suppressWarnings(sf::st_point_on_surface(g)); cen <- suppressWarnings(sf::st_centroid(g))
    ok <- lengths(sf::st_intersects(cen, g)) > 0
    xy <- sf::st_coordinates(pto); xy[ok, ] <- sf::st_coordinates(cen)[ok, ]
    # free width at that point, in mm of the sheet: twice the distance to the border
    d <- as.numeric(sf::st_distance(sf::st_as_sf(data.frame(x = xy[, 1], y = xy[, 2]), coords = c("x", "y"), crs = sf::st_crs(g)),
                                    sf::st_boundary(g), by_element = TRUE))
    libre <- 2 * d / escala * 1000
    # a letter is about 0.62 of its height wide
    tam <- min(3.2, 0.9 * libre / pmax(1, 0.62 * nchar(txt)))
    if (tam < 1.7) return(NULL)
    data.frame(x = xy[, 1], y = xy[, 2], txt = txt, tam = tam)
  }, error = function(e) NULL)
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

# numero con separador de miles
.carto_num <- function(x, d = 0) format(round(x, d), nsmall = d, big.mark = " ",
                                        trim = TRUE, scientific = FALSE)

# hectareas sobre el elipsoide WGS 84 (como ArcGIS), una por poligono
.carto_ha <- function(x) {
  s2 <- suppressMessages(sf::sf_use_s2(!requireNamespace("lwgeom", quietly = TRUE)))
  on.exit(suppressMessages(sf::sf_use_s2(s2)))
  as.numeric(sf::st_area(sf::st_transform(sf::st_geometry(x), 4326))) / 1e4
}

# color de cada clase de uso: los usos conocidos llevan el color acostumbrado,
# las clases repetidas (bosque primario, secundario) el mismo mas claro
.carto_colores_uso <- function(clases) {
  k <- tolower(iconv(clases, to = "ASCII//TRANSLIT", sub = ""))
  k[is.na(k)] <- ""
  reglas <- c("sin dato|sin clasif" = "#d9d9d9", "palma|campana" = "#eef8e6",
              "deforest|perdida" = "#d7191c", "bosque|forest" = "#1fa187",
              "purma|matorral|arbust|barbecho" = "#a6a11e", "cacao" = "#7a4a12",
              "cafe" = "#b5651d", "agua|laguna|cocha|\\brio" = "#6ec6e8",
              "sin uso|desnudo|suelo" = "#fbe3ae", "pasto|pastiz|ganad" = "#c5e08b",
              "arroz" = "#8fd19e", "maiz" = "#f4c430", "platano|banano" = "#d7e021",
              "urban|poblad|casa|vivienda|infra|constru" = "#c9a9a6")
  otros <- c("#8da0cb", "#e78ac3", "#fc8d62", "#a6761d", "#7570b3", "#66a61e", "#e6ab02",
             "#80b1d3", "#fb8072", "#bc80bd", "#b3de69", "#fccde5", "#ffed6f", "#1f78b4",
             "#cab2d6", "#b15928", "#999999", "#17becf", "#bcbd22", "#ff9896")
  g <- vapply(k, function(z) {
    h <- which(vapply(names(reglas), grepl, TRUE, x = z))
    if (length(h)) h[1] else NA_integer_
  }, 1L, USE.NAMES = FALSE)
  col <- character(length(k))
  sin <- which(is.na(g))
  col[sin] <- rep(otros, length.out = length(sin))
  for (r in unique(g[!is.na(g)])) {
    q <- which(g == r)
    fin <- if (grepl("palma", names(reglas)[r])) "#b9dea0" else "#ffffff"
    col[q] <- grDevices::colorRampPalette(c(reglas[[r]], fin))(length(q) + 1)[seq_along(q)]
  }
  stats::setNames(col, clases)
}

# uso de suelo recortado al limite: poligonos con clase, color y hectareas
.carto_uso <- function(x, lim, campo) {
  if (is.null(campo) || !campo %in% names(x))
    stop("Elige el campo con la clase de uso de suelo.")
  borde <- sf::st_union(sf::st_geometry(lim))
  x <- x[, campo]
  x$.uso <- trimws(as.character(x[[campo]]))
  x$.uso[is.na(x$.uso) | !nzchar(x$.uso)] <- "Sin dato"
  x <- suppressWarnings(sf::st_intersection(x[, ".uso"], borde))
  x <- x[sf::st_dimension(x) %in% 2, ]
  if (!nrow(x)) stop("La capa de uso de suelo no cae dentro del l\u00edmite.")
  x <- suppressWarnings(sf::st_collection_extract(x, "POLYGON"))
  x$.ha <- .carto_ha(x)
  t <- sort(tapply(x$.ha, x$.uso, sum), decreasing = TRUE)
  # los distritos van todos y con su nombre: en "Otros" no dirian nada
  dist <- identical(tolower(campo), "distrito") && length(t) <= 40
  if (length(t) > 18 && !dist) {
    message("SAYWA: el campo tiene ", length(t), " clases; se muestran las 17 m\u00e1s ",
            "grandes y el resto va en 'Otros'.")
    x$.uso[!x$.uso %in% names(t)[1:17]] <- "Otros"
    t <- sort(tapply(x$.ha, x$.uso, sum), decreasing = TRUE)
  }
  pal <- if (dist) stats::setNames(grDevices::hcl(h = (seq_along(t) * 137.5) %% 360, c = rep_len(c(45, 58, 38), length(t)),
                                                  l = rep_len(c(82, 72, 88), length(t))), names(t)) else .carto_colores_uso(names(t))
  x$.color <- unname(pal[x$.uso])
  sf::st_geometry(x) <- "geometry"
  total <- sum(.carto_ha(lim))
  if (sum(t) > 1.005 * total)
    message("SAYWA: los pol\u00edgonos de uso suman ", .carto_num(sum(t), 2), " ha y el l\u00edmite ",
            .carto_num(total, 2), " ha: hay pol\u00edgonos encimados en tu capa.")
  list(titulo = if (dist) "Distrito" else "Uso de suelo", sf = x, tabla = data.frame(clase = names(t), ha = as.numeric(t), color = unname(pal)))
}

.carto_es_palma <- function(clase) grepl("palma", clase, ignore.case = TRUE)

# trama de puntos verdes de la palma, cada 3 mm en la hoja
.carto_puntos_palma <- function(us, escala) {
  x <- us$sf[.carto_es_palma(us$sf$.uso), ]
  if (!nrow(x)) return(NULL)
  g <- sf::st_union(sf::st_geometry(x))
  paso <- 0.3 * escala / 100
  if (as.numeric(sf::st_area(g)) / paso^2 > 20000) return(NULL)
  p <- suppressWarnings(sf::st_make_grid(g, cellsize = paso, what = "centers", square = FALSE))
  p <- p[lengths(sf::st_intersects(p, g)) > 0]
  if (length(p)) sf::st_sf(geometry = p) else NULL
}

# leyenda de la hoja: solo lo que esta en el mapa; el uso de suelo con ha y %
.carto_leyenda <- function(ley, us = NULL, area = NA, caja = 0.52, fam = "sans") {
  k <- 0.52 / caja        # alturas en proporcion a la caja completa
  tit <- 0.06 * k
  n_uso <- if (is.null(us)) 0 else nrow(us$tabla) + 2
  filas <- ceiling(length(ley) / 2) + n_uso
  alto <- min(0.058 * k, (0.97 - tit) / max(filas, 1))
  tam <- max(2.1, min(3, alto / k * 52))
  g <- ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 1 - tit, ymax = 1,
                      fill = "grey88", color = NA) +
    ggplot2::annotate("text", family = fam, x = 0.5, y = 1 - tit / 2, label = "Leyenda", fontface = "bold", size = 3.6) +
    ggplot2::annotate("segment", x = 0, xend = 1, y = 1 - tit, yend = 1 - tit, linewidth = 0.4)
  y0 <- 1 - tit - 0.01 - alto / 2
  for (i in seq_along(ley)) {
    e <- ley[[i]]
    x <- if (i %% 2) 0.04 else 0.53
    y <- y0 - ((i - 1) %/% 2) * alto
    g <- g + switch(e$tipo,
      area = ggplot2::annotate("rect", xmin = x, xmax = x + 0.07, ymin = y - alto * 0.3,
                               ymax = y + alto * 0.3, fill = e$color, color = "grey30", linewidth = 0.2),
      borde = ggplot2::annotate("rect", xmin = x, xmax = x + 0.07, ymin = y - alto * 0.3,
                                ymax = y + alto * 0.3, fill = NA, color = e$color, linewidth = 0.8),
      linea = ggplot2::annotate("segment", x = x, xend = x + 0.07, y = y, yend = y,
                                color = e$color, linewidth = 0.9),
      punto = ggplot2::annotate("point", x = x + 0.035, y = y, color = e$color, size = 1.4)) +
      ggplot2::annotate("text", family = fam, x = x + 0.09, y = y, label = e$texto, hjust = 0, size = tam)
  }
  if (!is.null(us)) {
    t <- us$tabla
    y1 <- y0 - ceiling(length(ley) / 2) * alto
    y <- y1 - seq_len(nrow(t)) * alto
    yt <- y1 - (nrow(t) + 1) * alto
    g <- g +
      ggplot2::annotate("text", family = fam, x = 0.04, y = y1, label = if (is.null(us$titulo)) "Uso de suelo" else us$titulo, hjust = 0,
                        fontface = "bold", size = tam) +
      ggplot2::annotate("text", family = fam, x = c(0.80, 0.96), y = y1, label = c("ha", "%"), hjust = 1,
                        fontface = "bold", size = tam) +
      ggplot2::annotate("rect", xmin = 0.04, xmax = 0.11, ymin = y - alto * 0.3,
                        ymax = y + alto * 0.3, fill = t$color, color = "grey30", linewidth = 0.2) +
      ggplot2::annotate("text", family = fam, x = 0.13, y = y, label = t$clase, hjust = 0, size = tam) +
      ggplot2::annotate("text", family = fam, x = 0.80, y = y, label = .carto_num(t$ha, 2), hjust = 1, size = tam) +
      ggplot2::annotate("text", family = fam, x = 0.96, y = y, label = .carto_num(100 * t$ha / area, 1),
                        hjust = 1, size = tam) +
      ggplot2::annotate("segment", x = 0.04, xend = 0.96, y = yt + alto / 2, yend = yt + alto / 2,
                        linewidth = 0.3) +
      ggplot2::annotate("text", family = fam, x = 0.13, y = yt, label = if (identical(us$titulo, "Distrito")) "Total" else "Total clasificado", hjust = 0,
                        fontface = "bold", size = tam) +
      ggplot2::annotate("text", family = fam, x = 0.80, y = yt, label = .carto_num(sum(t$ha), 2), hjust = 1,
                        fontface = "bold", size = tam) +
      ggplot2::annotate("text", family = fam, x = 0.96, y = yt, label = .carto_num(100 * sum(t$ha) / area, 1),
                        hjust = 1, fontface = "bold", size = tam)
    pal <- which(.carto_es_palma(t$clase))
    if (length(pal)) {
      d <- expand.grid(x = c(0.055, 0.075, 0.095), y = y[pal])
      g <- g + ggplot2::annotate("point", x = d$x, y = d$y, color = "#2e9e1f", size = 0.7)
    }
  }
  g + saywa_caja()
}

# el pais con la zona del mapa resaltada
.carto_ubicacion <- function(lim, accent, fam = "sans") {
  vacio <- ggplot2::ggplot() + saywa_caja()
  # en plano: s2 rechaza limites con vertices repetidos
  s2 <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2)))
  w <- saywa_countries()
  if (is.null(w)) return(vacio)
  z <- sf::st_transform(sf::st_union(sf::st_geometry(lim)), 4326)
  pt <- suppressWarnings(sf::st_centroid(z))
  w <- sf::st_make_valid(w)
  d <- suppressMessages(lengths(sf::st_intersects(w, pt)) > 0)
  if (!any(d)) return(vacio)
  pais <- saywa_pais_cerca(w[which(d)[1], ], pt)
  nombre <- if ("nombre" %in% names(pais) && !is.na(pais$nombre)) pais$nombre else pais$admin
  bz <- sf::st_bbox(z); bp <- sf::st_bbox(pais)
  chico <- max(bz[["xmax"]] - bz[["xmin"]], bz[["ymax"]] - bz[["ymin"]]) <
    0.04 * (bp[["ymax"]] - bp[["ymin"]])
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = pais, fill = "#F4F1E8", color = "grey35", linewidth = 0.3) +
    (if (chico) ggplot2::geom_sf(data = pt, shape = 21, size = 2.4, fill = accent, color = "white")
     else ggplot2::geom_sf(data = z, fill = accent, color = accent, linewidth = 0.2)) +
    ggplot2::labs(title = nombre) +
    ggplot2::theme_void(base_family = fam) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 8, hjust = 0.5),
                   plot.background = ggplot2::element_rect(fill = "white", color = "black",
                                                           linewidth = 0.5),
                   plot.margin = ggplot2::margin(4, 4, 4, 4))
}

# codigos UBIGEO (2, 4 o 6 digitos) a nombres oficiales. El nombre sale de la
# ubicacion de cada poligono en los limites oficiales (geoperu), no del codigo.
.carto_ubigeo <- function(x, codigos) {
  cod <- trimws(as.character(codigos))
  n <- unique(nchar(cod[!is.na(cod)]))
  if (length(n) != 1 || !n %in% c(2, 4, 6) || !all(grepl("^[0-9]+$", cod[!is.na(cod)])) ||
      !requireNamespace("geoperu", quietly = TRUE)) return(codigos)
  tryCatch({
    pe <- geoperu::peru
    # en plano: los limites oficiales traen vertices repetidos que s2 rechaza
    s2 <- suppressMessages(sf::sf_use_s2(FALSE))
    on.exit(suppressMessages(sf::sf_use_s2(s2)))
    nivel <- c("2" = "departamento", "4" = "provincia", "6" = "distrito")[[as.character(n)]]
    p <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(x)))
    d <- suppressMessages(sf::st_intersects(sf::st_transform(p, sf::st_crs(pe)), pe))
    nom <- vapply(d, function(i) if (length(i)) as.character(pe[[nivel]][i[1]]) else NA_character_, "")
    # un nombre por codigo: el que mas se repite entre sus poligonos
    por <- tapply(nom, cod, function(v) {
      v <- v[!is.na(v)]; if (length(v)) names(sort(table(v), decreasing = TRUE))[1] else NA })
    out <- unname(por[cod])
    out <- ifelse(is.na(out), cod, gsub(" (De|Del|Y) ", " \\L\\1 ", tools::toTitleCase(tolower(out)), perl = TRUE))
    if (mean(out == cod, na.rm = TRUE) > 0.3) codigos else out
  }, error = function(e) codigos)
}
