#' Location map for theses and reports
#'
#' Build a cartographic sheet with the location of the experiment, following
#' the layout of Peruvian theses: the district with the study area as main
#' map; secondary maps with the country, the department and the province;
#' the experimental layout; a legend and a title block (cajetin).
#'
#' @param georef `sf` object returned by [saywa_georef()].
#' @param limits `sf` object with district boundaries and the columns
#'   `departamento`, `provincia` and `distrito`. When `NULL` (default), the
#'   INEI boundaries included in the `geoperu` package are used.
#' @param fill Character scalar. Column used to color the plots in the
#'   experimental layout panel (default = `"tratamiento"` when available).
#' @param label Character scalar. Column with the plot number shown in the
#'   experimental layout panel (default = `"plots"`). `NULL` hides it.
#' @param title Character scalar. Map title. When `NULL`, "Mapa de ubicacion
#'   del area de estudio" (with accents) is used.
#' @param project Character scalar. Thesis or project title (optional).
#' @param author Character scalar. Author or thesis student (optional).
#' @param advisor Character scalar. Advisor (optional).
#' @param institution Character scalar. Institution (optional).
#' @param sheet Character scalar. Sheet code (default = `"L-01"`).
#' @param date Character scalar. Date shown in the title block.
#' @param fondo Character scalar. Background of the main map: `"topografico"`
#'   (default), `"relieve"` or `"satelital"` (Esri); `"altitud"` (elevation
#'   coloured with hill shading, inside the district, needs `elevatr`);
#'   `"pendiente"` (slope classes in %, see [saywa_pendiente_clases()]); a
#'   Sentinel-2 index `"ndvi"`, `"ndre"`, `"ndmi"`, `"ndwi"`, `"evi"`,
#'   `"savi"` or `"gndvi"`; `"vhi"` (drought, NOAA 4 km); a Sentinel-2
#'   false-colour image `"agricultura"` (B11, B8, B2: healthy crops bright green)
#'   or `"infrarrojo"` (B8, B4, B3: vegetation red); or `"ninguno"`. See
#'   [saywa_indices()]. Requires
#'   internet and the `terra` package; Esri basemaps also need `maptiles`.
#' @param distrito Character scalar. Name of the district shown in the sheet,
#'   to correct the name found in the INEI limits (default = `NULL`, keep it).
#'   Only the text changes; the boundary drawn is still the INEI one.
#' @param provincia,departamento Character scalars. Names shown on the sheet,
#'   to correct the INEI ones (default = `NULL`, keep them). Only the text
#'   changes.
#' @param foto Character scalar. Path of a photo of the trial (`.jpg` or
#'   `.png`) pasted on the main map with a line to the study area, as in
#'   ArcGIS layouts (default = `NULL`, no photo).
#' @param foto_pos Character scalar. Corner of the photo: `"auto"` (the
#'   farthest from the study area), `"arriba_izq"`, `"arriba_der"`,
#'   `"abajo_izq"` or `"abajo_der"`.
#' @param capas_extra List of the user's own layers drawn on the main map,
#'   each a list with `data` (an `sf` object, any CRS) and optionally
#'   `nombre`, `color` (line), `relleno` (fill), `opacidad` (0 to 1),
#'   `grosor` (line width) and `etiqueta` (column with the labels). See
#'   [saywa_read_layer()] to read Shapefile, GeoPackage, GeoJSON or KML files.
#' @param anotaciones `data.frame` with columns `lon`, `lat` and `texto`:
#'   notes written on the main map (default = `NULL`).
#' @param indice_estilo Character scalar. How a satellite index background is
#'   drawn: `"continuo"` (default; a red-yellow-green ramp stretched between the
#'   2 \% and 98 \% of the values of the district, smooth, with its high and
#'   low values, as the "stretched" symbology of ArcGIS) or `"clases"` (five
#'   classes with the share of the district in each one). VHI always uses
#'   classes.
#' @param insets_estilo Character scalar. Style of the location maps (country,
#'   first and second level): `"atlas"` (default; green units, lilac
#'   neighbouring countries with their names, cyan sea, degrees on the four
#'   sides and a thick frame, as the printed atlas maps), `"satelite"` (as
#'   seen from space: satellite image with relief, boundaries, rivers and lakes)
#'   or `"gris"` (soft grey).
#' @param plantilla Character scalar. Layout of the sheet: `"clasica"` (main
#'   map, location maps in two columns, title block), `"columna"` (bigger main
#'   map and one column at the right with the location maps and the title
#'   block), `"circulos"` (circular zoom insets of the main map joined by dotted
#'   lines, and the photo in a circle) or `"solo_mapa"` (only the main map, for
#'   example the NDVI alone).
#' @param paneles Character vector. Panels to draw: any of `"pais"`,
#'   `"nivel1"` (department), `"nivel2"` (province), `"croquis"`, `"leyenda"`,
#'   `"cajetin"`. `NULL` (default) uses the ones of each template.
#' @param lupas `data.frame` with `lat`, `lon`, `radio` (m) and `titulo`: the
#'   places shown in the circular zoom insets (template `"circulos"`, at most
#'   2). `NULL` puts one on the study area.
#' @param marcos Named list to move or resize panels: each element
#'   `c(x =, y =, w =, h =)` in fractions of the sheet (lower left corner),
#'   named `principal`, `leyenda`, `pais`, `nivel1`, `nivel2`, `croquis`,
#'   `cajetin`, `lupa1`, `lupa2` or `foto`. Example: `list(pais = c(x = 0.61,
#'   y = 0.03, w = 0.18, h = 0.41))` puts the country map below.
#' @param voltear Character scalar. Mirror the layout of the sheet:
#'   `"horizontal"` puts the location maps on the left, `"vertical"` puts them
#'   below (and the title block on top), `"ambos"` both. Default `"no"`.
#' @param croquis Logical. Draw the "Croquis del ensayo" panel (layout of the
#'   plots of the experimental design). `NULL` (default) draws it only when
#'   `georef` has more than one plot, that is, when there is a design; with only
#'   the study area the province map takes its place.
#' @param elementos Character vector. Map elements to draw on the main map:
#'   any of `"norte"` (north arrow), `"escala"` (scale bar), `"cuadricula"`
#'   (coordinate grid) and `"etiqueta"` (label of the study area).
#' @param detalle Logical. When `TRUE` (default), download the complete INEI
#'   boundaries of the department (not simplified) with `geoperu`.
#' @param capas Logical. When `TRUE` (default), download rivers and roads of
#'   the district from OpenStreetMap. Downloads are cached, so the next maps
#'   are faster. When a server does not answer, the map is made without the
#'   layer and a warning is shown.
#' @param qr Character scalar. Content of the QR code printed on the sheet.
#'   By default, a Google Maps link to the study area, so the location opens
#'   on the phone when it is scanned. Use any URL (thesis, repository) or
#'   `NULL` to omit it. Requires the `qrcode` package, the same one used by
#'   `huito`.
#' @param width Numeric scalar. Printed width of the sheet in cm, used to
#'   calculate the numeric scale of each map (default = 42, A3 landscape).
#' @param style List of colors and font created by [saywa_style()]. Everything
#'   that is not geographic (colors, font) can be changed here; maps, limits,
#'   scales and coordinates are calculated automatically.
#'   Falls back to `"sans"` when the font is not installed.
#'
#' @return A `ggplot` object. Save it with the same width used in `width`,
#'   for example `ggsave("mapa.png", width = 42, height = 29.7, units = "cm")`.
#'
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' \dontrun{
#'
#' plots  <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
#' georef <- saywa_georef(plots, lon = -77.8712, lat = -6.2318, angulo = 20)
#'
#' mapa <- saywa_map(georef, author = "Bryan Chavez", institution = "UNTRM")
#' ggplot2::ggsave("mapa_ubicacion.png", mapa, width = 42, height = 29.7,
#'                 units = "cm", dpi = 300)
#'
#' }

saywa_map <- function(georef,
                      limits = NULL,
                      fill = "tratamiento",
                      label = "plots",
                      title = NULL,
                      project = NULL,
                      author = NULL,
                      advisor = NULL,
                      institution = NULL,
                      sheet = "L-01",
                      date = format(Sys.Date(), "%d/%m/%Y"),
                      fondo = c("topografico", "relieve", "satelital", "altitud", "pendiente",
                                "ndvi", "ndre", "ndmi", "ndwi", "evi", "savi", "gndvi", "vhi",
                                "agricultura", "infrarrojo", "ninguno"),
                      distrito = NULL,
                      provincia = NULL,
                      departamento = NULL,
                      foto = NULL,
                      foto_pos = "auto",
                      capas_extra = NULL,
                      anotaciones = NULL,
                      elementos = c("norte", "escala", "cuadricula", "etiqueta"),
                      croquis = NULL,
                      plantilla = c("clasica", "columna", "circulos", "solo_mapa"),
                      paneles = NULL,
                      lupas = NULL,
                      marcos = NULL,
                      voltear = c("no", "horizontal", "vertical", "ambos"),
                      indice_estilo = c("continuo", "clases"),
                      insets_estilo = c("atlas", "satelite", "gris"),
                      detalle = TRUE,
                      capas = TRUE,
                      qr = "maps",
                      width = 42,
                      style = saywa_style()) {

  # param -------------------------------------------------------------------

  if(!inherits(georef, "sf") || is.na(sf::st_crs(georef))) {
    stop("'georef' must be an sf object created by saywa_georef().",
         call. = FALSE)
  }

  # country of the experiment: INEI boundaries in Peru, geoBoundaries elsewhere
  pais <- list(admin = "Peru", nombre = "Per\u00fa", iso3 = "PER",
               niveles = saywa_admin_levels("PER"), fuente = "INEI (geoperu)")
  if(is.null(limits)) {
    g_c <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_union(
      sf::st_transform(georef, 4326)))))
    at <- saywa_country_at(g_c[1, 1], g_c[1, 2])
    if(!is.null(at) && at$iso3 != "PER") {
      saywa_progress(0.10, paste("Descargando l\u00edmites de", at$nombre, "(geoBoundaries)"))
      limits <- saywa_limites(at$iso3)
      if(is.null(limits)) {
        stop("No se pudieron descargar los l\u00edmites de ", at$nombre,
             " (geoBoundaries). Revisa la conexi\u00f3n a internet.", call. = FALSE)
      }
      pais <- list(admin = at$admin, nombre = enc2utf8(at$nombre), iso3 = at$iso3,
                   niveles = attr(limits, "niveles"), fuente = attr(limits, "fuente"))
      detalle <- FALSE
    } else {
      if(!requireNamespace("geoperu", quietly = TRUE)) {
        stop("Para la l\u00e1mina en el Per\u00fa instala 'geoperu' (l\u00edmites del INEI): ",
             "install.packages(\"geoperu\")", call. = FALSE)
      }
      limits <- geoperu::peru
    }
  } else if(!is.null(attr(limits, "niveles"))) {
    pais <- list(admin = NA_character_, nombre = attr(limits, "pais"), iso3 = attr(limits, "iso3"),
                 niveles = attr(limits, "niveles"), fuente = attr(limits, "fuente"))
    w <- saywa_countries()
    if(!is.null(w) && "iso3" %in% names(w) && pais$iso3 %in% w$iso3)
      pais$admin <- w$admin[match(pais$iso3, w$iso3)]
    detalle <- FALSE
  }

  needed <- c("departamento", "provincia", "distrito")

  if(!inherits(limits, "sf") || !all(needed %in% names(limits))) {
    stop("'limits' must be an sf object with the columns ",
         paste(needed, collapse = ", "), ".", call. = FALSE)
  }

  if(is.null(fill) || !fill %in% names(georef)) fill <- NULL

  font_family <- saywa_font(style$font)
  fondo <- match.arg(fondo)
  indice_estilo <- match.arg(indice_estilo)
  insets_estilo <- match.arg(insets_estilo)

  if(is.null(title) || !nzchar(title)) {
    title <- "Mapa de ubicaci\u00f3n del \u00e1rea de estudio"
  }

  # cowplot measures text with a null device; the default pdf device fails with
  # system fonts such as Arial ("failed to find or load PDF CID font")

  old_null_device <- cowplot::set_null_device("png")
  on.exit(cowplot::set_null_device(old_null_device), add = TRUE)

  # planar operations: official boundaries can have small topology issues ----

  s2_status <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2_status)), add = TRUE)

  limits <- sf::st_transform(limits, 4326)
  georef <- sf::st_transform(georef, 4326)

  # study area and administrative units ---------------------------------------

  bbox <- sf::st_bbox(georef)
  lon <- mean(bbox[c("xmin", "xmax")])
  lat <- mean(bbox[c("ymin", "ymax")])

  site <- sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326)

  hit <- suppressMessages(sf::st_intersects(site, limits)[[1]])
  # the boundaries are simplified: a field beside the sea or a border can fall a little
  # outside. The nearest unit is used and said, because it may not be the right one
  if(length(hit) == 0L) {
    k <- suppressMessages(sf::st_nearest_feature(site, limits))
    if(isTRUE(as.numeric(suppressMessages(sf::st_distance(site, sf::st_geometry(limits)[k], which = "Euclidean"))) < 0.02)) {
      hit <- k
      warning("El punto cae fuera del l\u00edmite por menos de 2 km; se us\u00f3 el distrito m\u00e1s cercano: ",
              saywa_nice_name(limits$distrito[k]), ". Verifica que sea el tuyo.", call. = FALSE)
    }
  }

  if(length(hit) == 0L) {
    stop("El punto cae fuera de los l\u00edmites del pa\u00eds (\u00bfen el mar?). Revisa la latitud y la longitud.",
         call. = FALSE)
  }

  place <- sf::st_drop_geometry(limits)[hit[1], needed]

  dissolve <- function(data, by) {
    groups <- split(sf::st_geometry(data), data[[by]])
    geometry <- suppressMessages(suppressWarnings(
      do.call(c, lapply(groups, function(g) sf::st_union(saywa_valido(g))))
    ))
    sf::st_sf(name = names(groups), geometry = sf::st_sfc(geometry, crs = 4326))
  }

  in_dep <- limits$departamento == place$departamento
  in_prov <- in_dep & limits$provincia == place$provincia

  # dissolving all of Peru takes many seconds: done once per R session
  saywa_progress(0.15, paste("Calculando mapas de", pais$nombre))
  country <- saywa_memo(c("pais", nrow(limits), round(sum(sf::st_bbox(limits)), 4)),
                        dissolve(limits, "departamento"))
  department <- saywa_memo(c("dep", place$departamento, sum(in_dep)),
                           dissolve(limits[in_dep, ], "provincia"))
  province <- limits[in_prov, ]
  district <- limits[in_prov & limits$distrito == place$distrito, ]

  sources <- pais$fuente

  if(isTRUE(detalle)) {
    saywa_progress(0.30, "Descargando l\u00edmites del INEI")
    detail <- saywa_detail_limits(place$departamento)
    if(!is.null(detail)) {
      # the simplified boundaries can put a point near a border in the
      # neighbouring district; the detailed ones decide the real district
      hit2 <- suppressMessages(sf::st_intersects(site, detail)[[1]])
      if(length(hit2) > 0L) {
        place <- sf::st_drop_geometry(detail)[hit2[1], needed]
        in_prov <- in_dep & limits$provincia == place$provincia
        province <- limits[in_prov, ]
        district <- limits[in_prov & limits$distrito == place$distrito, ]
      }
      d_prov <- detail[detail$provincia == place$provincia, ]
      d_dist <- d_prov[d_prov$distrito == place$distrito, ]
      if(nrow(d_dist) > 0) {
        province <- d_prov
        district <- d_dist
      }
    }
  }

  # INEI names come in capitals without accents; other sources keep theirs
  nice <- if(identical(pais$iso3, "PER")) saywa_nice_name else function(x) as.character(x)
  # the user can correct the names shown on the sheet; the INEI boundaries
  # (and the unit highlighted in each inset) stay the ones found by the point
  fix <- function(x, found) {
    if(!is.null(x) && length(x) == 1 && !is.na(x) && nzchar(trimws(x))) trimws(x) else nice(found)
  }
  show <- list(distrito = fix(distrito, place$distrito),
               provincia = fix(provincia, place$provincia),
               departamento = fix(departamento, place$departamento))

  # utm zone for maps in meters -------------------------------------------------

  zone <- floor((lon + 180) / 6) + 1
  epsg_utm <- if(lat < 0) 32700 + zone else 32600 + zone

  # sheet layout (fractions of the sheet) ---------------------------------------

  height <- width * 29.7 / 42

  # template, panels and where each one goes
  plantilla <- match.arg(plantilla)
  if(is.null(paneles)) paneles <- saywa_paneles_default(plantilla)
  paneles <- intersect(paneles, c("pais", "nivel1", "nivel2", "croquis", "leyenda", "cajetin"))
  # without an experimental design (only the study area) there is no croquis
  if(is.null(croquis)) croquis <- nrow(georef) > 1
  croquis <- isTRUE(croquis) && "croquis" %in% paneles && plantilla == "clasica"
  if(!is.null(lupas) && !is.data.frame(lupas)) lupas <- as.data.frame(lupas)
  n_lupas <- if(is.null(lupas) || !nrow(lupas)) 1 else min(2, nrow(lupas))
  con_foto <- !is.null(foto) && length(foto) == 1 && file.exists(foto)
  # two administrative levels only (e.g. Mexico: state and municipality): the
  # second-level map would repeat the main one
  if(!is.null(limits$provincia) && !is.null(limits$distrito) &&
     isTRUE(all(as.character(limits$provincia) == as.character(limits$distrito), na.rm = TRUE))) {
    paneles <- setdiff(paneles, "nivel2")
  }
  voltear <- match.arg(voltear)
  frames <- saywa_plantilla_frames(plantilla, paneles, croquis, n_lupas,
                                   foto = plantilla == "circulos" && con_foto)
  if(length(marcos)) {
    for(nm in intersect(names(marcos), names(saywa_panel_names))) {
      v <- marcos[[nm]]
      frames[[saywa_panel_names[[nm]]]] <- c(x = v[["x"]], y = v[["y"]], w = v[["w"]], h = v[["h"]])
    }
  }
  if(voltear %in% c("horizontal", "ambos"))
    frames <- lapply(frames, function(f) { f[["x"]] <- 1 - f[["x"]] - f[["w"]]; f })
  if(voltear %in% c("vertical", "ambos"))
    frames <- lapply(frames, function(f) { f[["y"]] <- 1 - f[["y"]] - f[["h"]]; f })
  show_panel <- function(p) p %in% paneles

  scale_of <- function(data_utm, frame) {
    bb <- sf::st_bbox(data_utm)
    ground <- c(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]])
    paper <- c(frame[["w"]] * width, frame[["h"]] * height) * 0.80 / 100
    saywa_round_scale(max(ground / paper))
  }

  # colors ----------------------------------------------------------------------

  col_line <- "grey35"
  col_base <- "grey94"
  col_focus <- style$focus
  col_site <- style$site
  col_arrow <- style$arrow

  # small maps ------------------------------------------------------------------

  # each one fills its place in the sheet, at a round scale
  hueco <- function(base, frame) {
    if(is.null(frame)) frame <- c(x = 0, y = 0, w = 0.18, h = 0.30)
    w <- frame[["w"]] * width - 2.4; h <- frame[["h"]] * height - (if(frame[["w"]] < 0.16) 2.6 else 2.15)
    bb <- sf::st_bbox(sf::st_transform(base, epsg_utm))
    m <- 0.03 * max(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]])
    # a tall territory in a wide place: not a long strip of its neighbours
    w <- min(w, h * max(1, 1.25 * (bb[["xmax"]] - bb[["xmin"]]) / (bb[["ymax"]] - bb[["ymin"]])))
    c(saywa_marco_escala(bb, m, w, h), w = w, h = h)
  }
  sub_scale <- function(k) paste0("Escala 1:", saywa_format_scale(k$escala))
  inset <- function(...) saywa_inset_suelto(..., epsg = epsg_utm, site = site, nice = nice,
                                     country_admin = pais$admin, estilo = insets_estilo,
                                     col_focus = col_focus, col_site = col_site, diseno = style$marco, accent = style$accent,
                                     font_family = font_family)

  # country map: far islands (Canarias, Galapagos, Hawaii...) would make the
  # mainland tiny, so the map shows the part of the country with the site
  country_view <- tryCatch(local({
    g <- suppressMessages(suppressWarnings(sf::st_simplify(sf::st_geometry(country), dTolerance = 0.01)))
    parts <- suppressWarnings(sf::st_cast(sf::st_union(g[!sf::st_is_empty(g)]), "POLYGON"))
    k <- suppressMessages(sf::st_intersects(site, parts)[[1]])
    k <- if(length(k)) k[1] else which.max(as.numeric(sf::st_area(parts)))
    bb_all <- sf::st_bbox(country); bb <- sf::st_bbox(parts[k])
    if((bb[["xmax"]] - bb[["xmin"]]) * (bb[["ymax"]] - bb[["ymin"]]) <
       0.6 * (bb_all[["xmax"]] - bb_all[["xmin"]]) * (bb_all[["ymax"]] - bb_all[["ymin"]])) {
      m <- 0.05 * max(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]])
      suppressWarnings(suppressMessages(sf::st_crop(country, c(
        xmin = bb[["xmin"]] - m, ymin = bb[["ymin"]] - m,
        xmax = bb[["xmax"]] + m, ymax = bb[["ymax"]] + m))))
    } else country
  }), error = function(e) country)

  h_country <- hueco(country_view, frames$country); h_dep <- hueco(department, frames$dep); h_prov <- hueco(province, frames$province)
  # country: first-level units, neighbouring countries and sea
  p_country <- inset(country_view, country_view[country_view$name == place$departamento, ],
                     pais$nombre, sub_scale(h_country), marco = h_country,
                     label_units = FALSE, label_countries = TRUE,
                     sea_label = identical(pais$iso3, "PER"))
  # department: its provinces with names, the other departments around
  p_department <- inset(department, department[department$name == place$provincia, ],
                        saywa_titulo(pais$niveles[1], show$departamento),
                        sub_scale(h_dep), marco = h_dep,
                        context = country[country$name != place$departamento, ])
  # province: its districts with names, the other provinces around
  p_province <- inset(province, province[province$distrito == place$distrito, ],
                      saywa_titulo(pais$niveles[2], show$provincia),
                      sub_scale(h_prov), marco = h_prov,
                      names_col = "distrito",
                      # the other provinces and, beyond them, the other
                      # first-level units (land, not sea, around the province)
                      context = c(sf::st_geometry(department[department$name != place$provincia, ]),
                                  sf::st_geometry(country[country$name != place$departamento, ])))

  # in a narrow frame the name goes in two lines: in one it left the sheet
  angosto <- function(p, f, k) {
    if(is.null(p) || is.null(f)) return(p)
    t <- p$labels$title
    if(f[["w"]] < 0.16) t <- sub(" de ", "\nde ", t)
    # a name longer than its map (bold 10 pt: about 0.2 cm a letter) goes in smaller letters
    n <- max(nchar(strsplit(t, "\n", fixed = TRUE)[[1]])); cabe <- (k$w + 1.4) / 0.2
    p <- p + ggplot2::labs(title = t)
    if(n > cabe) p + ggplot2::theme(plot.title = ggplot2::element_text(size = max(6, 10 * cabe / n))) else p
  }
  p_department <- angosto(p_department, frames$dep, h_dep); p_province <- angosto(p_province, frames$province, h_prov)
  p_country <- saywa_ajusta(p_country, frames$country, h_country$w, h_country$h, width, height)
  p_department <- saywa_ajusta(p_department, frames$dep, h_dep$w, h_dep$h, width, height)
  p_province <- saywa_ajusta(p_province, frames$province, h_prov$w, h_prov$h, width, height)

  # experimental layout -------------------------------------------------------

  layout_utm <- sf::st_transform(georef, epsg_utm)

  layout_fill <- if(is.null(fill)) {
    list(ggplot2::geom_sf(fill = col_base, color = col_line, linewidth = 0.3))
  } else {
    list(
      ggplot2::geom_sf(ggplot2::aes(fill = .data[[fill]]),
                       color = col_line, linewidth = 0.3),
      ggplot2::scale_fill_manual(values = saywa_palette(layout_utm[[fill]],
                                                        style$palette),
                                 name = NULL)
    )
  }

  label_col <- if(!is.null(label) && label %in% names(layout_utm)) label else NULL

  layout_labels <- if(is.null(label_col)) NULL else {
    centers <- suppressWarnings(sf::st_centroid(sf::st_geometry(layout_utm)))
    xy <- sf::st_coordinates(centers)
    # white text on dark plots, dark text on light plots
    fills <- if(is.null(fill)) rep(col_base, nrow(layout_utm)) else {
      saywa_palette(layout_utm[[fill]], style$palette)[as.character(layout_utm[[fill]])]
    }
    rgb <- grDevices::col2rgb(fills) / 255
    light <- 0.299 * rgb[1, ] + 0.587 * rgb[2, ] + 0.114 * rgb[3, ]
    ggplot2::annotate("text", x = xy[, 1], y = xy[, 2],
                      label = as.character(layout_utm[[label_col]]),
                      family = font_family, size = 2.2,
                      color = ifelse(light < 0.5, "white", "grey10"))
  }

  p_layout <- ggplot2::ggplot(layout_utm) +
    layout_fill +
    layout_labels +
    saywa_scalebar(layout_utm, font_family, below = TRUE) +
    ggplot2::coord_sf(crs = epsg_utm, datum = NA) +
    # room under the plots for the numbers of the scale bar
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.11, 0.05))) +
    ggplot2::labs(
      title = "Croquis del ensayo",
      subtitle = paste0(nrow(layout_utm), " unidades experimentales \u00b7 Escala 1:",
                        saywa_format_scale(scale_of(layout_utm,
                          if(is.null(frames$layout)) c(x = 0, y = 0, w = 0.18, h = 0.24) else frames$layout)))
    ) +
    saywa_theme_panel(font_family) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.key.size = ggplot2::unit(0.25, "cm"),
      legend.text = ggplot2::element_text(family = font_family, size = 6.5),
      legend.margin = ggplot2::margin(0, 0, 0, 0)
    ) +
    # long treatment names (varieties) go in two columns so none is cut
    ggplot2::guides(fill = ggplot2::guide_legend(ncol = 2, byrow = TRUE))

  # main map: district ----------------------------------------------------------

  district_utm <- sf::st_transform(district, epsg_utm)
  site_xy <- sf::st_coordinates(sf::st_transform(site, epsg_utm))[1, ]
  main_scale <- scale_of(district_utm, frames$main)

  extent <- sf::st_as_sfc(sf::st_bbox(sf::st_buffer(
    sf::st_geometry(district_utm), max(diff(sf::st_bbox(district_utm)[c(1, 3)]),
                                       diff(sf::st_bbox(district_utm)[c(2, 4)])) * 0.04
  )))

  # the map takes the whole of its place in the sheet, at a round scale
  main_w <- frames$main[["w"]] * width - 1.6; main_h <- frames$main[["h"]] * height - 2.9
  extent <- sf::st_as_sfc(sf::st_bbox(saywa_marco_escala(sf::st_bbox(extent), 0, main_w, main_h)$marco,
                                      crs = sf::st_crs(epsg_utm)))
  main_scale_cm <- diff(sf::st_bbox(extent)[c("xmin", "xmax")])[[1]] / main_w
  main_k <- saywa_cortes_utm(sf::st_bbox(extent), main_w, main_h, 8)

  mask <- suppressWarnings(sf::st_difference(extent,
                                             sf::st_union(district_utm)))

  # optional online layers ----------------------------------------------------

  es_indice <- fondo %in% names(saywa_indices())
  saywa_progress(0.45, "Descargando el fondo del mapa")
  ndvi_layer <- if(es_indice) {
    saywa_ndvi_fondo(extent, district_utm, font_family, indice = fondo, estilo = indice_estilo,
                     clave_dentro = !show_panel("leyenda") || is.null(frames$legend))
  } else if(fondo == "altitud") {
    saywa_dem_fondo(extent, district_utm, font_family)
  } else if(fondo == "pendiente") {
    saywa_slope_fondo(extent, district_utm, font_family)
  }
  if(fondo %in% c("altitud", "pendiente") && !is.null(ndvi_layer))
    sources <- c(sources, "Elevaci\u00f3n AWS Terrain Tiles (SRTM, Copernicus DEM)")
  # the index goes over the satellite image, as in ArcGIS maps; the altitude
  # goes alone, on white, as in the printed location figures
  compuesto <- fondo %in% c("agricultura", "infrarrojo")
  tiles <- if(es_indice) saywa_tiles(extent, "satelital") else
    if(compuesto) saywa_s2_rgb(extent, fondo) else
    if(!fondo %in% c("ninguno", "altitud", "pendiente")) saywa_tiles(extent, fondo) else NULL
  if(insets_estilo == "satelite" && (is.null(tiles) || compuesto)) sources <- c(sources, "Esri")
  if(!is.null(tiles)) sources <- c(sources, if(compuesto) paste0(
    "Sentinel-2 (ESA Copernicus), servicio Sentinel-2 Views de Esri: ",
    if(fondo == "agricultura") "combinaci\u00f3n Agricultura (B11, B8, B2)" else
      "infrarrojo color (B8, B4, B3)") else "Esri")
  if(!is.null(ndvi_layer)) {
    info <- saywa_index_info(fondo)
    sources <- c(sources, paste(info$sigla, if(!is.null(attr(ndvi_layer, "fuente"))) attr(ndvi_layer, "fuente") else info$fuente))
  }

  saywa_progress(0.65, "Descargando r\u00edos y v\u00edas (OpenStreetMap)")
  layers <- if(isTRUE(capas)) saywa_osm(district, epsg_utm) else list()
  if(length(layers) > 0) sources <- c(sources, "OpenStreetMap")

  roads <- layers$vias
  road <- function(class) {
    if(is.null(roads)) return(NULL)
    roads[roads$clase == class, ]
  }

  layer <- function(data, ...) {
    if(is.null(data) || nrow(data) == 0) return(NULL)
    ggplot2::geom_sf(data = data, ...)
  }

  bb_main <- sf::st_bbox(extent)

  # user's layers and notes, as added in an ArcGIS layout
  extra_layer <- saywa_extra_layers(capas_extra, epsg_utm, font_family)
  notes_layer <- saywa_notes_layer(anotaciones, epsg_utm, font_family)

  # photo of the trial, as pasted in ArcGIS layouts
  photo_layer <- NULL
  # (in the "circulos" template the photo goes in its own circle)
  if(con_foto && !(plantilla == "circulos" && !is.null(frames$foto))) {
    photo_layer <- tryCatch(saywa_photo_layer(foto, bb_main, site_xy, foto_pos),
                            error = function(e) {
                              warning("No se pudo usar la foto: ", conditionMessage(e), call. = FALSE)
                              NULL
                            })
  }

  saywa_progress(0.80, "Armando la l\u00e1mina")
  p_main <- ggplot2::ggplot() +
    tiles +
    ggplot2::geom_sf(data = mask, fill = "white",
                     alpha = if(is.null(tiles)) 1 else 0.55, color = NA) +
    ndvi_layer +
    {
      # plain grey only when nothing else (altitude, index) fills the district
      if(is.null(tiles) && is.null(ndvi_layer)) {
        ggplot2::geom_sf(data = district, fill = col_base, color = NA)
      }
    } +
    {if("cuadricula" %in% elementos) saywa_cuadricula(bb_main, main_w, main_h, 8)} +
    layer(layers$rios, color = style$river, linewidth = 0.45) +
    layer(road("vecinal"), color = style$roads[["vecinal"]], linewidth = 0.35,
          linetype = "22") +
    layer(road("departamental"), color = "grey25", linewidth = 1.3) +
    layer(road("departamental"), color = style$roads[["departamental"]], linewidth = 0.8) +
    layer(road("nacional"), color = "grey20", linewidth = 1.7) +
    layer(road("nacional"), color = style$roads[["nacional"]], linewidth = 1.1) +
    extra_layer +
    ggplot2::geom_sf(data = district, fill = NA, color = "white",
                     linewidth = 2.2) +
    ggplot2::geom_sf(data = district, fill = NA, color = "grey10",
                     linewidth = 0.8, linetype = "4212") +
    ggplot2::geom_sf(data = site, shape = 21, fill = col_site,
                     color = "white", size = 4.5, stroke = 1) +
    {if("etiqueta" %in% elementos)
      saywa_annotate_label(x = site_xy[1], y = site_xy[2],
                           label = "\u00c1rea de estudio",
                           family = font_family, fontface = "bold", size = 3.4,
                           vjust = if(plantilla == "circulos") 1.8 else -0.8, fill = "white", border = 0.25)} +
    notes_layer +
    photo_layer +
    {if("escala" %in% elementos) saywa_scalebar(extent, font_family)} +
    {if("norte" %in% elementos) saywa_north(extent, font_family, style$norte)} +
    saywa_marco_diseno(bb_main, main_scale_cm, style$marco, main_k$gx, main_k$gy, accent = style$accent) +
    ggplot2::coord_sf(
      crs = epsg_utm,
      datum = sf::st_crs(epsg_utm),
      xlim = bb_main[c("xmin", "xmax")],
      ylim = bb_main[c("ymin", "ymax")],
      expand = FALSE,
      # the zoom lines leave by the right side: no numbers under them
      label_axes = if(plantilla == "circulos") "E-EN" else "ENEN"
    ) +
    ggplot2::scale_x_continuous(breaks = main_k$x, labels = saywa_rotulo_utm("E")) +
    ggplot2::scale_y_continuous(breaks = main_k$y, labels = saywa_rotulo_utm("N")) +
    ggplot2::labs(
      title = saywa_titulo(pais$niveles[3], show$distrito),
      subtitle = paste0("Escala 1:", saywa_format_scale(main_scale)),
      x = NULL, y = NULL
    ) +
    ggplot2::theme_bw(base_size = 10, base_family = font_family) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 14),
      plot.subtitle = ggplot2::element_text(size = 10, color = "grey30"),
      panel.grid = ggplot2::element_blank(),
      panel.border = ggplot2::element_rect(fill = NA, color = "black",
                                           linewidth = 0.8),
      panel.ontop = TRUE,
      panel.background = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(color = "black", size = 8),
      axis.text.y = ggplot2::element_text(angle = 90, hjust = 0.5),
      axis.text.y.right = ggplot2::element_text(angle = 90, hjust = 0.5),
      axis.ticks.length = ggplot2::unit(-0.12, "cm")
    )

  # circular zoom insets ("circulos") ------------------------------------------

  lupa_list <- list(); p_lupas <- list(); p_foto <- NULL
  if(plantilla == "circulos") {
    lupa_list <- saywa_lupas_prepare(lupas, georef, site_xy, epsg_utm, extent)
    georef_utm <- sf::st_transform(georef, epsg_utm)
    # the zoom shows the place itself: the satellite image (sharp up close) and
    # the field, not the index of the main map (10-20 m pixels, a blur at
    # that scale)
    lupa_layers <- list(
      layer(layers$rios, color = style$river, linewidth = 0.8),
      layer(road("vecinal"), color = style$roads[["vecinal"]], linewidth = 0.6, linetype = "22"),
      layer(road("departamental"), color = style$roads[["departamental"]], linewidth = 1.2),
      layer(road("nacional"), color = style$roads[["nacional"]], linewidth = 1.6),
      extra_layer,
      ggplot2::geom_sf(data = district, fill = NA, color = "grey10", linewidth = 0.8, linetype = "4212"),
      ggplot2::geom_sf(data = georef_utm, fill = col_site, colour = "white", linewidth = 0.6, alpha = 0.45),
      ggplot2::geom_sf(data = site, shape = 21, fill = col_site, color = "white", size = 3, stroke = 0.8)
    )
    fondo_tiles <- if(identical(fondo, "topografico")) "topografico" else "satelital"
    for(i in seq_along(lupa_list)) {
      lp <- lupa_list[[i]]
      p_lupas[[i]] <- saywa_lupa_panel(lp$center, lp$radio, epsg_utm, lupa_layers,
                                       fondo_tiles, lp$titulo, col_arrow, font_family)
      # the same circle on the main map
      th <- seq(0, 2 * pi, length.out = 121)
      cx <- lp$center[1] + lp$radio * cos(th); cy <- lp$center[2] + lp$radio * sin(th)
      p_main <- p_main +
        ggplot2::annotate("path", x = cx, y = cy, colour = "white", linewidth = 1.6) +
        ggplot2::annotate("path", x = cx, y = cy, colour = col_arrow, linewidth = 0.8)
    }
    if(!is.null(frames$foto)) {
      p_foto <- tryCatch(saywa_foto_circulo(foto, col_arrow, font_family), error = function(e) NULL)
    }
  }

  # legend ----------------------------------------------------------------------

  qr_text <- if(identical(qr, "maps")) {
    sprintf("https://www.google.com/maps?q=%.6f,%.6f", lat, lon)
  } else {
    qr
  }

  p_legend <- saywa_legend(
    font_family = font_family,
    style = style,
    col_site = col_site,
    info = c(
      "Sistema" = paste0("WGS 84, UTM ", zone, if(lat < 0) " Sur" else " Norte", " (EPSG:", epsg_utm, ")"),
      "Meridiano central" = paste0(zone * 6 - 183, "\u00b0, factor de escala 0.9996"),
      "Falso este / norte" = paste0("500 000 m / ", if(lat < 0) "10 000 000 m" else "0 m"),
      "Latitud de origen" = "0\u00b0, unidades en metros",
      "Centro del \u00e1rea" = sprintf("%.5f\u00b0, %.5f\u00b0", lat, lon)),
    clave = attr(ndvi_layer, "clave"), ancho_cm = if(is.null(frames$legend)) 24.6 else frames$legend[["w"]] * width,
    sources = paste(sources, collapse = ", "),
    roads = !is.null(roads),
    rivers = !is.null(layers$rios)
  )

  # real scale of the main map on the A3 sheet, measured on its drawn frame
  # (before, a rounded estimate was printed)
  # the panel measures what the scale says
  p_main <- saywa_ajusta(p_main, frames$main, main_w, main_h, width, height)
  p_main <- saywa_suelta(p_main); p_country <- saywa_suelta(p_country); p_department <- saywa_suelta(p_department)
  p_province <- saywa_suelta(p_province); p_layout <- saywa_suelta(p_layout); p_lupas <- lapply(p_lupas, saywa_suelta)
  bm <- saywa_img_box(frames$main, bb_main, width, height,
                      margins = saywa_panel_margins(p_main))
  main_scale <- signif((bb_main[["xmax"]] - bb_main[["xmin"]]) /
                         ((bm[["x1"]] - bm[["x0"]]) * width / 100), 3)
  p_main <- p_main + ggplot2::labs(
    subtitle = paste0("Escala 1:", saywa_format_scale(main_scale), " (hoja A3)"))

  # title block (cajetin) -------------------------------------------------------

  p_cajetin <- saywa_cajetin(
    font_family = font_family,
    accent = style$accent,
    aspect = (frames$cajetin[["w"]] * width) / (frames$cajetin[["h"]] * height),
    ancho_cm = frames$cajetin[["w"]] * width, alto_cm = frames$cajetin[["h"]] * height,
    institution = institution,
    title = title,
    project = project,
    author = author,
    advisor = advisor,
    place = paste(show$distrito, show$provincia, show$departamento, sep = " \u00b7 "),
    scale = paste0("1:", saywa_format_scale(main_scale)),
    date = date,
    sheet = sheet,
    zone = paste0(zone, if(lat < 0) " Sur" else " Norte"),
    qr = saywa_qr_matrix(qr_text)
  )

  # sheet -------------------------------------------------------------------------

  draw <- function(plot, frame) {
    cowplot::draw_plot(plot, x = frame[["x"]], y = frame[["y"]],
                       width = frame[["w"]], height = frame[["h"]])
  }

  # boxes of the maps on the sheet, for the arrows and the zoom lines
  utm_bb <- function(x) if(is.list(x) && !is.null(x$marco)) x$marco else sf::st_bbox(sf::st_transform(x, epsg_utm))
  box_of <- function(frame, data, plot = NULL) {
    if(is.null(frame)) return(NULL)
    saywa_img_box(frame, utm_bb(data), width, height,
                  margins = if(!is.null(plot)) saywa_panel_margins(plot))
  }
  # each arrow finds a way free of the other maps, their titles and the blocks
  links <- if(plantilla != "solo_mapa" && !identical(style$arrow_type, "ninguna")) {
    ocupa <- function(panel, frame, data, plot) {
      if(!show_panel(panel) || is.null(frame)) return(NULL)
      saywa_ocupa(box_of(frame, data, plot), saywa_panel_margins(plot), plot$labels$title, plot$labels$subtitle, width, height)
    }
    marco <- function(f) if(is.null(f)) NULL else matrix(c(f[["x"]] * width, (f[["x"]] + f[["w"]]) * width, f[["y"]] * height, (f[["y"]] + f[["h"]]) * height), 1,
                                                         dimnames = list(NULL, c("x0", "x1", "y0", "y1")))
    cadena <- Filter(Negate(is.null), list(pais = ocupa("pais", frames$country, h_country, p_country),
                                           nivel1 = ocupa("nivel1", frames$dep, h_dep, p_department),
                                           nivel2 = ocupa("nivel2", frames$province, h_prov, p_province),
                                           principal = saywa_ocupa(box_of(frames$main, extent, p_main), saywa_panel_margins(p_main), p_main$labels$title,
                                                                   p_main$labels$subtitle, width, height)))
    fijos <- rbind(if(show_panel("leyenda")) marco(frames$legend), if(show_panel("cajetin")) marco(frames$cajetin), if(croquis) marco(frames$layout),
                   if(length(p_lupas) >= 1) marco(frames$lupa1), if(length(p_lupas) >= 2) marco(frames$lupa2), if(!is.null(p_foto)) marco(frames$foto))
    saywa_flechas(cadena, fijos, if(is.null(style$arrow_type)) "curva" else style$arrow_type, col_arrow, width, height)
  }

  # zoom lines: from the circle on the main map to its circular inset
  zoom_lines <- NULL
  if(length(lupa_list)) {
    b_main <- box_of(frames$main, extent, p_main)
    bbm <- sf::st_bbox(extent)
    to_sheet <- function(xy) c(b_main[["x0"]] + (xy[1] - bbm[["xmin"]]) / (bbm[["xmax"]] - bbm[["xmin"]]) *
                                 (b_main[["x1"]] - b_main[["x0"]]),
                               b_main[["y0"]] + (xy[2] - bbm[["ymin"]]) / (bbm[["ymax"]] - bbm[["ymin"]]) *
                                 (b_main[["y1"]] - b_main[["y0"]]))
    zoom_lines <- lapply(seq_along(lupa_list), function(i) {
      lp <- lupa_list[[i]]; fr <- frames[[paste0("lupa", i)]]
      if(is.null(fr)) return(NULL)
      sq <- c(xmin = 0, xmax = 1, ymin = 0, ymax = 1)
      bz <- saywa_img_box(fr, sq, width, height, margins = saywa_panel_margins(p_lupas[[i]]))
      cz <- c((bz[["x0"]] + bz[["x1"]]) / 2, (bz[["y0"]] + bz[["y1"]]) / 2)
      rz <- c((bz[["x1"]] - bz[["x0"]]) / 2, (bz[["y1"]] - bz[["y0"]]) / 2)
      cm <- to_sheet(lp$center)
      # the two lines touch the circle of the zoom, measured in cm on the sheet
      d <- (cm - cz) * c(width, height); r <- rz[1] * width; l <- sqrt(sum(d^2))
      if(l <= r) return(NULL)
      a <- atan2(d[2], d[1]) + c(-1, 1) * acos(r / l)
      ggplot2::annotate("segment", x = cm[1], y = cm[2], xend = cz[1] + r * cos(a) / width, yend = cz[2] + r * sin(a) / height,
                               colour = col_arrow, linewidth = 0.45, linetype = "22")
    })
  }

  sheet_plot <- cowplot::ggdraw() +
    ggplot2::annotate("rect", xmin = 0.004, xmax = 0.996, ymin = 0.006,
                      ymax = 0.994, fill = NA, color = "grey15",
                      linewidth = 1.1) +
    ggplot2::annotate("rect", xmin = 0.008, xmax = 0.992, ymin = 0.012,
                      ymax = 0.988, fill = NA, color = "grey15",
                      linewidth = 0.3) +
    draw(p_main, frames$main) +
    (if(show_panel("leyenda")) draw(p_legend, frames$legend)) +
    # in "solo_mapa" the country is a small inset inside the map, on white
    (if(show_panel("pais") && plantilla == "solo_mapa")
      ggplot2::annotate("rect", xmin = frames$country[["x"]], xmax = frames$country[["x"]] + frames$country[["w"]],
                        ymin = frames$country[["y"]], ymax = frames$country[["y"]] + frames$country[["h"]],
                        fill = "white", colour = "grey20", linewidth = 0.4)) +
    (if(show_panel("pais")) draw(p_country, frames$country)) +
    (if(show_panel("nivel1") && !is.null(frames$dep)) draw(p_department, frames$dep)) +
    (if(show_panel("nivel2") && !is.null(frames$province)) draw(p_province, frames$province)) +
    (if(croquis) draw(p_layout, frames$layout)) +
    (if(length(p_lupas) >= 1) draw(p_lupas[[1]], frames$lupa1)) +
    (if(length(p_lupas) >= 2 && !is.null(frames$lupa2)) draw(p_lupas[[2]], frames$lupa2)) +
    (if(!is.null(p_foto)) draw(p_foto, frames$foto)) +
    zoom_lines +
    (if(show_panel("cajetin")) draw(p_cajetin, frames$cajetin)) +
    # country -> first level -> second level -> main map
    links +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white",
                                                           color = NA))

  # everything needed to edit the sheet afterwards: the panels as separate
  # ggplots (change titles, colours, themes and rebuild) and the layers as sf
  # objects (open them in QGIS or ArcGIS with saywa_layers())
  attr(sheet_plot, "saywa_panels") <- Filter(Negate(is.null), list(
    principal = p_main, leyenda = p_legend, peru = p_country,
    departamento = p_department, provincia = p_province, croquis = if(croquis) p_layout,
    cajetin = p_cajetin,
    lupa1 = if(length(p_lupas) >= 1) p_lupas[[1]], lupa2 = if(length(p_lupas) >= 2) p_lupas[[2]],
    foto = p_foto
  ))
  attr(sheet_plot, "saywa_layers") <- Filter(Negate(is.null), list(
    peru = country,
    departamento = department,
    provincia = province,
    distrito = district,
    rios = layers$rios,
    vias = roads,
    parcelas = georef,
    capas_usuario = if(length(capas_extra)) tryCatch(
      do.call(rbind, lapply(seq_along(capas_extra), function(i) {
        x <- sf::st_transform(sf::st_zm(capas_extra[[i]]$data), 4326)
        sf::st_sf(capa = if(is.null(capas_extra[[i]]$nombre)) paste("capa", i) else capas_extra[[i]]$nombre,
                  geometry = sf::st_geometry(x))
      })), error = function(e) NULL),
    area_estudio = sf::st_sf(nombre = "\u00c1rea de estudio", geometry = site)
  ))
  attr(sheet_plot, "saywa_frames") <- frames
  attr(sheet_plot, "saywa_letra") <- font_family

  # ggplot2 remembers the last plot, with everything of this function
  try(ggplot2::set_last_plot(NULL), silent = TRUE)
  saywa_suelta(sheet_plot)
}

# helpers -----------------------------------------------------------------------

saywa_palette <- function(values,
                          palette = c("#86CD80", "#F4CB8C", "#F3BB00",
                                      "#0198CD", "#FE6673")) {

  levels <- sort(unique(as.character(values)))

  colors <- grDevices::colorRampPalette(palette)(max(length(levels), 1L))

  stats::setNames(colors[seq_along(levels)], levels)
}

saywa_theme_panel <- function(font_family) {
  ggplot2::theme_void(base_family = font_family) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 10,
                                         margin = ggplot2::margin(b = 3)),
      plot.subtitle = ggplot2::element_text(size = 8, color = "grey35",
                                            margin = ggplot2::margin(b = 3)),
      panel.border = ggplot2::element_rect(fill = NA, color = "grey20",
                                           linewidth = 0.5),
      panel.grid = ggplot2::element_line(color = "grey82", linewidth = 0.15,
                                         linetype = "dotted"),
      axis.text = ggplot2::element_text(size = 6.5, color = "grey35"),
      axis.text.y = ggplot2::element_text(angle = 90, hjust = 0.5),
      plot.margin = ggplot2::margin(4, 4, 4, 4)
    )
}

saywa_nice_length <- function(width) {
  target <- width / 4
  steps <- c(1, 2, 5) * 10^floor(log10(target))
  steps <- c(steps, 10 * steps[1])
  steps[max(which(steps <= target))]
}

# "Distrito, Provincia, Departamento" of a point in Peru; "" anywhere else
saywa_distrito_de <- function(lon, lat) {
  if(!requireNamespace("geoperu", quietly = TRUE)) return("")
  s2 <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2)))
  tryCatch({
    d <- geoperu::peru
    k <- suppressMessages(sf::st_intersects(sf::st_sfc(sf::st_point(c(lon, lat)), crs = sf::st_crs(d)), d))[[1]]
    if(!length(k)) return("")
    x <- unlist(sf::st_drop_geometry(d)[k[1], c("distrito", "provincia", "departamento")], use.names = FALSE)
    # the capitals repeat the name: "Lima, Lima, Lima"
    paste(unique(tools::toTitleCase(tolower(enc2utf8(as.character(x))))), collapse = ", ")
  }, error = function(e) "")
}

saywa_scalebar <- function(data_utm, font_family, below = FALSE) {

  bb <- sf::st_bbox(data_utm)
  width <- bb[["xmax"]] - bb[["xmin"]]
  height <- bb[["ymax"]] - bb[["ymin"]]

  len <- saywa_nice_length(width)
  h <- max(height, width) * 0.012
  x0 <- bb[["xmin"]] + width * 0.04
  # below = TRUE puts the bar under the data (croquis), not on top of the plots
  y0 <- if(below) bb[["ymin"]] - height * 0.05 - h else bb[["ymin"]] + height * 0.04

  label <- if(len >= 1000) paste(len / 1000, "km") else paste(len, "m")

  list(
    ggplot2::annotate("rect", xmin = x0, xmax = x0 + len / 2, ymin = y0,
                      ymax = y0 + h, fill = "grey20", color = "grey20"),
    ggplot2::annotate("rect", xmin = x0 + len / 2, xmax = x0 + len, ymin = y0,
                      ymax = y0 + h, fill = "white", color = "grey20"),
    # under the croquis the numbers go below the bar, away from the plots
    # over a dark photo black letters were lost: on white, as the measures
    if(below) ggplot2::annotate("text", x = c(x0, x0 + len), y = y0 - h * 1.2,
                                label = c("0", label), family = font_family, size = 2.6, vjust = 1) else
      saywa_annotate_label(x = c(x0, x0 + len), y = y0 + h * 1.6, label = c("0", label),
                           family = font_family, size = 2.6, vjust = 0, fill = "#FFFFFFCC", border = 0,
                           label.padding = ggplot2::unit(0.12, "lines"))
  )
}

saywa_north <- function(data_utm, font_family = "", tipo = "flecha") {

  bb <- sf::st_bbox(data_utm)
  if(!is.null(tipo) && !identical(tipo, "flecha")) return(saywa_norte_diseno(bb, font_family, tipo))
  width <- bb[["xmax"]] - bb[["xmin"]]
  height <- bb[["ymax"]] - bb[["ymin"]]

  s <- max(width, height) * 0.035
  cx <- bb[["xmax"]] - width * 0.06
  cy <- bb[["ymax"]] - max(height * 0.10, s * 2.9)   # the N inside the frame in a wide map

  list(
    ggplot2::annotate("polygon", x = c(cx, cx + s * 0.6, cx),
                      y = c(cy + s * 1.6, cy, cy + s * 0.4), fill = "grey20"),
    ggplot2::annotate("polygon", x = c(cx, cx - s * 0.6, cx),
                      y = c(cy + s * 1.6, cy, cy + s * 0.4), fill = "white",
                      color = "grey20", linewidth = 0.3),
    saywa_annotate_label(x = cx, y = cy + s * 2.15, label = "N", fontface = "bold", size = 3.5,
                         family = font_family, fill = "#FFFFFFCC", border = 0,
                         label.padding = ggplot2::unit(0.12, "lines"))
  )
}

saywa_round_scale <- function(x) {
  magnitude <- 10^floor(log10(x))
  ceiling(x / magnitude * 2) / 2 * magnitude
}

saywa_format_scale <- function(x) {
  formatC(x, format = "d", big.mark = " ")
}

# `clave`: key of the index of the map (see saywa_ndvi_fondo). Sizes are for the A3
# sheet: at A4 (0.71) the smallest text stays at 5 points
saywa_legend <- function(font_family, style, col_site, info, sources,
                         roads = FALSE, rivers = FALSE, clave = NULL, ancho_cm = 24.6) {

  txt <- 3.05
  y_head <- 0.755
  y <- c(0.60, 0.44, 0.28)
  corte <- if(is.null(clave)) 0.50 else 0.62
  # room for a text of `size` in `w` (fraction of the panel): smaller if it does not fit
  cabe <- function(label, size, w) min(size, w * ancho_cm / (max(nchar(label)) * 0.052))
  ink <- function(x, y, label, size, ...) ggplot2::annotate("text", x = x, y = y, label = label, family = font_family, size = size, hjust = 0, ...)
  header <- function(xmin, xmax, label) list(
    ggplot2::annotate("segment", x = xmin, xend = xmax, y = 0.86, yend = 0.86, color = "black", linewidth = 0.6),
    ggplot2::annotate("text", x = (xmin + xmax) / 2, y = 0.93, label = label, family = font_family, fontface = "bold", size = 3.7, color = style$accent))
  cm <- 1 / ancho_cm
  group <- function(x, w, title) list(ink(x, y_head, title, 3.2, fontface = "bold"),
    ggplot2::annotate("segment", x = x, xend = x + w, y = y_head - 0.065, yend = y_head - 0.065, color = "grey60", linewidth = 0.3))
  item <- function(x, row, label, ...) ink(x + 0.95 * cm, y[row], label, txt, ...)
  line <- function(x, row, ...) ggplot2::annotate("segment", x = x, xend = x + 0.7 * cm, y = y[row], yend = y[row], ...)

  x1 <- 0.4 * cm; x2 <- x1 + 4.3 * cm; x3 <- x2 + 4.0 * cm

  p <- ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1, fill = "white", color = "black", linewidth = 0.6) +
    header(0, corte, "LEYENDA") +
    group(x1, 3.8 * cm, if(rivers) "L\u00edmites y r\u00edos" else "L\u00edmites") +
    ggplot2::annotate("point", x = x1 + 0.35 * cm, y = y[1], shape = 21, fill = col_site, color = "white", size = 3.6, stroke = 0.8) +
    item(x1, 1, "\u00c1rea de estudio") +
    line(x1, 2, color = "grey10", linewidth = 0.7, linetype = "4212") +
    item(x1, 2, "L\u00edmite distrital")
  if(rivers) p <- p + line(x1, 3, color = style$river, linewidth = 0.7) +
    item(x1, 3, "R\u00edo / quebrada", fontface = "italic", color = style$river)
  if(roads) p <- p +
    group(x2, 3.4 * cm, "Red vial") +
    line(x2, 1, color = "grey20", linewidth = 1.7) + line(x2, 1, color = style$roads[["nacional"]], linewidth = 1.1) + item(x2, 1, "Nacional") +
    line(x2, 2, color = "grey25", linewidth = 1.3) + line(x2, 2, color = style$roads[["departamental"]], linewidth = 0.8) + item(x2, 2, "Departamental") +
    line(x2, 3, color = style$roads[["vecinal"]], linewidth = 0.4, linetype = "22") + item(x2, 3, "Vecinal")

  # key of the index: its ramp with the real values, or its classes
  if(!is.null(clave)) {
    x3 <- if(roads) x3 else x2; w3 <- corte - x3 - 0.3 * cm
    p <- p + group(x3, w3, clave$titulo)
    if(!is.null(clave$rampa)) {
      yy <- 0.40; h <- 0.13
      p <- p + ink(x3, 0.625, clave$detalle[1], cabe(clave$detalle[1], 2.8, w3)) +
        ggplot2::annotation_raster(matrix(clave$rampa, nrow = 1), xmin = x3, xmax = x3 + w3, ymin = yy, ymax = yy + h, interpolate = TRUE) +
        ggplot2::annotate("rect", xmin = x3, xmax = x3 + w3, ymin = yy, ymax = yy + h, fill = NA, color = "grey30", linewidth = 0.25) +
        ggplot2::annotate("text", x = c(x3, x3 + w3), y = yy - 0.085, label = sprintf(c("Bajo %.2f", "Alto %.2f"), clave$limites), family = font_family,
                          size = txt, hjust = c(0, 1), fontface = "bold") +
        ink(x3, 0.13, clave$detalle[2], cabe(clave$detalle[2], 2.7, w3), color = "grey30")
    } else {
      n <- length(clave$textos); ys <- seq(0.625, 0.16, length.out = max(n, 5))[seq_len(n)]
      p <- p + ggplot2::annotate("rect", xmin = x3, xmax = x3 + 0.6 * cm, ymin = ys - 0.045, ymax = ys + 0.045, fill = clave$colores, color = "grey30", linewidth = 0.2) +
        ink(x3 + 0.8 * cm, ys, clave$textos, cabe(clave$textos, 2.8, w3 - 0.8 * cm)) +
        ink(x3, 0.055, clave$detalle[2], 2.4, color = "grey30")
    }
  }

  # spatial reference, one datum per row, and the sources complete
  xr <- corte + 0.35 * cm; wr <- 1 - xr - 0.3 * cm
  fu <- strwrap(paste0("Fuentes: ", sources, ". Elaborado con saywa (R)."), width = floor(wr * ancho_cm / (2.55 * 0.050)))
  ys <- seq(0.775, 0.36, length.out = length(info))
  tam <- min(txt, wr * ancho_cm / (max(nchar(names(info))) * 0.058 + max(nchar(info)) * 0.053))
  p + ggplot2::annotate("segment", x = corte, xend = corte, y = 0, yend = 1, color = "black", linewidth = 0.6) +
    header(corte, 1, "REFERENCIA ESPACIAL") +
    ink(xr, ys, names(info), tam, fontface = "bold", color = "grey25") +
    ink(xr + max(nchar(names(info))) * tam * 0.058 * cm, ys, unname(info), tam) +
    ggplot2::annotate("segment", x = xr, xend = 1 - 0.3 * cm, y = 0.29, yend = 0.29, color = "grey70", linewidth = 0.25) +
    ggplot2::annotate("text", x = xr, y = 0.25, label = paste(fu, collapse = "\n"), family = font_family, size = if(length(fu) > 3) 2.2 else 2.55,
                      hjust = 0, vjust = 1, lineheight = 0.95, color = "grey30") +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void()
}

saywa_qr_matrix <- function(text) {

  if(is.null(text) || !nzchar(text)) return(NULL)

  if(!requireNamespace("qrcode", quietly = TRUE)) {
    warning("Instala 'qrcode' para agregar el c\u00f3digo QR.", call. = FALSE)
    return(NULL)
  }

  code <- tryCatch(qrcode::qr_code(text, ecl = "H"), error = function(e) NULL)
  if(is.null(code)) return(NULL)

  matrix <- unclass(code)
  dim(matrix) <- dim(code)

  # quiet zone of 2 modules, as required by readers
  out <- matrix(FALSE, nrow(matrix) + 4, ncol(matrix) + 4)
  out[3:(nrow(matrix) + 2), 3:(ncol(matrix) + 2)] <- matrix
  out
}

saywa_cajetin <- function(font_family, accent, aspect, institution, title,
                          project, author, advisor, place, scale, date, sheet,
                          zone, qr = NULL, roles = c("Tesista:", "Asesor:"),
                          ancho_cm = 13, alto_cm = 7.1) {

  # the text grows with the block, and a long one shrinks to fit
  k <- max(0.8, min(1.2, ancho_cm / 13, alto_cm / 7.1))
  cabe <- function(x, size, w) min(size * k, w * ancho_cm / (max(1, nchar(x)) * 0.060))

  value <- function(x) if(is.null(x) || !nzchar(x)) "\u2014" else x
  # a longer role goes over the name, not beside it
  arriba <- max(nchar(roles)) > 9
  red <- accent
  ink <- "grey15"
  hl <- function(y, x0 = 0, x1 = 1) {
    ggplot2::annotate("segment", x = x0, xend = x1, y = y, yend = y,
                      color = "black", linewidth = 0.5)
  }
  vl <- function(x, y0, y1) {
    ggplot2::annotate("segment", x = x, xend = x, y = y0, yend = y1,
                      color = "black", linewidth = 0.5)
  }
  cell <- function(x, y, label, value, size = 3.0) {
    list(
      ggplot2::annotate("text", x = x, y = y + 0.045, label = label,
                        family = font_family, size = 2.5 * k, hjust = 0,
                        color = "grey30"),
      ggplot2::annotate("text", x = x + 0.01, y = y - 0.03, label = value,
                        family = font_family, fontface = "bold", size = size * k,
                        hjust = 0, color = ink)
    )
  }

  text_w <- if(is.null(qr)) 1 else 0.74
  # the name keeps its place beside the stones in a wide or a narrow block
  marca <- min(8.5 * ancho_cm / 13, 8.5 * alto_cm / 6.2)
  # without institution the title goes in the middle of its box
  sube <- if(is.null(institution) || !nzchar(institution)) 0.045 else 0

  # saywa mark: three stacked stones (a saywa is an Andean stone marker)
  stones <- data.frame(
    x = c(0.040, 0.085, 0.085, 0.040,  0.047, 0.078, 0.078, 0.047,
          0.053, 0.072, 0.072, 0.053),
    y = c(0.815, 0.815, 0.865, 0.865,  0.872, 0.872, 0.917, 0.917,
          0.924, 0.924, 0.962, 0.962),
    id = rep(1:3, each = 4)
  )

  p <- ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
                      fill = "white", color = "black", linewidth = 0.9) +

    # brand ------------------------------------------------------------------
    ggplot2::geom_polygon(data = stones,
                          ggplot2::aes(x = .data$x, y = .data$y,
                                       group = .data$id),
                          fill = c(rep(ink, 8), rep(red, 4))[order(stones$id)],
                          color = NA) +
    ggplot2::annotate("text", x = 0.232, y = 0.895, label = "SAY",
                      family = font_family, fontface = "bold", size = marca,
                      hjust = 1, color = ink) +
    ggplot2::annotate("text", x = 0.232, y = 0.895, label = "WA",
                      family = font_family, fontface = "bold", size = marca,
                      hjust = 0, color = red) +
    ggplot2::annotate("text", x = 0.107, y = 0.825,
                      label = "DEL DISE\u00d1O EXPERIMENTAL AL TERRENO",
                      family = font_family, size = 2.2 * k, hjust = 0,
                      color = "grey35") +
    hl(0.78, 0, text_w) +

    # institution and title ----------------------------------------------------
    ggplot2::annotate("text", x = text_w / 2, y = 0.725,
                      label = if(is.null(institution)) "" else toupper(institution),
                      family = font_family, size = cabe(value(institution), 2.8, text_w - 0.04), color = "grey25") +
    ggplot2::annotate("text", x = text_w / 2, y = 0.645 + sube, label = toupper(title),
                      family = font_family, fontface = "bold", size = cabe(title, 3.7, (text_w - 0.03) * 0.88),
                      color = ink) +
    ggplot2::annotate("text", x = text_w / 2, y = 0.575 + sube, label = place,
                      family = font_family, size = cabe(place, 2.8, text_w - 0.04), color = "grey25") +
    hl(0.53, 0, text_w) +

    # project --------------------------------------------------------------------
    ggplot2::annotate("text", x = 0.02, y = 0.485, label = "PROYECTO",
                      family = font_family, fontface = "bold", size = 2.6 * k,
                      hjust = 0, color = red) +
    ggplot2::annotate("text", x = 0.02, y = 0.425, label = value(project),
                      family = font_family, size = cabe(value(project), 3.0, 0.94), hjust = 0) +
    hl(0.37) +

    # reference | scale | date | sheet --------------------------------------------
    ggplot2::annotate("text", x = 0.02, y = c(0.32, 0.265, 0.21),
                      label = c("S.C. UTM", "Datum WGS 84",
                                paste("Zona", zone)),
                      family = font_family, size = 2.6 * k, hjust = 0) +
    vl(0.27, 0.17, 0.37) +
    cell(0.29, 0.27, "Escala:", scale) +
    vl(0.52, 0.17, 0.37) +
    cell(0.54, 0.27, "Fecha:", date) +
    vl(0.80, 0.17, 0.37) +
    ggplot2::annotate("text", x = 0.90, y = 0.27, label = sheet,
                      family = font_family, fontface = "bold", size = 5.2,
                      color = ink) +
    hl(0.17) +

    # people -------------------------------------------------------------------
    ggplot2::annotate("text", x = c(0.02, 0.52), y = if(arriba) 0.125 else 0.085,
                      label = roles,
                      family = font_family, size = 2.6 * k, hjust = 0,
                      color = "grey30") +
    ggplot2::annotate("text", x = if(arriba) c(0.02, 0.52) else c(0.11, 0.605),
                      y = if(arriba) 0.055 else 0.085,
                      label = c(value(author), value(advisor)),
                      family = font_family, fontface = "bold", size = c(cabe(value(author), 2.9, if(arriba) 0.46 else 0.375), cabe(value(advisor), 2.9, if(arriba) 0.46 else 0.375)),
                      hjust = 0) +
    vl(0.50, 0, 0.17)

  # qr code ---------------------------------------------------------------------

  if(!is.null(qr)) {
    image <- ifelse(qr, "black", "white")

    # keep the qr square on paper: aspect = width / height of the cajetin
    qr_w <- min(0.46 / aspect, 1 - text_w - 0.03)
    qr_h <- qr_w * aspect
    qr_y <- 0.72 - qr_h / 2
    qr_x <- (text_w + 1) / 2

    p <- p +
      vl(text_w, 0.37, 1) +
      ggplot2::annotation_raster(image, xmin = qr_x - qr_w / 2,
                                 xmax = qr_x + qr_w / 2,
                                 ymin = qr_y, ymax = qr_y + qr_h,
                                 interpolate = FALSE) +
      ggplot2::annotate("text", x = 0.87, y = 0.42,
                        label = "Ubicaci\u00f3n en Google Maps",
                        family = font_family, size = 2.3 * k, color = "grey30")
  }

  p +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void()
}

# progress of a long sheet: the app sets option saywa.progress to a function
# (fraction, message) that writes where the sheet is; outside the app it does nothing
saywa_progress <- function(p, msg) {
  if(saywa_ligero()) gc()                 # what the step before does not use any more
  f <- getOption("saywa.progress")
  if(is.function(f)) try(f(p, msg), silent = TRUE)
  invisible(NULL)
}

# in-memory cache: heavy results that do not change during an R session
saywa_mem <- new.env(parent = emptyenv())

saywa_memo <- function(key, expr) {
  key <- paste(key, collapse = "|")
  if(!exists(key, envir = saywa_mem, inherits = FALSE)) {
    # a download that failed is not kept: one cut of the connection left the country
    # without boundaries until the program was closed
    if(is.null(expr)) return(NULL)
    assign(key, expr, envir = saywa_mem)
  }
  get(key, envir = saywa_mem, inherits = FALSE)
}

# online layers -------------------------------------------------------------------

saywa_cache_dir <- function() {
  dir <- tools::R_user_dir("saywa", which = "cache")
  if(!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir
}

saywa_utm_label <- function(x, axis = "") {
  out <- paste(format(x, big.mark = " ", scientific = FALSE, trim = TRUE),
               "m", axis)
  out[is.na(x)] <- NA
  out
}

saywa_detail_limits <- function(department) {

  file <- file.path(saywa_cache_dir(),
                    paste0("limites_", gsub("[^A-Z]", "", department), ".rds"))

  cached <- saywa_cache_read(file)
  if(!is.null(cached)) return(cached)

  if(!requireNamespace("geoperu", quietly = TRUE)) return(NULL)

  detail <- tryCatch(
    suppressMessages(geoperu::get_geo_peru(department, level = "dep",
                                           simplified = FALSE,
                                           showProgress = FALSE)),
    error = function(e) NULL
  )

  if(is.null(detail) || !all(c("provincia", "distrito") %in% names(detail))) {
    warning("No se pudieron descargar los l\u00edmites completos; ",
            "se usan los simplificados.", call. = FALSE)
    return(NULL)
  }

  detail <- sf::st_sf(
    sf::st_drop_geometry(detail)[, c("departamento", "provincia", "distrito")],
    geometry = sf::st_geometry(sf::st_transform(detail, 4326))
  )

  saveRDS(detail, file)
  detail
}

saywa_osm <- function(district, epsg_utm) {

  if(!requireNamespace("osmdata", quietly = TRUE)) {
    warning("Instala 'osmdata' para agregar r\u00edos y v\u00edas.", call. = FALSE)
    return(list())
  }

  bb <- sf::st_bbox(sf::st_transform(district, 4326))
  key <- paste(round(bb, 4), collapse = "_")
  file <- file.path(saywa_cache_dir(), paste0("osm_", gsub("[.-]", "", key), ".rds"))

  cached <- saywa_cache_read(file)
  if(!is.null(cached)) return(cached)

  # public Overpass servers; some are slow or blocked from some networks,
  # so each one gets a hard time limit and the first that answers is kept
  servers <- unique(c(getOption("saywa.overpass"),
                      "https://overpass-api.de/api/interpreter",
                      "https://maps.mail.ru/osm/tools/overpass/api/interpreter",
                      "https://overpass.private.coffee/api/interpreter",
                      "https://overpass.kumi.systems/api/interpreter"))

  # one request for rivers and roads together
  features <- c('"waterway"="river"', '"waterway"="stream"',
                '"highway"="trunk"', '"highway"="primary"',
                '"highway"="secondary"', '"highway"="tertiary"',
                '"highway"="unclassified"')

  q <- osmdata::opq(bbox = as.numeric(bb), timeout = 25)
  q <- osmdata::add_osm_features(q, features = features)
  body <- paste0("data=", utils::URLencode(osmdata::opq_string(q), reserved = TRUE))

  # the request is made here with curl so each server has a real time limit;
  # osmdata only parses the answer
  # one time budget for all the servers together: four slow servers used to
  # keep the app frozen for two minutes
  budget <- getOption("saywa.osm_budget", 45)
  start <- Sys.time()

  lines <- NULL
  for(url in servers) {
    left <- budget - as.numeric(difftime(Sys.time(), start, units = "secs"))
    if(left < 5) break
    lines <- tryCatch({
      h <- curl::new_handle(timeout = min(getOption("saywa.overpass_timeout", 30), left),
                            connecttimeout = min(10, left), postfields = body)
      res <- curl::curl_fetch_memory(url, handle = h)
      if(res$status_code != 200) stop("HTTP ", res$status_code)
      doc <- xml2::read_xml(rawToChar(res$content))
      suppressMessages(osmdata::osmdata_sf(q, doc = doc))$osm_lines
    }, error = function(e) NULL)
    if(!is.null(lines)) {
      options(saywa.overpass = url)   # remember the server that answered
      break
    }
  }

  clip <- function(x, cols) {
    if(is.null(x) || nrow(x) == 0) return(NULL)
    x <- sf::st_sf(x[, intersect(cols, names(x)), drop = FALSE])
    x <- suppressWarnings(suppressMessages(
      sf::st_intersection(saywa_valido(x), sf::st_geometry(district))
    ))
    if(nrow(x) == 0) NULL else sf::st_transform(x, epsg_utm)
  }

  rivers <- roads <- NULL
  if(!is.null(lines)) {
    if("waterway" %in% names(lines)) {
      rivers <- clip(lines[lines$waterway %in% c("river", "stream"), ],
                     c("name", "waterway"))
    }
    if("highway" %in% names(lines)) {
      roads <- clip(lines[lines$highway %in% c("trunk", "primary", "secondary",
                                               "tertiary", "unclassified"), ],
                    c("name", "highway"))
    }
  }

  if(!is.null(roads)) {
    roads$clase <- ifelse(roads$highway %in% c("trunk", "primary"), "nacional",
                   ifelse(roads$highway == "secondary", "departamental",
                          "vecinal"))
  }

  if(is.null(rivers) && is.null(roads)) {
    warning("OpenStreetMap no respondi\u00f3; el mapa se hizo sin r\u00edos ",
            "ni v\u00edas.", call. = FALSE)
    return(list())
  }

  layers <- list(rios = rivers, vias = roads)
  saveRDS(layers, file)
  layers
}

saywa_tiles <- function(extent, fondo) {

  if(!requireNamespace("maptiles", quietly = TRUE) ||
     !requireNamespace("terra", quietly = TRUE)) {
    warning("Instala 'maptiles' y 'terra' para usar fondos de Esri.",
            call. = FALSE)
    return(NULL)
  }

  service <- switch(fondo,
    topografico = "World_Topo_Map",
    relieve = "World_Shaded_Relief",
    satelital = "World_Imagery"
  )


  # about 1500 px across a wide map; a plot or a field (< 3 km) gets 3000 px,
  # so an A3 sheet at 300 dpi is not an enlarged image (few tiles there)
  bbx <- sf::st_bbox(sf::st_transform(extent, 4326))
  lat_c <- (bbx[["ymin"]] + bbx[["ymax"]]) / 2
  width_m <- max(diff(sf::st_bbox(extent)[c(1, 3)]), 50)
  px <- if(width_m < 3000) (if(saywa_ligero()) 1800 else 3000) else 1500
  zoom_want <- floor(log2(156543.03 * cos(lat_c * pi / 180) / (width_m / px)))
  # World_Shaded_Relief only has tiles up to level 13: above it Esri answers
  # "Map data not yet available" over the whole map. Imagery exists at zoom 17
  # everywhere; zoom 18-19 only where Esri has it, so it is used only after
  # checking that every tile of the map exists there
  zoom <- max(3, min(if(identical(fondo, "relieve")) 13 else 17, zoom_want))
  sharp <- FALSE
  if(identical(fondo, "satelital") && zoom_want > 17 &&
     requireNamespace("curl", quietly = TRUE)) {
    for(z in min(19, zoom_want):18) {
      if(saywa_esri_tiles_ok("World_Imagery", bbx, z)) { zoom <- z; sharp <- TRUE; break }
    }
  }

  provider <- maptiles::create_provider(
    name = paste0("esri_", fondo, if(sharp) "_hi"),
    url = paste0("https://server.arcgisonline.com/ArcGIS/rest/services/",
                 service, "/MapServer/tile/{z}/{y}/{x}.jpg",
                 if(sharp) "?blankTile=false"),
    citation = "Esri"
  )

  raster <- tryCatch(
    maptiles::get_tiles(sf::st_as_sf(extent), provider = provider, zoom = zoom,
                        crop = TRUE, project = TRUE,
                        cachedir = saywa_cache_dir(), verbose = FALSE),
    error = function(e) NULL
  )

  if(is.null(raster)) {
    warning("No se pudo descargar el fondo de Esri; el mapa se hizo sin fondo.",
            call. = FALSE)
    return(NULL)
  }

  saywa_raster_layer(raster)
}

# false-colour composite of Sentinel-2 made by Esri for the box of the map (the
# least cloudy images of the last 14 months), as an RGB raster in its CRS
saywa_s2_rgb <- function(extent, fondo) {
  for(p in c("curl", "terra")) {
    if(!requireNamespace(p, quietly = TRUE)) {
      warning("Instala '", p, "' para usar este fondo.", call. = FALSE)
      return(NULL)
    }
  }
  fn <- if(fondo == "agricultura") "Agriculture with DRA" else "Color Infrared with DRA"
  bb <- sf::st_bbox(extent)
  epsg <- sf::st_crs(extent)$epsg
  dx <- bb[["xmax"]] - bb[["xmin"]]
  dy <- bb[["ymax"]] - bb[["ymin"]]
  side <- min(if(saywa_ligero()) 1600 else 2400, max(dx, dy) / 10)
  w <- max(50, round(side * dx / max(dx, dy)))
  h <- max(50, round(side * dy / max(dx, dy)))
  enc <- function(x) utils::URLencode(x, reserved = TRUE)
  mosaic <- paste0('{"mosaicMethod":"esriMosaicAttribute","sortField":"cloudcover",',
                   '"ascending":true,"where":"cloudcover < 0.3"}')
  url <- paste0(
    "https://sentinel.arcgis.com/arcgis/rest/services/Sentinel2/ImageServer/exportImage?",
    "bbox=", paste(round(c(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]]), 1), collapse = ","),
    "&bboxSR=", epsg, "&imageSR=", epsg, "&size=", w, ",", h,
    "&format=png&interpolation=RSP_BilinearInterpolation",
    "&mosaicRule=", enc(mosaic),
    "&renderingRule=", enc(paste0('{"rasterFunction":"', fn, '"}')), "&f=image")
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file), add = TRUE)
  r <- tryCatch({
    h0 <- curl::new_handle(timeout = 120, connecttimeout = 15,
                           useragent = "saywa R package (github.com/bryanchavez03/saywa)")
    curl::curl_download(url, file, handle = h0, quiet = TRUE)
    x <- terra::rast(file)
    if(terra::nlyr(x) < 3) stop("no es una imagen RGB")
    # transparent pixels (no image there) go white
    if(terra::nlyr(x) >= 4) {
      a <- x[[4]]
      x <- x[[1:3]]
      x[a == 0] <- 255
    }
    terra::ext(x) <- terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]])
    terra::crs(x) <- paste0("EPSG:", epsg)
    x
  }, error = function(e) NULL)
  if(is.null(r)) {
    warning("No se pudo descargar la imagen Sentinel-2 (Esri); el mapa se hizo sin fondo.",
            call. = FALSE)
    return(NULL)
  }
  saywa_raster_layer(r)
}

saywa_raster_layer <- function(raster, vacio = "blanco") {

  canal <- function(i) terra::values(raster[[i]], mat = FALSE)
  r <- canal(1); hay <- if(vacio == "transparente") !is.na(r)
  image <- saywa_pixeles(r, canal(2), canal(3), terra::ncol(raster), terra::nrow(raster), hay)

  e <- as.vector(terra::ext(raster))

  saywa_capa_imagen(image, xmin = e[["xmin"]], xmax = e[["xmax"]],
                             ymin = e[["ymin"]], ymax = e[["ymax"]],
                             interpolate = TRUE)
}

#' Style of saywa maps
#'
#' Colors and font used by [saywa_map()]. Change any of them to adapt the sheet
#' to your institution; the geographic content is not affected.
#'
#' @param font Character scalar. Font family (default = `"Arial"`, the font used
#'   by ArcGIS). Falls back to `"sans"` when it is not installed.
#' @param accent Character scalar. Color of titles and highlights (default red,
#'   as in professional map sheets).
#' @param palette Character vector. Colors of the treatments in the
#'   experimental layout (default = TARPUY palette).
#' @param site Character scalar. Color of the study area point.
#' @param focus Character scalar. Color of the highlighted unit in the
#'   secondary maps.
#' @param arrow Character scalar. Color of the arrows between maps.
#' @param arrow_type Character scalar. Arrows between maps: `"curva"` (curved,
#'   default), `"recta"` (straight), `"angulo"` (right angles), `"fina"` (thin)
#'   or `"ninguna"` (none). Each one looks for a way free of maps and titles.
#' @param norte Character scalar. North of the maps: `"flecha"` (arrow, default),
#'   `"rosa"` (compass rose with N, S, E, O), `"cruz"` (cross with N, S, E, O) or
#'   `"circulo"` (arrow in a circle).
#' @param marco Character scalar. Frame of the maps: `"simple"` (default),
#'   `"doble"` (double line), `"cebra"` (black and white blocks on the grid),
#'   `"antiguo"` (old map) or `"esquinas"` (corners in the accent colour).
#' @param river Character scalar. Color of rivers and streams.
#' @param roads Named character vector with the colors of the `nacional`,
#'   `departamental` and `vecinal` road network.
#'
#' @return A list used by the `style` argument of [saywa_map()].
#'
#' @export
#'
#' @examples
#'
#' saywa_style(accent = "#1B5E20", palette = c("#264653", "#2A9D8F", "#E9C46A"))
#'

saywa_style <- function(font = "Arial",
                        accent = "#C0392B",
                        palette = c("#86CD80", "#F4CB8C", "#F3BB00", "#0198CD",
                                    "#FE6673"),
                        site = "#FE6673",
                        focus = "#F3BB00",
                        arrow = "#325d88",
                        arrow_type = c("curva", "recta", "angulo", "fina", "ninguna"),
                        norte = c("flecha", "rosa", "cruz", "circulo"),
                        marco = c("simple", "doble", "cebra", "antiguo", "esquinas"),
                        river = "#3B8BD0",
                        roads = c(nacional = "#E4572E",
                                  departamental = "#F2C14E",
                                  vecinal = "grey35")) {

  arrow_type <- match.arg(arrow_type); norte <- match.arg(norte); marco <- match.arg(marco)
  colors <- c(accent, palette, site, focus, arrow, river, roads)
  valid <- vapply(colors, function(x) {
    !inherits(tryCatch(grDevices::col2rgb(x), error = function(e) e), "error")
  }, logical(1))

  if(!all(valid)) {
    stop("Invalid color(s): ", paste(colors[!valid], collapse = ", "),
         call. = FALSE)
  }

  if(!all(c("nacional", "departamental", "vecinal") %in% names(roads))) {
    stop("'roads' must have the names nacional, departamental and vecinal.",
         call. = FALSE)
  }

  list(font = font, accent = accent, palette = palette, site = site,
       focus = focus, arrow = arrow, arrow_type = arrow_type, norte = norte, marco = marco, river = river, roads = roads)
}

# a cache file cut off by an interrupted download would break every map:
# if it cannot be read it is deleted and downloaded again
saywa_cache_read <- function(file) {
  if(!file.exists(file)) return(NULL)
  tryCatch(readRDS(file), error = function(e) {
    unlink(file)
    NULL
  })
}


# Place names from INEI come in capitals without accents ("JOSE MARIA QUIMPER").
# Title case in Spanish style, with the accents of common Peruvian toponyms.
saywa_nice_name <- function(x) {
  if(length(x) == 0 || is.na(x)) return(x)
  small <- c("de", "del", "la", "las", "los", "el", "y", "e", "en")
  words <- strsplit(tolower(trimws(as.character(x))), "\\s+")[[1]]
  words <- vapply(seq_along(words), function(i) {
    w <- words[i]
    if(i > 1 && w %in% small) return(w)
    hit <- saywa_accents[w]
    if(!is.na(hit)) return(unname(hit))
    paste0(toupper(substr(w, 1, 1)), substr(w, 2, nchar(w)))
  }, character(1))
  paste(words, collapse = " ")
}

saywa_accents <- c(
  peru = "Per\u00fa", ancash = "\u00c1ncash", apurimac = "Apur\u00edmac",
  huanuco = "Hu\u00e1nuco", junin = "Jun\u00edn", martin = "Mart\u00edn",
  camana = "Caman\u00e1", jose = "Jos\u00e9", maria = "Mar\u00eda",
  nicolas = "Nicol\u00e1s", pierola = "Pi\u00e9rola", bongara = "Bongar\u00e1",
  rodriguez = "Rodr\u00edguez", asuncion = "Asunci\u00f3n",
  concepcion = "Concepci\u00f3n", ascension = "Ascensi\u00f3n",
  chiliquin = "Chiliqu\u00edn", jesus = "Jes\u00fas", simon = "Sim\u00f3n",
  bolivar = "Bol\u00edvar", belen = "Bel\u00e9n", jaen = "Ja\u00e9n",
  juanjui = "Juanju\u00ed", rimac = "R\u00edmac", ancon = "Anc\u00f3n",
  rio = "R\u00edo", cesar = "C\u00e9sar", andres = "Andr\u00e9s",
  tomas = "Tom\u00e1s", ramon = "Ram\u00f3n", angel = "\u00c1ngel",
  galvez = "G\u00e1lvez", garcia = "Garc\u00eda", gonzalez = "Gonz\u00e1lez",
  fernandez = "Fern\u00e1ndez", sanchez = "S\u00e1nchez", perez = "P\u00e9rez",
  lopez = "L\u00f3pez", diaz = "D\u00edaz", gomez = "G\u00f3mez",
  alvarez = "\u00c1lvarez", martinez = "Mart\u00ednez", ramirez = "Ram\u00edrez",
  pachacamac = "Pachac\u00e1mac", huancane = "Huancan\u00e9",
  canete = "Ca\u00f1ete", ocona = "Oco\u00f1a", acari = "Acar\u00ed",
  lucanas = "Lucanas", ayavaca = "Ayabaca", sullana = "Sullana",
  tarapoto = "Tarapoto", yurimaguas = "Yurimaguas", leon = "Le\u00f3n",
  inambari = "Inambari", tambopata = "Tambopata", huancavelica = "Huancavelica",
  quimper = "Quimper", jauja = "Jauja", maranon = "Mara\u00f1\u00f3n",
  union = "Uni\u00f3n", independencia = "Independencia", republica = "Rep\u00fablica"
)


# NDVI of Sentinel-2 (10 m) for the whole district, as in ArcGIS maps: real
# NDVI values (recent images with few clouds), coloured with a continuous
# five-class red-to-green legend, shown only inside the district over the
# satellite image, with the share of each class
saywa_ndvi_fondo <- function(extent, area, font_family = "sans", indice = "ndvi",
                             estilo = "continuo", clave_dentro = TRUE) {

  info <- saywa_index_info(indice)
  for(p in c("curl", "jsonlite", "terra")) {
    if(!requireNamespace(p, quietly = TRUE)) {
      warning("Instala '", p, "' para usar el fondo ", info$sigla, ".", call. = FALSE)
      return(NULL)
    }
  }

  bb <- sf::st_bbox(extent)
  epsg <- sf::st_crs(extent)$epsg
  dx <- bb[["xmax"]] - bb[["xmin"]]
  dy <- bb[["ymax"]] - bb[["ymin"]]
  # 10 m pixels when the district is small, at most 2400 px on the long side
  # (20 m for the indices of that size: more pixels would say nothing more)
  side <- min(if(saywa_ligero()) 1400 else 2400, max(dx, dy) / if(identical(info$res, "20 m")) 20 else 10)
  talla <- function(s) { w <<- max(50, round(s * dx / max(dx, dy))); h <<- max(50, round(s * dy / max(dx, dy))) }
  w <- h <- NULL; talla(side)

  fecha <- NULL; nota <- NULL
  # without clouds and with the image corrected by the ESA; if it cannot be, the scene of Esri
  limpio <- if(info$id != "vhi") tryCatch(saywa_s2_compuesta(extent, area, info$id, lado = if(saywa_ligero()) 900 else 1400), error = function(e) NULL)
  if(!is.null(limpio) && limpio$lleno < 0.5) limpio <- NULL
  r <- if(!is.null(limpio)) {
    w <- terra::ncol(limpio$r); h <- terra::nrow(limpio$r)
    fe <- format(limpio$fechas, "%d/%m/%Y")
    nota <- list(texto = paste0("Sentinel-2 L2A, ", round(limpio$res), " m. Sin nubes, ", if(fe[1] == fe[2]) fe[1] else paste(fe, collapse = " a ")),
                 fuente = "Sentinel-2 L2A (ESA Copernicus), cat\u00e1logo Earth Search")
    if(limpio$lleno < 0.98) warning(sprintf("%s: en el %.0f %% del distrito no hubo ninguna fecha sin nubes; esa parte sale sin color.", info$sigla, 100 * (1 - limpio$lleno)), call. = FALSE)
    limpio$r
  } else tryCatch({
    if(info$id == "vhi") {
      x <- saywa_vhi_raster(extent)
      fecha <- attr(x, "fecha")
      # the 4 km cells on the map grid, without smoothing: they are what NOAA gives
      terra::resample(x, terra::rast(terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]]),
                                     ncols = w, nrows = h, crs = paste0("EPSG:", epsg)),
                      method = "near")
    } else {
      # the least cloudy images, one over the other until the whole map is
      # covered (one image is one satellite pass: a strip, and the latest one
      # alone left part of the map without index). The Esri service keeps only
      # the last 14 months, so they are always recent images.
      mosaic <- paste0('{"mosaicMethod":"esriMosaicAttribute","sortField":"cloudcover",',
                       '"ascending":true,"where":"cloudcover < 0.3"}')
      baja <- function() saywa_s2_download(c(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]]), epsg, w, h, info, mosaic)
      # it did not arrive in time: a lighter image is better than a sheet without index
      tryCatch(baja(), error = function(e) {
        if(side <= 700) return(baja())
        talla(700); x <- baja()
        warning("Tu internet est\u00e1 lento: el ", info$sigla, " se baj\u00f3 con menos detalle.", call. = FALSE); x
      })
    }
  }, error = function(e) NULL)
  if(is.null(r)) {
    warning("No se pudo descargar el ", info$sigla, " (", info$fuente, "): tu internet est\u00e1 lento o se cort\u00f3. El mapa sali\u00f3 sin \u00edndice; genera la l\u00e1mina otra vez.",
            call. = FALSE)
    return(NULL)
  }

  if(is.null(limpio) && info$id != "vhi")
    warning(info$sigla, ": no se pudo quitar las nubes (no respondi\u00f3 el cat\u00e1logo de la ESA). Las manchas rojas redondeadas pueden ser nubes, no falta de vegetaci\u00f3n.", call. = FALSE)
  # grid exactly on the requested box, NDVI only inside the district
  r <- terra::clamp(r, info$rango[1], info$rango[2], values = FALSE)
  r <- terra::mask(r, terra::vect(sf::st_union(sf::st_geometry(area))))
  v <- matrix(terra::values(r, mat = FALSE), nrow = h, ncol = w, byrow = TRUE)
  rm(r); if(saywa_ligero()) gc()

  # continuous ("stretched" in ArcGIS): the colours of the classes as one
  # ramp, stretched between the 2 % and 98 % of the values of the district, drawn
  # smooth; the legend gives the real high and low values. VHI keeps its
  # classes: its 4 km cells are what NOAA gives.
  if(identical(estilo, "continuo") && info$id != "vhi" && any(!is.na(v))) {
    return(structure(saywa_index_stretch(v, info, bb, area, extent, font_family, fecha, clave_dentro, nota), fuente = nota$fuente))
  }

  # five classes with sharp edges, as in ArcGIS NDVI maps
  cl <- info$clases
  k <- pmin(pmax(findInterval(v, cl$desde), 1L), nrow(cl))
  image <- saywa_paleta(as.vector(t(matrix(k, h, w))), cl$color, w, h)

  # share of the district in each class, for the legend
  n <- tabulate(k[!is.na(v)], nbins = nrow(cl))
  pct <- if(sum(n) > 0) round(100 * n / sum(n)) else rep(0, nrow(cl))
  lab <- paste0(format(cl$desde), " a ", format(cl$hasta), "  ", cl$clase, " (", pct, " %)")

  # the key goes to the legend of the sheet; inside the map it hid part of it
  if(!clave_dentro) return(structure(list(
    saywa_capa_imagen(image, xmin = bb[["xmin"]], xmax = bb[["xmax"]],
                               ymin = bb[["ymin"]], ymax = bb[["ymax"]], interpolate = FALSE)),
    fuente = nota$fuente,
    clave = list(titulo = info$sigla, detalle = c(info$nombre, if(!is.null(nota)) nota$texto else paste0(if(info$id == "vhi") "NOAA" else "Sentinel-2", ", ", info$res,
                                                                      if(!is.null(fecha)) paste0(", ", format(fecha, "%d/%m/%Y")))),
                 colores = cl$color, textos = paste0(cl$desde, " a ", cl$hasta, "  ", cl$clase, " (", pct, " %)"))))

  # legend "NDVI" with the classes, in the corner that hides the least of the
  # district (the north arrow is top right, the scale bar bottom left)
  bx <- dx * 0.030
  by <- dy * 0.036
  lw <- dx * 0.38
  lh <- by * 1.35 * nrow(cl) + dy * 0.085
  corners <- list(c(bb[["xmax"]] - dx * 0.015 - lw, bb[["ymin"]] + dy * 0.025),
                  c(bb[["xmin"]] + dx * 0.015, bb[["ymax"]] - dy * 0.025 - lh),
                  c(bb[["xmin"]] + dx * 0.015, bb[["ymin"]] + dy * 0.11),
                  c(bb[["xmax"]] - dx * 0.015 - lw, bb[["ymax"]] - dy * 0.20 - lh))
  dist_union <- sf::st_union(sf::st_geometry(area))
  hidden <- vapply(corners, function(o) {
    box <- sf::st_as_sfc(sf::st_bbox(c(xmin = o[1], ymin = o[2], xmax = o[1] + lw,
                                       ymax = o[2] + lh), crs = sf::st_crs(extent)))
    as.numeric(sum(sf::st_area(suppressWarnings(sf::st_intersection(box, dist_union)))))
  }, numeric(1))
  o <- corners[[which.min(hidden)]]
  x1 <- o[1] + dx * 0.015
  y1 <- o[2] + dy * 0.02
  ys <- y1 + (rev(seq_len(nrow(cl))) - 1) * by * 1.35

  list(
    saywa_capa_imagen(image, xmin = bb[["xmin"]], xmax = bb[["xmax"]],
                               ymin = bb[["ymin"]], ymax = bb[["ymax"]],
                               interpolate = FALSE),
    ggplot2::annotate("rect", xmin = o[1], xmax = o[1] + lw,
                      ymin = o[2], ymax = o[2] + lh,
                      fill = "white", alpha = 0.9, color = "grey40", linewidth = 0.2),
    ggplot2::annotate("rect", xmin = x1, xmax = x1 + bx, ymin = ys, ymax = ys + by,
                      fill = cl$color, color = "grey30", linewidth = 0.2),
    ggplot2::annotate("text", x = x1 + bx * 1.5, y = ys + by / 2, label = lab,
                      hjust = 0, size = 2.1, family = font_family),
    ggplot2::annotate("text", x = x1, y = max(ys) + by + dy * 0.035,
                      label = paste0(info$sigla, " (", if(info$id == "vhi") "NOAA" else "Sentinel-2", ", ",
                                     info$res, if(!is.null(fecha)) paste0(", semana del ", format(fecha, "%d/%m/%Y")), ")"),
                      hjust = 0, size = 2.7,
                      fontface = "bold", family = font_family)
  )
}

# "Departamento de Ucayali", but "Comunidad de Madrid" (not "Comunidad de
# Comunidad de Madrid") when the name already starts with the level
saywa_titulo <- function(nivel, nombre) {
  # "Regi\u00f3n Metropolitana", "Bogota Capital District": the name already says the level
  if(grepl(paste0("^", tolower(nivel), "\\b"), tolower(nombre))) nombre else paste(nivel, "de", nombre)
}

saywa_index_stretch <- function(v, info, bb, area, extent, font_family = "sans", fecha = NULL,
                                clave_dentro = TRUE, nota = NULL) {
  dx <- bb[["xmax"]] - bb[["xmin"]]; dy <- bb[["ymax"]] - bb[["ymin"]]
  # a sample of a million cells gives the same limits
  q <- stats::quantile(if(length(v) > 2e6) v[seq(1, length(v), length.out = 1e6)] else v, c(0.02, 0.98), na.rm = TRUE, names = FALSE)
  if(!all(is.finite(q)) || q[2] <= q[1]) q <- range(v, na.rm = TRUE) + c(-1e-6, 1e-6)
  ramp <- grDevices::colorRamp(info$clases$color, space = "Lab")
  # 1024 steps of the ramp: the eye does not tell them apart
  k <- as.integer(1.5 + 1023 * pmin(1, pmax(0, (t(v) - q[1]) / (q[2] - q[1]))))
  image <- saywa_paleta(k, grDevices::rgb(ramp(seq(0, 1, length.out = 1024)), maxColorValue = 255), ncol(v), nrow(v))

  # the two ends of the ramp are the 2 % and the 98 % of the values: what is written
  if(!clave_dentro) return(structure(list(
    saywa_capa_imagen(image, xmin = bb[["xmin"]], xmax = bb[["xmax"]],
                               ymin = bb[["ymin"]], ymax = bb[["ymax"]], interpolate = TRUE)),
    clave = list(titulo = info$sigla, detalle = c(info$nombre, if(!is.null(nota)) nota$texto else paste0("Sentinel-2 L1C, ", info$res, ". Sin correcci\u00f3n atmosf\u00e9rica")),
                 rampa = grDevices::rgb(ramp(seq(0, 1, length.out = 100)), maxColorValue = 255), limites = q)))

  # legend: gradient from high (top) to low, real values of the district
  lw <- dx * 0.27; lh <- dy * 0.30
  corners <- list(c(bb[["xmax"]] - dx * 0.015 - lw, bb[["ymin"]] + dy * 0.025),
                  c(bb[["xmin"]] + dx * 0.015, bb[["ymax"]] - dy * 0.025 - lh),
                  c(bb[["xmin"]] + dx * 0.015, bb[["ymin"]] + dy * 0.11),
                  c(bb[["xmax"]] - dx * 0.015 - lw, bb[["ymax"]] - dy * 0.20 - lh))
  dist_union <- sf::st_union(sf::st_geometry(area))
  hidden <- vapply(corners, function(o) {
    box <- sf::st_as_sfc(sf::st_bbox(c(xmin = o[1], ymin = o[2], xmax = o[1] + lw,
                                       ymax = o[2] + lh), crs = sf::st_crs(extent)))
    as.numeric(sum(sf::st_area(suppressWarnings(sf::st_intersection(box, dist_union)))))
  }, numeric(1))
  o <- corners[[which.min(hidden)]]
  gx <- o[1] + dx * 0.015; gw <- dx * 0.025
  gy0 <- o[2] + lh * 0.08; gy1 <- o[2] + lh * 0.72
  grad <- matrix(grDevices::rgb(ramp(seq(1, 0, length.out = 100)), maxColorValue = 255), ncol = 1)
  vmax <- max(v, na.rm = TRUE); vmin <- min(v, na.rm = TRUE)

  list(
    saywa_capa_imagen(image, xmin = bb[["xmin"]], xmax = bb[["xmax"]],
                               ymin = bb[["ymin"]], ymax = bb[["ymax"]], interpolate = TRUE),
    ggplot2::annotate("rect", xmin = o[1], xmax = o[1] + lw, ymin = o[2], ymax = o[2] + lh,
                      fill = "white", alpha = 0.9, color = "grey40", linewidth = 0.2),
    ggplot2::annotation_raster(grad, xmin = gx, xmax = gx + gw, ymin = gy0, ymax = gy1,
                               interpolate = TRUE),
    ggplot2::annotate("rect", xmin = gx, xmax = gx + gw, ymin = gy0, ymax = gy1,
                      fill = NA, color = "grey30", linewidth = 0.2),
    ggplot2::annotate("text", x = gx + gw * 1.4, y = c(gy1, gy0),
                      label = c(sprintf("Alto: %.2f", vmax), sprintf("Bajo: %.2f", vmin)),
                      hjust = 0, vjust = c(1, 0), size = 2.3, family = font_family),
    ggplot2::annotate("text", x = gx, y = o[2] + lh * 0.90,
                      label = paste0(info$sigla, " (Sentinel-2, ", info$res, ")"),
                      hjust = 0, size = 2.6, fontface = "bold", family = font_family),
    ggplot2::annotate("text", x = gx, y = o[2] + lh * 0.80,
                      label = info$nombre, hjust = 0, size = 1.9, colour = "grey30",
                      family = font_family)
  )
}

# TRUE when Esri has every tile of the area at zoom z (it answers 404 to
# blankTile=false where it has no imagery). At most 64 tiles are checked.
saywa_esri_tiles_ok <- function(service, bbx, z) {
  n <- 2^z
  tx <- function(lon) floor((lon + 180) / 360 * n)
  ty <- function(lat) {
    r <- lat * pi / 180
    floor((1 - log(tan(r) + 1 / cos(r)) / pi) / 2 * n)
  }
  xs <- tx(bbx[["xmin"]]):tx(bbx[["xmax"]])
  ys <- ty(bbx[["ymax"]]):ty(bbx[["ymin"]])
  if(length(xs) * length(ys) > 64) return(FALSE)
  for(i in xs) for(j in ys) {
    u <- sprintf(paste0("https://server.arcgisonline.com/ArcGIS/rest/services/",
                        "%s/MapServer/tile/%d/%d/%d?blankTile=false"), service, z, j, i)
    st <- tryCatch(curl::curl_fetch_memory(u, handle = curl::new_handle(
      nobody = TRUE, timeout = 10))$status_code, error = function(e) 0)
    if(!identical(as.integer(st), 200L)) return(FALSE)
  }
  TRUE
}
