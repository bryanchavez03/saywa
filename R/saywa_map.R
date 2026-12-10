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
#'   coloured with hill shading, inside the district, needs `elevatr`); a
#'   Sentinel-2 index `"ndvi"`, `"ndre"`, `"ndmi"` or `"ndwi"`; `"vhi"`
#'   (drought, NOAA 4 km); or `"ninguno"`. See [saywa_indices()]. Requires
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
                      fondo = c("topografico", "relieve", "satelital", "altitud", "ndvi", "ndre",
                                "ndmi", "ndwi", "vhi", "ninguno"),
                      distrito = NULL,
                      provincia = NULL,
                      departamento = NULL,
                      foto = NULL,
                      foto_pos = "auto",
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

  if(is.null(limits)) {
    if(!requireNamespace("geoperu", quietly = TRUE)) {
      stop("Install 'geoperu' to use the INEI boundaries: ",
           "install.packages(\"geoperu\")", call. = FALSE)
    }
    limits <- geoperu::peru
  }

  needed <- c("departamento", "provincia", "distrito")

  if(!inherits(limits, "sf") || !all(needed %in% names(limits))) {
    stop("'limits' must be an sf object with the columns ",
         paste(needed, collapse = ", "), ".", call. = FALSE)
  }

  if(is.null(fill) || !fill %in% names(georef)) fill <- NULL

  font_family <- saywa_font(style$font)
  fondo <- match.arg(fondo)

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

  if(length(hit) == 0L) {
    stop("The experiment is outside the boundaries in 'limits'.",
         call. = FALSE)
  }

  place <- sf::st_drop_geometry(limits)[hit[1], needed]

  dissolve <- function(data, by) {
    groups <- split(sf::st_geometry(data), data[[by]])
    geometry <- suppressMessages(suppressWarnings(
      do.call(c, lapply(groups, function(g) sf::st_union(sf::st_make_valid(g))))
    ))
    sf::st_sf(name = names(groups), geometry = sf::st_sfc(geometry, crs = 4326))
  }

  in_dep <- limits$departamento == place$departamento
  in_prov <- in_dep & limits$provincia == place$provincia

  # dissolving all of Peru takes many seconds: done once per R session
  country <- saywa_memo(c("pais", nrow(limits), round(sum(sf::st_bbox(limits)), 4)),
                        dissolve(limits, "departamento"))
  department <- saywa_memo(c("dep", place$departamento, sum(in_dep)),
                           dissolve(limits[in_dep, ], "provincia"))
  province <- limits[in_prov, ]
  district <- limits[in_prov & limits$distrito == place$distrito, ]

  sources <- "INEI (geoperu)"

  if(isTRUE(detalle)) {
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

  nice <- saywa_nice_name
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

  frames <- list(
    main     = c(x = 0.015, y = 0.215, w = 0.585, h = 0.765),
    legend   = c(x = 0.015, y = 0.025, w = 0.585, h = 0.175),
    country  = c(x = 0.610, y = 0.565, w = 0.185, h = 0.415),
    dep      = c(x = 0.805, y = 0.565, w = 0.180, h = 0.415),
    province = c(x = 0.610, y = 0.315, w = 0.185, h = 0.240),
    layout   = c(x = 0.805, y = 0.315, w = 0.180, h = 0.240),
    cajetin  = c(x = 0.610, y = 0.025, w = 0.375, h = 0.275)
  )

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

  sub_scale <- function(base, frame) {
    paste0("Escala 1:", saywa_format_scale(scale_of(sf::st_transform(base, epsg_utm), frame)))
  }
  inset <- function(...) saywa_inset(..., epsg = epsg_utm, site = site, nice = nice,
                                     col_focus = col_focus, col_site = col_site,
                                     font_family = font_family)

  # Peru: departments with their boundaries, neighbouring countries and sea
  p_country <- inset(country, country[country$name == place$departamento, ],
                     "Per\u00fa", sub_scale(country, frames$country),
                     label_units = FALSE, label_countries = TRUE, sea_label = TRUE)
  # department: its provinces with names, the other departments around
  p_department <- inset(department, department[department$name == place$provincia, ],
                        paste("Departamento de", show$departamento),
                        sub_scale(department, frames$dep),
                        context = country[country$name != place$departamento, ])
  # province: its districts with names, the other provinces around
  p_province <- inset(province, province[province$distrito == place$distrito, ],
                      paste("Provincia de", show$provincia),
                      sub_scale(province, frames$province),
                      names_col = "distrito",
                      context = department[department$name != place$provincia, ])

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
                      family = font_family, size = 1.9,
                      color = ifelse(light < 0.5, "white", "grey10"))
  }

  p_layout <- ggplot2::ggplot(layout_utm) +
    layout_fill +
    layout_labels +
    saywa_scalebar(layout_utm, font_family, below = TRUE) +
    ggplot2::coord_sf(crs = epsg_utm, datum = NA) +
    ggplot2::labs(
      title = "Croquis del ensayo",
      subtitle = paste0(nrow(layout_utm), " unidades experimentales \u00b7 Escala 1:",
                        saywa_format_scale(scale_of(layout_utm, frames$layout)))
    ) +
    saywa_theme_panel(font_family) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.key.size = ggplot2::unit(0.25, "cm"),
      legend.text = ggplot2::element_text(family = font_family, size = 5.5),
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

  mask <- suppressWarnings(sf::st_difference(extent,
                                             sf::st_union(district_utm)))

  # optional online layers ----------------------------------------------------

  es_indice <- fondo %in% names(saywa_indices())
  ndvi_layer <- if(es_indice) {
    saywa_ndvi_fondo(extent, district_utm, font_family, indice = fondo)
  } else if(fondo == "altitud") {
    saywa_dem_fondo(extent, district_utm, font_family)
  }
  if(fondo == "altitud" && !is.null(ndvi_layer)) sources <- c(sources, "Altitud AWS Terrain Tiles (SRTM, Copernicus DEM)")
  # the index goes over the satellite image, as in ArcGIS maps; the altitude
  # goes alone, on white, as in the printed location figures
  tiles <- if(es_indice) saywa_tiles(extent, "satelital") else
    if(!fondo %in% c("ninguno", "altitud")) saywa_tiles(extent, fondo) else NULL
  if(!is.null(tiles)) sources <- c(sources, "Esri")
  if(!is.null(ndvi_layer)) {
    info <- saywa_index_info(fondo)
    sources <- c(sources, paste(info$sigla, info$fuente))
  }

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

  # photo of the trial, as pasted in ArcGIS layouts
  photo_layer <- NULL
  if(!is.null(foto) && length(foto) == 1 && file.exists(foto)) {
    photo_layer <- tryCatch(saywa_photo_layer(foto, bb_main, site_xy, foto_pos),
                            error = function(e) {
                              warning("No se pudo usar la foto: ", conditionMessage(e), call. = FALSE)
                              NULL
                            })
  }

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
    layer(layers$rios, color = style$river, linewidth = 0.45) +
    layer(road("vecinal"), color = style$roads[["vecinal"]], linewidth = 0.35,
          linetype = "22") +
    layer(road("departamental"), color = "grey25", linewidth = 1.3) +
    layer(road("departamental"), color = style$roads[["departamental"]], linewidth = 0.8) +
    layer(road("nacional"), color = "grey20", linewidth = 1.7) +
    layer(road("nacional"), color = style$roads[["nacional"]], linewidth = 1.1) +
    ggplot2::geom_sf(data = district, fill = NA, color = "white",
                     linewidth = 2.2) +
    ggplot2::geom_sf(data = district, fill = NA, color = "grey10",
                     linewidth = 0.8, linetype = "4212") +
    ggplot2::geom_sf(data = site, shape = 21, fill = col_site,
                     color = "white", size = 4.5, stroke = 1) +
    saywa_annotate_label(x = site_xy[1], y = site_xy[2],
                         label = "\u00c1rea de estudio",
                         family = font_family, fontface = "bold", size = 3.4,
                         vjust = -0.8, fill = "white", border = 0.25) +
    photo_layer +
    saywa_scalebar(district_utm, font_family) +
    saywa_north(district_utm) +
    ggplot2::coord_sf(
      crs = epsg_utm,
      datum = sf::st_crs(epsg_utm),
      xlim = bb_main[c("xmin", "xmax")],
      ylim = bb_main[c("ymin", "ymax")],
      expand = FALSE,
      label_axes = "ENEN"
    ) +
    ggplot2::scale_x_continuous(labels = function(x) saywa_utm_label(x, "E")) +
    ggplot2::scale_y_continuous(labels = function(x) saywa_utm_label(x, "N")) +
    ggplot2::labs(
      title = paste("Distrito de", show$distrito),
      subtitle = paste0("Escala 1:", saywa_format_scale(main_scale)),
      x = NULL, y = NULL
    ) +
    ggplot2::theme_bw(base_size = 10, base_family = font_family) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 12),
      plot.subtitle = ggplot2::element_text(size = 8.5, color = "grey30"),
      panel.grid = ggplot2::element_line(color = "grey55", linewidth = 0.12),
      panel.border = ggplot2::element_rect(fill = NA, color = "black",
                                           linewidth = 0.8),
      panel.ontop = TRUE,
      panel.background = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(color = "black", size = 6.5),
      axis.text.y = ggplot2::element_text(angle = 90, hjust = 0.5),
      axis.ticks.length = ggplot2::unit(-0.12, "cm")
    )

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
    info = stats::setNames(
      c("WGS 84",
        "UTM",
        paste0(zone, if(lat < 0) " Sur" else " Norte", " (EPSG:", epsg_utm, ")"),
        paste0(zone * 6 - 183, "\u00b0"),
        "0\u00b0",
        "500 000 m",
        if(lat < 0) "10 000 000 m" else "0 m",
        "0.9996",
        "metros",
        sprintf("%.5f\u00b0, %.5f\u00b0", lat, lon)),
      c("Datum", "Proyecci\u00f3n", "Zona", "Meridiano central",
        "Latitud de origen", "Falso este", "Falso norte", "Factor de escala",
        "Unidades", "Centro del \u00e1rea")
    ),
    sources = paste(sources, collapse = ", "),
    qr = NULL,
    roads = !is.null(roads),
    rivers = !is.null(layers$rios)
  )

  # title block (cajetin) -------------------------------------------------------

  p_cajetin <- saywa_cajetin(
    font_family = font_family,
    accent = style$accent,
    aspect = (frames$cajetin[["w"]] * width) / (frames$cajetin[["h"]] * height),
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

  arrow <- function(x, y) {
    cowplot::draw_line(x = x, y = y, color = col_arrow, size = 0.9,
                       arrow = grid::arrow(length = grid::unit(0.25, "cm"),
                                           type = "closed"))
  }

  sheet_plot <- cowplot::ggdraw() +
    ggplot2::annotate("rect", xmin = 0.004, xmax = 0.996, ymin = 0.006,
                      ymax = 0.994, fill = NA, color = "grey15",
                      linewidth = 1.1) +
    ggplot2::annotate("rect", xmin = 0.008, xmax = 0.992, ymin = 0.012,
                      ymax = 0.988, fill = NA, color = "grey15",
                      linewidth = 0.3) +
    draw(p_main, frames$main) +
    draw(p_legend, frames$legend) +
    draw(p_country, frames$country) +
    draw(p_department, frames$dep) +
    draw(p_province, frames$province) +
    draw(p_layout, frames$layout) +
    draw(p_cajetin, frames$cajetin) +
    arrow(c(0.765, 0.835), c(0.770, 0.770)) +
    arrow(c(0.895, 0.770), c(0.585, 0.540)) +
    arrow(c(0.645, 0.607), c(0.440, 0.470)) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white",
                                                           color = NA))

  # everything needed to edit the sheet afterwards: the panels as separate
  # ggplots (change titles, colours, themes and rebuild) and the layers as sf
  # objects (open them in QGIS or ArcGIS with saywa_layers())
  attr(sheet_plot, "saywa_panels") <- list(
    principal = p_main, leyenda = p_legend, peru = p_country,
    departamento = p_department, provincia = p_province, croquis = p_layout,
    cajetin = p_cajetin
  )
  attr(sheet_plot, "saywa_layers") <- Filter(Negate(is.null), list(
    peru = country,
    departamento = department,
    provincia = province,
    distrito = district,
    rios = layers$rios,
    vias = roads,
    parcelas = georef,
    area_estudio = sf::st_sf(nombre = "\u00c1rea de estudio", geometry = site)
  ))
  attr(sheet_plot, "saywa_frames") <- frames

  sheet_plot
}

# helpers -----------------------------------------------------------------------

saywa_font <- function(value) {

  if(is.null(value) || is.na(value) || !nzchar(value)) return("sans")
  if(tolower(value) == "sans") return("sans")
  if(!requireNamespace("systemfonts", quietly = TRUE)) return("sans")

  fonts <- tryCatch(systemfonts::system_fonts()$family, error = function(e) NULL)

  if(any(tolower(fonts) == tolower(value))) value else "sans"
}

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
      plot.title = ggplot2::element_text(face = "bold", size = 9,
                                         margin = ggplot2::margin(b = 3)),
      plot.subtitle = ggplot2::element_text(size = 7, color = "grey35",
                                            margin = ggplot2::margin(b = 3)),
      panel.border = ggplot2::element_rect(fill = NA, color = "grey20",
                                           linewidth = 0.5),
      panel.grid = ggplot2::element_line(color = "grey82", linewidth = 0.15,
                                         linetype = "dotted"),
      axis.text = ggplot2::element_text(size = 5, color = "grey35"),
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
    ggplot2::annotate("text", x = c(x0, x0 + len),
                      y = if(below) y0 - h * 1.2 else y0 + h * 2.2,
                      label = c("0", label), family = font_family, size = 2.6,
                      vjust = if(below) 1 else 0)
  )
}

saywa_north <- function(data_utm) {

  bb <- sf::st_bbox(data_utm)
  width <- bb[["xmax"]] - bb[["xmin"]]
  height <- bb[["ymax"]] - bb[["ymin"]]

  s <- max(width, height) * 0.035
  cx <- bb[["xmax"]] - width * 0.06
  cy <- bb[["ymax"]] - height * 0.10

  list(
    ggplot2::annotate("polygon", x = c(cx, cx + s * 0.6, cx),
                      y = c(cy + s * 1.6, cy, cy + s * 0.4), fill = "grey20"),
    ggplot2::annotate("polygon", x = c(cx, cx - s * 0.6, cx),
                      y = c(cy + s * 1.6, cy, cy + s * 0.4), fill = "white",
                      color = "grey20", linewidth = 0.3),
    ggplot2::annotate("text", x = cx, y = cy + s * 2.1, label = "N",
                      fontface = "bold", size = 3.5)
  )
}

saywa_round_scale <- function(x) {
  magnitude <- 10^floor(log10(x))
  ceiling(x / magnitude * 2) / 2 * magnitude
}

saywa_format_scale <- function(x) {
  formatC(x, format = "d", big.mark = " ")
}

saywa_legend <- function(font_family, style, col_site, info, sources, qr = NULL,
                         roads = FALSE, rivers = FALSE) {

  txt <- 2.6             # ~7.5 pt
  y_head <- 0.72
  y <- c(0.55, 0.39, 0.23)

  header <- function(xmin, xmax, label) {
    list(
      ggplot2::annotate("segment", x = xmin, xend = xmax, y = 0.86,
                        yend = 0.86, color = "black", linewidth = 0.6),
      ggplot2::annotate("text", x = (xmin + xmax) / 2, y = 0.93, label = label,
                        family = font_family, fontface = "bold", size = 3.4,
                        color = style$accent)
    )
  }

  group <- function(x, title) {
    list(
      ggplot2::annotate("text", x = x, y = y_head, label = title,
                        family = font_family, fontface = "bold", size = 2.8,
                        hjust = 0),
      ggplot2::annotate("segment", x = x, xend = x + 0.14, y = y_head - 0.07,
                        yend = y_head - 0.07, color = "grey60", linewidth = 0.3)
    )
  }

  item <- function(x, row, label, ...) {
    ggplot2::annotate("text", x = x + 0.032, y = y[row], label = label,
                      family = font_family, size = txt, hjust = 0, ...)
  }

  line <- function(x, row, ...) {
    ggplot2::annotate("segment", x = x, xend = x + 0.024, y = y[row],
                      yend = y[row], ...)
  }

  x1 <- 0.015; x2 <- 0.175; x3 <- 0.335
  split1 <- 0.50; split2 <- if(is.null(qr)) 1 else 0.80

  p <- ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
                      fill = "white", color = "black", linewidth = 0.6) +
    header(0, split1, "LEYENDA") +
    group(x1, "L\u00edmites") +
    ggplot2::annotate("point", x = x1 + 0.012, y = y[1], shape = 21,
                      fill = col_site, color = "white", size = 3.3, stroke = 0.8) +
    item(x1, 1, "\u00c1rea de estudio") +
    line(x1, 2, color = "grey10", linewidth = 0.7, linetype = "4212") +
    item(x1, 2, "L\u00edmite distrital")

  if(roads) {
    p <- p +
      group(x2, "Red vial") +
      line(x2, 1, color = "grey20", linewidth = 1.7) +
      line(x2, 1, color = style$roads[["nacional"]], linewidth = 1.1) +
      item(x2, 1, "Nacional") +
      line(x2, 2, color = "grey25", linewidth = 1.3) +
      line(x2, 2, color = style$roads[["departamental"]], linewidth = 0.8) +
      item(x2, 2, "Departamental") +
      line(x2, 3, color = style$roads[["vecinal"]], linewidth = 0.35, linetype = "22") +
      item(x2, 3, "Vecinal")
  }

  if(rivers) {
    p <- p +
      group(x3, "Hidrograf\u00eda") +
      line(x3, 1, color = style$river, linewidth = 0.6) +
      item(x3, 1, "R\u00edo / quebrada", fontface = "italic", color = style$river)
  }

  # spatial reference -------------------------------------------------------

  half <- ceiling(length(info) / 2)
  col_x <- c(split1 + 0.012, split1 + (split2 - split1) / 2 + 0.006)
  rows <- seq(0.76, 0.16, length.out = half)

  ref_x <- rep(col_x, each = half)[seq_along(info)]
  ref_y <- rep(rows, 2)[seq_along(info)]
  label_w <- (split2 - split1) / 2 * 0.46

  p <- p +
    ggplot2::annotate("segment", x = split1, xend = split1, y = 0, yend = 1,
                      color = "black", linewidth = 0.6) +
    header(split1, split2, "REFERENCIA ESPACIAL") +
    ggplot2::annotate("text", x = ref_x, y = ref_y, label = names(info),
                      family = font_family, fontface = "bold", size = 2.3,
                      hjust = 0, color = "grey25") +
    ggplot2::annotate("text", x = ref_x + label_w, y = ref_y,
                      label = unname(info), family = font_family, size = 2.3,
                      hjust = 0) +
    ggplot2::annotate("text", x = split1 + 0.012, y = 0.055,
                      label = paste("Fuentes:", sources, "\u00b7 Elaborado con saywa (R)"),
                      family = font_family, size = 2.1, hjust = 0,
                      color = "grey30")

  # qr code -----------------------------------------------------------------

  if(!is.null(qr)) {

    image <- ifelse(qr, "black", "white")

    p <- p +
      ggplot2::annotate("segment", x = split2, xend = split2, y = 0, yend = 1,
                        color = "black", linewidth = 0.6) +
      header(split2, 1, "UBICACI\u00d3N") +
      ggplot2::annotation_raster(image, xmin = 0.843, xmax = 0.957,
                                 ymin = 0.25, ymax = 0.79,
                                 interpolate = FALSE) +
      ggplot2::annotate("text", x = 0.90, y = 0.13,
                        label = "Escanea para abrir en Google Maps",
                        family = font_family, size = 2.1, color = "grey25")
  }

  p +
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
                          zone, qr = NULL) {

  value <- function(x) if(is.null(x) || !nzchar(x)) "\u2014" else x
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
  cell <- function(x, y, label, value, size = 2.9) {
    list(
      ggplot2::annotate("text", x = x, y = y + 0.045, label = label,
                        family = font_family, size = 2.2, hjust = 0,
                        color = "grey30"),
      ggplot2::annotate("text", x = x + 0.01, y = y - 0.03, label = value,
                        family = font_family, fontface = "bold", size = size,
                        hjust = 0, color = ink)
    )
  }

  text_w <- if(is.null(qr)) 1 else 0.74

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
                      family = font_family, fontface = "bold", size = 8.5,
                      hjust = 1, color = ink) +
    ggplot2::annotate("text", x = 0.232, y = 0.895, label = "WA",
                      family = font_family, fontface = "bold", size = 8.5,
                      hjust = 0, color = red) +
    ggplot2::annotate("text", x = 0.107, y = 0.825,
                      label = "DEL DISE\u00d1O EXPERIMENTAL AL TERRENO",
                      family = font_family, size = 2.1, hjust = 0,
                      color = "grey35") +
    hl(0.78, 0, text_w) +

    # institution and title ----------------------------------------------------
    ggplot2::annotate("text", x = text_w / 2, y = 0.725,
                      label = toupper(value(institution)),
                      family = font_family, size = 2.6, color = "grey25") +
    ggplot2::annotate("text", x = text_w / 2, y = 0.645, label = toupper(title),
                      family = font_family, fontface = "bold", size = 3.6,
                      color = ink) +
    ggplot2::annotate("text", x = text_w / 2, y = 0.575, label = place,
                      family = font_family, size = 2.6, color = "grey25") +
    hl(0.53, 0, text_w) +

    # project --------------------------------------------------------------------
    ggplot2::annotate("text", x = 0.02, y = 0.485, label = "PROYECTO",
                      family = font_family, fontface = "bold", size = 2.4,
                      hjust = 0, color = red) +
    ggplot2::annotate("text", x = 0.02, y = 0.425, label = value(project),
                      family = font_family, size = 2.8, hjust = 0) +
    hl(0.37) +

    # reference | scale | date | sheet --------------------------------------------
    ggplot2::annotate("text", x = 0.02, y = c(0.32, 0.265, 0.21),
                      label = c("S.C. UTM", "Datum WGS 84",
                                paste("Zona", zone)),
                      family = font_family, size = 2.4, hjust = 0) +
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
    ggplot2::annotate("text", x = c(0.02, 0.52), y = 0.085,
                      label = c("Tesista:", "Asesor:"),
                      family = font_family, size = 2.3, hjust = 0,
                      color = "grey30") +
    ggplot2::annotate("text", x = c(0.11, 0.605), y = 0.085,
                      label = c(value(author), value(advisor)),
                      family = font_family, fontface = "bold", size = 2.6,
                      hjust = 0) +
    vl(0.50, 0, 0.17)

  # qr code ---------------------------------------------------------------------

  if(!is.null(qr)) {
    image <- ifelse(qr, "black", "white")

    # keep the qr square on paper: aspect = width / height of the cajetin
    qr_h <- 0.46
    qr_w <- qr_h / aspect
    qr_x <- (text_w + 1) / 2

    p <- p +
      vl(text_w, 0.37, 1) +
      ggplot2::annotation_raster(image, xmin = qr_x - qr_w / 2,
                                 xmax = qr_x + qr_w / 2,
                                 ymin = 0.49, ymax = 0.49 + qr_h,
                                 interpolate = FALSE) +
      ggplot2::annotate("text", x = 0.87, y = 0.42,
                        label = "Ubicaci\u00f3n en Google Maps",
                        family = font_family, size = 2.1, color = "grey30")
  }

  p +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void()
}

# in-memory cache: heavy results that do not change during an R session
saywa_mem <- new.env(parent = emptyenv())

saywa_memo <- function(key, expr) {
  key <- paste(key, collapse = "|")
  if(!exists(key, envir = saywa_mem, inherits = FALSE)) {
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
      sf::st_intersection(sf::st_make_valid(x), sf::st_geometry(district))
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

  provider <- maptiles::create_provider(
    name = paste0("esri_", fondo),
    url = paste0("https://server.arcgisonline.com/ArcGIS/rest/services/",
                 service, "/MapServer/tile/{z}/{y}/{x}.jpg"),
    citation = "Esri"
  )

  # Esri has no imagery above zoom 17 in many rural areas ("Map data not yet
  # available"): ask for about 1500 px across the map, never above zoom 17
  bbx <- sf::st_bbox(sf::st_transform(extent, 4326))
  lat_c <- (bbx[["ymin"]] + bbx[["ymax"]]) / 2
  width_m <- max(diff(sf::st_bbox(extent)[c(1, 3)]), 50)
  zoom <- floor(log2(156543.03 * cos(lat_c * pi / 180) / (width_m / 1500)))
  zoom <- max(3, min(17, zoom))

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

saywa_raster_layer <- function(raster) {

  values <- terra::as.array(raster)
  values[is.na(values)] <- 255

  image <- grDevices::rgb(values[, , 1], values[, , 2], values[, , 3],
                          maxColorValue = 255)
  dim(image) <- dim(values)[1:2]

  e <- as.vector(terra::ext(raster))

  ggplot2::annotation_raster(image, xmin = e[["xmin"]], xmax = e[["xmax"]],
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
                        river = "#3B8BD0",
                        roads = c(nacional = "#E4572E",
                                  departamental = "#F2C14E",
                                  vecinal = "grey35")) {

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
       focus = focus, arrow = arrow, river = river, roads = roads)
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
saywa_ndvi_fondo <- function(extent, area, font_family = "sans", indice = "ndvi") {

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
  side <- min(2400, max(dx, dy) / 10)
  w <- max(50, round(side * dx / max(dx, dy)))
  h <- max(50, round(side * dy / max(dx, dy)))

  fecha <- NULL
  r <- tryCatch({
    if(info$id == "vhi") {
      x <- saywa_vhi_raster(extent)
      fecha <- attr(x, "fecha")
      # the 4 km cells on the map grid, without smoothing: they are what NOAA gives
      terra::resample(x, terra::rast(terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]]),
                                     ncols = w, nrows = h, crs = paste0("EPSG:", epsg)),
                      method = "near")
    } else {
      mosaic <- '{"mosaicMethod":"esriMosaicAttribute","sortField":"acquisitiondate","ascending":false,"where":"cloudcover < 0.1"}'
      saywa_s2_download(c(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]]), epsg, w, h,
                        info, mosaic)
    }
  }, error = function(e) NULL)
  if(is.null(r)) {
    warning("No se pudo descargar el ", info$sigla, " (", info$fuente, "); el mapa se hizo sin fondo.",
            call. = FALSE)
    return(NULL)
  }

  # grid exactly on the requested box, NDVI only inside the district
  r[r < info$rango[1] | r > info$rango[2]] <- NA
  r <- terra::mask(r, terra::vect(sf::st_union(sf::st_geometry(area))))
  v <- matrix(terra::values(r, mat = FALSE), nrow = h, ncol = w, byrow = TRUE)

  # five classes with sharp edges, as in ArcGIS NDVI maps
  cl <- info$clases
  k <- findInterval(v, cl$desde, rightmost.closed = TRUE, all.inside = TRUE)
  image <- matrix(ifelse(is.na(v), "#FFFFFF00", cl$color[k]), nrow = h, ncol = w)

  # share of the district in each class, for the legend
  n <- tabulate(k[!is.na(v)], nbins = nrow(cl))
  pct <- if(sum(n) > 0) round(100 * n / sum(n)) else rep(0, nrow(cl))
  lab <- paste0(format(cl$desde), " a ", format(cl$hasta), "  ", cl$clase, " (", pct, " %)")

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
    ggplot2::annotation_raster(image, xmin = bb[["xmin"]], xmax = bb[["xmax"]],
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
