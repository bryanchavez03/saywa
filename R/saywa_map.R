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
#' @param title Character scalar. Map title.
#' @param project Character scalar. Thesis or project title (optional).
#' @param author Character scalar. Author or thesis student (optional).
#' @param advisor Character scalar. Advisor (optional).
#' @param institution Character scalar. Institution (optional).
#' @param sheet Character scalar. Sheet code (default = `"L-01"`).
#' @param date Character scalar. Date shown in the title block.
#' @param fondo Character scalar. Esri basemap of the main map: `"topografico"`
#'   (default), `"relieve"`, `"satelital"` or `"ninguno"`. Requires internet
#'   and the `maptiles` and `terra` packages.
#' @param detalle Logical. When `TRUE` (default), download the complete INEI
#'   boundaries of the department (not simplified) with `geoperu`.
#' @param capas Logical. When `TRUE` (default), download rivers and roads of
#'   the district from OpenStreetMap. Downloads are cached, so the next maps
#'   are faster. When a server does not answer, the map is made without the
#'   layer and a warning is shown.
#' @param width Numeric scalar. Printed width of the sheet in cm, used to
#'   calculate the numeric scale of each map (default = 42, A3 landscape).
#' @param font_family Character scalar. Font family (default = `"Arial"`, the
#'   font used by ArcGIS).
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
                      title = "Mapa de ubicaci\u00f3n del \u00e1rea de estudio",
                      project = NULL,
                      author = NULL,
                      advisor = NULL,
                      institution = NULL,
                      sheet = "L-01",
                      date = format(Sys.Date(), "%d/%m/%Y"),
                      fondo = c("topografico", "relieve", "satelital", "ninguno"),
                      detalle = TRUE,
                      capas = TRUE,
                      width = 42,
                      font_family = "Arial") {

  # param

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

  font_family <- saywa_font(font_family)
  fondo <- match.arg(fondo)

  # cowplot measures text with a null device; the default pdf device fails with
  # system fonts such as Arial ("failed to find or load PDF CID font")

  old_null_device <- cowplot::set_null_device("png")
  on.exit(cowplot::set_null_device(old_null_device), add = TRUE)

  # planar operations: official boundaries can have small topology issues

  s2_status <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2_status)), add = TRUE)

  limits <- sf::st_transform(limits, 4326)
  georef <- sf::st_transform(georef, 4326)

  # study area and administrative units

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

  country <- dissolve(limits, "departamento")
  department <- dissolve(limits[in_dep, ], "provincia")
  province <- limits[in_prov, ]
  district <- limits[in_prov & limits$distrito == place$distrito, ]

  sources <- "INEI (geoperu)"

  if(isTRUE(detalle)) {
    detail <- saywa_detail_limits(place$departamento)
    if(!is.null(detail)) {
      d_prov <- detail[detail$provincia == place$provincia, ]
      d_dist <- d_prov[d_prov$distrito == place$distrito, ]
      if(nrow(d_dist) > 0) {
        province <- d_prov
        district <- d_dist
      }
    }
  }

  nice <- function(x) tools::toTitleCase(tolower(x))

  # utm zone for maps in meters

  zone <- floor((lon + 180) / 6) + 1
  epsg_utm <- if(lat < 0) 32700 + zone else 32600 + zone

  # sheet layout (fractions of the sheet)

  height <- width * 29.7 / 42

  frames <- list(
    main     = c(x = 0.015, y = 0.215, w = 0.585, h = 0.765),
    legend   = c(x = 0.015, y = 0.025, w = 0.585, h = 0.175),
    country  = c(x = 0.610, y = 0.565, w = 0.185, h = 0.415),
    dep      = c(x = 0.805, y = 0.565, w = 0.180, h = 0.415),
    province = c(x = 0.610, y = 0.245, w = 0.185, h = 0.305),
    layout   = c(x = 0.805, y = 0.245, w = 0.180, h = 0.305),
    cajetin  = c(x = 0.610, y = 0.025, w = 0.375, h = 0.205)
  )

  scale_of <- function(data_utm, frame) {
    bb <- sf::st_bbox(data_utm)
    ground <- c(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]])
    paper <- c(frame[["w"]] * width, frame[["h"]] * height) * 0.80 / 100
    saywa_round_scale(max(ground / paper))
  }

  # colors

  col_line <- "grey35"
  col_base <- "grey94"
  col_focus <- "#F3BB00"
  col_site <- "#FE6673"
  col_arrow <- "#325d88"

  # small maps

  panel <- function(base, focus, label, frame) {

    base_utm <- sf::st_transform(base, epsg_utm)

    ggplot2::ggplot() +
      ggplot2::geom_sf(data = base, fill = col_base, color = col_line,
                       linewidth = 0.15) +
      ggplot2::geom_sf(data = focus, fill = col_focus, color = col_line,
                       linewidth = 0.3) +
      ggplot2::geom_sf(data = site, color = col_site, size = 1.2) +
      ggplot2::scale_x_continuous(n.breaks = 3) +
      ggplot2::scale_y_continuous(n.breaks = 4) +
      ggplot2::coord_sf(crs = epsg_utm, expand = TRUE) +
      ggplot2::labs(
        title = label,
        subtitle = paste0("Escala 1:", saywa_format_scale(scale_of(base_utm, frame)))
      ) +
      saywa_theme_panel(font_family)
  }

  p_country <- panel(country, country[country$name == place$departamento, ],
                     "Per\u00fa", frames$country)
  p_department <- panel(department,
                        department[department$name == place$provincia, ],
                        paste("Departamento de", nice(place$departamento)),
                        frames$dep)
  p_province <- panel(province,
                      province[province$distrito == place$distrito, ],
                      paste("Provincia de", nice(place$provincia)),
                      frames$province)

  # experimental layout

  layout_utm <- sf::st_transform(georef, epsg_utm)

  layout_fill <- if(is.null(fill)) {
    list(ggplot2::geom_sf(fill = col_base, color = col_line, linewidth = 0.3))
  } else {
    list(
      ggplot2::geom_sf(ggplot2::aes(fill = .data[[fill]]),
                       color = col_line, linewidth = 0.3),
      ggplot2::scale_fill_manual(values = saywa_palette(layout_utm[[fill]]),
                                 name = NULL)
    )
  }

  p_layout <- ggplot2::ggplot(layout_utm) +
    layout_fill +
    saywa_scalebar(layout_utm, font_family) +
    ggplot2::coord_sf(crs = epsg_utm, datum = NA) +
    ggplot2::labs(
      title = "Croquis del ensayo",
      subtitle = paste0(nrow(layout_utm), " unidades experimentales \u00b7 Escala 1:",
                        saywa_format_scale(scale_of(layout_utm, frames$layout)))
    ) +
    saywa_theme_panel(font_family) +
    ggplot2::theme(
      legend.position = "bottom",
      legend.key.size = ggplot2::unit(0.3, "cm"),
      legend.text = ggplot2::element_text(family = font_family, size = 6.5)
    )

  # main map: district

  district_utm <- sf::st_transform(district, epsg_utm)
  site_xy <- sf::st_coordinates(sf::st_transform(site, epsg_utm))[1, ]
  main_scale <- scale_of(district_utm, frames$main)

  extent <- sf::st_as_sfc(sf::st_bbox(sf::st_buffer(
    sf::st_geometry(district_utm), max(diff(sf::st_bbox(district_utm)[c(1, 3)]),
                                       diff(sf::st_bbox(district_utm)[c(2, 4)])) * 0.04
  )))

  mask <- suppressWarnings(sf::st_difference(extent,
                                             sf::st_union(district_utm)))

  # optional online layers

  tiles <- if(fondo != "ninguno") saywa_tiles(extent, fondo) else NULL
  if(!is.null(tiles)) sources <- c(sources, "Esri")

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

  p_main <- ggplot2::ggplot() +
    tiles +
    ggplot2::geom_sf(data = mask, fill = "white",
                     alpha = if(is.null(tiles)) 1 else 0.55, color = NA) +
    {
      if(is.null(tiles)) {
        ggplot2::geom_sf(data = district, fill = col_base, color = NA)
      }
    } +
    layer(layers$rios, color = "#3B8BD0", linewidth = 0.45) +
    layer(road("vecinal"), color = "grey35", linewidth = 0.35,
          linetype = "22") +
    layer(road("departamental"), color = "grey25", linewidth = 1.3) +
    layer(road("departamental"), color = "#F2C14E", linewidth = 0.8) +
    layer(road("nacional"), color = "grey20", linewidth = 1.7) +
    layer(road("nacional"), color = "#E4572E", linewidth = 1.1) +
    ggplot2::geom_sf(data = district, fill = NA, color = "white",
                     linewidth = 2.2) +
    ggplot2::geom_sf(data = district, fill = NA, color = "grey10",
                     linewidth = 0.8, linetype = "4212") +
    ggplot2::geom_sf(data = site, shape = 21, fill = col_site,
                     color = "white", size = 4.5, stroke = 1) +
    ggplot2::annotate("label", x = site_xy[1], y = site_xy[2],
                      label = "\u00c1rea de estudio",
                      family = font_family, fontface = "bold", size = 3.4,
                      vjust = -0.8, label.size = 0.25, fill = "white") +
    saywa_scalebar(district_utm, font_family) +
    saywa_north(district_utm) +
    ggplot2::coord_sf(
      crs = epsg_utm,
      datum = sf::st_crs(epsg_utm),
      xlim = bb_main[c("xmin", "xmax")],
      ylim = bb_main[c("ymin", "ymax")],
      expand = FALSE
    ) +
    ggplot2::scale_x_continuous(labels = saywa_utm_label) +
    ggplot2::scale_y_continuous(labels = saywa_utm_label) +
    ggplot2::labs(
      title = paste("Distrito de", nice(place$distrito)),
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

  # legend

  p_legend <- saywa_legend(
    font_family = font_family,
    col_site = col_site,
    col_focus = col_focus,
    col_base = col_base,
    lines = c(
      paste0("Coordenadas: ", sprintf("%.5f\u00b0, %.5f\u00b0", lat, lon)),
      paste0("Sistema de referencia: WGS 84 \u00b7 Proyecci\u00f3n UTM zona ",
             zone, if(lat < 0) " Sur" else " Norte",
             " (EPSG:", epsg_utm, ")"),
      paste0("Fuentes: ", paste(sources, collapse = ", "),
             " \u00b7 Elaborado con saywa")
    ),
    roads = !is.null(roads),
    rivers = !is.null(layers$rios)
  )

  # title block (cajetin)

  p_cajetin <- saywa_cajetin(
    font_family = font_family,
    institution = institution,
    title = title,
    project = project,
    author = author,
    advisor = advisor,
    place = paste(nice(place$distrito), nice(place$provincia),
                  nice(place$departamento), sep = " \u00b7 "),
    scale = paste0("1:", saywa_format_scale(main_scale)),
    date = date,
    sheet = sheet
  )

  # sheet

  draw <- function(plot, frame) {
    cowplot::draw_plot(plot, x = frame[["x"]], y = frame[["y"]],
                       width = frame[["w"]], height = frame[["h"]])
  }

  arrow <- function(x, y) {
    cowplot::draw_line(x = x, y = y, color = col_arrow, size = 0.9,
                       arrow = grid::arrow(length = grid::unit(0.25, "cm"),
                                           type = "closed"))
  }

  cowplot::ggdraw() +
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
    arrow(c(0.895, 0.770), c(0.585, 0.530)) +
    arrow(c(0.640, 0.560), c(0.420, 0.470)) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white",
                                                           color = NA))
}

# helpers

saywa_font <- function(value) {

  if(is.null(value) || is.na(value) || !nzchar(value)) return("sans")
  if(tolower(value) == "sans") return("sans")
  if(!requireNamespace("systemfonts", quietly = TRUE)) return("sans")

  fonts <- tryCatch(systemfonts::system_fonts()$family, error = function(e) NULL)

  if(any(tolower(fonts) == tolower(value))) value else "sans"
}

saywa_palette <- function(values) {

  levels <- sort(unique(as.character(values)))

  colors <- grDevices::colorRampPalette(
    c("#86CD80", "#F4CB8C", "#F3BB00", "#0198CD", "#FE6673")
  )(max(length(levels), 1L))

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

saywa_scalebar <- function(data_utm, font_family) {

  bb <- sf::st_bbox(data_utm)
  width <- bb[["xmax"]] - bb[["xmin"]]
  height <- bb[["ymax"]] - bb[["ymin"]]

  len <- saywa_nice_length(width)
  x0 <- bb[["xmin"]] + width * 0.04
  y0 <- bb[["ymin"]] + height * 0.04
  h <- max(height, width) * 0.012

  label <- if(len >= 1000) paste(len / 1000, "km") else paste(len, "m")

  list(
    ggplot2::annotate("rect", xmin = x0, xmax = x0 + len / 2, ymin = y0,
                      ymax = y0 + h, fill = "grey20", color = "grey20"),
    ggplot2::annotate("rect", xmin = x0 + len / 2, xmax = x0 + len, ymin = y0,
                      ymax = y0 + h, fill = "white", color = "grey20"),
    ggplot2::annotate("text", x = c(x0, x0 + len), y = y0 + h * 2.2,
                      label = c("0", label), family = font_family, size = 2.6,
                      vjust = 0)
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

saywa_legend <- function(font_family, col_site, col_focus, col_base, lines,
                         roads = FALSE, rivers = FALSE) {

  y <- c(0.76, 0.52, 0.28)

  p <- ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
                      fill = "white", color = "black", linewidth = 0.6) +
    ggplot2::annotate("text", x = 0.015, y = 0.95, label = "LEYENDA",
                      family = font_family, fontface = "bold", size = 3.4,
                      hjust = 0, vjust = 1) +

    # column 1: study area, district limit, rivers
    ggplot2::annotate("point", x = 0.03, y = y[1], shape = 21, fill = col_site,
                      color = "white", size = 4, stroke = 1) +
    ggplot2::annotate("segment", x = 0.012, xend = 0.05, y = y[2], yend = y[2],
                      color = "grey10", linewidth = 0.7, linetype = "4212") +
    ggplot2::annotate("text", x = 0.06, y = y[1:2],
                      label = c("\u00c1rea de estudio", "L\u00edmite distrital"),
                      family = font_family, size = 2.9, hjust = 0)

  if(rivers) {
    p <- p +
      ggplot2::annotate("segment", x = 0.012, xend = 0.05, y = y[3], yend = y[3],
                        color = "#3B8BD0", linewidth = 0.6) +
      ggplot2::annotate("text", x = 0.06, y = y[3], label = "R\u00edo / quebrada",
                        family = font_family, fontface = "italic", size = 2.9,
                        hjust = 0)
  }

  # column 2: road network
  if(roads) {
    p <- p +
      ggplot2::annotate("segment", x = 0.20, xend = 0.24, y = y[1], yend = y[1],
                        color = "grey20", linewidth = 1.7) +
      ggplot2::annotate("segment", x = 0.20, xend = 0.24, y = y[1], yend = y[1],
                        color = "#E4572E", linewidth = 1.1) +
      ggplot2::annotate("segment", x = 0.20, xend = 0.24, y = y[2], yend = y[2],
                        color = "grey25", linewidth = 1.3) +
      ggplot2::annotate("segment", x = 0.20, xend = 0.24, y = y[2], yend = y[2],
                        color = "#F2C14E", linewidth = 0.8) +
      ggplot2::annotate("segment", x = 0.20, xend = 0.24, y = y[3], yend = y[3],
                        color = "grey35", linewidth = 0.35, linetype = "22") +
      ggplot2::annotate("text", x = 0.25, y = y,
                        label = c("Red vial nacional", "Red vial departamental",
                                  "Red vial vecinal"),
                        family = font_family, size = 2.9, hjust = 0)
  }

  p +
    ggplot2::annotate("segment", x = 0.42, xend = 0.42, y = 0.08, yend = 0.92,
                      color = "grey70", linewidth = 0.3) +
    ggplot2::annotate("text", x = 0.44, y = y, label = lines,
                      family = font_family, size = 2.7, hjust = 0,
                      color = "grey15") +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void()
}

saywa_cajetin <- function(font_family, institution, title, project, author,
                          advisor, place, scale, date, sheet) {

  value <- function(x) if(is.null(x) || !nzchar(x)) "\u2014" else x

  rows <- data.frame(
    label = c("PROYECTO", "TESISTA", "ASESOR", "UBICACI\u00d3N"),
    value = c(value(project), value(author), value(advisor), place),
    y = c(0.535, 0.415, 0.295, 0.175)
  )

  ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
                      fill = "white", color = "grey20", linewidth = 0.6) +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0.82, ymax = 1,
                      fill = "#325d88", color = "grey20", linewidth = 0.6) +
    ggplot2::annotate("text", x = 0.5, y = 0.91,
                      label = toupper(value(institution)),
                      family = font_family, fontface = "bold", size = 3.4,
                      color = "white") +
    ggplot2::annotate("text", x = 0.5, y = 0.735, label = toupper(title),
                      family = font_family, fontface = "bold", size = 3.3) +
    ggplot2::annotate("segment", x = c(0, 0, 0, 0, 0),
                      xend = c(1, 1, 1, 1, 1),
                      y = c(0.65, 0.475, 0.355, 0.235, 0.115),
                      yend = c(0.65, 0.475, 0.355, 0.235, 0.115),
                      color = "grey60", linewidth = 0.3) +
    ggplot2::annotate("text", x = 0.02, y = rows$y, label = rows$label,
                      family = font_family, fontface = "bold", size = 2.5,
                      hjust = 0, color = "grey30") +
    ggplot2::annotate("text", x = 0.20, y = rows$y, label = rows$value,
                      family = font_family, size = 2.8, hjust = 0) +
    ggplot2::annotate("segment", x = c(0.333, 0.666), xend = c(0.333, 0.666),
                      y = 0, yend = 0.115, color = "grey60", linewidth = 0.3) +
    ggplot2::annotate("text", x = c(0.166, 0.5, 0.833), y = 0.058,
                      label = c(paste("ESCALA", scale), paste("FECHA", date),
                                paste("L\u00c1MINA", sheet)),
                      family = font_family, fontface = "bold", size = 2.6) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void()
}

# online layers

saywa_cache_dir <- function() {
  dir <- tools::R_user_dir("saywa", which = "cache")
  if(!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir
}

saywa_utm_label <- function(x) {
  format(x, big.mark = " ", scientific = FALSE, trim = TRUE)
}

saywa_detail_limits <- function(department) {

  file <- file.path(saywa_cache_dir(),
                    paste0("limites_", gsub("[^A-Z]", "", department), ".rds"))

  if(file.exists(file)) return(readRDS(file))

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

  if(file.exists(file)) return(readRDS(file))

  servers <- c("https://overpass-api.de/api/interpreter",
               "https://overpass.kumi.systems/api/interpreter")

  query <- function(key, value, type) {
    for(url in servers) {
      res <- tryCatch({
        osmdata::set_overpass_url(url)
        q <- osmdata::opq(bbox = as.numeric(bb), timeout = 90)
        q <- osmdata::add_osm_feature(q, key = key, value = value)
        suppressMessages(osmdata::osmdata_sf(q))[[type]]
      }, error = function(e) NULL)
      if(!is.null(res)) return(res)
    }
    NULL
  }

  clip <- function(x, cols) {
    if(is.null(x) || nrow(x) == 0) return(NULL)
    x <- sf::st_sf(x[, intersect(cols, names(x)), drop = FALSE])
    x <- suppressWarnings(suppressMessages(
      sf::st_intersection(sf::st_make_valid(x), sf::st_geometry(district))
    ))
    if(nrow(x) == 0) NULL else sf::st_transform(x, epsg_utm)
  }

  rivers <- clip(query("waterway", c("river", "stream"), "osm_lines"),
                 c("name", "waterway"))

  roads <- clip(query("highway", c("trunk", "primary", "secondary",
                                   "tertiary", "unclassified"), "osm_lines"),
                c("name", "highway"))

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

  raster <- tryCatch(
    maptiles::get_tiles(sf::st_as_sf(extent), provider = provider,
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
