#' Altitud y clima del sitio del ensayo
#'
#' Consulta dos servicios abiertos, sin clave: la altitud en el punto con
#' el modelo Copernicus DEM de Open-Meteo (si no responde, los AWS Terrain
#' Tiles del paquete \pkg{elevatr}) y el clima mensual promedio
#' con NASA POWER (paquete \pkg{nasapower}). Sirve para describir el area de
#' estudio en la tesis.
#'
#' @param lon,lat Coordenadas del ensayo en grados decimales (WGS84).
#' @param z Nivel de zoom del modelo de elevacion de respaldo (AWS). 12
#'   equivale a unos 30 m por pixel en la zona andina.
#'
#' @return Una lista con `altitud` (m s.n.m.) y `clima`, un data.frame con
#'   una fila por mes: `mes`, `tmax`, `tmin`, `tmed` ( grados C) y `pp` (mm/mes).
#'   Si un servicio no responde, su parte es `NA` o `NULL` y se emite un aviso.
#'
#' @examples
#' \dontrun{
#' sitio <- saywa_site(lon = -77.8712, lat = -6.2318)
#' sitio$altitud
#' saywa_climate_plot(sitio$clima)
#' }
#' @export
saywa_site <- function(lon, lat, z = 12) {

  stopifnot(is.numeric(lon), is.numeric(lat), abs(lat) <= 90, abs(lon) <= 180)

  alt <- saywa_altitude(lon, lat, z = z)

  list(
    lon = lon,
    lat = lat,
    altitud = alt,
    clima = saywa_climate(lon, lat, altitud = alt)
  )
}

saywa_altitude <- function(lon, lat, z = 12) {

  # 1. Open-Meteo elevation (Copernicus DEM 90 m): reachable on networks that
  #    block Amazon S3, such as some university networks
  if(requireNamespace("curl", quietly = TRUE) && requireNamespace("jsonlite", quietly = TRUE)) {
    alt <- tryCatch({
      url <- sprintf("https://api.open-meteo.com/v1/elevation?latitude=%.6f&longitude=%.6f", lat, lon)
      r <- curl::curl_fetch_memory(url, handle = curl::new_handle(timeout = 20, connecttimeout = 10))
      if(r$status_code == 200) as.numeric(jsonlite::fromJSON(rawToChar(r$content))$elevation[1]) else NA_real_
    }, error = function(e) NA_real_)
    if(is.finite(alt)) return(round(alt))
  }

  # 2. AWS Terrain Tiles through elevatr
  if(!requireNamespace("elevatr", quietly = TRUE)) {
    warning("No se pudo consultar la altitud (Open-Meteo no respondi\u00f3 e 'elevatr' no est\u00e1 instalado).",
            call. = FALSE)
    return(NA_real_)
  }
  tryCatch({
    pt <- data.frame(x = lon, y = lat)
    res <- suppressMessages(
      elevatr::get_elev_point(pt, prj = 4326, src = "aws", z = z)
    )
    round(as.numeric(res$elevation[1]))
  }, error = function(e) {
    warning("No se pudo consultar la altitud. Revisa tu conexi\u00f3n a internet; ",
            "algunas redes institucionales bloquean estos servicios.", call. = FALSE)
    NA_real_
  })
}

saywa_climate <- function(lon, lat, altitud = NA, lapse = -0.0065) {

  if(!requireNamespace("nasapower", quietly = TRUE)) {
    warning("Instala 'nasapower' para obtener el clima.", call. = FALSE)
    return(NULL)
  }

  tryCatch({
    res <- nasapower::get_power(
      community = "ag",
      pars = c("T2M", "T2M_MAX_AVG", "T2M_MIN_AVG", "PRECTOTCORR"),
      lonlat = c(lon, lat),
      temporal_api = "climatology"
    )
    res <- as.data.frame(res)
    meses <- toupper(month.abb)
    if(!all(c("PARAMETER", meses) %in% names(res))) {
      stop("formato inesperado de NASA POWER")
    }

    val <- function(par) as.numeric(res[res$PARAMETER == par, meses][1, ])
    dias <- c(31, 28.25, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)

    # MERRA-2 gives the mean elevation of its ~55 km cell; the temperature is
    # moved to the trial altitude with the standard lapse rate (-6.5 C/km)
    celda <- saywa_power_elevation(res)
    ajuste <- 0   # no altitude correction: wrong near the coast (thermal inversion)

    out <- data.frame(
      mes = factor(MESES_ES, levels = MESES_ES),
      tmax = round(val("T2M_MAX_AVG") + ajuste, 1),
      tmin = round(val("T2M_MIN_AVG") + ajuste, 1),
      tmed = round(val("T2M") + ajuste, 1),
      pp = round(val("PRECTOTCORR") * dias)   # mm/dia -> mm/mes
    )
    attr(out, "altitud_celda") <- celda
    attr(out, "ajuste_t") <- round(ajuste, 1)
    attr(out, "lat") <- lat
    out
  }, error = function(e) {
    warning("No se pudo consultar el clima de NASA POWER. Revisa tu conexi\u00f3n ",
            "a internet o intenta en unos minutos.", call. = FALSE)
    NULL
  })
}

MESES_ES <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun",
              "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")

# elevation of the MERRA-2 cell, read from the header nasapower keeps as attributes
saywa_power_elevation <- function(res) {
  txt <- unlist(lapply(attributes(res), function(a) if(is.character(a)) a))
  hit <- grep("Elevation from MERRA-2", txt, value = TRUE)
  if(!length(hit)) return(NA_real_)
  as.numeric(sub(".*=\\s*([0-9.]+).*", "\\1", hit[1]))
}

#' Climograma del sitio (Walter-Lieth)
#'
#' Climograma en la escala de Walter y Lieth, la usada en tesis y estudios de
#' suelos: 10  grados C de temperatura equivalen a 20 mm de precipitacion
#' (P = 2T), asi que un mes es seco cuando su barra queda por debajo de la
#' linea de temperatura media; esos meses se pintan en naranja. Sobre
#' 100 mm la escala de lluvia se comprime (1:10), como en el diagrama
#' original, para que los meses muy lluviosos de la selva no aplasten el
#' resto. La banda gris va de la minima a la maxima media mensual.
#'
#' @param clima data.frame devuelto en `saywa_site()$clima`.
#' @param font Fuente del grafico.
#' @param altitud Altitud del ensayo (m s.n.m.), para el subtitulo y el
#'   aviso de representatividad. Opcional.
#'
#' @return Un objeto ggplot.
#' @export
saywa_climate_plot <- function(clima, font = "Arial", altitud = NA) {

  stopifnot(is.data.frame(clima), all(c("mes", "tmax", "tmin", "tmed", "pp") %in% names(clima)))
  font <- saywa_font(font)

  # rain on the temperature axis: P/2 up to 100 mm, then 1:10 (Walter-Lieth)
  p2t <- function(p) ifelse(p <= 100, p / 2, 50 + (p - 100) / 20)
  t2p <- function(t) ifelse(t <= 50, t * 2, 100 + (t - 50) * 20)

  d <- clima
  d$x <- as.integer(d$mes)
  d$py <- p2t(d$pp)
  d$seco <- ifelse(d$pp < 2 * d$tmed, "Mes seco (P < 2T)", "Mes h\u00famedo")

  top <- max(c(d$tmax, d$py), na.rm = TRUE)
  low <- min(0, floor(min(d$tmin, na.rm = TRUE) / 5) * 5)
  top <- ceiling(max(top * 1.12, 10) / 5) * 5
  paso <- if(top - low > 40) 10 else 5
  top <- ceiling(top / paso) * paso

  kg <- tryCatch(saywa_koppen(clima, lat = attr(clima, "lat")), error = function(e) NULL)
  n_seco <- sum(d$pp < 2 * d$tmed)
  sub <- paste0(
    if(is.finite(altitud)) paste0(format(altitud, big.mark = " "), " m s.n.m. \u00b7 ") else "",
    sprintf("T media anual %.1f \u00b0C \u00b7 P anual %s mm \u00b7 %d %s",
            mean(d$tmed), format(sum(d$pp), big.mark = " "), n_seco,
            if(n_seco == 1) "mes seco" else "meses secos"),
    if(!is.null(kg)) paste0("\nK\u00f6ppen: ", kg$codigo, " (", kg$nombre, ")") else "")

  aj <- attr(clima, "ajuste_t")
  celda <- attr(clima, "altitud_celda")
  caption <- paste0("Fuente: NASA POWER, climatolog\u00eda 2001-2020 (MERRA-2 / IMERG, celda de 0.5\u00b0)",
                    if(!is.null(celda) && is.finite(celda)) paste0("; altitud media de la celda ",
                                                                  round(celda), " m"),
                    if(!is.null(aj) && aj != 0) paste0("; temperatura corregida por altitud (",
                                                       sprintf("%+.1f", aj), " \u00b0C)"))
  if(saywa_climate_warning(celda, altitud)) {
    caption <- paste0(caption, "\nAviso: la celda y el ensayo difieren en altitud; ",
                      "contrasta con una estaci\u00f3n SENAMHI cercana.")
  }

  ggplot2::ggplot(d, ggplot2::aes(x = .data$x)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
    ggplot2::geom_col(ggplot2::aes(y = .data$py, fill = .data$seco), width = 0.72) +
    ggplot2::geom_text(ggplot2::aes(y = .data$py, label = .data$pp),
                       vjust = -0.4, size = 2.7, colour = "#2C5D8A", family = font) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$tmin, ymax = .data$tmax),
                         fill = "grey55", alpha = 0.18) +
    ggplot2::geom_line(ggplot2::aes(y = .data$tmax), colour = "#C0392B",
                       linewidth = 0.5, linetype = "22") +
    ggplot2::geom_line(ggplot2::aes(y = .data$tmin), colour = "#325d88",
                       linewidth = 0.5, linetype = "22") +
    ggplot2::geom_line(ggplot2::aes(y = .data$tmed, colour = "T media"), linewidth = 1.1) +
    ggplot2::geom_point(ggplot2::aes(y = .data$tmed, colour = "T media"), size = 1.8) +
    ggplot2::annotate("text", x = 12.45, y = d$tmax[12], label = "m\u00e1x",
                      hjust = 0, size = 2.6, colour = "#C0392B", family = font) +
    ggplot2::annotate("text", x = 12.45, y = d$tmin[12], label = "m\u00edn",
                      hjust = 0, size = 2.6, colour = "#325d88", family = font) +
    ggplot2::scale_fill_manual(values = c("Mes seco (P < 2T)" = "#F2B35B",
                                          "Mes h\u00famedo" = "#7FB3E0"),
                               name = NULL) +
    ggplot2::scale_colour_manual(values = c("T media" = "#B03A2E"), name = NULL) +
    ggplot2::scale_x_continuous(breaks = 1:12, labels = levels(d$mes),
                                expand = ggplot2::expansion(add = c(0.5, 0.9))) +
    ggplot2::scale_y_continuous(
      name = "Temperatura (\u00b0C)", limits = c(low, top),
      breaks = seq(low, top, by = paso),
      expand = ggplot2::expansion(mult = c(0, 0.02)),
      sec.axis = ggplot2::sec_axis(t2p, name = "Precipitaci\u00f3n (mm/mes)",
                                   breaks = t2p(seq(max(low, 0), top, by = paso)))
    ) +
    ggplot2::labs(x = NULL, title = "Climograma del sitio (Walter-Lieth)",
                  subtitle = sub, caption = caption) +
    ggplot2::theme_minimal(base_family = font, base_size = 10) +
    ggplot2::theme(
      legend.position = "top", legend.justification = "left",
      plot.title = ggplot2::element_text(face = "bold"),
      plot.subtitle = ggplot2::element_text(colour = "grey25", lineheight = 1.15),
      plot.caption = ggplot2::element_text(colour = "grey40", size = 7.5, hjust = 0),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      axis.title.y.left = ggplot2::element_text(colour = "#B03A2E"),
      axis.title.y.right = ggplot2::element_text(colour = "#2C5D8A")
    )
}

# NASA POWER averages a ~55 km cell: on the coast or in steep valleys it can
# mix desert, sea and Andean slopes
saywa_climate_warning <- function(celda, altitud) {
  !is.null(celda) && is.finite(celda) && is.finite(altitud) &&
    abs(celda - altitud) > 400
}

#' Clasificacion climatica de K\u00f6ppen-Geiger
#'
#' Clasifica el clima mensual de `saywa_site()$clima` con los criterios de
#' Peel, Finlayson y McMahon (2007). Sirve para la descripcion del area
#' de estudio; el resultado es tan bueno como los datos de entrada.
#'
#' @param clima data.frame con `tmed` ( grados C) y `pp` (mm/mes), de enero a diciembre.
#' @param lat Latitud, para saber que meses son verano (por defecto sur).
#'
#' @return Lista con `codigo` (por ejemplo `"BWh"`) y `nombre`.
#' @export
saywa_koppen <- function(clima, lat = -10) {

  t <- clima$tmed
  p <- clima$pp
  stopifnot(length(t) == 12, length(p) == 12)
  if(is.null(lat) || !is.finite(lat)) lat <- -10

  mat <- mean(t); map <- sum(p)
  thot <- max(t); tcold <- min(t)
  # summer = the warmer half of the year (Oct-Mar in the south)
  verano <- if(lat < 0) c(10:12, 1:3) else 4:9
  invierno <- setdiff(1:12, verano)
  ps <- p[verano]; pw <- p[invierno]

  pth <- if(sum(pw) >= 0.7 * map) 2 * mat else
    if(sum(ps) >= 0.7 * map) 2 * mat + 28 else 2 * mat + 14

  tercera <- function() {
    if(thot >= 22) "a" else if(sum(t >= 10) >= 4) "b" else "c"
  }
  estacion <- function() {
    if(min(ps) < 40 && min(ps) < max(pw) / 3) "s"
    else if(min(pw) < max(ps) / 10) "w" else "f"
  }

  codigo <- if(thot < 10) {
    if(thot > 0) "ET" else "EF"
  } else if(map < 10 * pth) {
    paste0("B", if(map < 5 * pth) "W" else "S", if(mat >= 18) "h" else "k")
  } else if(tcold >= 18) {
    if(min(p) >= 60) "Af" else if(min(p) >= 100 - map / 25) "Am" else "Aw"
  } else if(tcold > 0) {
    paste0("C", estacion(), tercera())
  } else {
    paste0("D", estacion(), if(tcold < -38) "d" else tercera())
  }

  nombres <- c(
    Af = "tropical h\u00famedo", Am = "tropical monz\u00f3nico", Aw = "tropical de sabana",
    BWh = "des\u00e9rtico c\u00e1lido", BWk = "des\u00e9rtico fr\u00edo",
    BSh = "semi\u00e1rido c\u00e1lido", BSk = "semi\u00e1rido fr\u00edo",
    ET = "de tundra (alta monta\u00f1a)", EF = "de hielo perpetuo")
  grupo <- c(C = "templado", D = "continental")
  est <- c(s = "con verano seco", w = "con invierno seco", f = "sin estaci\u00f3n seca")
  ter <- c(a = "y verano c\u00e1lido", b = "y verano templado", c = "y verano fresco",
           d = "e invierno muy fr\u00edo")

  nombre <- if(codigo %in% names(nombres)) nombres[[codigo]] else {
    l <- strsplit(codigo, "")[[1]]
    paste(grupo[[l[1]]], est[[l[2]]], ter[[l[3]]])
  }
  list(codigo = codigo, nombre = unname(nombre))
}
