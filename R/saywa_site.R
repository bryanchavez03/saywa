#' Altitud y clima del sitio del ensayo
#'
#' Consulta dos servicios abiertos, sin clave: la altitud en el punto con
#' el modelo Copernicus DEM de Open-Meteo (si no responde, los AWS Terrain
#' Tiles del paquete \pkg{elevatr}) y el clima mensual promedio
#' con NASA POWER (paquete \pkg{nasapower}). Sirve para describir el área de
#' estudio en la tesis.
#'
#' @param lon,lat Coordenadas del ensayo en grados decimales (WGS84).
#' @param z Nivel de zoom del modelo de elevación de respaldo (AWS). 12
#'   equivale a unos 30 m por píxel en la zona andina.
#'
#' @return Una lista con `altitud` (m s.n.m.) y `clima`, un data.frame con
#'   una fila por mes: `mes`, `tmax`, `tmin`, `tmed` (°C) y `pp` (mm/mes).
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

#' Climograma del sitio
#'
#' Barras de precipitación mensual y líneas de temperatura máxima, media y
#' mínima, a partir de `saywa_site()$clima`.
#'
#' @param clima data.frame devuelto en `saywa_site()$clima`.
#' @param font Fuente del gráfico.
#'
#' @return Un objeto ggplot.
#' @export
saywa_climate_plot <- function(clima, font = "Arial") {

  aj <- attr(clima, "ajuste_t")
  caption <- paste0("Fuente: NASA POWER (MERRA-2, celda de 0.5\u00b0)",
                    if(!is.null(aj) && aj != 0) paste0("; temperatura corregida por altitud (",
                                                       sprintf("%+.1f", aj), " \u00b0C)"))

  stopifnot(is.data.frame(clima), all(c("mes", "tmax", "tmin", "tmed", "pp") %in% names(clima)))

  k <- max(clima$pp, na.rm = TRUE) / max(clima$tmax, 1, na.rm = TRUE)
  temp <- rbind(
    data.frame(mes = clima$mes, var = "T m\u00e1x", t = clima$tmax),
    data.frame(mes = clima$mes, var = "T media", t = clima$tmed),
    data.frame(mes = clima$mes, var = "T m\u00edn", t = clima$tmin)
  )

  ggplot2::ggplot(clima, ggplot2::aes(x = .data$mes)) +
    ggplot2::geom_col(ggplot2::aes(y = .data$pp), fill = "#9CC3E6", width = 0.7) +
    ggplot2::geom_line(data = temp,
                       ggplot2::aes(y = .data$t * k, colour = .data$var, group = .data$var),
                       linewidth = 0.9) +
    ggplot2::geom_point(data = temp,
                        ggplot2::aes(y = .data$t * k, colour = .data$var), size = 1.6) +
    ggplot2::scale_colour_manual(values = c("T m\u00e1x" = "#C0392B",
                                            "T media" = "#E67E22",
                                            "T m\u00edn" = "#325d88")) +
    ggplot2::scale_y_continuous(
      name = "Precipitaci\u00f3n (mm/mes)",
      sec.axis = ggplot2::sec_axis(~ . / k, name = "Temperatura (\u00b0C)")
    ) +
    ggplot2::labs(x = NULL, colour = NULL,
                  caption = caption) +
    ggplot2::theme_minimal(base_family = font) +
    ggplot2::theme(legend.position = "top",
                   panel.grid.minor = ggplot2::element_blank())
}
