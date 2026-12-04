#' Clima del ensayo: tiempo actual, pronóstico y campaña (Open-Meteo)
#'
#' Consulta Open-Meteo (gratis, sin clave) en la ubicación del ensayo:
#' el tiempo de ahora, el pronóstico de los próximos días y el clima diario
#' de toda la campaña (de la siembra a la cosecha, o hasta hoy), con los
#' grados-día acumulados.
#'
#' Los datos vienen de modelos meteorológicos (pronóstico de 1 a 11 km y
#' reanálisis ERA5 para el histórico), no de una estación. El histórico
#' llega con unos 5 días de retraso; los últimos días se completan con el
#' modelo de pronóstico.
#'
#' @param lat,lon Coordenadas del ensayo (grados decimales).
#' @param siembra Fecha de siembra (`Date` o texto "AAAA-MM-DD"). `NULL`
#'   para consultar solo el tiempo actual y el pronóstico.
#' @param cosecha Fecha de cosecha. `NULL` o futura: hasta hoy.
#' @param tbase Temperatura base del cultivo para los grados-día, en °C
#'   (10 para arroz y maíz, 5 para papa y trigo).
#' @param dias Días de pronóstico (1 a 16).
#'
#' @return Una lista de clase `saywa_clima` con `actual` (una fila),
#'   `pronostico` y `campania` (tablas diarias), y `lugar`.
#'
#' @examples
#' \dontrun{
#' cl <- saywa_clima(-16.5919, -72.7164, siembra = "2026-09-15")
#' cl$actual
#' saywa_clima_plot(cl)
#' }
#' @export
saywa_clima <- function(lat, lon, siembra = NULL, cosecha = NULL,
                        tbase = 10, dias = 7) {

  for(p in c("curl", "jsonlite")) {
    if(!requireNamespace(p, quietly = TRUE)) {
      stop("Instala '", p, "' para consultar el clima.", call. = FALSE)
    }
  }
  stopifnot(is.numeric(lat), is.numeric(lon), abs(lat) <= 90, abs(lon) <= 180)
  dias <- max(1, min(16, round(dias)))

  hoy <- Sys.Date()
  vars_d <- c("temperature_2m_max", "temperature_2m_min", "temperature_2m_mean",
              "precipitation_sum", "et0_fao_evapotranspiration")

  # forecast model: now, next days and (past_days) the last weeks
  pasado <- 0
  if(!is.null(siembra)) {
    siembra <- as.Date(siembra)
    fin <- if(is.null(cosecha)) hoy else min(as.Date(cosecha), hoy)
    if(siembra > fin) stop("La siembra es posterior a la cosecha o a hoy.", call. = FALSE)
    pasado <- as.numeric(min(92, max(0, hoy - siembra)))
  }

  fc <- saywa_meteo_get("https://api.open-meteo.com/v1/forecast", list(
    latitude = lat, longitude = lon, timezone = "auto",
    current = paste(c("temperature_2m", "relative_humidity_2m", "precipitation",
                      "wind_speed_10m", "weather_code"), collapse = ","),
    daily = paste(c(vars_d[-3], "precipitation_probability_max", "weather_code"),
                  collapse = ","),
    forecast_days = dias, past_days = pasado))

  cur <- fc$current
  actual <- data.frame(
    hora = as.POSIXct(cur$time, format = "%Y-%m-%dT%H:%M", tz = fc$timezone %||% "UTC"),
    temperatura = cur$temperature_2m,
    humedad = cur$relative_humidity_2m,
    lluvia = cur$precipitation,
    viento = cur$wind_speed_10m,
    cielo = saywa_wmo(cur$weather_code)
  )

  d <- saywa_meteo_daily(fc$daily)
  d$tmed <- (d$tmax + d$tmin) / 2
  pron <- d[d$fecha >= hoy, , drop = FALSE]
  pron$prob_lluvia <- unlist(fc$daily$precipitation_probability_max)[d$fecha >= hoy]
  pron$cielo <- saywa_wmo(unlist(fc$daily$weather_code)[d$fecha >= hoy])

  campania <- NULL
  if(!is.null(siembra)) {
    # ERA5 archive (about 5 days late) for the older part of the campaign
    hist <- NULL
    fin_arch <- min(fin, hoy - 6)
    if(siembra <= fin_arch) {
      ar <- saywa_meteo_get("https://archive-api.open-meteo.com/v1/archive", list(
        latitude = lat, longitude = lon, timezone = "auto",
        start_date = format(siembra), end_date = format(fin_arch),
        daily = paste(vars_d, collapse = ",")))
      hist <- saywa_meteo_daily(ar$daily)
    }
    reciente <- d[d$fecha >= siembra & d$fecha <= fin, , drop = FALSE]
    if(!is.null(hist)) reciente <- reciente[!reciente$fecha %in% hist$fecha, , drop = FALSE]
    campania <- if(is.null(hist)) reciente else rbind(hist[, names(reciente)], reciente)
    campania$tmed <- (campania$tmax + campania$tmin) / 2
    campania <- campania[order(campania$fecha), , drop = FALSE]
    campania$gdd <- pmax(0, campania$tmed - tbase)
    campania$gdd_acum <- cumsum(ifelse(is.na(campania$gdd), 0, campania$gdd))
    campania$lluvia_acum <- cumsum(ifelse(is.na(campania$lluvia), 0, campania$lluvia))
    campania$dds <- as.numeric(campania$fecha - siembra)
    attr(campania, "tbase") <- tbase
  }

  structure(list(actual = actual, pronostico = pron, campania = campania,
                 lugar = c(lat = lat, lon = lon), tbase = tbase,
                 elevacion = fc$elevation),
            class = "saywa_clima")
}

#' @export
print.saywa_clima <- function(x, ...) {
  a <- x$actual
  cat("Clima del ensayo (Open-Meteo) en", sprintf("%.4f, %.4f", x$lugar[1], x$lugar[2]), "\n")
  cat(sprintf("Ahora: %.1f \u00b0C, %s, humedad %s %%, viento %.0f km/h\n",
              a$temperatura, a$cielo, a$humedad, a$viento))
  if(!is.null(x$campania)) {
    cl <- x$campania
    cat(sprintf("Campa\u00f1a: %s a %s (%d d\u00edas), lluvia %.0f mm, %.0f grados-d\u00eda (base %g \u00b0C)\n",
                format(min(cl$fecha)), format(max(cl$fecha)), nrow(cl),
                max(cl$lluvia_acum), max(cl$gdd_acum), x$tbase))
  }
  invisible(x)
}

#' Gráfico del clima de la campaña
#'
#' Temperatura diaria (rango y media), lluvia diaria y grados-día
#' acumulados desde la siembra, listo para la tesis.
#'
#' @param x Objeto de [saywa_clima()] con campaña (`siembra` indicada).
#' @param font Fuente.
#' @return Un objeto ggplot (cowplot).
#' @export
saywa_clima_plot <- function(x, font = "sans") {

  if(is.null(x$campania)) stop("Indica la fecha de siembra en saywa_clima().", call. = FALSE)
  d <- x$campania
  font <- saywa_font(font)

  tema <- ggplot2::theme_minimal(base_family = font, base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major.x = ggplot2::element_blank(),
                   axis.title = ggplot2::element_text(size = 9.5, color = "#3A434C"),
                   axis.text = ggplot2::element_text(color = "#5B6670"),
                   plot.title = ggplot2::element_text(face = "bold", size = 11,
                                                      color = "#1E2328"),
                   plot.margin = ggplot2::margin(4, 10, 4, 6))
  xs <- ggplot2::scale_x_date(labels = function(v) ifelse(is.na(v), "", paste(format(v, "%d"), MESES_ES[as.integer(format(v, "%m"))])), expand = ggplot2::expansion(0.01))

  p1 <- ggplot2::ggplot(d, ggplot2::aes(x = .data$fecha)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$tmin, ymax = .data$tmax),
                         fill = "#F4B183", alpha = 0.45) +
    ggplot2::geom_line(ggplot2::aes(y = .data$tmax), color = "#C0392B", linewidth = 0.35) +
    ggplot2::geom_line(ggplot2::aes(y = .data$tmin), color = "#2E6DA4", linewidth = 0.35) +
    ggplot2::geom_line(ggplot2::aes(y = .data$tmed), color = "#7B3F00", linewidth = 0.8) +
    ggplot2::labs(x = NULL, y = "Temperatura (\u00b0C)",
                  title = "Temperatura diaria: m\u00e1xima, media y m\u00ednima") +
    xs + tema + ggplot2::theme(axis.text.x = ggplot2::element_blank())

  p2 <- ggplot2::ggplot(d, ggplot2::aes(x = .data$fecha, y = .data$lluvia)) +
    ggplot2::geom_col(fill = "#4A90C8", width = 0.8) +
    ggplot2::labs(x = NULL, y = "Lluvia (mm/d\u00eda)",
                  title = sprintf("Lluvia diaria (total %.0f mm)", max(d$lluvia_acum))) +
    xs + tema + ggplot2::theme(axis.text.x = ggplot2::element_blank())

  p3 <- ggplot2::ggplot(d, ggplot2::aes(x = .data$fecha, y = .data$gdd_acum)) +
    ggplot2::geom_area(fill = "#59A14F", alpha = 0.18) +
    ggplot2::geom_line(color = "#2E7D32", linewidth = 0.9) +
    ggplot2::labs(x = NULL, y = "Grados-d\u00eda (\u00b0C\u00b7d)",
                  title = sprintf("Grados-d\u00eda acumulados (base %g \u00b0C): %.0f",
                                  x$tbase, max(d$gdd_acum))) +
    xs + tema

  cap <- sprintf(paste0("Fuente: Open-Meteo (ERA5 y modelos de pron\u00f3stico), %.4f, %.4f",
                        "%s. Siembra: %s. Elaborado con saywa"),
                 x$lugar[1], x$lugar[2],
                 if(!is.null(x$elevacion)) sprintf(", %.0f m s. n. m.", x$elevacion) else "",
                 format(min(d$fecha), "%d/%m/%Y"))

  g <- cowplot::plot_grid(p1, p2, p3, ncol = 1, align = "v", axis = "lr",
                          rel_heights = c(1.15, 0.9, 1))
  cowplot::plot_grid(g, cowplot::ggdraw() +
                       cowplot::draw_label(cap, x = 0.01, hjust = 0, size = 8,
                                           fontfamily = font, colour = "#8A949E"),
                     ncol = 1, rel_heights = c(1, 0.05))
}

# helpers -------------------------------------------------------------------

`%||%` <- function(a, b) if(is.null(a)) b else a

saywa_meteo_get <- function(base, query) {
  url <- paste0(base, "?", paste0(names(query), "=",
                                  vapply(query, function(v) utils::URLencode(as.character(v), reserved = TRUE),
                                         character(1)), collapse = "&"))
  h <- curl::new_handle(timeout = 40, connecttimeout = 15)
  r <- tryCatch(curl::curl_fetch_memory(url, handle = h),
                error = function(e) stop("No se pudo conectar con Open-Meteo (",
                                         conditionMessage(e), "). Revisa tu internet ",
                                         "o si tu red bloquea api.open-meteo.com.",
                                         call. = FALSE))
  txt <- rawToChar(r$content)
  if(r$status_code != 200) {
    msg <- tryCatch(jsonlite::fromJSON(txt)$reason, error = function(e) txt)
    stop("Open-Meteo respondi\u00f3 con error ", r$status_code, ": ", msg, call. = FALSE)
  }
  jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

saywa_meteo_daily <- function(daily) {
  num <- function(v) as.numeric(vapply(v %||% list(), function(z) if(is.null(z)) NA_real_ else z, numeric(1)))
  n <- length(daily$time)
  get <- function(k) { v <- num(daily[[k]]); if(length(v) == n) v else rep(NA_real_, n) }
  data.frame(fecha = as.Date(unlist(daily$time)),
             tmax = get("temperature_2m_max"),
             tmin = get("temperature_2m_min"),
             tmed = get("temperature_2m_mean"),
             lluvia = get("precipitation_sum"),
             et0 = get("et0_fao_evapotranspiration"))
}

saywa_wmo <- function(code) {
  code <- suppressWarnings(as.integer(unlist(code)))
  out <- rep("sin dato", length(code))
  out[code %in% 0] <- "despejado"
  out[code %in% 1:2] <- "parcialmente nublado"
  out[code %in% 3] <- "nublado"
  out[code %in% c(45, 48)] <- "niebla"
  out[code %in% 51:57] <- "llovizna"
  out[code %in% 61:67] <- "lluvia"
  out[code %in% 71:77] <- "nieve o granizo"
  out[code %in% 80:82] <- "chubascos"
  out[code %in% 85:86] <- "chubascos de nieve"
  out[code %in% 95:99] <- "tormenta"
  out
}
