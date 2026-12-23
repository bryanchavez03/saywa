#' Clima del ensayo: tiempo actual, pronostico y campana (Open-Meteo)
#'
#' Consulta Open-Meteo (gratis, sin clave) en la ubicacion del ensayo:
#' el tiempo de ahora, el pronostico de los proximos dias y el clima diario
#' de toda la campana (de la siembra a la cosecha, o hasta hoy), con los
#' grados-dia acumulados.
#'
#' Los datos vienen de modelos meteorologicos (pronostico de 1 a 11 km y
#' reanalisis ERA5 para el historico), no de una estacion. El historico
#' llega con unos 5 dias de retraso; los ultimos dias se completan con el
#' modelo de pronostico.
#'
#' @param lat,lon Coordenadas del ensayo (grados decimales).
#' @param siembra Fecha de siembra (`Date` o texto "AAAA-MM-DD"). `NULL`
#'   para consultar solo el tiempo actual y el pronostico.
#' @param cosecha Fecha de cosecha. `NULL` o futura: hasta hoy.
#' @param tbase Temperatura base del cultivo para los grados-dia, en  grados C
#'   (10 para arroz y maiz, 5 para papa y trigo).
#' @param dias Dias de pronostico (1 a 16).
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

  hoy <- saywa_hoy(lon)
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
    daily = paste(c(vars_d[-3], "precipitation_probability_max", "weather_code", "wind_speed_10m_max"),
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
  pron$fuente <- rep("Pron\u00f3stico (Open-Meteo)", nrow(pron))
  pron$prob_lluvia <- unlist(fc$daily$precipitation_probability_max)[d$fecha >= hoy]
  pron$cielo <- saywa_wmo(unlist(fc$daily$weather_code)[d$fecha >= hoy])
  vm <- as.numeric(vapply(fc$daily$wind_speed_10m_max %||% list(), function(z) if(is.null(z)) NA_real_ else as.numeric(z), numeric(1)))
  pron$viento_max <- if(length(vm) == nrow(d)) vm[d$fecha >= hoy] else rep(NA_real_, nrow(pron))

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
      hist$fuente <- rep("Rean\u00e1lisis ERA5", nrow(hist))
    }
    reciente <- d[d$fecha >= siembra & d$fecha <= fin, , drop = FALSE]
    # the last days come from the forecast model run (analysis), not a station
    reciente$fuente <- rep("Modelo (\u00faltimos d\u00edas)", nrow(reciente))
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

  # humidity, radiation, wind and pressure: a separate query, so the rest of
  # the weather still works if one of these variables is not served
  extra_fc <- saywa_meteo_extra("https://api.open-meteo.com/v1/forecast", lat, lon,
                                list(forecast_days = dias, past_days = pasado))
  pron <- saywa_merge_extra(pron, extra_fc)
  if(!is.null(campania)) {
    extra <- extra_fc
    if(siembra <= min(fin, hoy - 6)) {
      ar_x <- saywa_meteo_extra("https://archive-api.open-meteo.com/v1/archive", lat, lon,
                                list(start_date = format(siembra), end_date = format(min(fin, hoy - 6))))
      if(!is.null(ar_x)) extra <- rbind(ar_x, extra[!extra$fecha %in% ar_x$fecha, , drop = FALSE])
    }
    campania <- saywa_merge_extra(campania, extra)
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

#' Grafico del clima de la campana (figura para tesis)
#'
#' Figura de varios paneles con el formato de un articulo cientifico,
#' pensada para el ancho de una pagina A4 (16 cm):
#' (a) temperatura diaria (rango, media y temperatura base),
#' (b) precipitacion y evapotranspiracion de referencia (ET0) diarias,
#' (c) balance hidrico acumulado (lluvia frente a ET0; el area naranja es el
#' deficit que tuvo que cubrir el riego) y
#' (d) grados-dia acumulados. El eje X marca la fecha y los dias despues de
#' la siembra (dds).
#'
#' @param x Objeto de [saywa_clima()] con campana (`siembra` indicada).
#' @param font Fuente.
#' @param resumen Logico. Linea con el resumen de la campana arriba de la
#'   figura (`TRUE`). Usa `FALSE` si el titulo va en el texto de la tesis.
#' @return Un objeto ggplot (cowplot). Guardalo a 16 x 20 cm, por ejemplo
#'   `ggplot2::ggsave("clima.png", p, width = 16, height = 20, units = "cm", dpi = 600)`.
#' @export
saywa_clima_plot <- function(x, font = "sans", resumen = TRUE) {

  if(is.null(x$campania)) stop("Indica la fecha de siembra en saywa_clima().", call. = FALSE)
  d <- x$campania
  font <- saywa_font(font)
  tbase <- x$tbase
  n <- nrow(d)
  siembra <- min(d$fecha)
  hay_et0 <- "et0" %in% names(d) && any(is.finite(d$et0))
  if(hay_et0) d$et0_acum <- cumsum(ifelse(is.na(d$et0), 0, d$et0))

  col_max <- "#B2182B"; col_min <- "#2166AC"; col_med <- "#1A1A1A"
  col_p <- "#3C78B4"; col_et <- "#E08214"; col_gdd <- "#1B7837"

  # journal style: white panel, axis lines, light horizontal grid, black text
  tema <- ggplot2::theme_classic(base_family = font, base_size = 9) +
    ggplot2::theme(
      axis.line = ggplot2::element_line(colour = "grey25", linewidth = 0.35),
      axis.ticks = ggplot2::element_line(colour = "grey25", linewidth = 0.3),
      axis.text = ggplot2::element_text(colour = "black", size = 7.5),
      axis.title.y = ggplot2::element_text(colour = "black", size = 8.5,
                                           margin = ggplot2::margin(r = 4)),
      panel.grid.major.y = ggplot2::element_line(colour = "grey90", linewidth = 0.25),
      legend.justification = c(0, 1),
      legend.direction = "horizontal",
      legend.background = ggplot2::element_rect(fill = grDevices::adjustcolor("white", 0.85), colour = NA),
      legend.key.width = ggplot2::unit(0.5, "cm"),
      legend.key.height = ggplot2::unit(0.25, "cm"),
      legend.text = ggplot2::element_text(size = 7),
      legend.title = ggplot2::element_blank(),
      legend.margin = ggplot2::margin(1, 3, 1, 3),
      legend.box = "horizontal",
      legend.box.just = "top",
      plot.tag = ggplot2::element_text(face = "bold", size = 10),
      plot.tag.position = c(0.005, 0.99),
      plot.margin = ggplot2::margin(6, 8, 2, 4)
    ) +
    # legend inside the panel, top left (the syntax changed in ggplot2 3.5)
    if(utils::packageVersion("ggplot2") >= "3.5.0") {
      ggplot2::theme(legend.position = "inside", legend.position.inside = c(0.005, 1))
    } else {
      ggplot2::theme(legend.position = c(0.005, 1))
    }

  # x axis from sowing: date and days after sowing (dds)
  paso <- if(n <= 75) 10 else if(n <= 150) 15 else 30
  cortes <- siembra + seq(0, n, by = paso)
  etiqueta <- function(v) {
    ifelse(is.na(v), "", paste0(format(v, "%d"), " ", MESES_ES[as.integer(format(v, "%m"))],
                                "\n", as.numeric(v - siembra), " dds"))
  }
  rango <- range(d$fecha)
  xs <- function(con_texto) ggplot2::scale_x_date(
    breaks = cortes, labels = if(con_texto) etiqueta else NULL,
    limits = rango + c(-1, 1), expand = ggplot2::expansion(0))
  sin_x <- ggplot2::theme(axis.text.x = ggplot2::element_blank())

  lineas <- c("M\u00e1xima" = col_max, "Media" = col_med, "M\u00ednima" = col_min)

  # (a) temperature ---------------------------------------------------------
  temp <- rbind(data.frame(fecha = d$fecha, v = d$tmax, s = "M\u00e1xima"),
                data.frame(fecha = d$fecha, v = d$tmed, s = "Media"),
                data.frame(fecha = d$fecha, v = d$tmin, s = "M\u00ednima"))
  temp$s <- factor(temp$s, levels = names(lineas))
  ylim_t <- range(c(d$tmin, d$tmax, tbase), na.rm = TRUE)
  ylim_t <- c(floor(ylim_t[1] - 1), ceiling(ylim_t[2] + (diff(ylim_t) * 0.25)))

  pa <- ggplot2::ggplot() +
    ggplot2::geom_ribbon(data = d, ggplot2::aes(x = .data$fecha, ymin = .data$tmin, ymax = .data$tmax),
                         fill = "grey80", alpha = 0.45) +
    ggplot2::geom_hline(yintercept = tbase, linetype = "22", colour = "grey35", linewidth = 0.35) +
    ggplot2::annotate("text", x = rango[2], y = tbase, label = sprintf("Tb = %g \u00b0C", tbase),
                      hjust = 1, vjust = -0.5, size = 2.5, colour = "grey30", family = font) +
    ggplot2::geom_line(data = temp, ggplot2::aes(x = .data$fecha, y = .data$v, colour = .data$s,
                                                 linewidth = .data$s)) +
    ggplot2::scale_colour_manual(values = lineas) +
    ggplot2::scale_linewidth_manual(values = c(0.4, 0.75, 0.4), guide = "none") +
    ggplot2::scale_y_continuous(limits = ylim_t, breaks = scales_pretty(ylim_t),
                                expand = ggplot2::expansion(0)) +
    ggplot2::labs(x = NULL, y = "Temperatura (\u00b0C)", tag = "(a)") +
    xs(FALSE) + tema + sin_x

  # (b) rain and ET0 ----------------------------------------------------------
  top_b <- max(c(d$lluvia, if(hay_et0) d$et0), 1, na.rm = TRUE) * 1.25
  pb <- ggplot2::ggplot(d, ggplot2::aes(x = .data$fecha)) +
    ggplot2::geom_col(ggplot2::aes(y = .data$lluvia, fill = "Precipitaci\u00f3n"), width = 0.75) +
    {if(hay_et0) ggplot2::geom_line(ggplot2::aes(y = .data$et0, colour = "ET0 (FAO-56)"), linewidth = 0.5)} +
    ggplot2::scale_fill_manual(values = c("Precipitaci\u00f3n" = col_p)) +
    ggplot2::scale_colour_manual(values = c("ET0 (FAO-56)" = col_et)) +
    ggplot2::scale_y_continuous(limits = c(0, top_b), expand = ggplot2::expansion(0)) +
    ggplot2::labs(x = NULL, y = "Lluvia y ET0 (mm/d\u00eda)", tag = "(b)") +
    xs(FALSE) + tema + sin_x +
    ggplot2::theme(legend.spacing.x = ggplot2::unit(0.2, "cm"))

  # (c) cumulative water balance ---------------------------------------------
  pc <- if(hay_et0) {
    bal <- rbind(data.frame(fecha = d$fecha, v = d$lluvia_acum, s = "Precipitaci\u00f3n acumulada"),
                 data.frame(fecha = d$fecha, v = d$et0_acum, s = "ET0 acumulada"))
    ggplot2::ggplot() +
      ggplot2::geom_ribbon(data = d, ggplot2::aes(x = .data$fecha,
                                                  ymin = pmin(.data$lluvia_acum, .data$et0_acum),
                                                  ymax = .data$et0_acum),
                           fill = col_et, alpha = 0.18) +
      ggplot2::geom_line(data = bal, ggplot2::aes(x = .data$fecha, y = .data$v, colour = .data$s),
                         linewidth = 0.75) +
      ggplot2::annotate("text", x = rango[2], y = max(d$et0_acum, d$lluvia_acum) * 0.06,
                        label = sprintf("D\u00e9ficit = %.0f mm", max(0, max(d$et0_acum) - max(d$lluvia_acum))),
                        hjust = 1, size = 2.6, colour = "#8C4A0B", family = font) +
      ggplot2::scale_colour_manual(values = c("Precipitaci\u00f3n acumulada" = col_p, "ET0 acumulada" = col_et),
                                   breaks = c("Precipitaci\u00f3n acumulada", "ET0 acumulada")) +
      ggplot2::scale_y_continuous(limits = c(0, max(d$et0_acum, d$lluvia_acum) * 1.18),
                                  expand = ggplot2::expansion(0)) +
      ggplot2::labs(x = NULL, y = "Acumulado (mm)", tag = "(c)") +
      xs(FALSE) + tema + sin_x
  }

  # (d) growing degree days ---------------------------------------------------
  pd <- ggplot2::ggplot(d, ggplot2::aes(x = .data$fecha, y = .data$gdd_acum)) +
    ggplot2::geom_area(fill = col_gdd, alpha = 0.10) +
    ggplot2::geom_line(colour = col_gdd, linewidth = 0.8) +
    ggplot2::annotate("text", x = rango[1] + 1, y = max(d$gdd_acum) * 1.08, hjust = 0,
                      label = sprintf("Base %g \u00b0C: %.0f \u00b0C d al %s", tbase, max(d$gdd_acum),
                                      format(rango[2], "%d/%m/%Y")),
                      size = 2.6, family = font) +
    ggplot2::scale_y_continuous(limits = c(0, max(d$gdd_acum, 1) * 1.18),
                                expand = ggplot2::expansion(0)) +
    ggplot2::labs(x = NULL, y = "Grados-d\u00eda (\u00b0C d)",
                  tag = if(hay_et0) "(d)" else "(c)") +
    xs(TRUE) + tema

  paneles <- Filter(Negate(is.null), list(pa, pb, pc, pd))
  alturas <- if(hay_et0) c(1.15, 0.8, 0.9, 1.05) else c(1.15, 0.9, 1.05)
  g <- cowplot::plot_grid(plotlist = paneles, ncol = 1, align = "v", axis = "lr",
                          rel_heights = alturas)

  cap <- sprintf(paste0("Fuente: Open-Meteo (rean\u00e1lisis ERA5 y pron\u00f3stico), %.4f\u00b0, %.4f\u00b0",
                        "%s \u00b7 Elaborado con saywa"),
                 x$lugar[1], x$lugar[2],
                 if(!is.null(x$elevacion)) sprintf(", %.0f m s.n.m.", x$elevacion) else "")
  piezas <- list(g, cowplot::ggdraw() +
                   cowplot::draw_label(cap, x = 0.01, hjust = 0, size = 6.5,
                                       fontfamily = font, colour = "grey35"))
  altos <- c(1, 0.035)

  if(isTRUE(resumen)) {
    txt <- sprintf(paste0("Campa\u00f1a %s \u2013 %s (%d d\u00edas) \u00b7 T media %.1f \u00b0C \u00b7 ",
                          "Lluvia %.0f mm%s \u00b7 %.0f \u00b0C d (Tb %g \u00b0C)"),
                   format(rango[1], "%d/%m/%Y"), format(rango[2], "%d/%m/%Y"), n,
                   mean(d$tmed, na.rm = TRUE), max(d$lluvia_acum),
                   if(hay_et0) sprintf(" \u00b7 ET0 %.0f mm", max(d$et0_acum)) else "",
                   max(d$gdd_acum), tbase)
    piezas <- c(list(cowplot::ggdraw() +
                       cowplot::draw_label(txt, x = 0.01, hjust = 0, size = 7.5, fontface = "bold",
                                           fontfamily = font, colour = "black")), piezas)
    altos <- c(0.035, altos)
  }

  cowplot::plot_grid(plotlist = piezas, ncol = 1, rel_heights = altos) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA))
}

# a few round breaks inside a range
scales_pretty <- function(r) {
  b <- pretty(r, n = 5)
  b[b >= r[1] & b <= r[2]]
}

# helpers -------------------------------------------------------------------

`%||%` <- function(a, b) if(is.null(a)) b else a

# today at the site, by its longitude: the server of the web app runs in UTC, and
# after 7 pm in Peru its date is already tomorrow
saywa_hoy <- function(lon) as.Date(format(Sys.time() + lon / 15 * 3600, "%Y-%m-%d", tz = "UTC"))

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

# daily humidity (%), solar radiation (MJ/m2), maximum wind (km/h) and sea
# level pressure (hPa); NULL if the service does not answer
saywa_meteo_extra <- function(base, lat, lon, extra_query) {
  vars <- c(hr = "relative_humidity_2m_mean", radiacion = "shortwave_radiation_sum",
            viento = "wind_speed_10m_max", presion = "pressure_msl_mean")
  for(v in list(vars, vars[1:3])) {
    res <- tryCatch(saywa_meteo_get(base, c(list(latitude = lat, longitude = lon, timezone = "auto",
                                                 daily = paste(v, collapse = ",")), extra_query)),
                    error = function(e) NULL)
    if(!is.null(res) && length(res$daily$time)) {
      num <- function(z) as.numeric(vapply(z %||% list(), function(k) if(is.null(k)) NA_real_ else k, numeric(1)))
      out <- data.frame(fecha = as.Date(unlist(res$daily$time)))
      for(k in names(vars)) {
        val <- if(vars[[k]] %in% names(res$daily)) num(res$daily[[vars[[k]]]]) else NA_real_
        out[[k]] <- if(length(val) == nrow(out)) val else NA_real_
      }
      return(out)
    }
  }
  NULL
}

saywa_merge_extra <- function(d, extra) {
  cols <- c("hr", "radiacion", "viento", "presion")
  if(is.null(d)) return(d)
  for(k in cols) d[[k]] <- if(is.null(extra)) NA_real_ else extra[[k]][match(d$fecha, extra$fecha)]
  d
}

#' Grafico de humedad, radiacion, viento y presion de la campana
#'
#' Cuatro paneles diarios con los datos de Open-Meteo (ERA5 para el pasado y
#' el modelo para los ultimos dias): humedad relativa media, radiacion solar,
#' viento maximo y presion a nivel del mar.
#'
#' @param x Objeto de [saywa_clima()] con campana.
#' @param font Fuente.
#' @return Un objeto ggplot.
#' @export
saywa_clima_extra_plot <- function(x, font = "sans") {
  font <- saywa_font(font)
  d <- x$campania
  if(is.null(d) || !any(c("hr", "radiacion", "viento", "presion") %in% names(d)))
    stop("No hay variables adicionales para la campa\u00f1a.", call. = FALSE)
  panel <- function(var, tit, uni, col) {
    if(!var %in% names(d) || all(is.na(d[[var]]))) return(NULL)
    ggplot2::ggplot(d, ggplot2::aes(.data$fecha, .data[[var]])) +
      ggplot2::geom_line(colour = col, linewidth = 0.6) +
      ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = "grey25",
                           linewidth = 0.4, linetype = "22", span = 0.4) +
      ggplot2::labs(title = tit, x = NULL, y = uni) +
      ggplot2::theme_minimal(base_family = font, base_size = 9) +
      ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 9),
                     panel.grid.minor = ggplot2::element_blank())
  }
  ps <- Filter(Negate(is.null), list(
    panel("hr", "(a) Humedad relativa media", "%", "#2E86C1"),
    panel("radiacion", "(b) Radiaci\u00f3n solar", "MJ/m\u00b2 d\u00eda", "#E67E22"),
    panel("viento", "(c) Viento m\u00e1ximo a 10 m", "km/h", "#5D6D7E"),
    panel("presion", "(d) Presi\u00f3n a nivel del mar", "hPa", "#7D3C98")))
  if(!length(ps)) stop("Open-Meteo no devolvi\u00f3 estas variables.", call. = FALSE)
  cowplot::plot_grid(plotlist = ps, ncol = 2, align = "v")
}
