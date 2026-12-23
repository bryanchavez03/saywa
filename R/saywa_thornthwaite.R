# Thornthwaite climate classification -------------------------------------------

#' Clasificacion climatica de Thornthwaite
#'
#' Clasificacion climatica de Thornthwaite (1948) en el punto del ensayo, con
#' las normales mensuales de temperatura y precipitacion (por ejemplo las de
#' NASA POWER que da [saywa_site()]):
#' evapotranspiracion potencial (EP) de Thornthwaite corregida por la duracion
#' del dia, balance hidrico mensual con 100 mm de agua util en el suelo
#' (Thornthwaite y Mather, 1955), indices hidrico, de aridez y de humedad, y la
#' formula climatica de cuatro letras: tipo de humedad, variacion estacional
#' de la humedad, eficiencia termica y concentracion estival de la eficiencia
#' termica.
#'
#' Es la clasificacion original de Thornthwaite (1948). El mapa de
#' clasificacion climatica del SENAMHI usa una adaptacion propia del metodo
#' (otros indices y letras), asi que sus codigos no son comparables uno a uno.
#'
#' @param clima `data.frame` con 12 filas (enero a diciembre) y las columnas
#'   `tmed` ( grados C) y `pp` (mm por mes); por ejemplo `saywa_site(...)$clima`.
#' @param lat Latitud (grados), para la duracion del dia y las estaciones.
#' @param agua_util Agua util del suelo para el balance (mm), por defecto 100.
#'
#' @return Lista con `mensual` (T, P, EP, EP sin corregir, almacenamiento,
#'   evapotranspiracion real, deficit y exceso por mes), `indices` (EP anual,
#'   deficit, exceso, Ih, Ia, Im, concentracion estival), `formula` (por
#'   ejemplo "B2 r B'2 a'") y `descripcion`.
#' @references Thornthwaite, C. W. (1948). An approach toward a rational
#'   classification of climate. Geographical Review, 38(1), 55-94.
#'
#'   Thornthwaite, C. W. y Mather, J. R. (1955). The water balance.
#'   Publications in Climatology, 8(1). Drexel Institute of Technology.
#' @export
#' @examples
#' clima <- data.frame(tmed = c(16.5, 16.4, 16.4, 16.3, 15.9, 15.3, 15.0, 15.4,
#'                              16.0, 16.5, 16.7, 16.6),
#'                     pp = c(95, 110, 125, 85, 45, 25, 20, 25, 45, 80, 85, 95))
#' saywa_thornthwaite(clima, lat = -6.23)$formula
saywa_thornthwaite <- function(clima, lat, agua_util = 100) {
  stopifnot(nrow(clima) == 12, all(c("tmed", "pp") %in% names(clima)))
  T <- as.numeric(clima$tmed); P <- as.numeric(clima$pp)
  if(anyNA(T) || anyNA(P)) stop("Faltan meses de temperatura o precipitaci\u00f3n.", call. = FALSE)

  # potential evapotranspiration (Thornthwaite, 1948); above 26.5 C, the table
  # of Thornthwaite as fitted by Willmott et al. (1985)
  Tp <- pmax(T, 0)
  I <- sum((Tp / 5)^1.514)
  a <- 6.75e-7 * I^3 - 7.71e-5 * I^2 + 1.792e-2 * I + 0.49239
  ep0 <- ifelse(Tp <= 0, 0,
                ifelse(Tp < 26.5, 16 * (10 * Tp / I)^a, -415.85 + 32.24 * Tp - 0.43 * Tp^2))
  # correction by day length and days of the month (mid month, FAO-56 eq. 24, 34)
  dias <- c(31, 28.25, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
  doy <- c(15, 46, 74, 105, 135, 166, 196, 227, 258, 288, 319, 349)
  dec <- 0.409 * sin(2 * pi * doy / 365 - 1.39)
  ws <- acos(pmin(1, pmax(-1, -tan(lat * pi / 180) * tan(dec))))
  N <- 24 / pi * ws
  ep <- ep0 * (N / 12) * (dias / 30)

  # monthly water balance (Thornthwaite and Mather, 1955): the soil starts full
  # at the end of the wettest season and is run for two years to settle
  st <- agua_util; alm <- etr <- def <- exc <- numeric(12)
  for(pass in 1:2) for(m in 1:12) {
    d <- P[m] - ep[m]
    if(d >= 0) {
      nuevo <- min(agua_util, st + d)
      exc[m] <- d - (nuevo - st); etr[m] <- ep[m]; def[m] <- 0
    } else {
      nuevo <- st * exp(d / agua_util)
      etr[m] <- P[m] + (st - nuevo); def[m] <- ep[m] - etr[m]; exc[m] <- 0
    }
    st <- nuevo; alm[m] <- st
  }

  EP <- sum(ep); S <- sum(exc); D <- sum(def)
  Ih <- 100 * S / EP; Ia <- 100 * D / EP; Im <- Ih - 0.6 * Ia

  # moisture type (Thornthwaite, 1948)
  hum <- if(Im >= 100) c("A", "Perh\u00famedo") else if(Im >= 80) c("B4", "H\u00famedo") else
    if(Im >= 60) c("B3", "H\u00famedo") else if(Im >= 40) c("B2", "H\u00famedo") else
    if(Im >= 20) c("B1", "H\u00famedo") else if(Im >= 0) c("C2", "Subh\u00famedo h\u00famedo") else
    if(Im >= -20) c("C1", "Subh\u00famedo seco") else if(Im >= -40) c("D", "Semi\u00e1rido") else
    c("E", "\u00c1rido")

  # seasons: the six warmest months are summer
  verano <- rank(-T, ties.method = "first") <= 6
  def_ver <- sum(def[verano]); def_inv <- sum(def[!verano])
  exc_ver <- sum(exc[verano]); exc_inv <- sum(exc[!verano])
  humedo <- hum[1] %in% c("A", "B4", "B3", "B2", "B1", "C2")
  est <- if(humedo) {
    if(Ia < 16.7) c("r", "con poca o ninguna deficiencia de agua")
    else if(Ia < 33.3) {
      if(def_ver >= def_inv) c("s", "con deficiencia moderada de agua en verano")
      else c("w", "con deficiencia moderada de agua en invierno")
    } else {
      if(def_ver >= def_inv) c("s2", "con gran deficiencia de agua en verano")
      else c("w2", "con gran deficiencia de agua en invierno")
    }
  } else {
    if(Ih < 10) c("d", "con poco o ning\u00fan exceso de agua")
    else if(Ih < 20) {
      if(exc_inv >= exc_ver) c("s", "con exceso moderado de agua en invierno")
      else c("w", "con exceso moderado de agua en verano")
    } else {
      if(exc_inv >= exc_ver) c("s2", "con gran exceso de agua en invierno")
      else c("w2", "con gran exceso de agua en verano")
    }
  }

  # thermal efficiency (annual PE, cm)
  epc <- EP / 10
  ter <- if(epc >= 114) c("A'", "megat\u00e9rmico") else if(epc >= 99.7) c("B'4", "mesot\u00e9rmico") else
    if(epc >= 85.5) c("B'3", "mesot\u00e9rmico") else if(epc >= 71.2) c("B'2", "mesot\u00e9rmico") else
    if(epc >= 57) c("B'1", "mesot\u00e9rmico") else if(epc >= 42.7) c("C'2", "microt\u00e9rmico") else
    if(epc >= 28.5) c("C'1", "microt\u00e9rmico") else if(epc >= 14.2) c("D'", "de tundra") else
    c("E'", "de helada")

  # summer concentration of thermal efficiency: PE of the three warmest months
  conc <- 100 * sum(sort(ep, decreasing = TRUE)[1:3]) / EP
  ce <- if(conc < 48) "a'" else if(conc < 51.9) "b'4" else if(conc < 56.3) "b'3" else
    if(conc < 61.6) "b'2" else if(conc < 68) "b'1" else if(conc < 76.3) "c'2" else
    if(conc < 88) "c'1" else "d'"

  mensual <- data.frame(mes = if(!is.null(clima$mes)) as.character(clima$mes) else month.abb,
                        tmed = round(T, 1), pp = round(P), ep_sin_corregir = round(ep0, 1),
                        ep = round(ep, 1), almacenamiento = round(alm, 1), etr = round(etr, 1),
                        deficit = round(def, 1), exceso = round(exc, 1))
  formula <- paste(hum[1], est[1], ter[1], ce)
  list(mensual = mensual,
       indices = c(ep_anual = round(EP), deficit = round(D), exceso = round(S),
                   Ih = round(Ih, 1), Ia = round(Ia, 1), Im = round(Im, 1),
                   concentracion_estival = round(conc, 1), I_calor = round(I, 1)),
       formula = formula,
       descripcion = paste0(hum[2], " (", hum[1], "), ", est[2], ", ", ter[2], " (", ter[1], ")"),
       fuente = "Thornthwaite (1948); balance h\u00eddrico de Thornthwaite y Mather (1955)")
}

#' Grafico del balance hidrico de Thornthwaite
#'
#' Precipitacion, evapotranspiracion potencial y real por mes, con el deficit
#' y el exceso de agua sombreados; la formula climatica en el subtitulo.
#'
#' @param x Resultado de [saywa_thornthwaite()].
#' @param font Fuente.
#' @return Un objeto ggplot.
#' @export
saywa_thornthwaite_plot <- function(x, font = "sans") {
  font <- saywa_font(font)
  m <- x$mensual
  m$i <- seq_len(nrow(m))
  lab <- if(all(m$mes %in% month.abb)) month.abb else m$mes
  long <- rbind(data.frame(i = m$i, v = m$pp, serie = "Precipitaci\u00f3n"),
                data.frame(i = m$i, v = m$ep, serie = "EP (potencial)"),
                data.frame(i = m$i, v = m$etr, serie = "ETR (real)"))
  ggplot2::ggplot() +
    ggplot2::geom_ribbon(data = m, ggplot2::aes(.data$i, ymin = .data$etr, ymax = .data$ep),
                         fill = "#E8A33D", alpha = 0.45) +
    ggplot2::geom_ribbon(data = m, ggplot2::aes(.data$i, ymin = .data$ep, ymax = pmax(.data$ep, .data$pp)),
                         fill = "#3B8BD0", alpha = 0.30) +
    ggplot2::geom_line(data = long, ggplot2::aes(.data$i, .data$v, colour = .data$serie,
                                                 linetype = .data$serie), linewidth = 0.8) +
    ggplot2::geom_point(data = long, ggplot2::aes(.data$i, .data$v, colour = .data$serie), size = 1.4) +
    ggplot2::scale_colour_manual(values = c("Precipitaci\u00f3n" = "#1F5F8B", "EP (potencial)" = "#C0392B",
                                            "ETR (real)" = "#2E7D32"), name = NULL) +
    ggplot2::scale_linetype_manual(values = c("Precipitaci\u00f3n" = "solid", "EP (potencial)" = "solid",
                                              "ETR (real)" = "22"), name = NULL) +
    ggplot2::scale_x_continuous(breaks = 1:12, labels = lab, expand = c(0.01, 0.01)) +
    ggplot2::labs(x = NULL, y = "mm por mes",
                  title = paste("Clasificaci\u00f3n de Thornthwaite:", x$formula),
                  subtitle = paste0(x$descripcion, ". Naranja: d\u00e9ficit; azul: exceso."),
                  caption = x$fuente) +
    ggplot2::theme_minimal(base_family = font, base_size = 10) +
    ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold"),
                   plot.caption = ggplot2::element_text(colour = "grey40", size = 7))
}
