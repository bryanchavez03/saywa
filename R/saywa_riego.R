#' Coeficientes de cultivo (Kc) de FAO-56
#'
#' Valores de Kc inicial, de mediados de temporada y final del Cuadro 12 de
#' FAO-56 (Allen et al., 1998) para algunos cultivos. Son valores para un clima
#' subhumedo (humedad relativa minima de 45 % y viento de 2 m/s); FAO-56
#' recomienda ajustarlos al clima local. Para otros cultivos usa
#' `cultivo = "Personalizado"` en la app o escribe tus propios Kc.
#'
#' Trae ademas, como punto de partida, una duracion de etapas del Cuadro 11
#' (`l_ini`, `l_des`, `l_med`, `l_fin`, en dias; `region` dice de donde es) y el
#' limite inferior de la profundidad de raices (`zr`, m) y la fraccion `p` del
#' Cuadro 22. Las etapas cambian mucho con la variedad y la zona: usa las de tu
#' campo si las tienes. Los cultivos permanentes no llevan etapas (`NA`).
#'
#' @return `data.frame` con `cultivo`, `kc_ini`, `kc_med`, `kc_fin`, `nota`,
#'   `l_ini`, `l_des`, `l_med`, `l_fin`, `region`, `zr` y `p`.
#' @references Allen, R. G., Pereira, L. S., Raes, D. y Smith, M. (1998).
#'   Crop evapotranspiration. FAO Irrigation and Drainage Paper 56. FAO, Roma.
#' @export
#' @examples
#' saywa_kc_fao()
saywa_kc_fao <- function() {
  data.frame(
    cultivo = c("Ma\u00edz (grano)", "Arroz", "Papa", "Frijol (grano seco)", "Soya",
                "Trigo de primavera", "Tomate", "Ca\u00f1a de az\u00facar", "Caf\u00e9 (suelo desnudo)",
                "Cacao", "Pl\u00e1tano (primer a\u00f1o)", "Palmeras (palma aceitera)"),
    kc_ini = c(0.30, 1.05, 0.50, 0.40, 0.40, 0.30, 0.60, 0.40, 0.90, 1.00, 0.50, 0.95),
    kc_med = c(1.20, 1.20, 1.15, 1.15, 1.15, 1.15, 1.15, 1.25, 0.95, 1.05, 1.10, 1.00),
    kc_fin = c(0.60, 0.75, 0.75, 0.35, 0.50, 0.33, 0.80, 0.75, 0.95, 1.05, 1.00, 1.00),
    nota = c("Kc final 0.35 si se cosecha seco en campo",
             "Kc final entre 0.90 y 0.60 (punto medio)",
             "", "", "",
             "Kc final entre 0.25 y 0.40 (punto medio)",
             "Kc final entre 0.70 y 0.90 (punto medio)",
             "", "", "", "", ""),
    # FAO-56 Table 11 (one of its rows, named in "region") and Table 22
    l_ini = c(20, 30, 25, 20, 15, 15, 30, 50, NA, NA, 120, NA),
    l_des = c(35, 30, 30, 30, 15, 25, 40, 70, NA, NA, 90, NA),
    l_med = c(40, 60, 45, 40, 40, 50, 40, 220, NA, NA, 120, NA),
    l_fin = c(30, 30, 30, 20, 15, 30, 25, 140, NA, NA, 60, NA),
    region = c("Nigeria, h\u00famedo", "tr\u00f3picos", "clima continental", "clima continental", "tr\u00f3picos",
               "India central", "zona \u00e1rida", "tr\u00f3picos", NA, NA, "Mediterr\u00e1neo", NA),
    zr = c(1.0, 0.5, 0.4, 0.6, 0.6, 1.0, 0.7, 1.2, 0.9, 0.7, 0.5, 0.7),
    p = c(0.55, 0.20, 0.35, 0.45, 0.50, 0.55, 0.40, 0.65, 0.40, 0.30, 0.35, 0.65)
  )
}

#' Propiedades del suelo de FAO-56
#'
#' Humedad a capacidad de campo y en el punto de marchitez permanente por
#' clase textural, del Cuadro 19 de FAO-56. FAO-56 da un rango para cada
#' clase; aqui se usa el punto medio. Si tienes analisis de suelo, usa tus
#' propios valores.
#'
#' @return `data.frame` con `textura`, `cc` (capacidad de campo) y `pmp`
#'   (punto de marchitez permanente), en m3/m3.
#' @references Allen et al. (1998), FAO-56, Cuadro 19.
#' @export
#' @examples
#' saywa_suelos_fao()
saywa_suelos_fao <- function() {
  x <- data.frame(
    textura = c("Arena", "Arena franca", "Franco arenoso", "Franco", "Franco limoso",
                "Limo", "Franco arcillo limoso", "Arcillo limoso", "Arcilla"),
    cc_min = c(0.07, 0.11, 0.18, 0.20, 0.22, 0.28, 0.30, 0.30, 0.32),
    cc_max = c(0.17, 0.19, 0.28, 0.30, 0.36, 0.36, 0.37, 0.42, 0.40),
    pmp_min = c(0.02, 0.03, 0.06, 0.07, 0.09, 0.12, 0.17, 0.17, 0.20),
    pmp_max = c(0.07, 0.10, 0.16, 0.17, 0.21, 0.22, 0.24, 0.29, 0.24)
  )
  data.frame(textura = x$textura,
             cc = round((x$cc_min + x$cc_max) / 2, 3),
             pmp = round((x$pmp_min + x$pmp_max) / 2, 3))
}

# daily Kc: one value, or the FAO-56 curve from the four stage lengths
saywa_kc_curve <- function(dds, kc, etapas = NULL) {
  if(length(kc) == 1 || is.null(etapas)) return(rep(kc[1], length(dds)))
  stopifnot(length(kc) == 3, length(etapas) == 4, all(etapas > 0))
  e <- cumsum(etapas)
  out <- ifelse(dds <= e[1], kc[1],
         ifelse(dds <= e[2], kc[1] + (kc[2] - kc[1]) * (dds - e[1]) / etapas[2],
         ifelse(dds <= e[3], kc[2],
         ifelse(dds <= e[4], kc[2] + (kc[3] - kc[2]) * (dds - e[3]) / etapas[4],
                kc[3]))))
  out
}

#' Planificacion del riego con FAO-56
#'
#' Calcula la evapotranspiracion del cultivo (ETc = Kc x ETo) y un balance
#' hidrico diario de la zona de raices (FAO-56, ecuacion 85) para saber cuando
#' y cuanto regar: el riego se aplica cuando el agotamiento supera el agua
#' facilmente aprovechable (AFA = p x ADT) y repone el suelo hasta capacidad de
#' campo. La lluvia efectiva es la que queda en la zona de raices (la que
#' excede la capacidad de campo se pierde por percolacion); no se considera
#' escorrentia ni ascenso capilar.
#'
#' No inventa datos: los dias sin ETo se omiten con un aviso, y el volumen o la
#' duracion solo se calculan si das el area y el caudal del sistema.
#'
#' @param clima `data.frame` diario con `fecha`, `et0` (mm) y `lluvia` (mm),
#'   y opcionalmente `fuente`. Por ejemplo, la campana y el pronostico de
#'   [saywa_clima()].
#' @param siembra Fecha de siembra (para los dias despues de la siembra).
#' @param kc Un Kc (etapa actual) o tres valores `c(inicial, medio, final)`.
#' @param etapas Con tres Kc: duracion en dias de las etapas inicial, de
#'   desarrollo, de mediados de temporada y final (FAO-56, Cuadro 11). Sin
#'   etapas se usa el primer Kc todos los dias.
#' @param cc,pmp Humedad volumetrica a capacidad de campo y en el punto de
#'   marchitez (m3/m3). Ver [saywa_suelos_fao()].
#' @param zr Profundidad de raices (m).
#' @param p Fraccion de agotamiento sin estres (FAO-56, Cuadro 22; 0.5 es un
#'   valor comun para muchos cultivos).
#' @param eficiencia Eficiencia de aplicacion del sistema de riego (0 a 1).
#' @param area_ha Area regada (ha). Opcional: para el volumen en m3.
#' @param caudal_m3h Caudal del sistema (m3/h). Opcional: para la duracion.
#' @param agotamiento_inicial Agotamiento al inicio, en fraccion del ADT
#'   (0 = suelo a capacidad de campo).
#'
#' @param zr_ini Profundidad de raices al sembrar (m). Con `zr_ini` y `etapas`,
#'   la raiz crece en linea recta desde la siembra hasta el inicio de mediados
#'   de temporada, donde llega a `zr`. El suelo que la raiz va alcanzando se
#'   toma con la humedad inicial. Sin `zr_ini`, la profundidad es siempre `zr`.
#' @param riegos Riegos que ya hiciste: `data.frame` con `fecha` y `mm` (lamina
#'   bruta aplicada). Entran al balance por la `eficiencia`.
#' @param planificar_desde Fecha desde la que el modelo programa riegos. Antes
#'   de ella solo cuentan los de `riegos`; si el suelo se agota, la ETc baja con
#'   el coeficiente de estres Ks (FAO-56, ecuacion 84). Sin fecha, programa
#'   todo el periodo como si siempre se hubiera regado a tiempo.
#' @param hoy Fecha de hoy, para el proximo riego.
#'
#' @return Objeto `saywa_riego`: lista con `diario` (balance dia por dia),
#'   `calendario` (riegos), `resumen` y `parametros`.
#' @references Allen et al. (1998), FAO-56, capitulo 8.
#' @export
#'
#' @examples
#' clima <- data.frame(fecha = as.Date("2026-09-01") + 0:29,
#'                     et0 = rep(4.5, 30), lluvia = c(rep(0, 20), 12, rep(0, 9)))
#' x <- saywa_riego(clima, siembra = as.Date("2026-09-01"), kc = 1.05,
#'                  cc = 0.25, pmp = 0.12, zr = 0.5, p = 0.5,
#'                  eficiencia = 0.9, area_ha = 1, caudal_m3h = 20)
#' x$calendario
#' x$resumen
saywa_riego <- function(clima, siembra, kc, etapas = NULL, cc, pmp, zr, p = 0.5,
                        eficiencia = 0.9, area_ha = NA, caudal_m3h = NA,
                        agotamiento_inicial = 0, zr_ini = NULL, riegos = NULL,
                        planificar_desde = NULL, hoy = Sys.Date()) {

  stopifnot(is.data.frame(clima), all(c("fecha", "et0", "lluvia") %in% names(clima)))
  if(!is.numeric(kc) || !length(kc) %in% c(1, 3) || anyNA(kc) || any(kc <= 0))
    stop("El Kc debe ser mayor que 0: un valor, o tres (inicial, medio y final).", call. = FALSE)
  if(!(is.numeric(cc) && is.numeric(pmp) && cc > pmp && pmp >= 0 && cc < 1)) {
    stop("Revisa el suelo: la capacidad de campo debe ser mayor que el punto de marchitez (m3/m3).",
         call. = FALSE)
  }
  if(!(is.numeric(zr) && zr > 0)) stop("Indica la profundidad de ra\u00edces (m).", call. = FALSE)
  if(!(p > 0 && p < 1)) stop("La fracci\u00f3n de agotamiento p debe estar entre 0 y 1.", call. = FALSE)
  if(!(eficiencia > 0 && eficiencia <= 1)) stop("La eficiencia debe estar entre 0 y 1.", call. = FALSE)

  d <- clima[order(clima$fecha), , drop = FALSE]
  d$fecha <- as.Date(d$fecha)
  sin_eto <- is.na(d$et0)
  if(all(sin_eto)) stop("No hay datos de ETo para el periodo.", call. = FALSE)
  if(any(sin_eto)) {
    warning(sum(sin_eto), " d\u00eda(s) sin ETo se omitieron del balance.", call. = FALSE)
    d <- d[!sin_eto, , drop = FALSE]
  }
  d$lluvia[is.na(d$lluvia)] <- 0
  if(is.null(d$fuente)) d$fuente <- NA_character_

  siembra <- as.Date(siembra)
  d$dds <- as.numeric(d$fecha - siembra)
  d$kc <- saywa_kc_curve(d$dds, kc, etapas)
  d$etc <- d$kc * d$et0

  # root depth of each day
  if(!is.null(zr_ini) && is.finite(zr_ini)) {
    if(!(zr_ini > 0 && zr_ini <= zr)) stop("La ra\u00edz al sembrar debe ser mayor que 0 y no pasar de la profundidad final.", call. = FALSE)
    if(is.null(etapas) || length(kc) != 3) stop("Para que la ra\u00edz crezca indica las cuatro etapas.", call. = FALSE)
    d$zr <- zr_ini + (zr - zr_ini) * pmin(1, pmax(0, d$dds / sum(etapas[1:2])))
  } else d$zr <- zr

  # total and readily available water in the root zone (FAO-56 eqs. 82-83)
  adt <- 1000 * (cc - pmp) * d$zr
  afa <- p * adt

  # irrigations already done
  hecho <- numeric(nrow(d))
  if(!is.null(riegos) && nrow(riegos)) {
    rf <- as.Date(riegos$fecha); mm <- as.numeric(riegos$mm)
    if(anyNA(rf) || any(!is.finite(mm) | mm < 0)) stop("Revisa los riegos que anotaste: fecha y mm.", call. = FALSE)
    fuera <- !rf %in% d$fecha
    if(any(fuera)) warning(sum(fuera), " riego(s) anotado(s) caen fuera del periodo y no se usaron.", call. = FALSE)
    for(i in which(!fuera)) hecho[match(rf[i], d$fecha)] <- hecho[match(rf[i], d$fecha)] + mm[i]
  }
  plan <- if(is.null(planificar_desde)) rep(TRUE, nrow(d)) else d$fecha >= as.Date(planificar_desde)

  n <- nrow(d)
  dr <- numeric(n); pe <- numeric(n); dp <- numeric(n); neto <- numeric(n); ks <- rep(1, n)
  prev <- agotamiento_inicial * adt[1]
  for(i in seq_len(n)) {
    if(i > 1) prev <- prev + agotamiento_inicial * (adt[i] - adt[i - 1])   # soil the root reaches
    # water stress of the day (FAO-56 eq. 84), only when nobody irrigated in time
    if(prev > afa[i]) ks[i] <- max(0, (adt[i] - prev) / ((1 - p) * adt[i]))
    et <- ks[i] * d$etc[i]
    x <- prev - d$lluvia[i] + et
    if(x < 0) { dp[i] <- -x; x <- 0 }          # excess over field capacity percolates
    pe[i] <- d$lluvia[i] - dp[i]
    if(hecho[i] > 0) {                          # irrigation already done
      en <- hecho[i] * eficiencia; neto[i] <- min(en, x)
      dp[i] <- dp[i] + en - neto[i]; x <- x - neto[i]
    }
    x <- min(x, adt[i])                         # the soil cannot dry beyond wilting point
    if(plan[i] && x > afa[i]) { neto[i] <- neto[i] + x; x <- 0 }   # irrigate: refill to field capacity
    dr[i] <- x
    prev <- x
  }

  d$ks <- ks
  d$etc_real <- ks * d$etc
  d$adt <- adt
  d$afa <- afa
  d$lluvia_efectiva <- pe
  d$percolacion <- dp
  d$agotamiento <- dr
  d$riego_neto <- neto
  # gross depth: what was applied (done) or what has to be applied (planned)
  auto <- pmax(0, neto - ifelse(hecho > 0, pmin(hecho * eficiencia, neto), 0))
  d$riego_bruto <- hecho + auto / eficiencia
  d$riego <- ifelse(hecho > 0, "Hecho", ifelse(neto > 0, ifelse(d$fecha < as.Date(hoy), "Supuesto", "Por hacer"), ""))
  d$volumen_m3 <- if(is.finite(area_ha) && area_ha > 0) d$riego_bruto * area_ha * 10 else NA_real_
  d$horas <- if(is.finite(caudal_m3h) && caudal_m3h > 0 && is.finite(area_ha) && area_ha > 0)
    d$volumen_m3 / caudal_m3h else NA_real_

  cal <- d[d$riego_bruto > 0, c("fecha", "dds", "riego", "fuente", "riego_neto", "riego_bruto",
                               "volumen_m3", "horas"), drop = FALSE]
  rownames(cal) <- NULL

  resumen <- list(
    dias = n,
    etc = sum(d$etc),
    etc_real = sum(d$etc_real),
    dias_estres = sum(ks < 1),
    lluvia = sum(d$lluvia),
    lluvia_efectiva = sum(d$lluvia_efectiva),
    riego_neto = sum(d$riego_neto),
    riego_bruto = sum(d$riego_bruto),
    volumen_m3 = if(is.finite(area_ha) && area_ha > 0) sum(d$volumen_m3) else NA_real_,
    riegos = nrow(cal),
    proximo = if(any(k <- d$riego == "Por hacer")) min(d$fecha[k]) else as.Date(NA)
  )

  structure(list(diario = d, calendario = cal, resumen = resumen,
                 parametros = list(adt = max(adt), afa = p * max(adt), zr_ini = zr_ini, kc = kc, etapas = etapas,
                                   cc = cc, pmp = pmp, zr = zr, p = p,
                                   eficiencia = eficiencia, area_ha = area_ha,
                                   caudal_m3h = caudal_m3h, siembra = siembra)),
            class = "saywa_riego")
}

#' Grafico del balance hidrico y del riego
#'
#' Dos paneles: (a) ETc y lluvia diarias con los riegos y (b) agotamiento de
#' la zona de raices frente al agua facilmente aprovechable (AFA) y total
#' (ADT). Los dias de pronostico van sombreados.
#'
#' @param x Objeto de [saywa_riego()].
#' @param font Fuente.
#' @return Un objeto ggplot (cowplot).
#' @export
saywa_riego_plot <- function(x, font = "sans") {
  stopifnot(inherits(x, "saywa_riego"))
  d <- x$diario
  font <- saywa_font(font)
  pr <- x$parametros
  fut <- d$fecha[grepl("Pron", d$fuente)]
  nor <- d$fecha[grepl("Promedio|t\u00edpico", d$fuente)]

  # forecast in light grey, the rest of the cycle (10-year average) hatched in a
  # warmer tone: it is what usually happens, not what will happen
  sombra <- list(
    if(length(fut)) ggplot2::annotate("rect", xmin = min(fut) - 0.5, xmax = max(fut) + 0.5,
                                      ymin = -Inf, ymax = Inf, fill = "grey60", alpha = 0.15),
    if(length(nor)) ggplot2::annotate("rect", xmin = min(nor) - 0.5, xmax = max(nor) + 0.5,
                                      ymin = -Inf, ymax = Inf, fill = "#E0C080", alpha = 0.18))
  tema <- ggplot2::theme_classic(base_family = font, base_size = 9) +
    ggplot2::theme(legend.position = "top", legend.justification = "left",
                   legend.title = ggplot2::element_blank(),
                   plot.margin = ggplot2::margin(5, 16, 5, 5),
                   panel.grid.major.y = ggplot2::element_line(colour = "grey90", linewidth = 0.25),
                   plot.tag = ggplot2::element_text(face = "bold"))

  fechas <- ggplot2::scale_x_date(labels = function(v) ifelse(is.na(v), "",
    paste(format(v, "%d"), MESES_ES[as.integer(format(v, "%m"))])))
  pa <- ggplot2::ggplot(d, ggplot2::aes(x = .data$fecha)) + sombra +
    ggplot2::geom_col(ggplot2::aes(y = .data$lluvia, fill = "Lluvia"), width = 0.8) +
    ggplot2::geom_col(ggplot2::aes(y = .data$riego_bruto, fill = "Riego (bruto)"), width = 0.8) +
    ggplot2::geom_line(ggplot2::aes(y = .data$etc, colour = "ETc = Kc \u00d7 ETo"), linewidth = 0.7) +
    ggplot2::scale_fill_manual(values = c("Lluvia" = "#3C78B4", "Riego (bruto)" = "#1B7837")) +
    ggplot2::scale_colour_manual(values = c("ETc = Kc \u00d7 ETo" = "#E08214")) +
    ggplot2::labs(x = NULL, y = "mm/d\u00eda", tag = "(a)") + fechas + tema

  pb <- ggplot2::ggplot(d, ggplot2::aes(x = .data$fecha)) + sombra +
    ggplot2::geom_line(ggplot2::aes(y = .data$afa), linetype = "22", colour = "#E08214") +
    ggplot2::geom_line(ggplot2::aes(y = .data$adt), linetype = "22", colour = "#B2182B") +
    # a growing root starts at the left with little water: label on the right
    saywa_annotate_label(x = if(is.null(pr$zr_ini)) min(d$fecha) else max(d$fecha),
                      y = c(d$afa[nrow(d)], d$adt[nrow(d)]), hjust = if(is.null(pr$zr_ini)) 0 else 1, vjust = 1.15,
                      fill = "#FFFFFFB3", border = 0, label.padding = ggplot2::unit(0.08, "lines"),
                      label = c(sprintf("AFA = %.0f mm (regar)", pr$afa),
                                sprintf("ADT = %.0f mm (marchitez)", pr$adt)),
                      size = 2.6, family = font, colour = c("#8C4A0B", "#7F1D1D")) +
    ggplot2::geom_line(ggplot2::aes(y = .data$agotamiento), colour = "#1A1A1A", linewidth = 0.7) +
    ggplot2::scale_y_reverse(limits = c(pr$adt * 1.15, 0)) +
    ggplot2::labs(x = NULL, y = "Agotamiento (mm)", tag = "(b)") + fechas + tema

  cap <- paste0("FAO-56 (Allen et al., 1998). ETo: Open-Meteo",
                if(length(fut)) "; gris = pron\u00f3stico" else "",
                if(length(nor)) paste0("; ocre = ", sub("^A", "a", sub("^P", "p", d$fuente[grepl("Promedio|t\u00edpico", d$fuente)][1])),
                                       " (no es pron\u00f3stico)") else "",
                ".")
  cowplot::plot_grid(
    cowplot::plot_grid(pa, pb, ncol = 1, align = "v", axis = "lr"),
    cowplot::ggdraw() + cowplot::draw_label(cap, x = 0.01, hjust = 0, size = 7,
                                            fontfamily = font, colour = "grey40"),
    ncol = 1, rel_heights = c(1, 0.05)) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA))
}

#' Clima esperado de los dias que faltan del ciclo
#'
#' ETo y lluvia diarias (reanalisis ERA5 de Open-Meteo) de los mismos dias del
#' calendario en los ultimos anos, para completar el plan de riego hasta la
#' cosecha cuando ya no hay pronostico. Por defecto devuelve los dias reales del
#' ano tipico: el que queda al centro cuando se ordenan por ETo menos lluvia.
#' El promedio dia por dia (`tipo = "promedio"`) reparte la lluvia en muchas
#' lluvias pequenas que nunca ocurren asi y hace ver que falta menos riego.
#'
#' @param lat,lon Coordenadas.
#' @param desde,hasta Fechas que faltan del ciclo.
#' @param anios Numero de anos anteriores (10).
#' @param tipo `"tipico"` o `"promedio"`.
#'
#' @return `data.frame` con `fecha`, `et0`, `lluvia` y `fuente`; atributos
#'   `anios` (periodo usado) y `series` (una tabla por ano, para
#'   [saywa_riego_anios()]).
#' @export
saywa_clima_normal <- function(lat, lon, desde, hasta, anios = 10, tipo = c("tipico", "promedio")) {
  tipo <- match.arg(tipo)
  desde <- as.Date(desde); hasta <- as.Date(hasta)
  if(hasta < desde) return(NULL)
  n <- as.integer(hasta - desde) + 1
  # the last window has to be over: ERA5 is a few days late
  fin <- saywa_hoy(lon) - 7
  ini <- function(k) seq(desde, by = paste0("-", k, " years"), length.out = 2)[2]
  k <- 1:(anios + 3)
  a0 <- as.Date(vapply(k, function(z) as.numeric(ini(z)), numeric(1)), origin = "1970-01-01")
  a0 <- utils::head(a0[a0 + n - 1 <= fin], anios)
  if(!length(a0)) return(NULL)
  # only the days that are needed of each year: Open-Meteo counts a long period as
  # many calls, and on the web several people share the limit of one server
  num <- function(z) as.numeric(vapply(z %||% list(), function(k) if(is.null(k)) NA_real_ else k, numeric(1)))
  partes <- list(); falla <- NULL; seguidas <- 0
  for(a in as.list(a0)) {
    clave <- paste("normal", round(lat, 3), round(lon, 3), format(a), n)
    p <- if(exists(clave, saywa_mem, inherits = FALSE)) get(clave, saywa_mem)
    for(intento in 1:2) {
      if(!is.null(p)) break
      if(intento == 2) Sys.sleep(getOption("saywa.meteo_espera", 2))
      p <- tryCatch({
        ar <- saywa_meteo_get("https://archive-api.open-meteo.com/v1/archive", list(
          latitude = lat, longitude = lon, timezone = "auto", start_date = format(a), end_date = format(a + n - 1),
          daily = "precipitation_sum,et0_fao_evapotranspiration"))
        data.frame(fecha = as.Date(unlist(ar$daily$time)), lluvia = num(ar$daily$precipitation_sum),
                   et0 = num(ar$daily$et0_fao_evapotranspiration))
      }, error = function(e) { falla <<- conditionMessage(e); NULL })
    }
    if(is.null(p)) { seguidas <- seguidas + 1; if(seguidas >= 2) break; next }
    seguidas <- 0; assign(clave, p, saywa_mem); partes <- c(partes, list(p))
  }
  # with fewer than 5 years there is no typical one
  if(length(partes) < min(5, length(a0))) stop(if(is.null(falla)) "sin datos" else falla, call. = FALSE)
  h <- do.call(rbind, partes); h <- h[!duplicated(h$fecha), ]
  saywa_normal_series(h, desde, a0, n, tipo)
}

saywa_normal_series <- function(h, desde, a0, n, tipo) {
  series <- lapply(seq_along(a0), function(i) {
    j <- match(a0[i] + 0:(n - 1), h$fecha)
    data.frame(fecha = desde + 0:(n - 1), et0 = h$et0[j], lluvia = h$lluvia[j],
               fuente = paste0("A\u00f1o t\u00edpico ", format(a0[i], "%Y"), " (ERA5)"))
  })
  names(series) <- format(a0, "%Y")
  series <- series[vapply(series, function(s) mean(is.na(s$et0) | is.na(s$lluvia)) < 0.02, logical(1))]
  if(!length(series)) return(NULL)
  yy <- range(as.integer(names(series)))
  out <- if(tipo == "tipico") {
    f <- vapply(series, function(s) sum(s$et0 - s$lluvia, na.rm = TRUE), numeric(1))
    series[[order(f)[ceiling(length(f) / 2)]]]
  } else {
    m <- function(v) rowMeans(do.call(cbind, lapply(series, `[[`, v)), na.rm = TRUE)
    data.frame(fecha = desde + 0:(n - 1), et0 = round(m("et0"), 2), lluvia = round(m("lluvia"), 1),
               fuente = paste0("Promedio ", yy[1], "-", yy[2], " (ERA5)"))
  }
  attr(out, "anios") <- paste0(yy[1], "-", yy[2])
  attr(out, "series") <- series
  out
}

#' Riego que haria falta segun el clima de cada ano
#'
#' Repite el plan de riego con lo que falta del ciclo visto en cada uno de los
#' ultimos anos, para saber entre cuanto y cuanto puede variar la necesidad de
#' agua y no quedarse con un solo numero.
#'
#' @param clima Clima conocido (campana y pronostico), como en [saywa_riego()].
#' @param series Atributo `series` de [saywa_clima_normal()].
#' @param ... Lo demas de [saywa_riego()].
#' @return `data.frame` con `anio`, `riego_neto`, `riego_bruto` (mm) y `riegos`.
#' @export
saywa_riego_anios <- function(clima, series, ...) {
  k <- c("fecha", "et0", "lluvia", "fuente")
  do.call(rbind, lapply(names(series), function(a) {
    r <- suppressWarnings(saywa_riego(rbind(clima[k], series[[a]][k]), ...))$resumen
    data.frame(anio = as.integer(a), riego_neto = r$riego_neto, riego_bruto = r$riego_bruto, riegos = r$riegos)
  }))
}
