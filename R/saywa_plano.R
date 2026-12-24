

# Lamina de un terreno (plano perimetrico), al estilo de las laminas de unidad
# productiva hechas en ArcGIS: el mapa grande es el terreno, con su borde, los
# vertices, la medida de cada lado, coordenadas UTM, norte y escala; a la
# derecha la informacion del terreno, la leyenda, el cuadro de coordenadas y el
# cajetin. Fondo: el ortomosaico del dron si se da, o la imagen satelital de
# Esri; encima, si se pide, un indice de Sentinel-2 (NDVI, NDRE...) recortado al
# terreno, en clases y suavizado como en ArcGIS.
saywa_plano <- function(terreno, title = NULL, project = NULL, author = NULL,
                        advisor = NULL, institution = NULL,
                        date = format(Sys.Date(), "%d/%m/%Y"), sheet = "P-01",
                        fondo = c("satelital", "sentinel", "topografico", "ninguno"),
                        ortomosaico = NULL, indice = NULL, nubes = 0.1,
                        clases = c("continuo", "fijas", "terreno"), suave = TRUE,
                        acabado = c("nitido", "suave", "pixel"),
                        despejado = FALSE, fecha_indice = NULL, indice_hecho = NULL, indice_dron = NULL,
                        propietario = NULL, lugar = NULL, medicion = NULL,
                        roles = c("Elaborado por:", "Revisado por:"),
                        style = saywa_style()) {

  fondo <- match.arg(fondo)
  clases <- match.arg(clases)
  acabado <- if (isTRUE(suave)) match.arg(acabado) else "pixel"
  font_family <- saywa_font(style$font)
  if (is.null(title) || !nzchar(title)) title <- "Plano del terreno"
  p <- saywa_parcela(terreno)
  epsg <- p$epsg
  zona <- paste0(epsg %% 100, if (epsg > 32700) " Sur" else " Norte")
  saywa_progress(0.15, "Midiendo el terreno")

  pol <- sf::st_transform(p$poligono, epsg)
  bb <- sf::st_bbox(pol)
  w <- bb[["xmax"]] - bb[["xmin"]]
  h <- bb[["ymax"]] - bb[["ymin"]]
  # margen alrededor del terreno: 25 % del lado mayor, al menos 30 m. El mapa
  # mide 26 x 25.8 cm en la hoja A3 y su marco sale de una escala redonda: la
  # escala escrita es la que se dibuja
  m <- max(30, 0.25 * max(w, h))
  mapa_w <- 26; mapa_h <- 25.8
  me <- saywa_marco_escala(bb, m, mapa_w, mapa_h)
  marco <- me$marco
  escala <- me$escala
  ext <- sf::st_as_sfc(sf::st_bbox(marco, crs = sf::st_crs(epsg)))

  # indice satelital recortado al terreno
  ind <- NULL
  # indice con la foto del dron: lista con archivos (o saywa_dron_bandas), indice y umbral
  if (!is.null(indice_dron)) {
    saywa_progress(0.3, "Calculando el \u00edndice con la foto del dron")
    ind <- tryCatch(saywa_plano_indice_dron(pol, indice_dron, p$area_ha, clases),
                    error = function(e) {
                      warning("No se pudo calcular el \u00edndice del dron: ", conditionMessage(e), call. = FALSE)
                      NULL
                    })
  } else if (!is.null(indice)) {
    saywa_progress(0.3, "Calculando el \u00edndice en el terreno")
    ind <- tryCatch(saywa_plano_indice(pol, indice, nubes, m, acabado != "pixel", p$area_ha, clases, despejado, fecha_indice, indice_hecho),
                    error = function(e) {
                      warning("No se pudo calcular el \u00edndice: ", conditionMessage(e),
                              call. = FALSE)
                      NULL
                    })
  }

  if (is.null(ortomosaico) && fondo == "topografico" && w < 1500)
    warning("El mapa topogr\u00e1fico de Esri casi no tiene detalle en un terreno tan chico y puede salir en blanco. Usa Sat\u00e9lite.", call. = FALSE)
  # fondo: dron; o Sentinel-2 del mismo dia que el indice; o imagen de Esri
  saywa_progress(0.5, "Descargando el fondo del mapa")
  capa_fondo <- capa_base <- NULL
  fuentes <- character(0)
  if (!is.null(ortomosaico)) {
    capa_fondo <- saywa_orto_layer(ortomosaico, ext)
    if (!is.null(capa_fondo)) {
      fuentes <- "Fondo: ortomosaico del dron"
      # donde el vuelo no llega se ve el satelite, no un hueco blanco
      if (fondo != "ninguno") capa_base <- suppressWarnings(saywa_tiles(ext, "satelital"))
      if (!is.null(capa_base)) fuentes <- "Fondo: ortomosaico del dron; alrededor, Esri, Maxar, Earthstar Geographics"
    }
  }
  if (is.null(capa_fondo) && fondo == "sentinel" && !is.null(ind$escena)) {
    capa_fondo <- saywa_s2_color(ext, ind$escena, ind$color_s2)
    if (!is.null(capa_fondo)) fuentes <- paste0("Fondo: Sentinel-2 color real del ",
                                                format(ind$fecha, "%d/%m/%Y"),
                                                " (misma escena que el \u00edndice)")
  }
  if (is.null(capa_fondo) && fondo != "ninguno") {
    capa_fondo <- suppressWarnings(saywa_tiles(ext, if (fondo == "topografico") "topografico" else "satelital"))
    if (!is.null(capa_fondo)) fuentes <- paste("Fondo: Esri, Maxar, Earthstar Geographics",
                                               "(fecha de la foto no indicada por el proveedor)")
  }
  if (!is.null(ind$dron)) {
    fuentes <- c(fuentes, paste0(ind$info$sigla, ": foto del dron (c\u00e1mara ", ind$dron$camara, "), ", ind$dron$fuente))
  } else if (!is.null(ind))
    fuentes <- c(fuentes, paste0(ind$info$sigla, ": Sentinel-2 (ESA)",
                                 if (identical(ind$nivel, "L2A")) " nivel 2A" else
                                   if (identical(ind$nivel, "L1C")) " nivel 1C, sin correcci\u00f3n atmosf\u00e9rica",
                                 ", escena del ", format(ind$fecha, "%d/%m/%Y")))

  # vertices y lados
  saywa_progress(0.65, "Dibujando el terreno")
  v <- p$vertices
  cen <- sf::st_coordinates(suppressWarnings(sf::st_centroid(pol)))[1, ]
  n <- nrow(v)
  sig <- c(seq_len(n)[-1], 1)
  ant <- c(n, seq_len(n - 1))
  # etiqueta de cada vertice hacia afuera del terreno, por la bisectriz de sus
  # dos lados (desde el centro caia encima de los lados en terrenos con entrantes)
  uni <- function(x, y) { d <- sqrt(x^2 + y^2); d[d == 0] <- 1; cbind(x / d, y / d) }
  a <- uni(v$este[ant] - v$este, v$norte[ant] - v$norte)
  b <- uni(v$este[sig] - v$este, v$norte[sig] - v$norte)
  dir <- -(a + b)
  recto <- sqrt(rowSums(dir^2)) < 0.05
  dir[recto, ] <- cbind(-b[recto, 2], b[recto, 1])
  dir <- uni(dir[, 1], dir[, 2])
  eps <- 0.02 * min(v$distancia_m)
  prueba <- sf::st_as_sf(data.frame(x = v$este + dir[, 1] * eps, y = v$norte + dir[, 2] * eps),
                         coords = c("x", "y"), crs = epsg)
  adentro <- lengths(sf::st_intersects(prueba, pol)) > 0
  dir[adentro, ] <- -dir[adentro, ]
  cm <- escala / 100  # metros del terreno en 1 cm de la hoja
  v$lx <- v$este + dir[, 1] * 0.75 * cm
  v$ly <- v$norte + dir[, 2] * 0.75 * cm
  # con muchos vertices se rotula uno de cada k (todos van en el dibujo)
  k_v <- max(1, ceiling(n / 40))
  rot <- v[seq(1, n, by = k_v), ]
  # la medida va sobre el lado; en lados de menos de 2 cm en la hoja no cabe y
  # se lee en el cuadro de coordenadas
  lados <- data.frame(x = (v$este + v$este[sig]) / 2, y = (v$norte + v$norte[sig]) / 2,
                      txt = sprintf("%.2f m", v$distancia_m))[v$distancia_m / cm >= 2, ]

  # el indice como imagen: sus colores y, de la foto, solo la textura (surcos, arboles).
  # El indice del dron ya tiene su propio detalle
  textura <- if (!is.null(ind) && is.null(ind$dron) && acabado == "nitido" && fondo != "topografico")
    tryCatch(saywa_textura_foto(capa_fondo, pol), error = function(e) NULL)
  if (!is.null(textura)) fuentes <- c(fuentes, paste0("Relieve del dibujo: textura de la foto, sin efecto en el ", ind$info$sigla))
  # sobre rojos y verdes, el borde del terreno va en negro
  borde <- if (identical(ind$tipo, "continuo")) "#111111" else style$accent
  cortes <- saywa_cortes_utm(marco, mapa_w, mapa_h)
  mapa <- ggplot2::ggplot() +
    capa_base +
    capa_fondo +
    # con un indice, lo de afuera se aclara: el terreno es lo que se lee
    {if (!is.null(ind) && !is.null(capa_fondo))
      ggplot2::geom_sf(data = suppressWarnings(sf::st_difference(ext, sf::st_geometry(pol))), fill = "white", alpha = 0.12, color = NA)} +
    {if (identical(ind$tipo, "continuo")) list(
      saywa_indice_capa(ind$r, pol, saywa_color_indice(ind), textura, suave = acabado != "pixel"),
      if (length(ind$cortes) && acabado != "pixel" && is.null(ind$dron)) ggplot2::geom_contour(data = ind$df, ggplot2::aes(.data$x, .data$y, z = .data$v), breaks = ind$cortes, colour = "grey10", linewidth = 0.35))
    else if (!is.null(ind)) saywa_indice_capa(ind$r, pol, saywa_color_indice(ind), textura, suave = acabado != "pixel")} +
    saywa_cuadricula(marco, mapa_w, mapa_h) +
    ggplot2::geom_sf(data = pol, fill = NA, color = "white", linewidth = 2.2) +
    ggplot2::geom_sf(data = pol, fill = NA, color = borde, linewidth = 1) +
    do.call(ggplot2::geom_label, c(list(data = lados, mapping = ggplot2::aes(x = .data$x, y = .data$y,
                                                                             label = .data$txt),
                                        size = 2.4, family = font_family, fill = "white", alpha = 0.85),
                                   saywa_borde_etiqueta(0))) +
    ggplot2::geom_point(data = v, ggplot2::aes(x = .data$este, y = .data$norte),
                        shape = 21, size = 2.6, fill = borde, color = "white",
                        stroke = 0.8) +
    do.call(ggplot2::geom_label, c(list(data = rot, mapping = ggplot2::aes(x = .data$lx, y = .data$ly,
                                                                           label = .data$vertice),
                                        size = 2.8, family = font_family, fontface = "bold", fill = "white"),
                                   saywa_borde_etiqueta(0.25))) +
    saywa_scalebar(ext, font_family) +
    saywa_north(ext, font_family, style$norte) +
    saywa_marco_diseno(marco, cm, style$marco, cortes$gx, cortes$gy, accent = style$accent) +
    ggplot2::labs(title = title,
                  subtitle = paste0("Escala 1:", saywa_format_scale(escala),
                                    " (hoja A3)  \u00b7  WGS 84 / UTM zona ", zona),
                  x = NULL, y = NULL) +
    ggplot2::theme_bw(base_size = 10, base_family = font_family) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 12),
                   plot.subtitle = ggplot2::element_text(size = 8.5, color = "grey30")) +
    saywa_marco_utm(epsg, marco, mapa_w, mapa_h)

  # paneles de la derecha
  hoja <- as.Date(date, format = "%d/%m/%Y")
  if (is.na(hoja)) hoja <- Sys.Date()
  saywa_progress(0.8, "Armando el cuadro de coordenadas")
  fmt <- function(x, d = 2) format(round(x, d), nsmall = d, big.mark = " ", trim = TRUE,
                                scientific = FALSE)
  hay <- function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(trimws(x))
  filas <- c(
    if (hay(propietario)) c("Propietario" = trimws(propietario)),
    if (hay(lugar)) c("Ubicaci\u00f3n" = trimws(lugar)),
    "Centroide" = sprintf("%s mE ; %s mN", fmt(cen[1], 0), fmt(cen[2], 0)),
    "Referencia espacial" = paste("WGS 84 UTM Zona", zona),
    "\u00c1rea total" = sprintf("%s ha  (%s m\u00b2)", fmt(p$area_ha, 4), fmt(p$area_m2)),
    "Per\u00edmetro" = sprintf("%s m", fmt(p$perimetro_m)),
    "V\u00e9rtices" = as.character(nrow(v)),
    if (hay(medicion)) c("Medici\u00f3n" = trimws(medicion)))
  if (!is.null(ind$dron)) filas <- c(filas,
    "\u00cdndice" = paste0(ind$info$sigla, " \u00b7 dron, c\u00e1mara ", ind$dron$camara),
    "Colores" = if (identical(ind$tipo, "continuo")) "del m\u00e1s bajo al m\u00e1s alto del terreno" else if (identical(ind$tipo, "terreno")) "del terreno (5 grupos iguales)" else "clases fijas",
    if (ind$dron$cubre < 1) c("Parte con vuelo" = sprintf("%.2f ha (%.0f %%)", ind$dron$ha, 100 * ind$dron$cubre)),
    "Suelo cubierto por plantas" = sprintf("%.0f %%", ind$dron$cobertura),
    "Promedio en el terreno" = sprintf("%.2f", ind$media))
  else if (!is.null(ind)) filas <- c(filas,
    "\u00cdndice" = paste0(ind$info$sigla, " \u00b7 Sentinel-2 (", ind$info$res, ")"),
    "Escena" = sprintf("%s (%s) \u00b7 nubes %s %%%s",
                       format(ind$fecha, "%d/%m/%Y"),
                       {n_d <- max(0L, as.integer(hoja - as.Date(ind$fecha)))
                       if (n_d == 0) "hoy" else if (n_d == 1) "hace 1 d\u00eda" else paste("hace", n_d, "d\u00edas")},
                       round(100 * if (isTRUE(is.finite(ind$nubes_terreno))) ind$nubes_terreno else ind$nubes),
                       if (isTRUE(is.finite(ind$nubes_terreno))) " en el terreno" else " en toda la escena"),
    "Colores" = if (identical(ind$tipo, "continuo")) "del m\u00e1s bajo al m\u00e1s alto del terreno" else if (identical(ind$tipo, "terreno")) "del terreno (5 grupos iguales)" else
      if (identical(ind$nivel, "L1C")) "clases fijas (sin correcci\u00f3n atmosf\u00e9rica)" else "clases fijas (comparables entre fechas)",
    "Promedio en el terreno" = sprintf("%.2f", ind$media),
    if (isTRUE(ind$cubre < 1)) c("Parte con imagen" = sprintf("%.2f ha (%.0f %%)", ind$ha, 100 * ind$cubre)),
    # pocos pixeles: el promedio vale, el borde de las zonas no
    if (ind$pixeles < 100) c("Detalle del \u00edndice" = sprintf("%s: zonas orientativas",
      if (ind$pixeles < 1.5) "1 p\u00edxel" else paste(round(ind$pixeles), "p\u00edxeles"))))
  info_p <- saywa_panel_tabla("Informaci\u00f3n del terreno", names(filas), unname(filas),
                              font_family)
  ley_p <- saywa_plano_leyenda(ind, borde, font_family, p$area_ha)
  cuadro <- saywa_cuadro_vertices(p, font_family, style$accent)
  ubic <- saywa_plano_ubicacion(pol, font_family, style$accent)

  # cajetin (el mismo de la lamina de ubicacion)
  caj <- saywa_cajetin(
    font_family = font_family, accent = style$accent,
    aspect = (0.31 * 42) / (0.24 * 29.7),
    institution = institution, title = title, project = project,
    author = author, advisor = advisor,
    place = sprintf("%s ha \u00b7 %s m de per\u00edmetro", fmt(p$area_ha, 4),
                    fmt(p$perimetro_m)),
    scale = paste0("1:", saywa_format_scale(escala)), date = date, sheet = sheet,
    zone = zona, roles = roles)

  saywa_progress(0.9, "Armando la l\u00e1mina")
  pie <- paste(c(fuentes, "Medidas: SAYWA (elipsoide WGS 84)"), collapse = "  \u00b7  ")
  hoja <- cowplot::ggdraw() +
    cowplot::draw_grob(saywa_panel_fijo(saywa_suelta(mapa), mapa_w, mapa_h),
                       x = 0.005, y = 0.03, width = 0.67, height = 0.957) +
    # ubicacion en el pais: recuadro chico en la esquina del mapa
    cowplot::draw_plot(ubic, x = 0.555, y = 0.085, width = 0.095, height = 0.17) +
    cowplot::draw_plot(info_p, x = 0.68, y = 0.775, width = 0.31, height = 0.205) +
    cowplot::draw_plot(ley_p, x = 0.68, y = 0.505, width = 0.31, height = 0.26) +
    cowplot::draw_plot(cuadro, x = 0.68, y = 0.27, width = 0.31, height = 0.225) +
    cowplot::draw_plot(caj, x = 0.68, y = 0.02, width = 0.31, height = 0.24) +
    cowplot::draw_label(pie, x = 0.02, y = 0.02, hjust = 0, size = 6.5,
                        fontfamily = font_family, color = "grey35") +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white",
                                                           color = "black",
                                                           linewidth = 1))
  attr(hoja, "saywa_letra") <- font_family
  try(ggplot2::set_last_plot(NULL), silent = TRUE)
  saywa_suelta(hoja)
}

# indice de Sentinel-2 recortado al terreno: clases, area y % de cada clase
saywa_plano_indice <- function(pol, indice, nubes, margen, suave = TRUE, area_ha = NA,
                               clases = "fijas", despejado = FALSE, fecha = NULL, hecho = NULL) {
  # ya calculado en la app para este mismo terreno: ni otra descarga ni otro valor
  if (!is.null(hecho$pix) && !isTRUE(suave)) hecho$ndvi <- hecho$pix
  x <- if (!is.null(hecho)) hecho else saywa_ndvi(sf::st_sf(geometry = pol), radio = margen, nubes = nubes,
                  indice = indice, despejado = despejado, fecha = fecha)
  info <- saywa_index_info(indice)
  cl <- info$clases
  r <- if (inherits(x$ndvi, "PackedSpatRaster")) terra::unwrap(x$ndvi) else x$ndvi
  if (!isTRUE(sf::st_crs(terra::crs(r)) == sf::st_crs(pol)))
    r <- terra::project(r, sf::st_crs(pol)$wkt, method = "bilinear")
  names(r) <- "v"
  # bilineal primero y clases despues: bordes de clase suaves, como en ArcGIS;
  # celdas de ~1 m para que el recorte siga el borde del terreno
  f <- max(1, round(terra::res(r)[1]))
  # en terrenos chicos, celdas de medio metro: en la hoja no se notan los escalones
  if (f > 1 && isTRUE(is.finite(area_ha)) && area_ha < 8) f <- 2 * f
  if (f > 1) r <- if (isTRUE(suave)) saywa_afina(r, f) else terra::disagg(r, fact = f, method = "near")
  r <- terra::mask(r, terra::vect(sf::st_sf(geometry = pol)))
  df <- terra::as.data.frame(r, xy = TRUE, na.rm = TRUE)
  if (!nrow(df)) stop("el terreno es m\u00e1s chico que un p\u00edxel de Sentinel-2")
  # igual que con el dron: las hectareas son las que la imagen tiene
  total <- terra::global(terra::mask(terra::init(r, 1), terra::vect(sf::st_sf(geometry = pol))), "notNA")[1, 1]
  cubre <- min(1, nrow(df) / total)
  if (cubre > 0.98) cubre <- 1 else {
    warning(sprintf("La imagen del sat\u00e9lite cubre solo el %.0f %% del terreno. Las hect\u00e1reas y el promedio son de esa parte.", 100 * cubre), call. = FALSE)
    if (is.finite(area_ha)) area_ha <- area_ha * cubre
  }
  k <- saywa_plano_clases(df, cl, clases, prod(terra::res(r)), area_ha)
  ko <- if (identical(clases, "continuo")) saywa_plano_continuo(df, info$id, cl, area_ha, prod(terra::res(r)))
  list(cubre = cubre, ha = area_ha, df = k$df, r = r, tabla = k$tabla, info = info, fecha = x$fecha, nubes = x$nubes, nubes_terreno = x$nubes_terreno,
       escena = x$escena, color_s2 = x$color, nivel = x$nivel, media = mean(df$v), tipo = clases,
       rampa = ko$rampa, limites = ko$limites, mediana = ko$mediana, cortes = ko$cortes, zonas = ko$zonas,
       pixeles = as.numeric(sf::st_area(pol)) / as.numeric(sub(" m$", "", info$res))^2)
}

# caja con titulo y filas "etiqueta: valor", como "Informacion de la U.P."
saywa_panel_tabla <- function(titulo, etiquetas, valores, font_family = "sans") {
  n <- length(etiquetas)
  y <- 0.80 - (seq_len(n) - 0.5) * (0.76 / n)
  tam <- max(2.4, min(3, 27 / n))
  ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0.84, ymax = 1,
                      fill = "grey88", color = NA) +
    ggplot2::annotate("text", x = 0.5, y = 0.92, label = titulo, fontface = "bold",
                      size = 3.4, family = font_family) +
    ggplot2::annotate("segment", x = 0, xend = 1, y = 0.84, yend = 0.84, linewidth = 0.4) +
    ggplot2::annotate("text", x = 0.03, y = y, label = etiquetas, hjust = 0,
                      size = tam, family = font_family) +
    ggplot2::annotate("text", x = 0.97, y = y, label = valores, hjust = 1,
                      size = tam, family = font_family, fontface = "bold") +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(panel.border = ggplot2::element_rect(fill = NA, color = "black",
                                                        linewidth = 0.5))
}

# leyenda: limite y vertices; con indice, cada clase con sus hectareas y su %
saywa_plano_leyenda <- function(ind, accent, font_family = "sans", area_ha = NA) {
  g <- ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0.88, ymax = 1,
                      fill = "grey88", color = NA) +
    ggplot2::annotate("text", x = 0.5, y = 0.94, label = "Leyenda", fontface = "bold",
                      size = 3.4, family = font_family) +
    ggplot2::annotate("segment", x = 0, xend = 1, y = 0.88, yend = 0.88, linewidth = 0.4) +
    # limite del terreno y vertice
    ggplot2::annotate("rect", xmin = 0.04, xmax = 0.12, ymin = 0.76, ymax = 0.82,
                      fill = NA, color = accent, linewidth = 0.9) +
    ggplot2::annotate("text", x = 0.15, y = 0.79, label = "L\u00edmite del terreno",
                      hjust = 0, size = 2.9, family = font_family) +
    ggplot2::annotate("point", x = 0.58, y = 0.79, shape = 21, size = 2.6,
                      fill = accent, color = "white", stroke = 0.8) +
    ggplot2::annotate("text", x = 0.62, y = 0.79, label = "V\u00e9rtice",
                      hjust = 0, size = 2.9, family = font_family)
  if (is.null(ind)) {
    return(g +
      ggplot2::annotate("text", x = 0.04, y = 0.62, hjust = 0, vjust = 1, size = 2.7,
                        family = font_family, color = "grey30", lineheight = 1.1,
                        label = paste0("Para ver el vigor del cultivo en el terreno, elige\n",
                                       "un \u00edndice (NDVI, NDRE, NDMI...) en Fondo.")) +
      ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
      ggplot2::theme_void() +
      ggplot2::theme(panel.border = ggplot2::element_rect(fill = NA, color = "black",
                                                          linewidth = 0.5)))
  }
  if (identical(ind$tipo, "continuo")) return(saywa_plano_leyenda_continua(g, ind, font_family))
  t <- ind$tabla
  n <- nrow(t)
  y <- 0.62 - (seq_len(n) - 1) * (0.52 / n)
  fmt <- function(x, d) format(round(x, d), nsmall = d, decimal.mark = ".", trim = TRUE)
  g +
    ggplot2::annotate("text", x = 0.04, y = 0.70, hjust = 0, size = 2.9,
                      family = font_family, fontface = "bold",
                      label = paste("Clases de", ind$info$sigla)) +
    ggplot2::annotate("text", x = c(0.70, 0.88), y = 0.70, hjust = 1, size = 2.6,
                      family = font_family, fontface = "bold", label = c("ha", "%")) +
    ggplot2::annotate("rect", xmin = 0.04, xmax = 0.12, ymin = y - 0.03, ymax = y + 0.03,
                      fill = t$color, color = "grey30", linewidth = 0.2) +
    ggplot2::annotate("text", x = 0.15, y = y, hjust = 0, size = 2.6, family = font_family,
                      label = sprintf("%s (%s a %s)", t$clase, fmt(t$desde, 2), fmt(t$hasta, 2))) +
    ggplot2::annotate("text", x = 0.70, y = y, hjust = 1, size = 2.6, family = font_family,
                      label = fmt(t$ha, 3)) +
    ggplot2::annotate("text", x = 0.88, y = y, hjust = 1, size = 2.6, family = font_family,
                      label = fmt(t$pct, 1)) +
    ggplot2::annotate("segment", x = 0.04, xend = 0.96, y = 0.075, yend = 0.075,
                      linewidth = 0.3) +
    ggplot2::annotate("text", x = 0.15, y = 0.04, hjust = 0, size = 2.7,
                      family = font_family, fontface = "bold", label = "Total") +
    ggplot2::annotate("text", x = 0.70, y = 0.04, hjust = 1, size = 2.7,
                      family = font_family, fontface = "bold", label = fmt(sum(t$ha), 3)) +
    ggplot2::annotate("text", x = 0.88, y = 0.04, hjust = 1, size = 2.7,
                      family = font_family, fontface = "bold", label = "100.0") +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(panel.border = ggplot2::element_rect(fill = NA, color = "black",
                                                        linewidth = 0.5))
}

# cuadro de coordenadas como en un plano perimetrico
saywa_cuadro_vertices <- function(p, font_family = "sans", accent = "#C62828") {
  v <- p$vertices
  total <- nrow(v)
  # hasta 24 filas se leen; de ahi en adelante se avisa cuantos faltan
  if (total > 24) v <- v[1:23, ]
  n <- nrow(v)
  filas <- n + 1 + (total > 24)
  y <- 0.80 - (seq_len(filas) - 0.5) * (0.76 / filas)
  cols <- c(0.03, 0.17, 0.38, 0.58, 0.80)
  cab <- c("V\u00e9rtice", "Lado", "Dist. (m)", "Este (m)", "Norte (m)")
  tam <- max(1.8, min(2.7, 30 / filas))
  fmt <- function(x) format(round(x, 2), nsmall = 2, big.mark = " ", trim = TRUE,
                                scientific = FALSE)
  datos <- cbind(v$vertice, v$lado, fmt(v$distancia_m), fmt(v$este), fmt(v$norte))
  g <- ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0.86, ymax = 1,
                      fill = "grey88", color = NA) +
    ggplot2::annotate("text", x = 0.5, y = 0.93, label = "Cuadro de coordenadas (UTM)",
                      fontface = "bold", size = 3.4, family = font_family) +
    ggplot2::annotate("segment", x = 0, xend = 1, y = 0.86, yend = 0.86, linewidth = 0.4) +
    ggplot2::annotate("text", x = cols, y = y[1], label = cab, hjust = 0,
                      fontface = "bold", size = tam, family = font_family) +
    ggplot2::annotate("segment", x = 0.02, xend = 0.98, y = y[1] - 0.5 * (0.76 / filas),
                      yend = y[1] - 0.5 * (0.76 / filas), linewidth = 0.3)
  for (j in seq_along(cols))
    g <- g + ggplot2::annotate("text", x = cols[j], y = y[1 + seq_len(n)], label = datos[, j],
                               hjust = 0, size = tam, family = font_family)
  if (total > 24)
    g <- g + ggplot2::annotate("text", x = cols[1], y = y[filas], hjust = 0, size = tam,
                               family = font_family, fontface = "italic",
                               label = sprintf("... y %d v\u00e9rtices m\u00e1s (%d en total)",
                                               total - n, total))
  g +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(panel.border = ggplot2::element_rect(fill = NA, color = "black",
                                                        linewidth = 0.5))
}

# el pais donde esta el terreno, con un punto (mapa del mundo incluido en saywa)
saywa_plano_ubicacion <- function(pol, font_family = "sans", accent = "#C62828") {
  pt <- suppressWarnings(sf::st_transform(sf::st_centroid(pol), 4326))
  w <- saywa_countries()
  vacio <- ggplot2::ggplot() + ggplot2::theme_void()
  if (is.null(w)) return(vacio)
  w <- sf::st_make_valid(w)
  dentro <- suppressMessages(lengths(sf::st_intersects(w, pt)) > 0)
  if (!any(dentro)) return(vacio)
  pais <- saywa_pais_cerca(w[which(dentro)[1], ], pt)
  nombre <- if ("nombre" %in% names(pais) && !is.na(pais$nombre)) pais$nombre else pais$admin
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = pais, fill = "#F4F1E8", color = "grey35", linewidth = 0.3) +
    ggplot2::geom_sf(data = pt, shape = 21, size = 2.4, fill = accent, color = "white",
                     stroke = 0.7) +
    ggplot2::labs(title = nombre) +
    ggplot2::theme_void(base_family = font_family) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 7,
                                                      hjust = 0.5),
                   plot.background = ggplot2::element_rect(fill = "white", color = "black",
                                                           linewidth = 0.4),
                   plot.margin = ggplot2::margin(3, 3, 3, 3))
}

# la parte del pais donde esta el terreno, sin los territorios lejanos: con Alaska,
# Hawai o las Canarias el pais salia diminuto
saywa_pais_cerca <- function(pais, pt, grados = 5) {
  s2 <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2)))
  tryCatch(suppressWarnings(suppressMessages({
    g <- sf::st_cast(sf::st_cast(sf::st_geometry(pais), "MULTIPOLYGON"), "POLYGON")
    crs <- sf::st_crs(g); g <- sf::st_set_crs(g, NA)
    k <- which.min(sf::st_distance(g, sf::st_set_crs(sf::st_geometry(pt), NA))[, 1])
    # islands one near the other are followed from the piece of the field
    dentro <- seq_along(g) == k
    repeat {
      mas <- !dentro & as.numeric(sf::st_distance(g, sf::st_union(g[dentro]))) <= grados
      if (!any(mas)) break
      dentro <- dentro | mas
    }
    sf::st_geometry(pais) <- sf::st_set_crs(sf::st_sfc(sf::st_combine(g[dentro])[[1]]), crs)
    pais
  })), error = function(e) pais)
}

# ortomosaico del dron (GeoTIFF RGB) recortado al marco, como capa de fondo
saywa_orto_layer <- function(path, ext) {
  if (!requireNamespace("terra", quietly = TRUE)) return(NULL)
  tryCatch({
    r <- terra::rast(path)
    if (terra::nlyr(r) < 3) return(NULL)
    # el rojo, verde y azul por su nombre (una multiespectral los trae en otro orden)
    b <- tryCatch(saywa_dron_bandas(path)$capas$banda, error = function(e) NULL)
    k <- match(c("rojo", "verde", "azul"), b)
    # una multiespectral sin azul no es una foto: pintada como tal sale morada y negra
    if (anyNA(k) && any(c("borde_rojo", "nir") %in% b)) {
      warning("El archivo del dron no tiene la banda azul: sirve para el \u00edndice, no como foto. El fondo es el sat\u00e9lite.", call. = FALSE)
      return(NULL)
    }
    if (anyNA(k)) k <- 1:3
    masc <- if (terra::nlyr(r) == 4 && identical(b[4], "otra")) 4
    r <- r[[c(k, masc)]]
    # se recorta primero (en su sistema) para no proyectar todo el vuelo
    e_r <- sf::st_bbox(sf::st_transform(ext, terra::crs(r)))
    r <- terra::crop(r, terra::ext(e_r[["xmin"]], e_r[["xmax"]], e_r[["ymin"]], e_r[["ymax"]]))
    # a lo mas 3000 pixeles de ancho: suficiente para una A3 y liviano en memoria
    f <- ceiling(max(dim(r)[1:2]) / 3000)
    # el borde sin foto del vuelo (mascara, o todo en cero) va transparente, no negro
    nada <- terra::app(r[[1:3]], sum) == 0
    if (!is.null(masc)) nada <- nada | r[[4]] == 0
    r <- terra::mask(r[[1:3]], nada, maskvalues = 1)
    if (f > 1) r <- terra::aggregate(r, f, fun = "mean", na.rm = TRUE)
    r <- terra::project(r, sf::st_crs(ext)$wkt, method = "bilinear")
    bb <- sf::st_bbox(ext)
    r <- terra::crop(r, terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]]))
    # 16 bits u otros rangos: se llevan a 0-255
    mx <- max(terra::global(r, "max", na.rm = TRUE)[, 1], na.rm = TRUE)
    if (is.finite(mx) && (mx > 255 || mx <= 2)) r <- terra::clamp(r / mx * 255, 0, 255)
    saywa_raster_layer(r, vacio = "transparente")
  }, error = function(e) NULL)
}


# Sentinel-2 en color real de una escena dada (la misma del indice), como fondo
saywa_s2_color <- function(ext, escena, archivos = NULL) {
  if (is.null(escena) || !requireNamespace("curl", quietly = TRUE)) return(NULL)
  bb <- sf::st_bbox(ext)
  epsg <- sf::st_crs(ext)$epsg
  if (length(archivos)) {
    # la foto en color de la misma escena corregida
    r <- tryCatch({
      gdal <- saywa_gdal_web(); on.exit(gdal(), add = TRUE)
      paso <- max(2.5, max(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]]) / 2000)
      g <- terra::rast(xmin = bb[["xmin"]], xmax = bb[["xmax"]], ymin = bb[["ymin"]], ymax = bb[["ymax"]],
                       resolution = paso, crs = paste0("EPSG:", epsg))
      x <- NULL
      for (a in archivos) {
        v <- saywa_s2_leer(a, g, "bilinear")
        if (is.null(v) || terra::nlyr(v) < 3) next
        v <- terra::mask(v[[1:3]], sum(v[[1:3]]) == 0, maskvalues = 1)
        x <- if (is.null(x)) v else terra::cover(x, v)
      }
      if (is.null(x)) stop("sin foto")
      # brillo: del 2 al 98 % de los valores, igual para los tres colores
      q <- stats::quantile(terra::values(x), c(0.02, 0.98), na.rm = TRUE, names = FALSE)
      if (diff(q) > 0) x <- terra::clamp((x - q[1]) / diff(q) * 255, 0, 255)
      x
    }, error = function(e) NULL)
    if (is.null(r)) {
      warning("No se pudo descargar la foto de Sentinel-2 del mismo d\u00eda; se usa la de Esri.", call. = FALSE)
      return(NULL)
    }
    return(saywa_raster_layer(r))
  }
  dx <- bb[["xmax"]] - bb[["xmin"]]; dy <- bb[["ymax"]] - bb[["ymin"]]
  # pixeles de 10 m, pedidos a 2.5 m para que el remuestreo los suavice
  w <- max(50, min(2000, round(dx / 2.5))); h <- max(50, min(2000, round(dy / 2.5)))
  enc <- function(x) utils::URLencode(x, reserved = TRUE)
  url <- paste0(
    "https://sentinel.arcgis.com/arcgis/rest/services/Sentinel2/ImageServer/exportImage?",
    "bbox=", paste(round(c(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]]), 1), collapse = ","),
    "&bboxSR=", epsg, "&imageSR=", epsg, "&size=", w, ",", h,
    "&format=png&interpolation=RSP_BilinearInterpolation",
    "&mosaicRule=", enc(paste0('{"mosaicMethod":"esriMosaicLockRaster","lockRasterIds":[', escena, ']}')),
    "&renderingRule=", enc('{"rasterFunction":"Natural Color with DRA"}'), "&f=image")
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file), add = TRUE)
  r <- tryCatch({
    curl::curl_download(url, file, quiet = TRUE, handle = curl::new_handle(
      timeout = 90, connecttimeout = 15,
      useragent = "saywa R package (github.com/bryanchavez03/saywa)"))
    x <- terra::rast(file)
    if (terra::nlyr(x) < 3) stop("no es una imagen RGB")
    x <- x[[1:3]]
    terra::ext(x) <- terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]])
    terra::crs(x) <- paste0("EPSG:", epsg)
    x
  }, error = function(e) NULL)
  if (is.null(r)) {
    warning("No se pudo descargar la foto de Sentinel-2 del mismo d\u00eda; se usa la de Esri.",
            call. = FALSE)
    return(NULL)
  }
  saywa_raster_layer(r)
}

# leyenda de la rampa: cuanto terreno hay de cada valor (histograma), la rampa con sus
# numeros y las tres zonas con sus hectareas
saywa_plano_leyenda_continua <- function(g, ind, font_family = "sans") {
  tx <- function(x, y, l, s = 2.7, h = 0, ...) ggplot2::annotate("text", x = x, y = y, label = l, hjust = h, size = s, family = font_family, ...)
  L <- ind$limites; x0 <- 0.05; x1 <- 0.95
  px <- function(v) x0 + (pmin(pmax(v, L[1]), L[2]) - L[1]) / diff(L) * (x1 - x0)
  nb <- 36; b <- seq(L[1], L[2], length.out = nb + 1)
  # lo que queda fuera de la rampa (2 % por lado) no se amontona en las puntas
  k <- findInterval(ind$df$v, b, rightmost.closed = TRUE); n <- tabulate(k[k >= 1 & k <= nb], nb)
  col <- grDevices::colorRampPalette(ind$rampa)(nb)
  y0 <- 0.455; al <- 0.165 * n / max(n)
  marcas <- pretty(L, 5); marcas <- marcas[marcas >= L[1] & marcas <= L[2]]
  # las de los extremos quedan escritas; una marca pegada a ellas las taparia
  marcas <- marcas[marcas - L[1] > 0.19 * diff(L) & L[2] - marcas > 0.19 * diff(L)]
  z <- ind$zonas; yz <- c(0.215, 0.140, 0.065)
  g +
    tx(x0, 0.69, paste0(ind$info$sigla, " dentro del terreno"), 3.1, fontface = "bold") +
    tx(x1, 0.69, sprintf("mediana %.2f", ind$mediana), 2.7, 1) +
    ggplot2::annotate("rect", xmin = px(b[-(nb + 1)]), xmax = px(b[-1]), ymin = y0, ymax = y0 + al, fill = col, color = "white", linewidth = 0.15) +
    ggplot2::annotation_raster(matrix(grDevices::colorRampPalette(ind$rampa)(200), nrow = 1), xmin = x0, xmax = x1, ymin = 0.375, ymax = 0.44, interpolate = TRUE) +
    ggplot2::annotate("rect", xmin = x0, xmax = x1, ymin = 0.375, ymax = 0.44, fill = NA, color = "grey25", linewidth = 0.3) +
    (if (length(marcas)) ggplot2::annotate("segment", x = px(marcas), xend = px(marcas), y = 0.375, yend = 0.360, linewidth = 0.3)) +
    (if (length(marcas)) tx(px(marcas), 0.330, sprintf("%.2f", marcas), 2.5, 0.5, color = "grey25")) +
    tx(x0, 0.330, sprintf("Bajo %.2f", L[1]), 2.7, 0, fontface = "bold") + tx(x1, 0.330, sprintf("Alto %.2f", L[2]), 2.7, 1, fontface = "bold") +
    ggplot2::annotate("segment", x = 0.03, xend = 0.97, y = 0.275, yend = 0.275, color = "grey70", linewidth = 0.3) +
    (if (length(ind$cortes)) list(
      ggplot2::annotate("rect", xmin = x0, xmax = x0 + 0.05, ymin = yz - 0.022, ymax = yz + 0.022, fill = grDevices::colorRampPalette(ind$rampa)(100)[c(12, 50, 88)], color = "grey10", linewidth = 0.3),
      tx(x0 + 0.075, yz, sprintf(c("Zona baja (menos de %.2f)", "Zona media (entre las l\u00edneas finas)", "Zona alta (m\u00e1s de %.2f)"), c(ind$cortes[1], 0, ind$cortes[2])), 2.7),
      tx(0.76, yz, sprintf("%.2f ha", z$ha), 2.7, 1), tx(x1, yz, sprintf("%.0f %%", z$pct), 2.7, 1, fontface = "bold"))
     else tx(x0, 0.14, paste0("Terreno parejo: casi todo est\u00e1 a menos de 0.05\nde la mediana. No hace falta manejarlo por zonas."), 2.7, lineheight = 1)) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(panel.border = ggplot2::element_rect(fill = NA, color = "black", linewidth = 0.5))
}

# rampa del terreno: del 2 al 98 % de sus valores y nunca menos de 0.10, para que el
# ruido de un terreno parejo no parezca una diferencia. Las zonas son las de la app
saywa_plano_continuo <- function(df, id, cl, area_ha, celda, paso = 0.05) {
  q <- stats::quantile(df$v, c(0.02, 0.98), names = FALSE); me <- stats::median(df$v)
  # con dron se ven plantas y suelo por separado: 0.05 dejaria la zona media vacia
  if (is.null(paso)) paso <- max(0.05, round(diff(q) / 6, 2))
  if (diff(q) < 0.1) q <- mean(q) + c(-0.05, 0.05)
  k <- c(sum(df$v < me - paso), 0, sum(df$v > me + paso)); k[2] <- nrow(df) - k[1] - k[3]
  pct <- 100 * k / nrow(df); hay <- (pct[1] + pct[3]) >= 1
  list(rampa = saywa_rampa_lote(id, cl), limites = q, mediana = me, cortes = if (hay) me + c(-paso, paso),
       zonas = data.frame(pct = pct, ha = if (is.finite(area_ha)) pct / 100 * area_ha else k * celda / 1e4))
}

# clase de cada celda, con las hectareas y el % de cada clase
saywa_plano_clases <- function(df, cl, clases, celda, area_ha) {
  if (identical(clases, "terreno")) {
    # cinco grupos con la misma cantidad de terreno, del valor mas bajo al mas alto:
    # muestra las zonas del terreno aunque todo caiga en una sola clase fija
    q <- unique(stats::quantile(df$v, seq(0, 1, 0.2), names = FALSE))
    if (length(q) < 3) q <- range(df$v) + c(-1e-6, 1e-6)
    nq <- length(q) - 1
    nom <- c("Muy bajo", "Bajo", "Medio", "Alto", "Muy alto")
    nom <- if (nq == 5) nom else paste("Grupo", seq_len(nq))
    cl <- data.frame(clase = paste(nom, "del terreno"), desde = q[-length(q)], hasta = q[-1],
                     color = grDevices::colorRampPalette(
                       c("#d7191c", "#fdae61", "#ffffbf", "#a6d96a", "#1a9641"))(nq))
  }
  k <- pmin(pmax(findInterval(df$v, cl$desde), 1L), nrow(cl))
  df$clase <- factor(cl$clase[k], levels = cl$clase)
  n <- as.numeric(table(df$clase))
  tabla <- data.frame(clase = cl$clase, color = cl$color, desde = cl$desde,
                      hasta = cl$hasta, pct = 100 * n / sum(n))
  # hectareas de cada clase sobre el area exacta del terreno (no por celdas)
  tabla$ha <- if (is.finite(area_ha)) tabla$pct / 100 * area_ha else n * celda / 1e4
  list(df = df, tabla = tabla)
}

# indice de la foto del dron recortado al terreno
saywa_plano_indice_dron <- function(pol, d, area_ha = NA, clases = "fijas") {
  bb <- sf::st_bbox(pol)
  # celda para que el terreno tenga a lo mas ~1800 celdas de lado: basta en una A3
  res <- max(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]]) / 1800
  x <- saywa_dron_indice(sf::st_sf(geometry = pol), d$archivos, d$indice, res = res, umbral = d$umbral)
  r <- c(x$indice, x$plantas)
  if (!isTRUE(sf::st_crs(terra::crs(r)) == sf::st_crs(pol)))
    r <- terra::project(r, sf::st_crs(pol)$wkt, method = "near")
  r <- terra::mask(r, terra::vect(sf::st_sf(geometry = pol)))
  df <- terra::as.data.frame(r, xy = TRUE, na.rm = TRUE)
  names(df) <- c("x", "y", "v", "pl")
  if (!nrow(df)) stop("la foto no cubre el terreno")
  # las hectareas son las que el vuelo vio: lo que falta no se reparte entre las zonas
  cubre <- min(1, nrow(df) * prod(terra::res(r)) / as.numeric(sf::st_area(pol)))
  if (cubre > 0.99) cubre <- 1 else {
    warning(sprintf("El vuelo cubre solo el %.0f %% del terreno. Las hect\u00e1reas y el promedio son de esa parte.", 100 * cubre), call. = FALSE)
    if (is.finite(area_ha)) area_ha <- area_ha * cubre
  }
  # los indices de camara RGB no tienen clases fijas publicadas: van las del terreno
  cl <- saywa_indices()[[x$info$id]]$clases
  if (is.null(cl) && identical(clases, "fijas")) clases <- "terreno"
  ko <- if (identical(clases, "continuo")) saywa_plano_continuo(df, x$info$id, cl, area_ha, prod(terra::res(r)), NULL)
  k <- saywa_plano_clases(df, cl, if (is.null(cl)) "terreno" else clases, prod(terra::res(r)), area_ha)
  list(df = k$df, r = r[[1]], tabla = k$tabla, info = list(sigla = x$info$sigla, res = ""), media = mean(df$v), tipo = clases,
       rampa = ko$rampa, limites = ko$limites, mediana = ko$mediana, cortes = ko$cortes, zonas = ko$zonas,
       dron = list(cubre = cubre, ha = area_ha, camara = if (x$camara == "rgb") "RGB" else x$camara, cobertura = 100 * mean(df$pl == 1), fuente = x$info$fuente))
}
