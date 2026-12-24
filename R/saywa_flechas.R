# Arrows between the maps of the sheet ----------------------------------------------
#
# An arrow looks for its own way: from any side of a map to any side of the next, with
# the curve that touches no other map, no title and no axis label. All in centimetres.

saywa_flecha_tipos <- c("curva", "recta", "angulo", "fina", "ninguna")

# what a panel occupies: the map with its axis labels, and apart its title, that can be
# wider than the map. `img` is the map (sheet fractions), `mar` the margins in cm
saywa_ocupa <- function(img, mar, titulo = NULL, sub = NULL, width = 42, height = 29.7) {
  x0 <- img[["x0"]] * width; x1 <- img[["x1"]] * width; y0 <- img[["y0"]] * height; y1 <- img[["y1"]] * height
  eje <- 0.6
  l <- min(mar[["left"]], eje); r <- min(mar[["right"]], eje); b <- min(mar[["bottom"]], eje); a <- min(mar[["top"]], eje)
  z <- rbind(c(x0 - l, x1 + r, y0 - b, y1 + a))
  n <- function(k, cm) if(is.character(k) && length(k) == 1 && !is.na(k)) max(nchar(strsplit(k, "\n")[[1]])) * cm else 0
  w <- max(n(titulo, 0.21), n(sub, 0.17))
  if(w > 0) z <- rbind(z, c(x0 - 0.1, x0 + w, y1 + a, y1 + mar[["top"]]))
  colnames(z) <- c("x0", "x1", "y0", "y1")
  z
}

saywa_bezier <- function(p0, p1, p2, n = 40) {
  t <- seq(0, 1, length.out = n)
  cbind((1 - t)^2 * p0[1] + 2 * (1 - t) * t * p1[1] + t^2 * p2[1],
        (1 - t)^2 * p0[2] + 2 * (1 - t) * t * p1[2] + t^2 * p2[2])
}

# points of an arrow from the panel `a` to the panel `b` (rows of saywa_ocupa) that
# avoid `otros`; `choca` says how much of it could not be avoided
saywa_ruta_flecha <- function(a, b, otros = NULL, tipo = "curva", gap = 0.22, cm = c(42, 29.7)) {
  caja <- function(m) c(min(m[, 1]), max(m[, 2]), min(m[, 3]), max(m[, 4]))
  todo <- rbind(a, b, otros)
  salidas <- function(m, pos) {
    z <- m[1, ]; q <- caja(m)
    do.call(rbind, lapply(pos, function(k) {
      x <- z[1] + k * (z[2] - z[1]); y <- z[3] + k * (z[4] - z[3])
      # above, clear of the title when it is there
      tapa <- if(nrow(m) > 1 && x < m[2, 2] + 0.1) q[4] else z[4]
      data.frame(x = c(z[1] - gap, z[2] + gap, x, x), y = c(y, y, z[3] - gap, tapa + gap),
                 nx = c(-1, 1, 0, 0), ny = c(0, 0, -1, 1), centro = abs(k - 0.5))
    }))
  }
  s <- salidas(a, c(0.08, 0.2, 0.35, 0.5, 0.65, 0.8, 0.92)); e <- salidas(b, seq(0.1, 0.9, by = 0.1))
  mejor <- NULL
  # how much of a line falls on something, with room for its thickness and its head
  toca <- function(p) {
    n <- nrow(p); r <- rep(0.12, n); d <- rev(cumsum(c(0, rev(sqrt(rowSums(diff(p)^2)))))); r[d < 0.75 & d > 0.25] <- 0.3
    m <- rep(FALSE, n)
    for(i in seq_len(nrow(todo))) m <- m | (p[, 1] > todo[i, 1] - r & p[, 1] < todo[i, 2] + r & p[, 2] > todo[i, 3] - r & p[, 2] < todo[i, 4] + r)
    m <- m | p[, 1] < 0.5 | p[, 1] > cm[1] - 0.5 | p[, 2] < 0.5 | p[, 2] > cm[2] - 0.5
    mean(m)
  }
  curvas <- if(tipo == "recta") 0 else c(0, 0.18, -0.18, 0.32, -0.32, 0.5, -0.5)
  for(i in seq_len(nrow(s))) for(j in seq_len(nrow(e))) {
    p0 <- c(s$x[i], s$y[i]); p2 <- c(e$x[j], e$y[j]); d <- p2 - p0; len <- sqrt(sum(d^2))
    if(len < 0.35) next
    n0 <- c(s$nx[i], s$ny[i]); n2 <- c(e$nx[j], e$ny[j])
    # it leaves outwards and arrives inwards
    if(sum(d * n0) <= 0.05 * len || sum(d * -n2) <= 0.05 * len) next
    costo0 <- len + 1.2 * s$centro[i] + 0.8 * e$centro[j] + if(len < 1.4) 3 * (1.4 - len) else 0
    if(!is.null(mejor) && costo0 > mejor$costo) next
    vias <- if(tipo == "angulo") {
      esquina <- if(n0[1] != 0) c(p2[1], p0[2]) else c(p0[1], p2[2])
      if((n0[1] != 0) == (n2[1] != 0)) {
        m <- (p0 + p2) / 2
        list(if(n0[1] != 0) rbind(p0, c(m[1], p0[2]), c(m[1], p2[2]), p2) else rbind(p0, c(p0[1], m[2]), c(p2[1], m[2]), p2))
      } else list(rbind(p0, esquina, p2))
    } else {
      nrm <- c(-d[2], d[1]) / len
      lapply(curvas, function(k) saywa_bezier(p0, (p0 + p2) / 2 + nrm * k * len, p2))
    }
    for(v in seq_along(vias)) {
      p <- vias[[v]]
      q <- if(tipo == "angulo") do.call(rbind, lapply(seq_len(nrow(p) - 1), function(k) cbind(seq(p[k, 1], p[k + 1, 1], length.out = 15), seq(p[k, 2], p[k + 1, 2], length.out = 15)))) else p
      # a gentle curve looks better than none; a very bent one, worse
      forma <- if(tipo %in% c("recta", "angulo")) 0 else c(0.6, 0, 0, 0.25, 0.25, 0.9, 0.9)[v]
      ch <- toca(q); costo <- costo0 + forma + if(ch > 0) 1000 * (0.05 + ch) else 0
      if(is.null(mejor) || costo < mejor$costo) mejor <- list(p = p, costo = costo, choca = ch, len = sum(sqrt(rowSums(diff(p)^2))))
    }
  }
  mejor
}

# the arrows of a chain of panels, one after the other. Each one avoids the others
# already placed; if there is no clean way for one it is not drawn (better none than
# one across a map)
saywa_flechas <- function(cadena, fijos = NULL, tipo = "curva", colour = "#325d88", width = 42, height = 29.7) {
  if(length(cadena) < 2 || tipo == "ninguna") return(NULL)
  puestas <- NULL; capas <- list()
  for(i in seq_len(length(cadena) - 1)) {
    otros <- rbind(fijos, do.call(rbind, cadena[-c(i, i + 1)]), puestas)
    r <- NULL
    # the type asked for; without room for it, a curve of the same thickness
    for(q in unique(paste(rep(c(if(tipo == "fina") "curva" else tipo, "curva"), each = 2), c(0.22, 0.1)))) {
      forma <- sub(" .*", "", q); g <- as.numeric(sub(".* ", "", q))
      r <- saywa_ruta_flecha(cadena[[i]], cadena[[i + 1]], otros, forma, gap = g, cm = c(width, height))
      if(!is.null(r) && r$choca > 0.06) r <- NULL
      if(!is.null(r)) break
    }
    if(is.null(r)) next
    p <- r$p
    if(nrow(p) < 5) p <- do.call(rbind, lapply(seq_len(nrow(p) - 1), function(k) cbind(seq(p[k, 1], p[k + 1, 1], length.out = 15), seq(p[k, 2], p[k + 1, 2], length.out = 15))))
    puestas <- rbind(puestas, cbind(x0 = p[, 1] - 0.3, x1 = p[, 1] + 0.3, y0 = p[, 2] - 0.3, y1 = p[, 2] + 0.3))
    capas <- c(capas, list(saywa_flecha(r, tipo, colour, width, height)))
  }
  capas
}

# the layer of one arrow
saywa_flecha <- function(r, tipo = "curva", colour = "#325d88", width = 42, height = 29.7) {
  k <- min(1, r$len / 1.6)                 # a short arrow has a small head
  if(tipo == "curva") return(saywa_flecha_punta(r$p, colour, width, height, cuerpo = c(0.015, 0.13) * k, punta = 0.42 * k, largo = 0.67 * k))
  g <- if(tipo == "fina") 0.018 else 0.055
  saywa_flecha_punta(r$p, colour, width, height, cuerpo = c(g, g), punta = (if(tipo == "fina") 0.17 else 0.28) * k, largo = (if(tipo == "fina") 0.42 else 0.5) * k)
}

# line of points (cm) with thickness and head, as polygons in fractions of the sheet
saywa_flecha_punta <- function(p, colour, width, height, cuerpo, punta, largo) {
  if(nrow(p) < 5) p <- do.call(rbind, lapply(seq_len(nrow(p) - 1), function(k) cbind(seq(p[k, 1], p[k + 1, 1], length.out = 12), seq(p[k, 2], p[k + 1, 2], length.out = 12))))
  p <- p[c(TRUE, rowSums(abs(diff(p))) > 1e-9), , drop = FALSE]
  s <- c(0, cumsum(sqrt(rowSums(diff(p)^2)))); fin <- max(s) - largo
  tip <- p[nrow(p), ]
  base <- c(stats::approx(s, p[, 1], fin)$y, stats::approx(s, p[, 2], fin)$y)
  q <- rbind(p[s < fin - 1e-6, , drop = FALSE], base)
  d <- diff(q); d <- d / sqrt(rowSums(d^2)); w <- seq(cuerpo[1], cuerpo[2], length.out = nrow(q))
  # each stretch is a piece, with a round joint: corners come out clean
  th <- seq(0, 2 * pi, length.out = 17)[-1]
  piezas <- c(lapply(seq_len(nrow(d)), function(i) { n <- c(-d[i, 2], d[i, 1]); rbind(q[i, ] + n * w[i], q[i + 1, ] + n * w[i + 1], q[i + 1, ] - n * w[i + 1], q[i, ] - n * w[i]) }),
              if(nrow(q) > 2) lapply(2:(nrow(q) - 1), function(i) cbind(q[i, 1] + w[i] * cos(th), q[i, 2] + w[i] * sin(th))))
  u <- tip - base; u <- u / sqrt(sum(u^2)); n <- c(-u[2], u[1])
  piezas <- c(piezas, list(rbind(base + n * punta, tip, base - n * punta)))
  z <- do.call(rbind, lapply(seq_along(piezas), function(i) data.frame(x = piezas[[i]][, 1] / width, y = piezas[[i]][, 2] / height, g = i)))
  ggplot2::annotate("polygon", x = z$x, y = z$y, group = z$g, fill = colour, colour = NA)
}
