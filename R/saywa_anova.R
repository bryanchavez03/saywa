# Experimental design and analysis of variance -----------------------------------

# text to number: decimal comma, thousands separator and the usual ways of
# writing "no data"; anything else that is not a number is NA
saywa_num <- function(x) {
  if(is.numeric(x)) return(as.numeric(x))
  s <- gsub("[[:space:]\u00a0]", "", as.character(x))
  coma <- regexpr(",[^,]*$", s) > 0; punto <- regexpr("\\.[^.]*$", s) > 0
  ult <- regexpr(",[^,]*$", s) > regexpr("\\.[^.]*$", s)
  s <- ifelse(coma & punto & ult, gsub(",", ".", gsub(".", "", s, fixed = TRUE), fixed = TRUE),
       ifelse(coma & punto, gsub(",", "", s, fixed = TRUE), sub(",", ".", s, fixed = TRUE)))
  suppressWarnings(as.numeric(s))
}

saywa_vacio <- function(x) {
  s <- tolower(trimws(as.character(x)))
  is.na(x) | s %in% c("", "na", "n/a", "nan", "-", "--", ".", "s/d", "sd", "nd", "n.d.")
}

# is this column a variable with numbers? "raros": texts that keep a column that
# is mostly numbers from being read as one
saywa_es_num <- function(x) {
  v <- x[!saywa_vacio(x)]
  if(!length(v)) return(list(num = FALSE, raros = character(0), vacia = TRUE))
  n <- saywa_num(v)
  list(num = !anyNA(n), vacia = FALSE,
       raros = if(anyNA(n) && mean(is.na(n)) < 0.5) unique(as.character(v[is.na(n)])) else character(0))
}

# csv of Excel in English (comma) or Spanish (semicolon, decimal comma), or tab;
# UTF-8 or Windows encoding
saywa_leer_csv <- function(path) {
  l <- readLines(path, warn = FALSE)
  if(!all(validUTF8(l))) l <- iconv(l, from = "windows-1252", to = "UTF-8") else Encoding(l) <- "UTF-8"
  l <- sub("^\ufeff", "", l)
  l <- l[nzchar(trimws(l))]
  if(!length(l)) stop("El archivo est\u00e1 vac\u00edo.", call. = FALSE)
  if(grepl("^sep=", l[1])) l <- l[-1]
  cuenta <- vapply(c(";", "\t", ","), function(s)
    length(strsplit(l[1], s, fixed = TRUE)[[1]]), integer(1))
  sep <- names(cuenta)[which.max(cuenta)]
  d <- utils::read.table(text = l, sep = sep, header = TRUE, quote = "\"", colClasses = "character",
                         check.names = FALSE, fill = TRUE, comment.char = "", encoding = "UTF-8")
  names(d) <- trimws(names(d))
  for(k in names(d)) {
    e <- saywa_es_num(d[[k]])
    d[[k]][saywa_vacio(d[[k]])] <- NA
    if(e$num) d[[k]] <- saywa_num(d[[k]])
  }
  d
}

# letters from the significant pairs (insert and absorb, Piepho 2004): two
# treatments share a letter if and only if they do not differ
saywa_letras <- function(niveles, sig) {
  k <- length(niveles)
  cols <- list(rep(TRUE, k))
  for(p in seq_len(nrow(sig))) {
    i <- sig[p, 1]; j <- sig[p, 2]
    nuevas <- list()
    for(cc in cols) {
      if(cc[i] && cc[j]) {
        a <- cc; a[i] <- FALSE; b <- cc; b[j] <- FALSE
        nuevas <- c(nuevas, list(a, b))
      } else nuevas <- c(nuevas, list(cc))
    }
    nuevas <- unique(nuevas)
    sobra <- vapply(seq_along(nuevas), function(u) any(vapply(seq_along(nuevas), function(w)
      u != w && all(nuevas[[w]][nuevas[[u]]]) && sum(nuevas[[w]]) > sum(nuevas[[u]]), logical(1))), logical(1))
    cols <- nuevas[!sobra]
  }
  cols <- cols[order(vapply(cols, function(cc) which(cc)[1], integer(1)),
                     vapply(cols, function(cc) max(which(cc)), integer(1)))]
  let <- c(letters, LETTERS, paste0(letters, "1"))
  vapply(seq_len(k), function(i) paste(let[which(vapply(cols, `[`, logical(1), i))], collapse = ""), "")
}

# means with letters. est: means; vd: variance of the difference of each pair
saywa_comparar <- function(est, vd, gl, prueba, alfa = 0.05) {
  o <- order(-est); est <- est[o]; vd <- vd[o, o, drop = FALSE]
  k <- length(est)
  cb <- utils::combn(k, 2)
  dif <- est[cb[1, ]] - est[cb[2, ]]
  t <- abs(dif) / sqrt(vd[t(cb)])
  p <- switch(prueba,
    tukey = stats::ptukey(t * sqrt(2), k, gl, lower.tail = FALSE),
    lsd = 2 * stats::pt(-t, gl),
    duncan = {
      r <- cb[2, ] - cb[1, ] + 1
      1 - stats::ptukey(t * sqrt(2), r, gl)^(1 / (r - 1))
    })
  sig <- p < alfa
  if(prueba == "duncan") {
    # a pair inside a range that does not differ does not differ either
    for(q in seq_along(sig)) if(sig[q])
      sig[q] <- !any(!sig & cb[1, ] <= cb[1, q] & cb[2, ] >= cb[2, q])
  }
  list(orden = o, letras = saywa_letras(names(est), t(cb)[sig, , drop = FALSE]),
       pares = data.frame(grupo1 = names(est)[cb[1, ]], grupo2 = names(est)[cb[2, ]],
                          diferencia = unname(dif), p = unname(p), stringsAsFactors = FALSE))
}

#' Analisis de varianza y comparacion de medias de un ensayo
#'
#' Analiza una variable segun el diseno con que se instalo el ensayo:
#' completamente al azar (DCA), bloques al azar (DBCA), cuadrado latino o
#' parcelas divididas, con uno o dos factores. La unidad experimental es la
#' parcela: si hay varias plantas o muestras por parcela, primero se promedian
#' (contarlas como repeticiones infla los grados de libertad del error y hace
#' que casi todo salga significativo).
#'
#' Tukey y LSD usan medias ajustadas (iguales a las aritmeticas si no faltan
#' parcelas). Con dos factores la suma de cuadrados es de tipo II. En parcelas
#' divididas el factor de la parcela principal se prueba con el error (a) y el
#' de la subparcela y la interaccion con el error (b); las letras de la
#' combinacion comparan las subparcelas dentro de cada nivel de la parcela
#' principal. `"noparam"` usa Kruskal-Wallis y Dunn sin bloque, y Friedman con
#' comparaciones de rangos por pares con bloque, siempre con ajuste de Holm.
#'
#' @param datos `data.frame` con una fila por parcela (o por planta).
#' @param variable,tratamiento Nombres de las columnas de la variable y del
#'   tratamiento (o factor A; en parcelas divididas, el de la parcela
#'   principal).
#' @param factor2 Columna del segundo factor (opcional; en parcelas divididas,
#'   el de la subparcela).
#' @param bloque Columna del bloque (DBCA y parcelas divididas).
#' @param fila,columna Columnas del cuadrado latino.
#' @param parcela Columna que identifica la parcela, para promediar plantas.
#' @param diseno `"dca"`, `"dbca"`, `"latino"` o `"divididas"`.
#' @param prueba `"tukey"`, `"duncan"`, `"lsd"` o `"noparam"`.
#' @param transformar `"ninguna"`, `"log"` (log(y), o log(y + 1) si hay ceros),
#'   `"raiz"` (raiz de y + 0,5) o `"arcoseno"` (para porcentajes de 0 a 100).
#' @param alfa Nivel de significancia.
#'
#' @return Objeto `saywa_anova`: lista con `tabla`, `medias` (una tabla por
#'   efecto), `pares`, `principal` (el efecto que conviene leer), `supuestos`,
#'   `notas`, `cv`, `p` y los datos usados.
#' @references Steel, R. G. D. y Torrie, J. H. (1980). Principles and
#'   Procedures of Statistics. McGraw-Hill. Piepho, H. P. (2004). An algorithm
#'   for a letter-based representation of all-pairwise comparisons. Journal of
#'   Computational and Graphical Statistics 13: 456-466.
#' @export
#' @examples
#' set.seed(1)
#' d <- expand.grid(planta = 1:4, dosis = c("0", "60", "80"), bloque = 1:4)
#' d$parcela <- as.integer(interaction(d$dosis, d$bloque))
#' d$altura <- 50 + 5 * (d$dosis == "80") + rnorm(12, 0, 2)[d$parcela] + rnorm(48)
#' x <- saywa_anova(d, "altura", "dosis", bloque = "bloque", parcela = "parcela")
#' x
saywa_anova <- function(datos, variable, tratamiento, factor2 = NULL, bloque = NULL, fila = NULL,
                        columna = NULL, parcela = NULL,
                        diseno = if(is.null(bloque)) "dca" else "dbca",
                        prueba = c("tukey", "duncan", "lsd", "noparam"),
                        transformar = c("ninguna", "log", "raiz", "arcoseno"), alfa = 0.05) {
  prueba <- match.arg(prueba); transformar <- match.arg(transformar)
  diseno <- match.arg(diseno, c("dca", "dbca", "latino", "divididas"))
  alto <- function(...) stop(paste0(...), call. = FALSE)
  datos <- as.data.frame(datos)
  usa <- c(tratamiento, factor2, bloque, fila, columna, parcela, variable)
  if(length(falta <- setdiff(usa, names(datos)))) alto("No existe la columna: ", paste(falta, collapse = ", "))
  if(diseno == "dca") bloque <- NULL
  if(diseno %in% c("dbca", "divididas") && is.null(bloque)) alto("Elige la columna del bloque.")
  if(diseno == "latino" && (is.null(fila) || is.null(columna))) alto("El cuadrado latino necesita la fila y la columna.")
  if(diseno == "divididas" && is.null(factor2)) alto("Parcelas divididas necesita el segundo factor (el de la subparcela).")
  if(diseno == "latino" && !is.null(factor2)) alto("El cuadrado latino se analiza con un solo factor.")
  roles <- c(tratamiento, factor2, bloque, if(diseno == "latino") c(fila, columna))
  if(anyDuplicated(roles)) alto("Elegiste la misma columna para dos cosas distintas: ", roles[duplicated(roles)][1])

  notas <- character(0)
  fac <- function(k) {
    v <- datos[[k]]
    if(is.numeric(v)) factor(v) else factor(trimws(as.character(v)), levels = unique(trimws(as.character(v))))
  }
  d <- data.frame(y = saywa_num(datos[[variable]]), A = fac(tratamiento))
  if(!is.null(factor2)) d$B <- fac(factor2)
  if(!is.null(bloque)) d$bl <- fac(bloque)
  if(diseno == "latino") { d$fi <- fac(fila); d$co <- fac(columna) }
  if(!is.null(parcela)) d$pa <- as.character(datos[[parcela]])
  malo <- !is.finite(d$y) & !saywa_vacio(datos[[variable]])
  if(any(malo)) notas <- c(notas, sprintf("No se leyeron como n\u00famero y se dejaron fuera: %s.",
                                          paste(utils::head(unique(as.character(datos[[variable]][malo])), 5), collapse = ", ")))
  sin <- sum(!is.finite(d$y))
  d <- droplevels(d[is.finite(d$y) & stats::complete.cases(d[setdiff(names(d), "y")]), , drop = FALSE])
  if(sin > 0) notas <- c(notas, sprintf("%d fila(s) sin dato no entraron al an\u00e1lisis.", sin))
  if(nrow(d) < 3 || nlevels(d$A) < 2 || (!is.null(d$B) && nlevels(d$B) < 2))
    alto("Faltan datos: la variable necesita valores en al menos 2 tratamientos.")

  # the experimental unit is the plot: plants of the same plot are averaged ----
  nfil <- nrow(d); clave <- setdiff(names(d), "y")
  promedia <- function(d, clave) {
    a <- stats::aggregate(d["y"], d[clave], mean)
    a[c("y", clave)]
  }
  if(!is.null(parcela)) {
    # one plot has one treatment in one block
    d2 <- promedia(d, clave)
    if(nrow(d2) < nfil) {
      notas <- c(notas, sprintf("%d datos de %d parcelas: se promedi\u00f3 por parcela antes del an\u00e1lisis (las plantas de una parcela no son repeticiones).",
                                nfil, nrow(d2)))
      d <- d2
    }
    d$pa <- NULL
  }
  clave <- setdiff(names(d), "y")
  if(diseno != "dca" && any(rep <- duplicated(d[clave]))) {
    n1 <- nrow(d)
    if(is.null(parcela)) {
      d <- promedia(d, clave)
      notas <- c(notas, sprintf("Hay varios datos por tratamiento en cada bloque (%d en %d celdas): se promediaron, porque sin una columna que identifique la parcela no se sabe si son plantas o parcelas.",
                                n1, nrow(d)))
    } else if(diseno %in% c("latino", "divididas")) {
      alto("Hay m\u00e1s de una parcela por combinaci\u00f3n en el mismo bloque: revisa el dise\u00f1o elegido.")
    }
  }
  if(diseno == "dca" && is.null(parcela))
    notas <- c(notas, "Cada fila se tom\u00f3 como una parcela. Si son plantas de una misma parcela, elige la columna que identifica la parcela.")
  d <- droplevels(d)

  # transformation -------------------------------------------------------------
  d$yo <- d$y
  tr_txt <- NULL
  if(prueba == "noparam" && transformar != "ninguna") {
    notas <- c(notas, "La prueba no param\u00e9trica usa rangos: no se transform\u00f3."); transformar <- "ninguna"
  }
  if(transformar == "log") {
    if(any(d$y < 0)) alto("El logaritmo no admite valores negativos.")
    mas <- any(d$y == 0); d$y <- log(d$y + mas); tr_txt <- if(mas) "log(y + 1)" else "log(y)"
  } else if(transformar == "raiz") {
    if(any(d$y < 0)) alto("La ra\u00edz no admite valores negativos.")
    d$y <- sqrt(d$y + 0.5); tr_txt <- "\u221a(y + 0,5)"
  } else if(transformar == "arcoseno") {
    if(any(d$y < 0 | d$y > 100)) alto("El arcoseno es para porcentajes entre 0 y 100.")
    d$y <- asin(sqrt(d$y / 100)) * 180 / pi; tr_txt <- "arcoseno \u221a(y/100)"
  }
  if(!is.null(tr_txt)) notas <- c(notas, paste0("An\u00e1lisis con ", tr_txt, "; las medias de la tabla est\u00e1n en la unidad original."))

  dos <- !is.null(d$B)
  nom <- c(A = tratamiento, B = factor2, AB = if(dos) paste(tratamiento, "\u00d7", factor2))
  if(dos) d$AB <- factor(paste(d$A, d$B, sep = " \u00b7 "),
                         levels = as.vector(t(outer(levels(d$A), levels(d$B), paste, sep = " \u00b7 "))))
  fp <- function(p) ifelse(is.na(p), NA, ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3)))
  tab_med <- function(col, letras = NULL, orden = NULL) {
    n <- tapply(d$yo, d[[col]], length); m <- tapply(d$yo, d[[col]], mean); s <- tapply(d$yo, d[[col]], stats::sd)
    data.frame(tratamiento = names(m), n = as.integer(n), media = as.numeric(m), de = as.numeric(s),
               ee = as.numeric(s / sqrt(n)), max = as.numeric(tapply(d$yo, d[[col]], max)), stringsAsFactors = FALSE)
  }

  # non-parametric ---------------------------------------------------------------
  if(prueba == "noparam") {
    if(dos || diseno %in% c("latino", "divididas"))
      alto("La prueba no param\u00e9trica es para un solo factor en DCA o DBCA. Con dos factores usa ANOVA; si no se cumplen los supuestos, prueba una transformaci\u00f3n.")
    k <- nlevels(d$A)
    if(diseno == "dca") {
      h <- stats::kruskal.test(d$y, d$A); n <- nrow(d)
      rk <- rank(d$y); mr <- tapply(rk, d$A, mean); ni <- tapply(rk, d$A, length)
      emp <- table(d$y)
      s2 <- n * (n + 1) / 12 - sum(emp^3 - emp) / (12 * (n - 1))
      vd <- outer(1 / ni, 1 / ni, `+`) * s2
      ef <- unname(h$statistic) / (n - 1)
      tab <- data.frame(Prueba = "Kruskal-Wallis", Estadistico = unname(h$statistic), GL = k - 1,
                        p = fp(h$p.value), Efecto = ef)
      metodo <- "Kruskal-Wallis y Dunn (Holm)"
    } else {
      if(any(duplicated(d[c("A", "bl")]))) d <- droplevels(cbind(d2 <- promedia(d[c("y", "A", "bl")], c("A", "bl")), yo = d2$y))
      w <- tapply(d$y, list(d$bl, d$A), mean)
      if(anyNA(w)) {
        notas <- c(notas, sprintf("Friedman usa solo bloques completos: se quit\u00f3 %d bloque(s).", sum(!stats::complete.cases(w))))
        w <- w[stats::complete.cases(w), , drop = FALSE]
        d <- droplevels(d[d$bl %in% rownames(w), ])
      }
      if(nrow(w) < 2) alto("Friedman necesita al menos 2 bloques completos.")
      h <- stats::friedman.test(w); b <- nrow(w)
      R <- t(apply(w, 1, rank)); mr <- colMeans(R)
      # rank variance inside blocks, with ties
      s2 <- sum((R - (k + 1) / 2)^2) / (b * (k - 1))
      vd <- matrix(2 * s2 / b, k, k)
      ef <- unname(h$statistic) / (b * (k - 1))
      tab <- data.frame(Prueba = "Friedman", Estadistico = unname(h$statistic), GL = k - 1,
                        p = fp(h$p.value), Efecto = ef)
      metodo <- "Friedman y comparaciones de rangos (Holm)"
    }
    if(!is.finite(h$p.value)) alto("Todos los valores son iguales: no hay nada que comparar.")
    m <- tab_med("A"); o <- order(-mr); mr <- mr[o]; vd <- vd[o, o]
    cb <- utils::combn(k, 2); z <- (mr[cb[1, ]] - mr[cb[2, ]]) / sqrt(vd[t(cb)])
    ph <- stats::p.adjust(2 * stats::pnorm(-abs(z)), "holm")
    m <- m[match(names(mr), m$tratamiento), ]
    m$mediana <- as.numeric(tapply(d$yo, d$A, stats::median)[m$tratamiento])
    m$rango_medio <- as.numeric(mr)
    m$grupo <- saywa_letras(names(mr), t(cb)[ph < alfa, , drop = FALSE])
    rownames(m) <- NULL
    pares <- data.frame(grupo1 = names(mr)[cb[1, ]], grupo2 = names(mr)[cb[2, ]], z = unname(z), p = unname(ph))
    if(h$p.value >= alfa && any(ph < alfa))
      notas <- c(notas, "La prueba global no es significativa: no interpretes las letras.")
    return(structure(list(tabla = tab, medias = list(A = m), pares = list(A = pares), principal = "A",
                          nombres = nom["A"], supuestos = NULL, notas = notas, cv = NA, n = nrow(d), p = h$p.value,
                          est = unname(h$statistic), gl = k - 1, efecto = ef, metodo = metodo, prueba = prueba,
                          diseno = diseno, variable = variable, alfa = alfa, datos = d, residuos = NULL,
                          transformar = transformar), class = "saywa_anova"))
  }

  # models -------------------------------------------------------------------------
  ctr <- c(if(!is.null(bloque)) "bl", if(diseno == "latino") c("fi", "co"))
  if(dos && any(table(d$A, d$B) == 0))
    alto("Faltan combinaciones de ", tratamiento, " y ", factor2, ": analiza la combinaci\u00f3n como un solo tratamiento.")
  f <- function(...) stats::reformulate(c(ctr, ...), "y")
  sce <- function(m) sum(stats::residuals(m)^2)
  llano <- function(m) if(stats::df.residual(m) < 1 || sce(m) < 1e-12 * max(1, sum(d$y^2)))
    alto("No quedan grados de libertad (o variaci\u00f3n) para el error: faltan repeticiones.")

  if(diseno == "divididas") {
    if(any(table(d$bl, d$A, d$B) != 1)) {
      tt <- as.data.frame(table(d$bl, d$A, d$B)); tt <- tt[tt$Freq != 1, ][1, ]
      alto(sprintf("Parcelas divididas necesita todas las parcelas con dato; falta, por ejemplo: bloque %s, %s, %s.",
                   tt[[1]], tt[[2]], tt[[3]]))
    }
    a <- nlevels(d$A); b <- nlevels(d$B); r <- nlevels(d$bl)
    if(r < 2) alto("Hacen falta al menos 2 bloques.")
    m <- stats::lm(y ~ bl * A + A * B, d); llano(m)
    g <- mean(d$y); sc <- function(v, n) n * sum((tapply(d$y, v, mean) - g)^2)
    s_bl <- sc(d$bl, a * b); s_a <- sc(d$A, r * b)
    s_ea <- sc(interaction(d$bl, d$A), b) - s_bl - s_a
    s_b <- sc(d$B, r * a); s_ab <- sc(interaction(d$A, d$B), r) - s_a - s_b; s_eb <- sce(m)
    gl <- c(r - 1, a - 1, (r - 1) * (a - 1), b - 1, (a - 1) * (b - 1), a * (r - 1) * (b - 1))
    SC <- c(s_bl, s_a, s_ea, s_b, s_ab, s_eb); CM <- SC / gl
    Fv <- c(CM[1] / CM[3], CM[2] / CM[3], NA, CM[4] / CM[6], CM[5] / CM[6], NA)
    pv <- stats::pf(Fv, gl, c(gl[3], gl[3], NA, gl[6], gl[6], NA), lower.tail = FALSE)
    fuente <- c(bloque, tratamiento, "Error (a)", factor2, nom[["AB"]], "Error (b)")
    pef <- c(A = pv[2], B = pv[4], AB = pv[5]); Fef <- c(A = Fv[2], B = Fv[4], AB = Fv[5])
    glef <- list(A = gl[2:3], B = gl[c(4, 6)], AB = gl[5:6])
    cv <- c("a" = 100 * sqrt(CM[3]) / g, "b" = 100 * sqrt(CM[6]) / g)
    vdif <- list(A = 2 * CM[3] / (r * b), B = 2 * CM[6] / (r * a), AB = 2 * CM[6] / r)
    gle <- c(A = gl[3], B = gl[6], AB = gl[6])
    res <- stats::residuals(m); rs <- res / sqrt(CM[6] * gl[6] / nrow(d))
  } else {
    m <- stats::lm(if(dos) f("A", "B", "A:B") else f("A"), d); llano(m)
    gm <- stats::df.residual(m); cme <- sce(m) / gm
    filas <- list()
    if(length(ctr)) {
      ac <- stats::anova(m)
      nc <- c(bl = bloque, fi = fila, co = columna)
      for(q in ctr) filas[[length(filas) + 1]] <- data.frame(Fuente = nc[[q]], GL = ac[q, "Df"], SC = ac[q, "Sum Sq"])
    }
    # type II: each main effect given the other, the interaction last
    ef <- if(!dos) list(A = list(f(if(length(ctr)) NULL else "1"), f("A"))) else
      list(A = list(f("B"), f("A", "B")), B = list(f("A"), f("A", "B")), AB = list(f("A", "B"), f("A", "B", "A:B")))
    Fef <- pef <- numeric(0); glef <- list()
    for(q in names(ef)) {
      m0 <- stats::lm(ef[[q]][[1]], d); m1 <- stats::lm(ef[[q]][[2]], d)
      gq <- stats::df.residual(m0) - stats::df.residual(m1); sq <- sce(m0) - sce(m1)
      filas[[length(filas) + 1]] <- data.frame(Fuente = nom[[q]], GL = gq, SC = sq)
      Fef[q] <- sq / gq / cme; glef[[q]] <- c(gq, gm)
      pef[q] <- stats::pf(Fef[[q]], gq, gm, lower.tail = FALSE)
    }
    tb <- do.call(rbind, c(filas, list(data.frame(Fuente = "Error", GL = gm, SC = sce(m)))))
    fuente <- tb$Fuente; gl <- tb$GL; SC <- tb$SC; CM <- SC / gl
    Fv <- c(CM[-length(CM)] / cme, NA); pv <- stats::pf(Fv, gl, gm, lower.tail = FALSE)
    cv <- 100 * sqrt(cme) / abs(mean(d$y))
    gle <- c(A = gm, B = gm, AB = gm)
    res <- stats::residuals(m); rs <- suppressWarnings(stats::rstandard(m))
  }
  tab <- data.frame(Fuente = fuente, GL = as.integer(gl), SC = SC, CM = CM, F = Fv, p = fp(pv))
  rownames(tab) <- NULL

  # means ---------------------------------------------------------------------------
  if(diseno != "divididas") {
    niv <- lapply(d[c(ctr, "A", if(dos) "B")], function(v) factor(levels(v), levels = levels(v)))
    rej <- expand.grid(niv)
    if(dos) rej$AB <- factor(paste(rej$A, rej$B, sep = " \u00b7 "), levels = levels(d$AB))
    # columns that are not estimable (none in the designs accepted here) are dropped
    X <- stats::model.matrix(stats::delete.response(stats::terms(m)), rej)
    ok <- !is.na(stats::coef(m)); V <- stats::vcov(m)[ok, ok, drop = FALSE]
  }
  medias <- pares <- list()
  balance <- length(unique(as.vector(table(d$A)))) == 1 && (!dos || length(unique(as.vector(table(d$A, d$B)))) == 1) &&
    (!length(ctr) || length(unique(as.vector(table(d[[ctr[1]]], d$A)))) == 1)
  for(q in names(nom)) {
    lv <- levels(d[[q]])
    if(diseno == "divididas") {
      est <- tapply(d$y, d[[q]], mean); vd <- matrix(vdif[[q]], length(lv), length(lv), dimnames = list(lv, lv))
    } else {
      L <- t(vapply(lv, function(z) colMeans(X[rej[[q]] == z, , drop = FALSE]), numeric(ncol(X))))[, ok, drop = FALSE]
      est <- stats::setNames(as.numeric(L %*% stats::coef(m)[ok]), lv)
      C <- L %*% V %*% t(L); vd <- outer(diag(C), diag(C), `+`) - 2 * C
    }
    mm <- tab_med(q)
    if(q == "AB" && diseno == "divididas") {
      gr <- character(length(lv)); pp <- list()
      for(z in levels(d$A)) {
        i <- which(lv %in% paste(z, levels(d$B), sep = " \u00b7 "))
        cm <- saywa_comparar(est[i], vd[i, i], gle[[q]], prueba, alfa)
        gr[i[cm$orden]] <- cm$letras; pp[[z]] <- cm$pares
      }
      mm$grupo <- gr; pares[[q]] <- do.call(rbind, unname(pp))
    } else {
      cm <- saywa_comparar(est, vd, gle[[q]], prueba, alfa)
      if(!balance && transformar == "ninguna") mm$media_ajustada <- as.numeric(est)
      mm <- mm[cm$orden, ]; mm$grupo <- cm$letras; pares[[q]] <- cm$pares
    }
    rownames(mm) <- NULL; medias[[q]] <- mm
  }
  if(!balance && diseno != "divididas")
    notas <- c(notas, "Faltan parcelas (datos desbalanceados): las letras comparan medias ajustadas.")
  principal <- if(!dos) "A" else if(pef[["AB"]] < alfa) "AB" else if(pef[["A"]] <= pef[["B"]]) "A" else "B"
  if(dos) notas <- c(notas, if(pef[["AB"]] < alfa)
    sprintf("La interacci\u00f3n es significativa: el efecto de %s cambia seg\u00fan %s. Lee las combinaciones, no los promedios de cada factor.%s",
            factor2, tratamiento, if(diseno == "divididas") paste0(" Las letras comparan ", factor2, " dentro de cada nivel de ", tratamiento, ".") else "")
    else "La interacci\u00f3n no es significativa: cada factor se lee por separado.")
  if(pef[[principal]] >= alfa && any(pares[[principal]]$p < alfa))
    notas <- c(notas, "El ANOVA no es significativo: no interpretes las letras.")

  # assumptions ------------------------------------------------------------------------
  tt <- if(dos) d$AB else d$A
  sw <- if(length(res) >= 3 && length(res) <= 5000 && stats::sd(res) > 0) stats::shapiro.test(res)$p.value else NA
  bt <- if(all(table(tt) >= 2)) suppressWarnings(tryCatch(stats::bartlett.test(res, tt)$p.value, error = function(e) NA)) else NA
  raro <- which(is.finite(rs) & abs(rs) > 3)
  ok_s <- isTRUE(sw >= alfa); ok_b <- isTRUE(bt >= alfa)
  dict <- if(is.na(sw) || is.na(bt)) "No se pudieron revisar todos los supuestos: hay muy pocas repeticiones." else
    if(ok_s && ok_b) "Se cumplen los supuestos: el ANOVA es adecuado." else
      paste0(if(!ok_s && !ok_b) "Los residuos no son normales y las varianzas son distintas" else
        if(!ok_s) "Los residuos no son normales" else "Las varianzas son distintas entre tratamientos",
        if(transformar == "ninguna") ": prueba una transformaci\u00f3n" else ": la transformaci\u00f3n no lo resolvi\u00f3",
        if(!dos && diseno %in% c("dca", "dbca")) " o la prueba no param\u00e9trica." else ".")
  if(length(raro)) dict <- paste0(dict, " Revisa ", if(length(raro) == 1) "este dato alejado" else "estos datos alejados", ": ",
    paste(sprintf("%s%s = %s", as.character(tt[raro]), if(!is.null(d$bl)) paste0(" (", bloque, " ", d$bl[raro], ")") else "",
                  format(signif(d$yo[raro], 4), trim = TRUE)), collapse = "; "), ".")
  if(any(gle[principal] < 6)) notas <- c(notas, sprintf("El error tiene solo %d grados de libertad: el ensayo detecta \u00fanicamente diferencias grandes.", as.integer(gle[principal])))

  structure(list(tabla = tab, medias = medias, pares = pares, principal = principal, nombres = nom,
                 supuestos = list(shapiro = sw, bartlett = bt, dictamen = dict), notas = notas, cv = cv, n = nrow(d),
                 p = pef[[principal]], p_efectos = pef, est = Fef[[principal]], gl = glef[[principal]], efecto = NA,
                 metodo = c(tukey = "Tukey", duncan = "Duncan", lsd = "LSD de Fisher")[[prueba]], prueba = prueba,
                 diseno = diseno, variable = variable, alfa = alfa, datos = d, residuos = res,
                 transformar = transformar), class = "saywa_anova")
}

#' @export
print.saywa_anova <- function(x, ...) {
  cat(sprintf("%s: %s, n = %d%s\n\n", x$variable, c(dca = "DCA", dbca = "DBCA", latino = "cuadrado latino",
      divididas = "parcelas divididas")[[x$diseno]], x$n,
      if(anyNA(x$cv)) "" else paste0(", CV = ", paste(sprintf("%.1f %%", x$cv), collapse = " y "))))
  print(x$tabla, digits = 4, row.names = FALSE)
  cat("\n", x$nombres[[x$principal]], " - ", x$metodo, "\n", sep = "")
  print(x$medias[[x$principal]][intersect(c("tratamiento", "n", "media", "media_ajustada", "grupo"), names(x$medias[[x$principal]]))], digits = 4, row.names = FALSE)
  for(n in c(x$supuestos$dictamen, x$notas)) cat("\n- ", n, sep = "")
  cat("\n")
  invisible(x)
}

#' Crear el diseno de un ensayo
#'
#' Sortea los tratamientos en el campo y devuelve el libro de campo con las
#' columnas que usa el resto del paquete. DCA y DBCA (con uno o dos factores)
#' se hacen con el paquete \pkg{inti}; el cuadrado latino y las parcelas
#' divididas, aqui. La semilla queda guardada para poder repetir el sorteo.
#'
#' @param factores Lista con nombre: los niveles de uno o dos factores. En
#'   parcelas divididas el primero va en la parcela principal.
#' @param tipo `"crd"` (DCA), `"rcbd"` (DBCA), `"latino"` o `"divididas"`.
#' @param rep Repeticiones o bloques (en el cuadrado latino son tantas como
#'   tratamientos).
#' @param filas Filas en el campo (opcional; solo DCA y DBCA).
#' @param semilla Semilla del sorteo.
#' @param proyecto Codigo del ensayo, para el codigo de cada parcela.
#'
#' @return `data.frame` con una fila por parcela; atributo `info` con el diseno
#'   y la semilla.
#' @export
#' @examples
#' saywa_diseno(list(riego = c("si", "no"), variedad = c("A", "B", "C")),
#'              tipo = "divididas", rep = 3, semilla = 10)
saywa_diseno <- function(factores, tipo = c("rcbd", "crd", "latino", "divididas"), rep = 3, filas = NA,
                         semilla = sample.int(1e5, 1), proyecto = "ensayo") {
  tipo <- match.arg(tipo)
  factores <- lapply(factores, function(v) unique(as.character(v)))
  if(!length(factores) %in% 1:2 || is.null(names(factores)) || any(lengths(factores) < 2))
    stop("Cada factor necesita un nombre y al menos 2 niveles.", call. = FALSE)
  if(anyDuplicated(tolower(names(factores)))) stop("Los dos factores tienen el mismo nombre.", call. = FALSE)
  res <- c("plots", "rows", "cols", "block", "rep", "sort", "ntreat", "qrcode", "design")
  if(any(tolower(names(factores)) %in% res))
    stop("Cambia el nombre del factor: ", paste(res, collapse = ", "), " los usa el libro de campo.", call. = FALSE)
  rep <- as.integer(rep)
  if(tipo %in% c("crd", "rcbd")) {
    saywa_need("inti")
    d <- as.data.frame(inti::design_repblock(nfactors = length(factores), factors = factores, type = tipo, rep = rep,
                                             nrows = filas, seed = semilla, project = proyecto)$fieldbook)
  } else {
    viejo <- if(exists(".Random.seed", globalenv())) get(".Random.seed", globalenv()) else NULL
    on.exit(if(!is.null(viejo)) assign(".Random.seed", viejo, globalenv()), add = TRUE)
    set.seed(semilla)
    if(tipo == "latino") {
      if(length(factores) != 1) stop("El cuadrado latino es para un solo factor.", call. = FALSE)
      t <- factores[[1]]; k <- length(t); rep <- k
      if(k < 3 || k > 10) stop("El cuadrado latino necesita entre 3 y 10 tratamientos.", call. = FALSE)
      q <- outer(0:(k - 1), 0:(k - 1), function(i, j) (i + j) %% k + 1)
      q <- q[sample(k), sample(k)]; q[] <- sample(k)[q]
      d <- expand.grid(cols = 1:k, rows = 1:k); d$ntreat <- q[cbind(d$rows, d$cols)]
      d[[names(factores)]] <- t[d$ntreat]; d$plots <- d$rows * 1000 + d$cols; d$sort <- seq_len(nrow(d))
    } else {
      if(length(factores) != 2) stop("Parcelas divididas necesita dos factores.", call. = FALSE)
      A <- factores[[1]]; B <- factores[[2]]; na <- length(A); nb <- length(B)
      d <- do.call(rbind, lapply(seq_len(rep), function(b) {
        a <- sample(na)
        x <- data.frame(block = b, rows = b, cols = seq_len(na * nb), A = A[base::rep(a, each = nb)],
                        B = B[as.vector(vapply(a, function(z) sample(nb), integer(nb)))])
        x$sort <- x$cols; x$plots <- b * 1000 + x$cols; x
      }))
      d$ntreat <- (match(d$A, A) - 1) * nb + match(d$B, B)
      names(d)[names(d) == "A"] <- names(factores)[1]; names(d)[names(d) == "B"] <- names(factores)[2]
    }
    d$design <- tipo; d$qrcode <- paste(proyecto, d$plots, sep = "_")
    d <- d[c("qrcode", "plots", "ntreat", names(factores), "sort", if(tipo == "divididas") "block", "rows", "cols", "design")]
  }
  attr(d, "info") <- data.frame(
    dato = c("diseno", "factores", "repeticiones", "semilla", "sorteo"),
    valor = c(c(crd = "DCA", rcbd = "DBCA", latino = "Cuadrado latino", divididas = "Parcelas divididas")[[tipo]],
              paste(names(factores), collapse = " x "), rep, semilla, format(Sys.Date())))
  d
}
