# Images of the maps as packed pixels ("nativeRaster": one whole number each). As text
# ("#3A5F21") an A3 sheet needed more than 1 GB, all that the web server has, and it
# closed. Pixels go by rows from the upper left corner, as terra::values() gives them.
saywa_pixeles <- function(r, g, b, ancho, alto, hay = NULL) {
  canal <- function(x) { x <- as.integer(x + 0.5); x[is.na(x)] <- 255L; pmin(255L, pmax(0L, x)) }
  p <- canal(r) + 256L * canal(g); p <- p + 65536L * canal(b) - 16777216L
  if(!is.null(hay)) p[!hay] <- 16777215L                 # white, transparent
  saywa_nativo(p, ancho, alto)
}

saywa_nativo <- function(p, ancho, alto) structure(p, dim = c(as.integer(alto), as.integer(ancho)), class = "nativeRaster", channels = 4L)

# image of a palette: `k`, number of the colour of each pixel; NA, transparent
saywa_paleta <- function(k, colores, ancho, alto) {
  m <- grDevices::col2rgb(colores)
  p <- (m[1, ] + 256L * m[2, ] + 65536L * m[3, ] - 16777216L)[k]
  p <- as.integer(p); p[is.na(p)] <- 16777215L
  saywa_nativo(p, ancho, alto)
}

# red, green, blue and alpha (0-255) of an image of a layer, as matrices with the shape
# of the image; also for images as text
saywa_canales <- function(im) {
  if(!inherits(im, "nativeRaster")) {
    im <- as.matrix(im); d <- dim(im); k <- grDevices::col2rgb(as.vector(im), alpha = TRUE)
    return(lapply(1:4, function(i) matrix(k[i, ], d[1], d[2])))
  }
  d <- dim(im); p <- as.integer(unclass(im))
  lapply(0:3, function(i) matrix(bitwAnd(bitwShiftR(p, 8L * i), 255L), d[1], d[2], byrow = TRUE))
}

# the web server has 1 GB for everybody: there the images have the pixels that the sheet
# shows in a printed A3, and no more. On a computer, all of them
saywa_ligero <- function() isTRUE(getOption("saywa.ligero", identical(Sys.getenv("R_CONFIG_ACTIVE"), "shinyapps")))

saywa_rotulo_utm <- function(eje) { force(eje); function(x) saywa_utm_label(x, eje) }

# a plot of ggplot2 holds everything that existed where it was made (images as numbers,
# boundaries of the whole department): a sheet weighed 470 MB to show 30. The drawing
# does not need them: its data are inside its layers
saywa_suelta <- function(p) {
  if(is.null(p)) return(p)
  tryCatch({
    saywa_suelta_capas(p$layers)
    for(n in c("layout", "coordinates", "facet", "guides", "scales")) saywa_suelta_super(tryCatch(p[[n]], error = function(e) NULL))
    p$mapping <- saywa_suelta_aes(p$mapping)
    p$plot_env <- globalenv()
  }, error = function(e) NULL)
  p
}

# the same for layers that are not in a plot yet
saywa_suelta_capas <- function(x) {
  limpia <- function(l) tryCatch({
    saywa_suelta_super(l)
    if(length(l$mapping)) l$mapping <- saywa_suelta_aes(l$mapping)
  }, error = function(e) NULL)
  if(inherits(x, "LayerInstance") || inherits(x, "Layer")) limpia(x) else if(is.list(x)) for(l in x) if(inherits(l, "Layer")) limpia(l)
  x
}

# each piece of a plot knows its parent through a function that keeps where it was created:
# another function takes its place, with the parent and nothing else
saywa_suelta_super <- function(l) tryCatch({
  if(inherits(l, "ggproto") && is.function(l$super)) {
    e <- new.env(parent = baseenv()); e$padre <- l$super()
    l$super <- eval(quote(function() padre), e)
  }
  invisible(l)
}, error = function(e) NULL)

# aes() remembers the function where it was written, with every object in it. When it uses
# nothing of that function (only columns), it is enough to remember the package
saywa_suelta_aes <- function(m) {
  for(i in seq_along(m)) tryCatch({
    q <- m[[i]]
    if(rlang::is_quosure(q)) {
      e <- rlang::quo_get_env(q); fin <- topenv(e); usa <- all.names(rlang::quo_get_expr(q)); libre <- TRUE
      while(!identical(e, fin) && !identical(e, emptyenv())) {
        if(any(vapply(usa, exists, logical(1), envir = e, inherits = FALSE))) { libre <- FALSE; break }
        e <- parent.env(e)
      }
      if(libre) m[[i]] <- rlang::quo_set_env(q, fin)
    }
  }, error = function(e) NULL)
  m
}

# one image as a layer of the map, without what it was made from
saywa_capa_imagen <- function(im, xmin, xmax, ymin, ymax, interpolate = TRUE) {
  saywa_suelta_capas(ggplot2::annotation_raster(im, xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, interpolate = interpolate))
}
