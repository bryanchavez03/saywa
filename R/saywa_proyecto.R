#' Guardar y abrir proyectos de SAYWA
#'
#' Un proyecto es un archivo `.saywa` (texto JSON) que se guarda en la
#' computadora de cada usuario: no se sube a ningun servidor. Guarda los valores
#' que se llenaron en la app, el terreno dibujado y los archivos subidos
#' (fieldbook, varias muestras de suelo), para continuar otro dia o
#' compartirlo con quien uno quiera.
#'
#' @param path Archivo `.saywa`.
#' @param inputs Lista con nombre: un valor (texto, numero, logico, fecha) o un
#'   vector corto por cada campo.
#' @param terreno Poligono del terreno (`sf`/`sfc`, WGS84) o `NULL`.
#' @param archivos Lista con nombre de archivos subidos: cada uno una lista con
#'   `name` (nombre original) y `datapath` (ruta), como los de `fileInput()`.
#'
#' @return `saywa_proyecto_guardar()` devuelve `path` (invisible).
#'   `saywa_proyecto_leer()` devuelve una lista con `inputs`, `terreno` (`sfc`
#'   o `NULL`), `archivos` (copias en una carpeta temporal, con `name` y
#'   `datapath`), `version` y `creado`.
#' @export
#' @examples
#' f <- tempfile(fileext = ".saywa")
#' saywa_proyecto_guardar(f, inputs = list(title = "Ensayo de cacao", lat = -6.23, lon = -77.87))
#' p <- saywa_proyecto_leer(f)
#' p$inputs$title
saywa_proyecto_guardar <- function(path, inputs = list(), terreno = NULL, archivos = list()) {
  saywa_need("jsonlite")
  ok <- vapply(inputs, function(v) is.null(v) || is.atomic(v) || inherits(v, "Date"), logical(1))
  inputs <- lapply(inputs[ok], function(v) {
    if(inherits(v, "Date") || inherits(v, "POSIXt")) v <- as.character(v)
    if(is.null(v)) v <- character(0)
    v
  })
  ter <- NULL
  if(!is.null(terreno)) {
    g <- sf::st_transform(sf::st_geometry(terreno), 4326)[[1]]
    ter <- unname(sf::st_coordinates(g)[, 1:2, drop = FALSE])
  }
  arch <- list()
  for(id in names(archivos)) {
    a <- archivos[[id]]
    if(is.null(a) || !file.exists(a$datapath)) next
    tam <- file.size(a$datapath)
    if(tam > 20 * 1024^2) stop("El archivo '", a$name, "' pesa mas de 20 MB.", call. = FALSE)
    arch[[id]] <- list(name = basename(a$name),
                       base64 = jsonlite::base64_enc(readBin(a$datapath, "raw", tam)))
  }
  x <- list(saywa_proyecto = 1L,
            version = as.character(utils::packageVersion("saywa")),
            creado = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            inputs = inputs, terreno = ter, archivos = arch)
  writeLines(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null",
                              digits = NA, pretty = TRUE), path, useBytes = TRUE)
  invisible(path)
}

#' @rdname saywa_proyecto_guardar
#' @export
saywa_proyecto_leer <- function(path) {
  saywa_need("jsonlite")
  x <- tryCatch(jsonlite::fromJSON(paste(readLines(path, warn = FALSE, encoding = "UTF-8"),
                                         collapse = "\n"), simplifyVector = TRUE),
                error = function(e) NULL)
  if(!is.list(x) || is.null(x$saywa_proyecto))
    stop("El archivo no es un proyecto de SAYWA (.saywa).", call. = FALSE)

  # values only (text, numbers, logical), short: nothing from the file runs
  inputs <- list()
  for(id in names(x$inputs)) {
    v <- x$inputs[[id]]
    if(!grepl("^[A-Za-z][A-Za-z0-9_]*$", id)) next
    if(is.null(v)) v <- NA          # an empty field stays empty when opened
    if(is.list(v) && !length(v)) v <- character(0)
    if(!is.atomic(v) || length(v) > 50) next
    if(is.character(v)) v <- substr(enc2utf8(v), 1, 20000)
    inputs[[id]] <- v
  }

  ter <- NULL
  m <- x$terreno
  if(is.matrix(m) && ncol(m) == 2 && nrow(m) >= 4 && is.numeric(m) && all(is.finite(m)) &&
     all(abs(m[, 1]) <= 180) && all(abs(m[, 2]) <= 90)) {
    if(!all(m[1, ] == m[nrow(m), ])) m <- rbind(m, m[1, ])
    ter <- tryCatch(sf::st_make_valid(sf::st_sfc(sf::st_polygon(list(m)), crs = 4326)),
                    error = function(e) NULL)
  }

  archivos <- list()
  dir <- tempfile("saywa_proyecto_"); dir.create(dir)
  for(id in names(x$archivos)) {
    a <- x$archivos[[id]]
    nm <- gsub("[^A-Za-z0-9._ -]", "_", basename(as.character(a$name)[1]))
    if(!grepl("\\.(xlsx|xls|csv)$", nm, ignore.case = TRUE)) next
    raw <- tryCatch(jsonlite::base64_dec(as.character(a$base64)[1]), error = function(e) NULL)
    if(is.null(raw)) next
    f <- file.path(dir, paste0(id, "_", nm)); writeBin(raw, f)
    archivos[[id]] <- list(name = nm, datapath = f)
  }
  list(inputs = inputs, terreno = ter, archivos = archivos,
       version = as.character(x$version)[1], creado = as.character(x$creado)[1])
}
