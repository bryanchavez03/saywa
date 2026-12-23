#' Guardar la lamina en PNG o PDF, en A3 o A4
#'
#' La lamina de `saywa_map()` esta disenada para A3 apaisado (42 x 29.7 cm).
#' En A4 se entrega como una reduccion de esa misma lamina, igual que una
#' fotocopia reducida: todo queda en su lugar y el texto sale un 30 % mas
#' pequeno.
#'
#' En PDF se prueba primero el dispositivo cairo y, si no carga (en macOS
#' necesita XQuartz), el dispositivo Quartz del sistema.
#'
#' @param plot Lamina devuelta por `saywa_map()`.
#' En SVG (y en PDF A3) la lamina es vectorial y los textos siguen siendo
#' texto: se abre en Inkscape (gratis), Illustrator, CorelDRAW o PowerPoint
#' (Insertar > Imagen > "Convertir en forma") para mover recuadros, cambiar
#' textos, colores o agregar logos.
#'
#' La letra se elige al hacer la lamina (ver [saywa_letras_disponibles()]). En
#' PDF, las letras que no estan instaladas se dibujan como contornos (paquete
#' \pkg{showtext}): se ven igual en cualquier computadora, pero ese texto ya no
#' se puede editar. En SVG siguen siendo texto y hay que tener la letra
#' instalada para editarlas.
#'
#' @param file Ruta del archivo; la extension (`.png`, `.pdf` o `.svg`) decide el formato.
#' @param paper `"A3"` o `"A4"`.
#' @param dpi Resolucion del PNG.
#'
#' @return La ruta del archivo, de forma invisible.
#' @export
saywa_save <- function(plot, file, paper = c("A3", "A4"), dpi = 300) {

  paper <- match.arg(paper)
  ext <- tolower(tools::file_ext(file))
  if(!ext %in% c("png", "pdf", "svg")) stop("Usa un archivo .png, .pdf o .svg.", call. = FALSE)

  # the sheet may come from another process: its font is made ready here
  letra <- saywa_font(attr(plot, "saywa_letra"))

  a3 <- c(42, 29.7)
  a4 <- c(29.7, 21)

  if(ext == "png") {
    # A4 at `dpi` has the same pixels as A3 at dpi * 29.7 / 42
    ggplot2::ggsave(file, plot, width = a3[1], height = a3[2], units = "cm",
                    dpi = if(paper == "A3") dpi else round(dpi * a4[1] / a3[1]),
                    device = "png", bg = "white")
    return(invisible(file))
  }

  if(ext == "svg") {
    if(!requireNamespace("svglite", quietly = TRUE)) {
      stop("Instala 'svglite' para la l\u00e1mina editable: install.packages(\"svglite\")",
           call. = FALSE)
    }
    # always drawn at A3: the sheet was laid out for that size
    # the text stays editable: whoever opens the file needs the font (a browser
    # takes it from Google Fonts)
    web <- if(letra %in% ls(.saywa_letras_env))
      paste0("https://fonts.googleapis.com/css2?family=", gsub(" ", "+", sub(" saywa$", "", letra)), ":wght@400;700")
    dis <- if(!is.null(web) && "web_fonts" %in% names(formals(svglite::svglite)))
      function(...) svglite::svglite(..., web_fonts = web) else svglite::svglite
    ggplot2::ggsave(file, plot, width = a3[1], height = a3[2], units = "cm",
                    device = dis, bg = "white")
    if(grepl(" saywa$", letra)) {
      x <- readLines(file, warn = FALSE, encoding = "UTF-8")
      writeLines(gsub(letra, sub(" saywa$", "", letra), x, fixed = TRUE), file, useBytes = TRUE)
    }
    return(invisible(file))
  }

  if(paper == "A3") {
    saywa_pdf_device(file, a3, function() print(plot), letra)
    return(invisible(file))
  }

  # A4 pdf: the A3 sheet rendered at high resolution and placed on the page
  if(!requireNamespace("png", quietly = TRUE)) {
    stop("Instala 'png' para el PDF en A4.", call. = FALSE)
  }
  tmp <- tempfile(fileext = ".png")
  on.exit(unlink(tmp), add = TRUE)
  ggplot2::ggsave(tmp, plot, width = a3[1], height = a3[2], units = "cm",
                  dpi = 300, device = "png", bg = "white")
  img <- png::readPNG(tmp)
  saywa_pdf_device(file, a4, function() grid::grid.raster(img, interpolate = TRUE))
  invisible(file)
}

# open a pdf device that works on this machine, draw, close
saywa_pdf_device <- function(file, size_cm, draw, font = NULL) {

  w <- size_cm[1] / 2.54
  h <- size_cm[2] / 2.54

  try_device <- function(open) {
    before <- grDevices::dev.cur()
    ok <- tryCatch({
      suppressWarnings(open())
      # a device that failed to load (cairo without XQuartz) opens nothing
      if(grDevices::dev.cur() == before) stop("device not opened")
      saywa_con_letra(font, draw)
      grDevices::dev.off()
      TRUE
    }, error = function(e) {
      if(grDevices::dev.cur() != before) try(grDevices::dev.off(), silent = TRUE)
      FALSE
    })
    ok && file.exists(file) && file.info(file)$size > 0
  }

  if(capabilities("cairo") &&
     try_device(function() grDevices::cairo_pdf(file, width = w, height = h))) {
    return(invisible(file))
  }

  if(Sys.info()[["sysname"]] == "Darwin" &&
     try_device(function() grDevices::quartz(type = "pdf", file = file,
                                             width = w, height = h))) {
    return(invisible(file))
  }

  if(try_device(function() grDevices::pdf(file, width = w, height = h))) {
    return(invisible(file))
  }

  stop("No se pudo crear el PDF en esta computadora.", call. = FALSE)
}
