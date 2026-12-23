# Fonts of the sheets --------------------------------------------------------------
#
# Seven families of Google Fonts travel with the package (inst/fonts, SIL Open
# Font License, cut down to the characters of Spanish and the symbols of the
# sheets), so a sheet looks the same on Windows, macOS, a server without Arial
# and without internet. Any other family of Google Fonts is downloaded once per
# session.

.saywa_letras_env <- new.env(parent = emptyenv())

saywa_letras_incluidas <- function() {
  c("Arimo", "Open Sans", "Roboto", "Roboto Condensed", "Montserrat", "Poppins", "Source Serif 4")
}

#' Letras para las laminas y los graficos
#'
#' Lista las letras que se pueden usar en [saywa_style()] y en los graficos: las
#' de Google Fonts que vienen con el paquete (funcionan sin internet), otras de
#' Google Fonts que se descargan al usarlas y las instaladas en la computadora.
#' Tambien se puede escribir el nombre de cualquier otra familia de
#' <https://fonts.google.com>.
#'
#' Arimo tiene las mismas medidas que Arial: se usa en su lugar donde Arial no
#' esta instalada, como en un servidor Linux.
#'
#' @return `data.frame` con `letra`, `origen` (`"incluida"`, `"google"` o
#'   `"computadora"`) y `uso`.
#' @export
#' @examples
#' saywa_letras_disponibles()
saywa_letras_disponibles <- function() {
  inc <- data.frame(
    letra = saywa_letras_incluidas(), origen = "incluida",
    uso = c("igual que Arial", "cl\u00e1sica y clara", "moderna", "angosta, para textos largos",
            "t\u00edtulos elegantes", "redonda y amable", "con remates, para tesis"))
  goo <- data.frame(
    letra = c("Lato", "Source Sans 3", "Nunito", "Raleway", "Inter", "Work Sans", "IBM Plex Sans", "PT Sans",
              "Barlow Condensed", "Oswald", "Merriweather", "EB Garamond", "Playfair Display", "Libre Baskerville"),
    origen = "google",
    uso = c("suave", "limpia", "redondeada", "elegante", "pantalla", "moderna", "t\u00e9cnica", "cl\u00e1sica",
            "angosta", "t\u00edtulos altos", "con remates", "libro antiguo", "t\u00edtulos con remates", "con remates"))
  sis <- if(requireNamespace("systemfonts", quietly = TRUE))
    tryCatch(unique(systemfonts::system_fonts()$family), error = function(e) character(0)) else character(0)
  pc <- c("Arial", "Arial Narrow", "Times New Roman", "Calibri", "Cambria", "Verdana", "Tahoma", "Georgia",
          "Helvetica", "Helvetica Neue", "Garamond", "Century Gothic", "Gill Sans", "Futura")
  pc <- pc[tolower(pc) %in% tolower(sis)]
  rbind(inc, goo, if(length(pc)) data.frame(letra = pc, origen = "computadora", uso = "instalada"))
}

# the family to use for `value`: itself if it is installed, registered from the
# package or downloaded from Google Fonts; "sans" if there is no way
saywa_font <- function(value) {
  if(is.null(value) || is.na(value) || !nzchar(trimws(value))) return("sans")
  value <- trimws(value)
  if(tolower(value) %in% c("sans", "serif", "mono")) return(tolower(value))
  if(!requireNamespace("systemfonts", quietly = TRUE)) return("sans")
  igual <- function(v) { i <- match(tolower(value), tolower(v)); if(is.na(i)) NULL else v[i] }

  usadas <- ls(.saywa_letras_env)
  ya <- match(tolower(sub(" saywa$", "", value)), tolower(sub(" saywa$", "", usadas)))
  if(!is.na(ya)) return(usadas[ya])
  value <- sub(" saywa$", "", value)
  inc <- igual(saywa_letras_incluidas())
  if(!is.null(inc)) return(saywa_letra_registrar(inc, saywa_letra_archivos(inc)))
  sis <- igual(tryCatch(systemfonts::system_fonts()$family, error = function(e) NULL))
  if(!is.null(sis)) return(sis)
  if(tolower(value) %in% c("arial", "helvetica", "liberation sans"))
    return(saywa_letra_registrar("Arimo", saywa_letra_archivos("Arimo")))

  f <- saywa_letra_google(value)
  if(is.null(f)) {
    warning("No se encontr\u00f3 la letra '", value, "' en la computadora ni en Google Fonts; se usa Arimo.", call. = FALSE)
    return(saywa_letra_registrar("Arimo", saywa_letra_archivos("Arimo")))
  }
  saywa_letra_registrar(value, f)
}

saywa_letra_archivos <- function(familia) {
  d <- system.file("fonts", package = "saywa")
  f <- file.path(d, paste0(gsub(" ", "", familia), "-", c("Regular", "Bold", "Italic", "BoldItalic"), ".ttf"))
  if(!nzchar(d) || !all(file.exists(f))) return(NULL)
  stats::setNames(f, c("plain", "bold", "italic", "bolditalic"))
}

# for ragg and svglite (PNG and SVG); the files are kept for the PDF
saywa_letra_registrar <- function(familia, f) {
  if(is.null(f)) return("sans")
  for(k in c(familia, paste(familia, "saywa")))
    if(exists(k, .saywa_letras_env, inherits = FALSE)) return(k)
  # another version of the family may be installed (often a variable font, that R
  # draws thin): then ours goes with a name of its own
  usa <- familia
  if(tolower(familia) %in% tolower(c(systemfonts::system_fonts()$family, systemfonts::registry_fonts()$family)))
    usa <- paste(familia, "saywa")
  if(!usa %in% systemfonts::registry_fonts()$family) {
    ok <- tryCatch({
      systemfonts::register_font(usa, plain = f[["plain"]], bold = f[["bold"]], italic = f[["italic"]],
                                 bolditalic = f[["bolditalic"]])
      TRUE
    }, error = function(e) FALSE)
    if(!ok) return("sans")
  }
  assign(usa, f, .saywa_letras_env)
  usa
}

# TTF files of a family of Google Fonts. The css of Google gives TTF links to a
# client that is not a browser. Not every family has bold or italic: from more to
# less, and what is missing uses the closest one
saywa_letra_google <- function(familia) {
  if(!requireNamespace("curl", quietly = TRUE) || !grepl("^[A-Za-z0-9 ]{2,40}$", familia)) return(NULL)
  q <- gsub(" +", "+", familia)
  for(ejes in c(":ital,wght@0,400;0,700;1,400;1,700", ":wght@400;700", "")) {
    css <- tryCatch({
      r <- saywa_letra_bajar(paste0("https://fonts.googleapis.com/css2?family=", q, ejes))
      if(r$status_code == 200) rawToChar(r$content) else NULL
    }, error = function(e) NULL)
    if(is.null(css)) next
    b <- regmatches(css, gregexpr("@font-face *\\{[^}]*\\}", css))[[1]]
    u <- sub(".*url\\(['\"]?(https://[^)'\"]+)['\"]?\\).*", "\\1", gsub("\n", " ", b))
    ok <- grepl("^https://fonts\\.gstatic\\.com/.*\\.(ttf|otf)$", u)
    if(!any(ok)) next
    b <- b[ok]; u <- u[ok]
    cara <- paste0(ifelse(grepl("font-weight: *(bold|700)", b), "bold", ""), ifelse(grepl("font-style: *italic", b), "italic", ""))
    cara[cara == ""] <- "plain"
    f <- vapply(seq_along(u), function(i) {
      a <- file.path(tempdir(), paste0("saywa_", gsub(" ", "", familia), "_", cara[i], ".ttf"))
      tryCatch({
        r <- saywa_letra_bajar(u[i])
        if(r$status_code != 200 || length(r$content) < 1000) stop("sin archivo")
        writeBin(r$content, a); a
      }, error = function(e) NA_character_)
    }, "")
    names(f) <- cara
    f <- f[!is.na(f)]
    if(!"plain" %in% names(f)) next
    toma <- function(...) { k <- intersect(c(...), names(f)); f[[k[1]]] }
    return(c(plain = f[["plain"]], bold = toma("bold", "plain"), italic = toma("italic", "plain"),
             bolditalic = toma("bolditalic", "bold", "italic", "plain")))
  }
  NULL
}

saywa_letra_bajar <- function(url) {
  h <- curl::new_handle(timeout = 20, connecttimeout = 8, useragent = "saywa R package")
  curl::curl_fetch_memory(url, handle = h)
}

# draw with a registered font in a device that only knows the installed ones
# (PDF): 'showtext' draws the letters as outlines
saywa_con_letra <- function(font, draw) {
  f <- if(!is.null(font) && exists(font, .saywa_letras_env, inherits = FALSE)) get(font, .saywa_letras_env)
  if(is.null(f)) return(draw())
  if(!requireNamespace("showtext", quietly = TRUE)) {
    warning("Para el PDF con la letra ", font, " instala 'showtext': install.packages(\"showtext\"). ",
            "Se us\u00f3 la letra del sistema.", call. = FALSE)
    return(draw())
  }
  sysfonts::font_add(font, regular = f[["plain"]], bold = f[["bold"]], italic = f[["italic"]],
                     bolditalic = f[["bolditalic"]])
  showtext::showtext_begin()
  on.exit(showtext::showtext_end(), add = TRUE)
  draw()
}
