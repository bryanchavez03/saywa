# Icon of the desktop --------------------------------------------------------------

# branch of GitHub where the desktop icon looks for new versions
saywa_canal <- function() getOption("saywa.canal", "v030")

#' Icono de SAYWA en el escritorio
#'
#' Crea en el escritorio un icono que abre SAYWA con doble clic, sin abrir R ni
#' RStudio. Funciona en Mac, Windows y Linux. La app corre en la computadora: no
#' gasta el servidor de la web ni tiene su limite de tiempo.
#'
#' Al abrir, busca en GitHub si hay una version nueva y pregunta antes de
#' instalarla. Sin internet se abre la version instalada (los mapas y las
#' imagenes de satelite si necesitan internet). SAYWA se cierra solo al cerrar la
#' pestana del navegador.
#'
#' Si actualizas o cambias de lugar el programa R, vuelve a correr
#' `saywa_acceso()` para renovar el icono.
#'
#' @param carpeta Carpeta donde se crea el icono. `NULL`: el escritorio.
#'
#' @return La ruta del icono, invisible.
#' @export
#' @examples
#' \dontrun{
#' saywa_acceso()
#' }
saywa_acceso <- function(carpeta = NULL) {
  sistema <- if(.Platform$OS.type == "windows") "windows" else if(Sys.info()[["sysname"]] == "Darwin") "mac" else "linux"
  if(is.null(carpeta)) carpeta <- saywa_escritorio(sistema)
  if(!dir.exists(carpeta)) stop("No existe la carpeta ", carpeta, call. = FALSE)
  datos <- tools::R_user_dir("saywa", "data")
  out <- saywa_acceso_crear(carpeta, datos, sistema)
  message("Listo: SAYWA est\u00e1 en ", out, "\n\u00c1brelo con doble clic.")
  invisible(out)
}

saywa_escritorio <- function(sistema) {
  d <- ""
  # with OneDrive the desktop of Windows is in another folder
  if(sistema == "windows") d <- tryCatch(suppressWarnings(system2("powershell", c("-NoProfile", "-Command",
    shQuote("[Console]::OutputEncoding=[Text.Encoding]::UTF8; [Environment]::GetFolderPath('Desktop')")), stdout = TRUE))[1], error = function(e) "")
  if(sistema == "linux" && nzchar(Sys.which("xdg-user-dir"))) d <- system2("xdg-user-dir", "DESKTOP", stdout = TRUE)[1]
  Encoding(d) <- "UTF-8"
  if(is.na(d) || !nzchar(d) || !dir.exists(d)) d <- path.expand(if(sistema == "windows") file.path(Sys.getenv("USERPROFILE"), "Desktop") else "~/Desktop")
  d
}

saywa_acceso_crear <- function(carpeta, datos, sistema) {
  dir.create(datos, recursive = TRUE, showWarnings = FALSE)
  org <- system.file("escritorio", package = "saywa")
  # the packages of this R, whatever the icon finds in its environment
  abrir <- file.path(normalizePath(datos), "abrir.R")
  con <- file(abrir, open = "wb")
  writeLines(enc2utf8(c(paste0(".libPaths(", paste(deparse(normalizePath(.libPaths(), "/")), collapse = ""), ")"),
                        readLines(file.path(org, "abrir.R"), encoding = "UTF-8", warn = FALSE))), con, useBytes = TRUE)
  close(con)
  rscript <- file.path(R.home("bin"), if(sistema == "windows") "Rscript.exe" else "Rscript")
  registro <- file.path(normalizePath(datos), "saywa.log")

  if(sistema == "mac") {
    app <- file.path(normalizePath(carpeta), "SAYWA.app")
    unlink(app, recursive = TRUE)
    dir.create(file.path(app, "Contents", "MacOS"), recursive = TRUE)
    dir.create(file.path(app, "Contents", "Resources"))
    file.copy(file.path(org, "saywa.icns"), file.path(app, "Contents", "Resources", "saywa.icns"))
    writeLines(c('<?xml version="1.0" encoding="UTF-8"?>',
      '<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">',
      '<plist version="1.0"><dict>',
      '<key>CFBundleName</key><string>SAYWA</string>',
      '<key>CFBundleDisplayName</key><string>SAYWA</string>',
      '<key>CFBundleIdentifier</key><string>io.github.bryanchavez03.saywa</string>',
      paste0('<key>CFBundleShortVersionString</key><string>', utils::packageVersion("saywa"), '</string>'),
      '<key>CFBundlePackageType</key><string>APPL</string>',
      '<key>CFBundleExecutable</key><string>SAYWA</string>',
      '<key>CFBundleIconFile</key><string>saywa</string>',
      # without a window of its own: it does not stay jumping in the Dock
      '<key>LSUIElement</key><true/>',
      '</dict></plist>'), file.path(app, "Contents", "Info.plist"))
    exe <- file.path(app, "Contents", "MacOS", "SAYWA")
    writeLines(c("#!/bin/bash",
      "# programs opened from the Finder come without a language: accents would break",
      'export LANG="${LANG:-en_US.UTF-8}"',
      'export PATH="$PATH:/usr/local/bin:/opt/homebrew/bin"',
      paste0("R_SAYWA=", shQuote(rscript)),
      "# if R was updated, the one that there is now",
      'for r in "$R_SAYWA" /Library/Frameworks/R.framework/Resources/bin/Rscript /usr/local/bin/Rscript /opt/homebrew/bin/Rscript; do',
      '  [ -x "$r" ] && break', "done",
      'if [ ! -x "$r" ]; then',
      "  osascript -e 'display dialog \"No se encontr\u00f3 R. Inst\u00e1lalo desde cran.r-project.org y vuelve a abrir SAYWA.\" with title \"SAYWA\" buttons {\"Aceptar\"}'",
      "  exit 1", "fi",
      '[ -z "$SAYWA_PRUEBA" ] && osascript -e \'display notification "Abriendo... se ver\u00e1 en tu navegador" with title "SAYWA"\'',
      paste0('exec "$r" --no-save --no-restore ', shQuote(abrir), " > ", shQuote(registro), " 2>&1")), exe, useBytes = TRUE)
    Sys.chmod(exe, "755")
    return(app)
  }

  if(sistema == "windows") {
    lnk <- file.path(normalizePath(carpeta), "SAYWA.lnk")
    file.copy(file.path(org, "saywa.ico"), file.path(datos, "saywa.ico"), overwrite = TRUE)
    w <- function(p) gsub("'", "''", normalizePath(p, "\\", mustWork = FALSE), fixed = TRUE)
    ps <- tempfile(fileext = ".ps1"); on.exit(unlink(ps), add = TRUE)
    txt <- paste0("$s = (New-Object -ComObject WScript.Shell).CreateShortcut('", w(lnk), "')\r\n",
      "$s.TargetPath = '", w(rscript), "'\r\n",
      "$s.Arguments = '--no-save --no-restore \"", w(abrir), "\"'\r\n",
      "$s.WorkingDirectory = '", w(datos), "'\r\n",
      "$s.IconLocation = '", w(file.path(datos, "saywa.ico")), "'\r\n",
      "$s.Description = 'SAYWA: del dise\u00f1o experimental al terreno'\r\n",
      # the black window stays small in the task bar
      "$s.WindowStyle = 7\r\n$s.Save()\r\n")
    con <- file(ps, open = "wb"); writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(enc2utf8(txt))), con); close(con)
    system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", shQuote(ps)), stdout = TRUE, stderr = TRUE)
    if(!file.exists(lnk)) stop("Windows no dej\u00f3 crear el icono en ", carpeta, ". Prueba con otra carpeta.", call. = FALSE)
    return(lnk)
  }

  dsk <- file.path(normalizePath(carpeta), "saywa.desktop")
  file.copy(file.path(org, "saywa.png"), file.path(datos, "saywa.png"), overwrite = TRUE)
  writeLines(c("[Desktop Entry]", "Type=Application", "Name=SAYWA",
               paste0("Exec=\"", rscript, "\" --no-save --no-restore \"", abrir, "\""),
               paste0("Icon=", file.path(normalizePath(datos), "saywa.png")), "Terminal=false"), dsk)
  Sys.chmod(dsk, "755")
  dsk
}
