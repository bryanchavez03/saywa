# Opens SAYWA from the icon of the desktop made by saywa_acceso(). It looks for a
# newer version, asks before installing it, and opens the app in the browser. With
# no internet it opens the version of the computer.
local({
  mac <- Sys.info()[["sysname"]] == "Darwin"; win <- .Platform$OS.type == "windows"
  prueba <- Sys.getenv("SAYWA_PRUEBA")     # a port: automatic test, without windows
  puerto <- Sys.getenv("SAYWA_PUERTO")     # opened by the program, that has its own window
  if(nzchar(Sys.getenv("SAYWA_FOTO"))) prueba <- puerto
  options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 900)

  message("SAYWA ", tryCatch(as.character(utils::packageVersion("saywa")), error = function(e) "?"), " - ", R.version.string)

  # a message, or a question (TRUE if the answer is yes), in a window of the system
  ventana <- function(txt, pregunta = FALSE) {
    message(txt)
    if(nzchar(prueba)) return(FALSE)
    if(mac) {
      q <- gsub("\"", "'", txt, fixed = TRUE)
      r <- suppressWarnings(system2("osascript", c("-e", shQuote(paste0(
        "display dialog \"", q, "\" with title \"SAYWA\" buttons ",
        if(pregunta) "{\"Ahora no\", \"Actualizar\"} default button 2" else "{\"Aceptar\"} default button 1",
        " giving up after 60"))), stdout = TRUE, stderr = FALSE))
      return(pregunta && any(grepl("Actualizar", r)))
    }
    if(win) {
      f <- tempfile(fileext = ".ps1"); on.exit(unlink(f))
      con <- file(f, open = "wb")
      writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(enc2utf8(paste0(
        "Add-Type -AssemblyName System.Windows.Forms\n",
        "[System.Windows.Forms.MessageBox]::Show('", gsub("'", "''", txt, fixed = TRUE), "', 'SAYWA', '",
        if(pregunta) "YesNo" else "OK", "')")))), con)
      close(con)
      r <- suppressWarnings(system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", shQuote(f)), stdout = TRUE))
      return(pregunta && any(grepl("Yes", r)))
    }
    pregunta
  }

  # newer version?
  if(!nzchar(prueba)) tryCatch({
    rama <- saywa:::saywa_canal()
    viejo <- options(timeout = 6)
    d <- readLines(paste0("https://raw.githubusercontent.com/bryanchavez03/saywa/", rama, "/DESCRIPTION"), warn = FALSE)
    options(viejo)
    nueva <- sub("^Version: *", "", grep("^Version:", d, value = TRUE)[1])
    tengo <- as.character(utils::packageVersion("saywa"))
    if(utils::compareVersion(nueva, tengo) > 0 && requireNamespace("remotes", quietly = TRUE) &&
       ventana(paste0("Hay una version nueva de SAYWA: ", nueva, " (tienes la ", tengo, "). ",
                      "Se instala en un par de minutos. Quieres actualizar?"), pregunta = TRUE)) {
      # another R does it: a package in use cannot be replaced on Windows
      lib <- dirname(find.package("saywa"))
      cod <- paste0(".libPaths(", paste(deparse(.libPaths()), collapse = ""), "); options(repos = c(CRAN = 'https://cloud.r-project.org')); ",
                    "remotes::install_github('bryanchavez03/saywa', ref = '", rama, "', upgrade = 'never', lib = ", deparse(lib), ")")
      f <- tempfile(fileext = ".R"); writeLines(cod, f)
      unloadNamespace("saywa")
      est <- system2(file.path(R.home("bin"), "Rscript"), shQuote(f))
      ventana(if(est == 0) paste0("Listo: SAYWA ", nueva, " instalado. Se abre ahora.") else
        "No se pudo actualizar. SAYWA se abre con la version que ya tienes; intentalo otro dia.")
    }
  }, error = function(e) message("Sin buscar version nueva: ", conditionMessage(e)))

  options(saywa.escritorio = !nzchar(puerto))
  # the automatic test closes it by itself
  if(nzchar(prueba) && !nzchar(puerto)) later::later(function() shiny::stopApp(), 25)
  tryCatch(
    if(nzchar(prueba)) saywa::saywa(port = as.integer(prueba), launch.browser = FALSE) else
      if(nzchar(puerto)) saywa::saywa(port = as.integer(puerto), launch.browser = FALSE) else
      saywa::saywa(port = httpuv::randomPort(), launch.browser = TRUE),
    error = function(e) {
      ventana(paste0("SAYWA no se pudo abrir: ", conditionMessage(e)))
      quit(save = "no", status = 1)
    })
})
