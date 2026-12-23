test_that("the icon of the desktop is made and opens the app", {
  skip_on_cran()
  # it runs in another R: the package has to be installed
  skip_if(!file.exists(system.file("Meta", "package.rds", package = "saywa")), "saywa is not installed")
  for(p in c("shiny", "bslib", "shinydashboard", "leaflet", "DT", "readxl", "colourpicker", "writexl", "jsonlite", "curl", "httpuv")) skip_if_not_installed(p)
  sistema <- if(.Platform$OS.type == "windows") "windows" else if(Sys.info()[["sysname"]] == "Darwin") "mac" else "linux"
  d <- file.path(tempfile("escritorio "), "con espacio"); dir.create(d, recursive = TRUE)
  datos <- file.path(d, "datos")
  ico <- saywa_acceso_crear(d, datos, sistema)
  expect_true(file.exists(ico))

  puerto <- httpuv::randomPort()
  old <- Sys.getenv("SAYWA_PRUEBA", NA); Sys.setenv(SAYWA_PRUEBA = puerto)
  on.exit(if(is.na(old)) Sys.unsetenv("SAYWA_PRUEBA") else Sys.setenv(SAYWA_PRUEBA = old), add = TRUE)
  log <- file.path(datos, "saywa.log")
  if(sistema == "mac") {
    system2(shQuote(file.path(ico, "Contents", "MacOS", "SAYWA")), wait = FALSE, stdout = FALSE, stderr = FALSE)
  } else if(sistema == "windows") {
    # what the shortcut has written inside is what is run
    ps <- system2("powershell", c("-NoProfile", "-Command", shQuote(paste0(
      "$s=(New-Object -ComObject WScript.Shell).CreateShortcut('", normalizePath(ico), "'); $s.TargetPath; $s.Arguments"))), stdout = TRUE)
    expect_true(file.exists(ps[1])); expect_match(ps[2], "abrir.R", fixed = TRUE)
    system2(shQuote(ps[1]), ps[2], wait = FALSE, stdout = log, stderr = log)
  } else {
    ex <- sub("^Exec=", "", grep("^Exec=", readLines(ico), value = TRUE))
    system(paste(ex, ">", shQuote(log), "2>&1"), wait = FALSE)
  }
  pag <- ""; motivo <- ""
  for(i in 1:90) {
    pag <- tryCatch({
      z <- curl::curl_fetch_memory(paste0("http://127.0.0.1:", puerto, "/"), handle = curl::new_handle(timeout = 60, noproxy = "*"))
      motivo <- paste("HTTP", z$status_code, "-", length(z$content), "bytes"); rawToChar(z$content)
    }, error = function(e) { motivo <<- conditionMessage(e); "" })
    if(nzchar(pag)) break
    Sys.sleep(1)
  }
  if(!grepl("saywa_ui.js", pag, fixed = TRUE)) {
    # the reason, in the report itself: from outside only the last lines are seen
    reg <- if(file.exists(log)) utils::tail(readLines(log, warn = FALSE), 30) else "(no log: the icon did not start anything)"
    fail(paste(c(paste("SAYWA did not open from the icon:", motivo), paste("log:", reg)), collapse = "\n"))
  } else succeed()
  # the test does not leave it open
  for(i in 1:30) {
    vivo <- !inherits(tryCatch(curl::curl_fetch_memory(paste0("http://127.0.0.1:", puerto, "/")), error = function(e) e), "error")
    if(!vivo) break
    Sys.sleep(1)
  }
  expect_false(vivo)
})
