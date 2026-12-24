# -------------------------------------------------------------------------
# SAYWA app: server
# -------------------------------------------------------------------------

library(shiny)
library(saywa)

# background process for the map sheet --------------------------------------

use_mirai <- requireNamespace("mirai", quietly = TRUE) && isTRUE(getOption("saywa.mirai", TRUE))
# on the web (1 GB for everybody) the reader of images keeps 5 % of the memory of the
# whole machine, that is much more than ours: 32 MB are enough
if(tryCatch(utils::getFromNamespace("saywa_ligero", "saywa")(), error = function(e) FALSE)) {
  Sys.setenv(GDAL_CACHEMAX = "32")
  if(requireNamespace("terra", quietly = TRUE)) try({ terra::gdalCache(32); terra::terraOptions(memmax = 0.06, progress = 0) }, silent = TRUE)
}
has_task_button <- utils::packageVersion("bslib") >= "0.7.0"
sheet_timeout <- getOption("saywa.sheet_timeout", 360)   # seconds

if(use_mirai) {
  # one worker is enough on shinyapps.io; if the app was stopped badly in this
  # R session the old daemons are still set and are reset first
  # on a computer, two (the sheet and the soil do not wait for each other) and one
  # more only for Sentinel-2, that has its own helpers
  en_web <- identical(Sys.getenv("R_CONFIG_ACTIVE"), "shinyapps")
  obreros <- if(en_web) 1 else 2
  ok <- tryCatch({ mirai::daemons(obreros); TRUE }, error = function(e) {
    try(mirai::daemons(0), silent = TRUE)
    tryCatch({ mirai::daemons(obreros); TRUE }, error = function(e) FALSE)
  })
  if(isTRUE(ok)) shiny::onStop(function() mirai::daemons(0)) else use_mirai <- FALSE
  if(use_mirai && !en_web) {
    ok <- tryCatch({ try(mirai::daemons(0, .compute = "saywa_ndvi"), silent = TRUE); mirai::daemons(1, .compute = "saywa_ndvi"); TRUE }, error = function(e) FALSE)
    if(isTRUE(ok)) shiny::onStop(function() mirai::daemons(0, .compute = "saywa_ndvi")) else en_web <- TRUE
  }
}

# scenes of Sentinel-2 read at the same time by the worker that looks for them
saywa_hilos_app <- if(use_mirai && !en_web) getOption("saywa.hilos", {
  k <- suppressWarnings(parallel::detectCores()); if(is.na(k)) k <- 2L
  as.integer(max(2, min(4, k - 1))) }) else 1L
saywa_pozo <- if(saywa_hilos_app > 1) "saywa_ndvi" else "default"

# saywa opened with devtools::load_all(): the worker must load the same code,
# not the installed package (it would build the sheet with the old version)
saywa_dev_path <- tryCatch({
  if(requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("saywa"))
    getNamespaceInfo("saywa", "path") else NULL
}, error = function(e) NULL)

# builds the sheet and a light preview; runs inside the worker, so it only
# uses saywa:: and returns plain values (plot, preview file, warnings)
saywa_build_sheet <- function(args) {
  # The worker is a plain R process: when ggplot/cowplot measure text with no
  # device open, R opens its default pdf() device, which only knows PostScript
  # fonts and warns "font family 'Arial' not found in PostScript font
  # database". A png device knows the system fonts (Arial) and measures right.
  # ragg knows every installed font (Arial on Windows); the Windows png()
  # device only knows "sans", "serif" and "mono" and warns "font family not
  # found in Windows font database"
  open_png <- if(requireNamespace("ragg", quietly = TRUE)) {
    function(file, ...) ragg::agg_png(file, ...)
  } else {
    function(file, ...) grDevices::png(file, ...)
  }
  old_device <- options(device = function(...) open_png(tempfile(fileext = ".png"), ...))
  open_png(tempfile(fileext = ".png"), width = 42, height = 29.7, units = "cm", res = 72)
  measuring <- grDevices::dev.cur()
  on.exit({
    if(measuring %in% grDevices::dev.list()) grDevices::dev.off(measuring)
    options(old_device)
  }, add = TRUE)

  # anything else of this kind is only about text metrics, not the map
  font_warning <- function(w) grepl("font database|font family", conditionMessage(w))

  # progress for the bar of Mapa terreno: "fraction|message" in a small file
  avance <- function(p, m) {
    if(!is.null(args$progreso)) try(writeLines(sprintf("%.2f|%s", p, m), args$progreso), silent = TRUE)
    if(is.function(args$enviar)) try(args$enviar(p, m), silent = TRUE)
  }
  old_prog <- options(saywa.progress = avance)
  on.exit(options(old_prog), add = TRUE)
  avance(0.05, "Iniciando")
  if(!is.null(args$dev_path) && !"saywa" %in% loadedNamespaces())
    suppressMessages(pkgload::load_all(args$dev_path, quiet = TRUE, export_all = FALSE,
                                       helpers = FALSE, attach_testthat = FALSE))

  warnings <- character(0)
  plot <- withCallingHandlers(
    if(identical(args$tipo, "plano")) {
      do.call(saywa:::saywa_plano, c(args$plano, args$common))
    } else if(identical(args$tipo, "ndvi")) {
      x <- saywa::saywa_ndvi(args$georef, radio = args$radio, nubes = args$nubes, despejado = isTRUE(args$despejado),
                             indice = if(is.null(args$indice)) "ndvi" else args$indice)
      do.call(saywa::saywa_ndvi_map, c(list(x), args$common))
    } else {
      do.call(saywa::saywa_map, c(args$map, args$common))
    },
    warning = function(w) {
      if(!font_warning(w) && !grepl("GDAL|vsicurl|TIFFRead|TIFFFill", conditionMessage(w))) warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  avance(0.92, "Dibujando la vista previa")
  preview <- tempfile(fileext = ".png")
  withCallingHandlers(
    ggplot2::ggsave(preview, plot, width = 42, height = 29.7, units = "cm",
                    dpi = 130, bg = "white",
                    device = if(requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"),
    warning = function(w) if(font_warning(w)) invokeRestart("muffleWarning"))
  try(ggplot2::set_last_plot(NULL), silent = TRUE)
  avance(1, "Listo")
  list(plot = plot, preview = preview, warnings = warnings, tipo = args$tipo)
}
# only base R and saywa inside: the worker does not need this file's objects
environment(saywa_build_sheet) <- globalenv()

# opened from the icon of the desktop: it closes by itself when the last tab is
# closed (after a while, so that reloading the page does not close it)
sesiones <- 0

function(input, output, session) {

  # an unexpected error in an observer closes the whole session in Shiny, with all the
  # work of the user: here it is said and the app goes on. req() keeps its own way
  a_salvo <- function(expr) tryCatch(expr, error = function(e) {
    if(inherits(e, "shiny.silent.error")) stop(e)
    message("SAYWA, error evitado: ", conditionMessage(e))
    showNotification(paste0(if(identical(isolate(input$lang), "en")) "That could not be done and nothing was lost. Check the last value you changed. Detail: " else
      "No se pudo hacer eso, pero no perdiste nada. Revisa el \u00faltimo dato que cambiaste. Detalle: ",
      substr(conditionMessage(e), 1, 160)), id = "a_salvo", type = "error", duration = 10)
    invisible(NULL)
  })
  observe <- function(x, ...) {
    x <- substitute(x); donde <- parent.frame()
    shiny::observe(bquote(.(a_salvo)(.(x))), env = donde, quoted = TRUE, ...)
  }
  observeEvent <- function(eventExpr, handlerExpr, ...) {
    ev <- substitute(eventExpr); h <- substitute(handlerExpr); donde <- parent.frame()
    shiny::observeEvent(bquote(.(a_salvo)(.(ev))), bquote(.(a_salvo)(.(h))), event.env = donde, handler.env = donde,
                        event.quoted = TRUE, handler.quoted = TRUE, ...)
  }

  if(isTRUE(getOption("saywa.escritorio"))) {
    sesiones <<- sesiones + 1
    session$onSessionEnded(function() {
      sesiones <<- sesiones - 1
      later::later(function() if(sesiones <= 0) stopApp(), getOption("saywa.escritorio_espera", 20))
    })
  }

  # first zoom where a plot of `lado` metres is ~30 px wide on screen
  label_zoom <- function(lado) {
    m_px <- function(z) 156543 * cos(isolate(input$lat) * pi / 180) / 2^z
    z <- which(lado / m_px(0:22) >= 30)
    if(length(z)) max(min(z) - 1, 15) else 22
  }

  # uploaded files (fieldbook, soil samples): the last uploaded or the one
  # that came in an opened project
  fb_file <- reactiveVal(NULL); lote_arch <- reactiveVal(NULL)
  observeEvent(input$file, fb_file(input$file))
  observeEvent(input$lote_file, lote_arch(input$lote_file))

  # design with inti: the field book goes into the same flow as an uploaded Excel
  observeEvent(input$dis_crear, {
    if(!requireNamespace("inti", quietly = TRUE))
      return(showNotification('Instala el paquete inti: install.packages("inti")', type = "error"))
    niveles <- function(x) {
      v <- unique(trimws(strsplit(if(is.null(x)) "" else x, "[,\n]")[[1]])); v[nzchar(v)]
    }
    niv <- niveles(input$dis_niveles)
    if(length(niv) < 2)
      return(showNotification("Escribe al menos 2 tratamientos.", type = "warning"))
    fac <- trimws(input$dis_factor)
    if(!nzchar(fac)) fac <- "tratamiento"
    fs <- stats::setNames(list(niv), fac)
    niv2 <- niveles(input$dis_niveles2)
    if(input$dis_tipo == "latino") niv2 <- character(0)
    if(length(niv2)) {
      fac2 <- trimws(input$dis_factor2)
      fs[[if(nzchar(fac2)) fac2 else "factor2"]] <- niv2
    }
    if(input$dis_tipo == "divididas" && length(fs) < 2)
      return(showNotification("Parcelas divididas necesita el segundo factor (la subparcela).", type = "warning"))
    semilla <- if(isTRUE(is.finite(input$dis_semilla))) as.integer(input$dis_semilla) else sample.int(1e5, 1)
    d <- tryCatch(saywa::saywa_diseno(fs, tipo = input$dis_tipo, rep = input$dis_rep,
                                      filas = if(isTRUE(is.finite(input$dis_filas))) input$dis_filas else NA,
                                      semilla = semilla, proyecto = input$dis_proyecto),
                  error = function(e) e)
    if(inherits(d, "error")) return(showNotification(conditionMessage(d), type = "error"))
    # degrees of freedom of the error: few of them, and only big differences show
    t <- prod(lengths(fs)); r <- if(input$dis_tipo == "latino") length(niv) else input$dis_rep
    gle <- switch(input$dis_tipo, crd = t * (r - 1), rcbd = (t - 1) * (r - 1), latino = (t - 1) * (t - 2),
                  divididas = (length(niv) - 1) * (r - 1))
    f <- tempfile("diseno_saywa", fileext = ".xlsx")
    writexl::write_xlsx(list(fb = as.data.frame(d), info = attr(d, "info")), f)
    session$sendInputMessage("source", list(value = "excel"))
    session$sendInputMessage("gsheet_tab", list(value = "fb"))
    fb_file(list(name = "diseno_saywa.xlsx", datapath = f))
    showNotification(sprintf("Dise\u00f1o creado: %d parcelas (semilla %d, para repetir el sorteo). Ya aparece en el terreno.",
                             nrow(d), semilla), type = "message", duration = 8)
    if(gle < 12)
      showNotification(sprintf("El error%s tendr\u00e1 solo %d grados de libertad: con menos de 12 el ensayo detecta \u00fanicamente diferencias grandes. Considera m\u00e1s repeticiones.",
                               if(input$dis_tipo == "divididas") " de la parcela principal" else "", as.integer(gle)),
                       type = "warning", duration = 12)
  })

  # evaluation sheet: the plots in the order they are walked in the field (row
  # by row, turning at each end) and an empty column per variable
  output$dis_hoja <- downloadHandler(
    filename = function() paste0("hoja_evaluacion_", input$dis_proyecto, ".xlsx"),
    content = function(file) {
      fb <- as.data.frame(fieldbook())
      if(all(c("rows", "cols") %in% names(fb))) {
        r <- as.numeric(fb$rows)
        cc <- as.numeric(fb$cols)
        fb <- fb[order(r, ifelse(r %% 2 == 1, cc, -cc)), , drop = FALSE]
      }
      # every column of the design goes in: without the second factor or the block
      # the analysis cannot be done later
      keep <- names(fb)[!names(fb) %in% c("sort", "ntreat")]
      hoja <- fb[, keep, drop = FALSE]
      vars <- trimws(strsplit(input$dis_vars, ",")[[1]])
      vars <- unique(vars[nzchar(vars)])
      if(!length(vars)) vars <- "variable_1"
      np <- if(isTRUE(is.finite(input$dis_plantas))) max(1, min(50, round(input$dis_plantas))) else 1
      if(np > 1) {
        hoja <- hoja[rep(seq_len(nrow(hoja)), each = np), , drop = FALSE]
        hoja$planta <- rep(seq_len(np), length.out = nrow(hoja))
      }
      for(v in vars) hoja[[v]] <- NA_character_
      hoja$observaciones <- NA_character_
      hoja <- cbind(orden = seq_len(nrow(hoja)), hoja)
      writexl::write_xlsx(list(evaluacion = hoja), file)
    })

  output$dis_xlsx <- downloadHandler(
    filename = function() paste0("fieldbook_", input$dis_proyecto, ".xlsx"),
    content = function(file) {
      req(fb_file())
      file.copy(fb_file()$datapath, file)
    })


  # ANOVA of the field book: numeric columns are the variables, the others the
  # treatment and the block (agricolae: Tukey, Duncan, LSD)
  observeEvent(fieldbook(), {
    d <- as.data.frame(fieldbook())
    low <- tolower(names(d))
    sist <- names(d)[low %in% c("plots", "plot", "parcela", "rows", "cols", "row", "col", "fila", "columna", "block",
                                "bloque", "rep", "repeticion", "ntreat", "sort", "qrcode", "design", "orden", "planta")]
    tip <- lapply(d, saywa:::saywa_es_num)
    es <- vapply(tip, `[[`, logical(1), "num"); vacias <- names(d)[vapply(tip, `[[`, logical(1), "vacia")]
    raro <- Filter(length, lapply(tip, `[[`, "raros"))
    # mostly numbers with a loose text: still a variable, the text is left out
    num <- setdiff(names(d)[es | names(d) %in% names(raro)], sist)
    fac <- setdiff(names(d), c(num, sist, vacias))
    # doses written as numbers (0, 50, 100) are treatments too: few values, repeated
    dosis <- num[vapply(num, function(k) { u <- length(unique(d[[k]][!is.na(d[[k]])])); u >= 2 && u <= nrow(d) / 2 && u <= 30 }, logical(1))]
    updateSelectInput(session, "an_var", choices = num,
                      selected = c(setdiff(num, dosis), num)[1])
    # a design just made has no data yet: that is not a problem
    if(!length(num) && nrow(d) > 0 && !identical(isolate(input$dis_paso), "disenar"))
      showNotification(paste("El fieldbook no tiene variables con datos para el ANOVA.",
                             "Llena en la Hoja de evaluaci\u00f3n una columna con n\u00fameros (por ejemplo rendimiento) y s\u00fabela."),
                       type = "warning", duration = 10)
    if(length(raro))
      showNotification(paste0("Hay textos entre los n\u00fameros y no entrar\u00e1n al an\u00e1lisis: ",
                              paste(sprintf("%s (%s)", names(raro), vapply(raro, function(v) paste(utils::head(v, 3), collapse = ", "), "")), collapse = "; ")),
                       type = "warning", duration = 12)
    dis <- if("design" %in% low) tolower(as.character(d[[which(low == "design")[1]]][1])) else ""
    trts <- c(fac, dosis)
    obs <- grepl("^(obs|observ|nota|coment|fecha)", tolower(trts))
    trts <- c(trts[!obs], trts[obs])
    t1 <- intersect(c(if(dis %in% c("", NA)) fill_col(), trts), trts)[1]
    # a second factor is proposed when it crosses evenly with the first (every
    # combination, the same number of times); a dose written as a number is one
    cruza <- function(k) {
      z <- table(d[[t1]], d[[k]])
      ncol(z) > 1 && all(z > 0) && length(unique(as.vector(z))) == 1
    }
    t2 <- if(is.na(t1) || isTRUE(dis == "latino")) character(0) else Filter(cruza, setdiff(trts[!obs[order(obs)]], t1))
    if(length(intersect(t2[1], num)))
      updateSelectInput(session, "an_var", choices = num, selected = c(setdiff(num, dosis), "")[1])
    updateSelectInput(session, "an_trat", choices = trts, selected = t1)
    updateSelectInput(session, "an_trat2", choices = c("Ninguno" = "", trts), selected = if(length(t2)) t2[1] else "")
    pick <- function(...) { i <- match(c(...), low); i <- i[!is.na(i)]; if(length(i)) names(d)[i[1]] else "" }
    # "rep" of a completely randomized design is not a block
    blk <- pick("block", "bloque", if(!isTRUE(dis == "crd")) c("rep", "repeticion"))
    updateSelectInput(session, "an_bloque", choices = names(d), selected = blk)
    updateSelectInput(session, "an_fila", choices = names(d), selected = pick("rows", "row", "fila"))
    updateSelectInput(session, "an_col", choices = names(d), selected = pick("cols", "col", "columna"))
    updateSelectInput(session, "an_parcela", choices = c("No tengo esa columna" = "", names(d)),
                      selected = pick("plots", "plot", "parcela", "qrcode"))
    updateSelectInput(session, "an_diseno",
                      selected = if(isTRUE(dis %in% c("latino", "lsd"))) "latino" else if(isTRUE(dis == "divididas")) "divididas"
                                 else if(isTRUE(dis == "crd") || !nzchar(blk)) "dca" else "dbca")
  })

  # Cerrar diseno: quita el fieldbook y los resultados (no borra archivos)
  an_ok <- reactiveVal(FALSE)
  observeEvent(input$an_go, an_ok(TRUE), priority = 10)
  observeEvent(input$dis_cerrar, {
    showModal(modalDialog(
      title = tr("Cerrar el dise\u00f1o", "Close the design"),
      tr("Se quitan el fieldbook cargado y los resultados del an\u00e1lisis. No se borra ning\u00fan archivo de tu computadora.",
         "The loaded fieldbook and the analysis results are removed. No file on your computer is deleted."),
      footer = tagList(modalButton(tr("Cancelar", "Cancel")),
                       actionButton("dis_cerrar_ok", tr("Cerrar", "Close"), class = "btn-danger")),
      easyClose = TRUE))
  })
  observeEvent(input$dis_cerrar_ok, {
    removeModal()
    an_ok(FALSE)
    fb_file(NULL)
    updateTextInput(session, "gsheet_url", value = "")
    session$sendCustomMessage("saywa-reset-file", "file")
    showNotification("Dise\u00f1o cerrado. Puedes crear o subir otro.", type = "message")
  })

  anova_res <- eventReactive(input$an_go, {
    d <- as.data.frame(fieldbook())
    req(input$an_var %in% names(d), input$an_trat %in% names(d))
    v <- function(x) if(is.null(x) || !nzchar(x) || !x %in% names(d)) NULL else x
    dis <- input$an_diseno
    x <- tryCatch(saywa::saywa_anova(
      d, input$an_var, input$an_trat, factor2 = if(dis != "latino") v(input$an_trat2),
      bloque = if(dis %in% c("dbca", "divididas")) v(input$an_bloque),
      fila = if(dis == "latino") v(input$an_fila), columna = if(dis == "latino") v(input$an_col),
      parcela = v(input$an_parcela), diseno = dis, prueba = input$an_prueba,
      transformar = input$an_transf), error = function(e) e)
    if(inherits(x, "error")) {
      showNotification(conditionMessage(x), type = "error", duration = 12)
      return(NULL)
    }
    ef <- stats::setNames(names(x$medias), x$nombres[names(x$medias)])
    updateSelectInput(session, "an_efecto", choices = ef, selected = x$principal)
    x
  })
  an_x <- reactive({ r <- if(isTRUE(an_ok())) anova_res(); req(r); r })
  an_ef <- reactive({ r <- an_x(); if(isTRUE(input$an_efecto %in% names(r$medias))) input$an_efecto else r$principal })
  output$an_varios <- reactive({ r <- if(isTRUE(an_ok())) anova_res(); length(r$medias) > 1 })
  outputOptions(output, "an_varios", suspendWhenHidden = FALSE)

  output$an_res <- renderUI({
    r <- an_x()
    np <- r$prueba == "noparam"
    cv <- if(np) "" else if(length(r$cv) == 2) sprintf(", CV(a) = %.1f %%, CV(b) = %.1f %%", r$cv[1], r$cv[2]) else sprintf(", CV = %.1f %%", r$cv)
    sig <- function(p, n) sprintf(if(isTRUE(p < 0.05)) "Hay diferencias significativas entre %s (p < 0.05)."
                                  else "No se detectaron diferencias significativas entre %s (p \u2265 0.05).", n)
    frases <- if(length(r$medias) == 1) sig(r$p, "tratamientos") else
      c(if(r$principal != "AB") vapply(c("A", "B"), function(q) sig(r$p_efectos[[q]], paste("los niveles de", r$nombres[[q]])), ""))
    tagList(
      tags$h5(class = "mt-3", sprintf("%s: %d parcelas%s", r$variable, r$n, cv)),
      lapply(frases, tags$p, class = "mb-1"),
      if(length(r$notas)) div(class = "border rounded bg-light text-dark small py-2 px-2 my-2", tags$ul(class = "mb-0", lapply(r$notas, tags$li))),
      tags$small(class = "text-muted",
                 sprintf("%s (\u03b1 = 0.05). Las que comparten letra no difieren.", r$metodo)))
  })
  r3 <- function(d) { k <- vapply(d, is.double, logical(1)); d[k] <- lapply(d[k], function(v) round(v, 3)); d }
  output$an_tabla <- renderTable(r3(an_x()$tabla), na = "", digits = 3)
  output$an_medias <- renderTable({
    m <- an_x()$medias[[an_ef()]]; m$max <- NULL
    names(m) <- c(tratamiento = "Tratamiento", n = "n", media = "Media", de = "Desv. est\u00e1ndar", ee = "Error est\u00e1ndar",
                  mediana = "Mediana", rango_medio = "Rango medio", media_ajustada = "Media ajustada", grupo = "Grupo")[names(m)]
    m
  }, na = "", digits = 2)

  an_fig <- reactive({
    r <- an_x(); q <- an_ef()
    d <- r$datos; res <- r$medias[[q]]
    d$trat <- factor(d[[q]], levels = res$tratamiento)
    res$trat <- factor(res$tratamiento, levels = res$tratamiento)
    rango <- max(diff(range(d$yo)), 1e-9)
    fp <- function(p) if(p < 0.001) "< 0.001" else sprintf("= %.3f", p)
    np <- r$prueba == "noparam"
    sub <- if(np) sprintf("%s: \u03c7\u00b2(%d) = %.2f, p %s, %s = %.2f", r$tabla$Prueba, r$gl[1], r$est, fp(r$p),
                          if(r$diseno == "dca") "\u03b5\u00b2" else "W de Kendall", r$efecto)
    else {
      i <- match(r$nombres[[q]], r$tabla$Fuente)
      e <- if(r$diseno == "divididas" && q == "A") "Error (a)" else if(r$diseno == "divididas") "Error (b)" else "Error"
      sprintf("ANOVA: F(%d, %d) = %.2f, p %s", r$tabla$GL[i], r$tabla$GL[match(e, r$tabla$Fuente)], r$tabla$F[i], fp(r$p_efectos[[q]]))
    }
    g <- if(identical(input$an_tipo, "barras")) {
      ggplot2::ggplot(res, ggplot2::aes(trat, media, fill = trat)) +
        ggplot2::geom_col(width = 0.7) +
        ggplot2::geom_errorbar(ggplot2::aes(ymin = media - ee, ymax = media + ee), width = 0.2, na.rm = TRUE) +
        ggplot2::geom_text(ggplot2::aes(y = ifelse(is.na(ee), media, media + ee), label = grupo), vjust = -0.6, size = 5) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(if(any(res$media < 0)) 0.05 else 0, 0.12)))
    } else {
      ggplot2::ggplot(d, ggplot2::aes(trat, yo)) +
        ggplot2::geom_boxplot(outlier.shape = NA, width = 0.35, fill = NA, linewidth = 0.6) +
        ggplot2::geom_jitter(ggplot2::aes(colour = trat), width = 0.12, height = 0, size = 2.6, alpha = 0.6) +
        ggplot2::geom_text(data = res, ggplot2::aes(y = max + rango * 0.08, label = grupo), size = 5)
    }
    pie <- paste0("Letras iguales: sin diferencia significativa (\u03b1 = 0.05). ", r$metodo,
                  if(q == "AB" && r$diseno == "divididas") paste0(", dentro de cada nivel de ", r$nombres[["A"]]) else "",
                  if(identical(input$an_tipo, "barras")) ". Barras: \u00b1 error est\u00e1ndar" else "")
    g + ggplot2::labs(x = r$nombres[[q]], y = r$variable, subtitle = sub, caption = pie) +
      ggplot2::theme_minimal(base_size = 13) +
      ggplot2::theme(legend.position = "none", panel.grid.minor = ggplot2::element_blank(),
                     axis.text.x = if(nrow(res) > 6 || max(nchar(res$tratamiento)) > 14) ggplot2::element_text(angle = 40, hjust = 1),
                     axis.title = ggplot2::element_text(face = "bold"))
  })
  # a chart in a closed section can report a width of zero: it waits to be seen (the
  # device cannot draw it and filled the console with errors)
  ancho <- function(id) function() { w <- session$clientData[[paste0("output_", id, "_width")]]; req(is.numeric(w), w > 20); w }
  output$an_plot <- renderPlot(width = ancho("an_plot"), expr = an_fig(), res = 90)
  output$an_png <- downloadHandler(
    filename = function() paste0("anova_", input$an_var, ".png"),
    content = function(file) ggplot2::ggsave(file, an_fig(), width = 18, height = 12, units = "cm", dpi = 600, bg = "white"))

  output$an_sup <- renderUI({
    r <- an_x()
    if(is.null(r$supuestos)) return(tags$p(class = "text-muted", "La prueba no param\u00e9trica no pide normalidad ni varianzas iguales."))
    tags$p(r$supuestos$dictamen)
  })
  output$an_diag <- renderPlot(width = ancho("an_diag"), expr = {
    r <- an_x(); req(r$residuos)
    pv <- function(p) if(is.na(p)) "sin calcular" else sprintf("p = %.3f", p)
    op <- par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
    on.exit(par(op))
    hist(r$residuos, main = sprintf("Residuos (Bartlett %s)", pv(r$supuestos$bartlett)),
         xlab = "Residuo", ylab = "Frecuencia", col = "#c9d6e6", border = "white")
    qqnorm(r$residuos, main = sprintf("Normalidad Q-Q (Shapiro %s)", pv(r$supuestos$shapiro)),
           xlab = "Cuantiles te\u00f3ricos", ylab = "Residuos", pch = 19, col = "#325d88")
    qqline(r$residuos, col = "#d9534f", lwd = 2)
  })

  output$an_xlsx <- downloadHandler(
    filename = function() paste0("anova_", input$an_var, ".xlsx"),
    content = function(file) {
      r <- an_x()
      hojas <- list(anova = r$tabla)
      for(q in names(r$medias)) {
        n <- c(A = "medias_A", B = "medias_B", AB = "medias_AxB")[[q]]
        m <- r$medias[[q]]; m$max <- NULL
        hojas[[n]] <- m; hojas[[sub("medias", "pares", n)]] <- r$pares[[q]]
      }
      dd <- r$datos[setdiff(names(r$datos), c("pa", "y", "AB"))]
      names(dd) <- c(A = r$nombres[["A"]], B = if("B" %in% names(r$nombres)) r$nombres[["B"]] else "B", bl = "bloque",
                     fi = "fila", co = "columna", yo = r$variable)[names(dd)]
      hojas$datos_por_parcela <- dd
      hojas$notas <- data.frame(nota = c(paste("M\u00e9todo:", r$metodo), if(!is.null(r$supuestos)) r$supuestos$dictamen, r$notas))
      writexl::write_xlsx(hojas, file)
    })

  # fieldbook ---------------------------------------------------------------

  fieldbook <- reactive({

    input$fb_reload   # "Actualizar" vuelve a leer el Sheet o el Excel

    fb <- switch(
      input$source,
      excel = {
        req(fb_file())
        path <- fb_file()$datapath
        if(grepl("\\.csv$", fb_file()$name, ignore.case = TRUE)) {
          tryCatch(saywa:::saywa_leer_csv(path), error = function(e) validate(need(FALSE, conditionMessage(e))))
        } else {
          sheets <- readxl::excel_sheets(path)
          readxl::read_excel(path, sheet = if(input$gsheet_tab %in% sheets) input$gsheet_tab else 1)
        }
      },
      gsheet = {
        req(nzchar(trimws(input$gsheet_url)))
        validate(need(requireNamespace("googlesheets4", quietly = TRUE),
                      "Instala 'googlesheets4' para leer Google Sheets."))
        googlesheets4::gs4_deauth()
        tryCatch(
          googlesheets4::read_sheet(input$gsheet_url, sheet = input$gsheet_tab),
          error = function(e) validate(need(FALSE, paste(
            "No se pudo leer el Google Sheet. Revisa que est\u00e9 compartido como",
            "'Cualquier persona con el enlace' y que exista la hoja",
            shQuote(input$gsheet_tab), ".")))
        )
      }
    )

    as.data.frame(fb)
  })

  # hoja "info": si el libro de campo trae coordenadas y medidas, se usan solas
  fb_info <- reactive({
    input$fb_reload
    info <- tryCatch(switch(
      input$source,
      excel = {
        req(fb_file())
        path <- fb_file()$datapath
        if(!"info" %in% readxl::excel_sheets(path)) NULL
        else readxl::read_excel(path, sheet = "info", col_names = FALSE, .name_repair = "minimal")
      },
      gsheet = {
        req(nzchar(trimws(input$gsheet_url)))
        googlesheets4::read_sheet(input$gsheet_url, sheet = "info", col_names = FALSE)
      }), error = function(e) NULL)
    if(is.null(info) || ncol(info) < 2) return(NULL)
    key <- tolower(iconv(as.character(info[[1]]), to = "ASCII//TRANSLIT"))
    key <- gsub("[^a-z_]", "", key)
    val <- suppressWarnings(as.numeric(gsub(",", ".", as.character(info[[2]]))))
    find <- function(pattern) {
      i <- which(grepl(pattern, key) & is.finite(val))
      if(length(i)) val[i[1]] else NA_real_
    }
    list(lat = find("^(lat|latitud|latitude)$"),
         lon = find("^(lon|long|longitud|longitude)$"),
         ancho = find("^(ancho|ancho_parcela|ancho_parcela_m|plot_width)$"),
         largo = find("^(largo|largo_parcela|largo_parcela_m|plot_length)$"),
         calle = find("^(calle|calle_entre_parcelas|calle_entre_parcelas_m|alley)$"),
         siembra = {
           i <- which(grepl("^(fecha_siembra|fecha_de_siembra|siembra|sowing_date)$", key))
           txt <- if(length(i)) as.character(info[[2]][i[1]]) else NA
           num <- suppressWarnings(as.numeric(txt))
           if(is.na(txt)) NA
           else if(is.finite(num)) as.Date(num, origin = "1899-12-30")
           else as.Date(txt, tryFormats = c("%Y-%m-%d", "%d/%m/%Y", "%d-%m-%Y"),
                        optional = TRUE)
         })
  })

  observeEvent(fb_info(), {
    inf <- fb_info()
    used <- character(0)
    if(is.finite(inf$lat) && is.finite(inf$lon) && abs(inf$lat) <= 90 && abs(inf$lon) <= 180) {
      updateNumericInput(session, "lat", value = round(inf$lat, 7))
      updateNumericInput(session, "lon", value = round(inf$lon, 7))
      used <- c(used, "coordenadas")
    }
    for(k in c("ancho", "largo", "calle")) {
      if(is.finite(inf[[k]]) && inf[[k]] > 0) {
        updateNumericInput(session, k, value = inf[[k]])
        used <- c(used, k)
      }
    }
    if(!is.null(inf$siembra) && !is.na(inf$siembra)) {
      updateDateInput(session, "clima_siembra", value = inf$siembra)
      used <- c(used, "fecha de siembra")
    }
    if(length(used)) {
      showNotification(paste0("Hoja 'info': se usaron ", paste(used, collapse = ", "),
                              ". Puedes cambiarlos en Terreno."),
                       type = "message", duration = 6)
    }
  })

  observeEvent(fieldbook(), {
    cols <- names(fieldbook())
    pick <- function(x, default) if(default %in% cols) default else x[1]
    updateSelectInput(session, "col_rows", choices = cols, selected = pick(cols, "rows"))
    updateSelectInput(session, "col_cols", choices = cols, selected = pick(cols, "cols"))
    updateSelectInput(session, "col_label", choices = cols, selected = pick(cols, "plots"))
    updateSelectInput(session, "col_fill", choices = cols,
                      selected = {
                        trt <- intersect(c("tratamiento", "treat", "variedad", "variety",
                                           "genotipo", "genotype", "ntreat"), cols)
                        if(length(trt)) trt[1] else cols[1]
                      })
  })

  # 3D view: any numeric variable of the field book can raise the plots
  observeEvent(fieldbook(), {
    fb <- fieldbook()
    skip <- c("plots", "rows", "cols", "block", "sort", "ntreat", "row", "col")
    num <- names(fb)[vapply(fb, is.numeric, logical(1)) & !tolower(names(fb)) %in% skip]
    updateSelectInput(session, "h3d",
                      choices = c(stats::setNames("plano", "Planas"),
                                  stats::setNames(num, num)),
                      selected = "plano")
  })

  observeEvent(input$go_field, {
    updateNavbarPage(session, "tabs", selected = "Terreno")
  })

  # tutorial video: www/tutorial.mp4 or options(saywa.tutorial = "<youtube embed url>")
  # how to cite: from the installed package, so it always matches DESCRIPTION
  output$cita <- renderUI({
    txt <- tryCatch(suppressWarnings(format(utils::citation("saywa"), style = "html")),
                    error = function(e) character(0))
    if(!length(txt)) return(NULL)
    # DESCRIPTION has no Date: the year of the installed build
    d <- utils::packageDescription("saywa")
    yr <- regmatches(paste(d$Date, d$Packaged, d$Built), regexpr("20[0-9]{2}", paste(d$Date, d$Packaged, d$Built)))
    txt <- gsub("(????)", paste0("(", if(length(yr)) yr else format(Sys.Date(), "%Y"), ")"), txt[1], fixed = TRUE)
    div(class = "small saywa-cita", HTML(txt))
  })

  # examples of map sheets: every lamina_*.png / .jpg in www/galeria, in name
  # order; the file name after "lamina_" is the caption (lamina_clasica_satelite.png
  # -> "Clasica satelite"). Nothing there, no section.
  output$galeria_laminas <- renderUI({
    fs <- sort(list.files(file.path("www", "galeria"), pattern = "^lamina_.*\\.(png|jpe?g)$",
                          ignore.case = TRUE))
    if(!length(fs)) return(NULL)
    cap <- gsub("_", " ", sub("^lamina_(.*)\\.[^.]+$", "\\1", fs))
    cap <- paste0(toupper(substring(cap, 1, 1)), substring(cap, 2))
    # names with their accents, that a file cannot have
    bien <- c("Circulos ndvi" = "C\u00edrculos de zoom, con NDVI", "Clasica humedad" = "Cl\u00e1sica, con humedad de la vegetaci\u00f3n (NDMI)", "Solo mapa relieve" = "Solo mapa, con relieve")
    cap <- ifelse(cap %in% names(bien), bien[cap], cap)
    tagList(
      h3(class = "saywa-home-h", tr("Ejemplos de l\u00e1minas", "Map sheet examples")),
      div(class = "saywa-gal",
          lapply(seq_along(fs), function(i)
            tags$a(class = "saywa-gal-item", href = file.path("galeria", fs[i]), target = "_blank",
                   title = tr("Ver en grande", "View full size"),
                   tags$img(src = file.path("galeria", fs[i]), loading = "lazy", alt = cap[i]),
                   tags$figcaption(cap[i])))),
      tags$p(class = "small text-muted mt-2",
             tr("Hechas con SAYWA. Haz clic en una para verla en grande.",
                "Made with SAYWA. Click one to see it full size."))
    )
  })

  output$tutorial_video <- renderUI({
    url <- getOption("saywa.tutorial", "https://www.youtube-nocookie.com/embed/R97DpbMaAgc")
    if(file.exists(file.path("www", "tutorial.mp4"))) {
      tags$video(src = "tutorial.mp4", controls = NA, class = "saywa-video")
    } else if(nzchar(url)) {
      div(class = "saywa-video-wrap",
          tags$iframe(src = url, class = "saywa-video", allowfullscreen = NA,
                      allow = "accelerometer; encrypted-media; picture-in-picture",
                      frameborder = "0"))
    } else {
      div(class = "saywa-video-empty",
          icon("circle-play"),
          p(tr("El video tutorial estar\u00e1 disponible pronto.",
               "The video tutorial will be available soon.")),
          tags$small(class = "text-muted",
                     tr("Mientras tanto, empieza con los 3 pasos de arriba.",
                        "Meanwhile, start with the 3 steps above.")))
    }
  })

  # news: first section of NEWS.md of the installed package
  output$news <- renderUI({
    f <- system.file("NEWS.md", package = "saywa")
    if(!nzchar(f)) return(tags$small(class = "text-muted", "NEWS.md"))
    x <- readLines(f, encoding = "UTF-8", warn = FALSE)
    head_at <- grep("^# ", x)
    if(length(head_at) == 0) return(NULL)
    end <- if(length(head_at) > 1) head_at[2] - 1 else length(x)
    HTML(shiny::markdown(paste(x[head_at[1]:end], collapse = "\n")))
  })

  # recent projects: kept in this browser by saywa_ui.js
  observeEvent(fieldbook(), {
    if(identical(input$source, "gsheet") && nzchar(trimws(input$gsheet_url))) {
      session$sendCustomMessage("saywa-recent", list(
        url = trimws(input$gsheet_url), tab = input$gsheet_tab,
        n = nrow(fieldbook()), date = format(Sys.Date(), "%d/%m/%Y")))
    }
  }, ignoreInit = TRUE)

  observeEvent(input$recent_open, {
    rec <- input$recent_open
    updateRadioButtons(session, "source", selected = "gsheet")
    updateTextInput(session, "gsheet_url", value = rec$url)
    if(!is.null(rec$tab) && nzchar(rec$tab)) updateTextInput(session, "gsheet_tab", value = rec$tab)
    updateNavbarPage(session, "tabs", selected = "Diseno")
  })

  # nothing loaded yet: show what to do instead of an empty table
  has_fb <- reactive({
    if(identical(input$source, "excel")) !is.null(fb_file()) else nzchar(trimws(input$gsheet_url))
  })

  output$fb_empty <- renderUI({
    req(!has_fb())
    div(class = "saywa-empty",
        icon("table"),
        p(span(class = "lang-es", "Pega el link de tu Google Sheet o sube tu Excel para ver aqu\u00ed el fieldbook."),
          span(class = "lang-en", "Paste your Google Sheet link or upload your Excel to see the fieldbook here.")))
  })

  # layout of the trial, as it goes in the field
  output$dis_hay <- reactive(isTRUE(has_fb()))
  outputOptions(output, "dis_hay", suspendWhenHidden = FALSE)
  output$dis_croquis <- renderPlot(width = ancho("dis_croquis"), expr = {
    d <- tryCatch(fb_ready(), error = function(e) NULL)
    validate(need(!is.null(d) && nrow(d) > 1, "El croquis sale cuando el fieldbook tiene filas y columnas."))
    f <- fill_col(); l <- if(isTRUE(input$col_label %in% names(d))) as.character(d[[input$col_label]]) else ""
    d$.f <- factor(as.character(d[[f]]), levels = levels_fill()); d$.l <- l
    ggplot2::ggplot(d, ggplot2::aes(x = .data$cols, y = .data$rows, fill = .data$.f)) +
      ggplot2::geom_tile(color = "white", linewidth = 1.6) +
      ggplot2::geom_text(ggplot2::aes(label = .data$.l), size = 4, fontface = "bold", color = "white") +
      ggplot2::scale_fill_manual(values = stats::setNames(unname(palette()), levels_fill()), name = NULL) +
      ggplot2::coord_equal(ratio = min(2, max(0.5, input$largo / input$ancho))) + ggplot2::theme_void(base_size = 14) +
      ggplot2::theme(legend.position = "bottom")
  }, res = 96)

  output$fb_table <- DT::renderDT({
    es <- !identical(input$lang, "en")
    DT::datatable(
      fieldbook(), rownames = FALSE,
      options = list(
        pageLength = 8, scrollX = TRUE, dom = "tip",
        language = if(es) list(
          info = "Mostrando _START_ a _END_ de _TOTAL_ parcelas",
          infoEmpty = "Sin datos",
          paginate = list(previous = "Anterior", `next` = "Siguiente")
        ) else list(
          info = "Showing _START_ to _END_ of _TOTAL_ plots",
          paginate = list(previous = "Previous", `next` = "Next")
        )
      )
    )
  })

  output$fb_open <- renderUI({
    req(identical(input$source, "gsheet"), nzchar(trimws(input$gsheet_url)))
    tags$a(href = trimws(input$gsheet_url), target = "_blank",
           class = "btn btn-sm btn-outline-primary",
           icon("table"),
           span(class = "lang-es", "Abrir en Google Sheets"),
           span(class = "lang-en", "Open in Google Sheets"))
  })

  # fieldbook with the column names saywa expects ------------------------------

  # without a fieldbook, saywa works with coordinates only: one rectangle, the
  # study area, with the width and length of the Plots card
  sin_fb <- reactive(!isTRUE(has_fb()))

  fb_ready <- reactive({
    if(sin_fb()) {
      return(data.frame(rows = 1, cols = 1, plots = "1",
                        area = "\u00c1rea de estudio", stringsAsFactors = FALSE))
    }
    fb <- fieldbook()
    req(input$col_rows %in% names(fb), input$col_cols %in% names(fb))
    num <- function(x) suppressWarnings(as.numeric(as.character(x)))
    fb$rows <- num(fb[[input$col_rows]])
    fb$cols <- num(fb[[input$col_cols]])
    ok <- function(v) !anyNA(v) && all(v >= 1) && all(v == round(v))
    validate(need(nrow(fb) > 0, "El fieldbook est\u00e1 vac\u00edo."),
             need(ok(fb$rows) && ok(fb$cols),
                  "Filas y columnas deben ser n\u00fameros enteros desde 1, sin celdas vac\u00edas. Revisa qu\u00e9 columnas elegiste."))
    # several plants per plot (evaluation sheet): on the map each plot goes once,
    # with the mean of its numbers
    pos <- paste(fb$rows, fb$cols)
    if(anyDuplicated(pos) && isTRUE(input$col_label %in% names(fb)) &&
       all(tapply(as.character(fb[[input$col_label]]), pos, function(v) length(unique(v))) == 1)) {
      uno <- fb[!duplicated(pos), , drop = FALSE]
      for(k in setdiff(names(fb)[vapply(fb, is.numeric, logical(1))], c("rows", "cols", input$col_label)))
        uno[[k]] <- as.numeric(tapply(fb[[k]], factor(pos, unique(pos)), mean, na.rm = TRUE))
      fb <- uno
    }
    if(anyDuplicated(paste(fb$rows, fb$cols))) {
      showNotification("Hay parcelas con la misma fila y columna: se dibujar\u00e1n encimadas. Revisa las columnas elegidas.",
                       type = "warning", id = "dup_pos", duration = 8)
    }
    fb
  })

  # plots in meters and on the map ----------------------------------------------

  plots <- reactive({
    req(input$ancho > 0, input$largo > 0, input$calle >= 0)
    tryCatch(saywa_plots(fb_ready(), ancho = input$ancho, largo = input$largo, calle = input$calle),
             error = function(e) validate(conditionMessage(e)))
  })

  # typing a coordinate or moving the angle redrew the 2D and 3D maps on every
  # keystroke and froze Terreno: wait until the value stops changing
  pos <- debounce(reactive(list(lon = input$lon, lat = input$lat,
                                angulo = input$angulo)), 500)

  # field drawn on the image (Terreno, "Dibujar terreno") ------------------------

  dibujo <- reactiveVal(NULL)
  observeEvent(input$terreno_dibujo, {
    xy <- input$terreno_dibujo$coords
    if(is.null(xy) || length(xy) < 3) { dibujo(NULL); return() }
    m <- do.call(rbind, lapply(xy, function(p) as.numeric(unlist(p))[1:2]))
    m <- rbind(m, m[1, ])
    # un dibujo con lados que se cruzan (como un 8) no sirve: se avisa y no se usa
    s2 <- suppressMessages(sf::sf_use_s2(FALSE))
    g <- tryCatch(sf::st_sfc(sf::st_polygon(list(m)), crs = 4326), error = function(e) NULL)
    if(!is.null(g) && !isTRUE(sf::st_is_valid(g))) g <- NULL
    suppressMessages(sf::sf_use_s2(s2))
    if(is.null(g) || sf::st_is_empty(g)) {
      showNotification("No se pudo usar el dibujo: revisa que los lados no se crucen.", type = "warning")
      return()
    }
    dibujo(g)
    # every tab (Clima, Suelo, lamina) follows the drawn field
    cen <- sf::st_coordinates(suppressWarnings(sf::st_centroid(g)))
    # unname(): a named number goes to the browser as {"Y": ...} and the input empties
    updateNumericInput(session, "lat", value = unname(round(cen[1, 2], 6)))
    updateNumericInput(session, "lon", value = unname(round(cen[1, 1], 6)))
  })

  # its corners go to the map, where "Editar" lets them be dragged
  observeEvent(dibujo(), {
    g <- dibujo()
    session$sendCustomMessage("saywa3dcampo", if(is.null(g)) list(coords = NULL) else {
      p <- sf::st_cast(sf::st_geometry(g), "POLYGON")
      m <- if(length(p) == 1 && length(p[[1]]) == 1) p[[1]][[1]] else NULL
      if(is.null(m) || nrow(m) > 301) list(no = TRUE) else
        list(coords = lapply(seq_len(nrow(m) - 1), function(i) as.numeric(m[i, 1:2])))
    })
  }, ignoreNULL = FALSE)

  # the field from pasted corners or a file: the same as a drawing
  usar_terreno <- function(g, origen) {
    dibujo(sf::st_sfc(sf::st_geometry(g)[[1]], crs = 4326))
    cen <- sf::st_coordinates(suppressWarnings(sf::st_centroid(g)))
    updateNumericInput(session, "lat", value = unname(round(cen[1, 2], 6)))
    updateNumericInput(session, "lon", value = unname(round(cen[1, 1], 6)))
    session$sendCustomMessage("saywa3dfly", list(lon = unname(cen[1, 1]), lat = unname(cen[1, 2]), zoom = 17))
    n <- attr(g, "poligonos")
    if(isTRUE(n > 1)) showNotification(
      if(isTRUE(input$terreno_todos)) paste0("El archivo trae ", n, " pol\u00edgonos: se us\u00f3 el contorno de todos.") else
        paste0("El archivo trae ", n, " pol\u00edgonos: se us\u00f3 el m\u00e1s grande. Si son las parcelas de un ensayo, marca \"Juntar todos los pol\u00edgonos\"."),
      type = "warning", duration = 12)
    showNotification(paste0("Terreno cargado (", origen, ")",
                            if(isTRUE(attr(g, "ordenado"))) ": ordenamos las esquinas para que los lados no se crucen" else "",
                            "."), type = "message", duration = 6)
  }
  observeEvent(input$esquinas_go, {
    g <- tryCatch(saywa::saywa_terreno(input$esquinas), error = function(e) e)
    if(inherits(g, "error")) return(showNotification(conditionMessage(g), type = "error", duration = 8))
    usar_terreno(g, "esquinas pegadas")
  })
  observeEvent(list(input$terreno_file, input$terreno_todos), {
    f <- input$terreno_file; req(f)
    # keep the extension: sf reads the format from it
    path <- file.path(dirname(f$datapath), f$name)
    file.copy(f$datapath, path, overwrite = TRUE)
    g <- tryCatch(saywa::saywa_terreno(path, poligonos = if(isTRUE(input$terreno_todos)) "todos" else "mayor"), error = function(e) e)
    if(inherits(g, "error")) return(showNotification(conditionMessage(g), type = "error", duration = 8))
    usar_terreno(g, f$name)
  })

  # a new place far from the drawing (search, other coordinates) leaves it behind
  observeEvent(pos(), {
    g <- dibujo(); p <- pos()
    req(g, is.numeric(p$lon), is.numeric(p$lat))
    pt <- sf::st_sfc(sf::st_point(c(p$lon, p$lat)), crs = 4326)
    d <- suppressMessages(as.numeric(sf::st_distance(pt, g)))
    if(is.finite(d) && d > 2000) {
      dibujo(NULL)
      showNotification("Nuevo lugar: se borr\u00f3 el terreno dibujado.", type = "message", duration = 5)
    }
  }, ignoreInit = TRUE)

  output$dibujo_info <- renderUI({
    g <- dibujo(); req(g)
    # elipsoide WGS 84 (como ArcGIS) si hay lwgeom: la esfera de s2 daba ~0,5 % de mas
    s2 <- suppressMessages(sf::sf_use_s2(!requireNamespace("lwgeom", quietly = TRUE)))
    on.exit(suppressMessages(sf::sf_use_s2(s2)))
    a <- as.numeric(sf::st_area(g)); per <- as.numeric(sf::st_length(sf::st_cast(g, "MULTILINESTRING")))
    n <- nrow(sf::st_coordinates(g)) - 1
    div(class = "saywa-draw-info",
        icon("draw-polygon"),
        tags$b(tr(" Terreno dibujado: ", " Drawn field: ")),
        sprintf("%s m\u00b2 (%s ha) \u00b7 per\u00edmetro %s m \u00b7 %d v\u00e9rtices",
                format(round(a), big.mark = " "), format(round(a / 1e4, 3), nsmall = 3),
                format(round(per, 1), nsmall = 1), n),
        if(!sin_fb()) tags$small(class = "text-muted",
                                 tr(" (con fieldbook, el dibujo es solo referencia: las parcelas siguen tu dise\u00f1o)",
                                    " (with a fieldbook the drawing is a reference only)")),
        tags$button(type = "button", class = "btn btn-link btn-sm", onclick = "saywa3dDrawClear()",
                    icon("trash"), tr(" Borrar dibujo", " Clear drawing")))
  })

  georef <- reactive({
    # without fieldbook the drawn field is the study area
    if(sin_fb() && !is.null(dibujo())) {
      return(sf::st_sf(rows = 1, cols = 1, plots = "1", area = "\u00c1rea de estudio",
                       geometry = dibujo()))
    }
    p <- pos()
    req(is.numeric(p$lon), is.numeric(p$lat), abs(p$lat) <= 90, abs(p$lon) <= 180)
    saywa_georef(plots(), lon = p$lon, lat = p$lat, angulo = p$angulo)
  })

  # columns for colour and label (fixed ones without a fieldbook)
  # (from the fieldbook selectors; they called themselves and a loaded
  # fieldbook crashed the app)
  fill_col <- reactive(if(sin_fb()) "area" else input$col_fill)
  label_col <- reactive(if(sin_fb()) "plots" else input$col_label)

  # treatment colors ---------------------------------------------------------------

  levels_fill <- reactive({
    req(fill_col() %in% names(fb_ready()))
    sort(unique(as.character(fb_ready()[[fill_col()]])))
  })

  output$palette_ui <- renderUI({
    lv <- levels_fill()
    default <- saywa:::saywa_palette(lv)
    fluidRow(lapply(seq_along(lv), function(i) {
      column(4, colourpicker::colourInput(paste0("pal_", i), lv[i],
                                          unname(default[i])))
    }))
  })

  palette <- reactive({
    lv <- levels_fill()
    default <- unname(saywa:::saywa_palette(lv))
    vapply(seq_along(lv), function(i) {
      value <- input[[paste0("pal_", i)]]
      if(is.null(value) || !nzchar(value)) default[i] else value
    }, character(1))
  })

  # Esri has sharp imagery only in some places; elsewhere it serves a grey
  # "Map data not yet available" tile. The base layer stops at zoom 17
  # (available everywhere) and is enlarged beyond it; a second layer adds
  # zoom 18-19 only where those tiles exist (blankTile=false gives 404).
  add_base <- function(map, provider) {
    map <- leaflet::addProviderTiles(map, provider, group = "base",
                                     options = leaflet::providerTileOptions(maxNativeZoom = 17, maxZoom = 22))
    if(identical(provider, "Esri.WorldImagery")) {
      map <- leaflet::addTiles(map, group = "base",
                               urlTemplate = paste0("https://server.arcgisonline.com/ArcGIS/rest/services/",
                                                    "World_Imagery/MapServer/tile/{z}/{y}/{x}?blankTile=false"),
                               attribution = "Esri",
                               options = leaflet::tileOptions(minZoom = 18, maxNativeZoom = 19, maxZoom = 22))
    }
    map
  }

  # terreno: leaflet ----------------------------------------------------------------

  output$map <- leaflet::renderLeaflet({
    leaflet::leaflet(options = leaflet::leafletOptions(maxZoom = 22)) |>
      add_base("Esri.WorldImagery") |>
      leaflet::setView(lng = isolate(input$lon), lat = isolate(input$lat),
                       zoom = 18)
  })


  # zoom to the whole trial when the place, the plot size or the fieldbook change
  # (not when the angle moves, so the view stays still while rotating)
  # the map only exists after the Terreno tab is opened; messages sent before
  # that are lost, so drawing waits until leaflet reports its first zoom
  map_ready <- reactiveVal(FALSE)
  observeEvent(input$map_zoom, map_ready(TRUE), once = TRUE)

  last_fit <- reactiveVal("")
  observe({
    req(map_ready())
    g <- tryCatch(georef(), error = function(e) NULL)
    req(g)
    # refit only when the place, the size or the number of plots change
    key <- paste(isolate(input$lat), isolate(input$lon), input$ancho, input$largo, input$calle, nrow(g))
    req(!identical(key, isolate(last_fit())))
    last_fit(key)
    bb <- as.numeric(sf::st_bbox(g))
    leaflet::leafletProxy("map") |>
      leaflet::fitBounds(bb[1], bb[2], bb[3], bb[4],
                         options = list(padding = c(40, 40), maxZoom = 21))
  })

  # ubicacion: buscar, pegar y validar ------------------------------------------

  go_to <- function(lat, lon, zoom = 18) {
    updateNumericInput(session, "lat", value = round(lat, 6))
    updateNumericInput(session, "lon", value = round(lon, 6))
    leaflet::leafletProxy("map") |> leaflet::setView(lng = lon, lat = lat, zoom = zoom)
    # the 3D view jumps to the place at once (it does not wait for the plots)
    session$sendCustomMessage("saywa3dfly", list(lon = lon, lat = lat, zoom = min(zoom, 17)))
  }

  # the coordinates field always shows the current point (search, click, paste)
  observeEvent(list(input$lat, input$lon), {
    req(is.numeric(input$lat), is.numeric(input$lon))
    txt <- paste0(round(input$lat, 6), ", ", round(input$lon, 6))
    if(!identical(trimws(input$coords_paste), txt))
      updateTextInput(session, "coords_paste", value = txt)
  }, ignoreInit = TRUE)

  observeEvent(input$coords_go, {
    nums <- suppressWarnings(as.numeric(regmatches(
      input$coords_paste, gregexpr("-?[0-9]+\\.?[0-9]*", input$coords_paste))[[1]]))
    if(length(nums) < 2 || anyNA(nums[1:2])) {
      showNotification("Pega las coordenadas como: -6.2318, -77.8712", type = "error")
      return()
    }
    go_to(lat = nums[1], lon = nums[2])
  })

  # the name of the place of the coordinates, written in the search box: district
  # of the INEI in Peru (no internet); the browser adds the nearest village
  pos_lenta <- debounce(reactive(list(lat = input$lat, lon = input$lon)), 600)
  observeEvent(pos_lenta(), {
    p <- pos_lenta(); req(is.numeric(p$lat), is.numeric(p$lon), abs(p$lat) <= 90, abs(p$lon) <= 180)
    session$sendCustomMessage("saywa-lugar", list(lat = p$lat, lon = p$lon, base = saywa:::saywa_distrito_de(p$lon, p$lat)))
  })

  # a suggestion chosen in the search box (saywa_ui.js, Photon): Peru or world
  observeEvent(input$place_pick, {
    pk <- input$place_pick
    lat <- suppressWarnings(as.numeric(pk$lat)); lon <- suppressWarnings(as.numeric(pk$lon))
    req(is.finite(lat), is.finite(lon))
    showNotification(paste("\u2713", pk$label), type = "message", duration = 4)
    go_to(lat = lat, lon = lon, zoom = 15)
  })

  # magnifier with no suggestion on screen: ask Nominatim, Peru first and then
  # the world; 8 s at most so the app never hangs
  observeEvent(input$place_go, {
    q <- trimws(input$place)
    req(nzchar(q))
    buscar <- function(pais) {
      url <- paste0("https://nominatim.openstreetmap.org/search?format=json&limit=1",
                    "&accept-language=es", if(nzchar(pais)) paste0("&countrycodes=", pais),
                    "&q=", utils::URLencode(q, reserved = TRUE))
      tryCatch({
        h <- curl::new_handle(timeout = 8, connecttimeout = 4,
                              useragent = "saywa R package (github.com/bryanchavez03/saywa)")
        r <- curl::curl_fetch_memory(url, handle = h)
        if(r$status_code != 200) stop("HTTP ", r$status_code)
        x <- jsonlite::fromJSON(rawToChar(r$content))
        if(NROW(x) == 0) NULL else x
      }, error = function(e) NULL)
    }
    res <- buscar("pe")
    if(is.null(res)) res <- buscar("")
    if(is.null(res)) {
      showNotification("No se encontr\u00f3 el lugar. Escribe al menos 3 letras y elige una sugerencia, o pega las coordenadas de Google Maps.",
                       type = "warning", duration = 7)
      return()
    }
    showNotification(paste("\u2713", res$display_name[1]), type = "message", duration = 4)
    session$sendCustomMessage("saywa-lugar-elegido", list(lat = as.numeric(res$lat[1]), lon = as.numeric(res$lon[1])))
    go_to(lat = as.numeric(res$lat[1]), lon = as.numeric(res$lon[1]), zoom = 15)
  })

  observeEvent(list(input$lat, input$lon), {
    req(is.numeric(input$lat), is.numeric(input$lon))
    if(abs(input$lat) > 90) {
      showNotification(
        "La latitud debe estar entre -90 y 90. \u00bfInvertiste latitud y longitud?",
        type = "error", id = "coords_warn")
    } else if(input$lat < -19 || input$lat > 1 || input$lon < -82 || input$lon > -68) {
      showNotification(
        paste("Fuera del Per\u00fa: la l\u00e1mina usa los l\u00edmites administrativos del pa\u00eds",
              "(geoBoundaries) en lugar de los del INEI.",
              "Si el punto deb\u00eda estar en el Per\u00fa, revisa el signo y el orden de latitud y longitud."),
        type = "message", id = "coords_warn", duration = 8)
    } else {
      removeNotification("coords_warn")
    }
  }, ignoreInit = TRUE)

  observeEvent(input$map_click, {
    updateNumericInput(session, "lon", value = round(input$map_click$lng, 6))
    updateNumericInput(session, "lat", value = round(input$map_click$lat, 6))
  })

  observe({
    req(map_ready())
    g <- georef()
    fill <- fill_col()
    lv <- levels_fill()
    colors <- unname(stats::setNames(palette(), lv)[as.character(g[[fill]])])
    label <- as.character(g[[label_col()]])
    # fieldbook values come from the user's file: escape them before using HTML
    esc <- htmltools::htmlEscape
    info <- paste0("<b>", esc(label), "</b><br>", esc(fill), ": ", esc(as.character(g[[fill]])))

    proxy <- leaflet::leafletProxy("map") |>
      leaflet::clearGroup("plots") |>
      leaflet::clearGroup("labels") |>
      # colour "painted" on the ground: the fill is blended (multiply) with the
      # image, so rows, soil and shadows still show through, like a dye
      leaflet::addPolygons(data = g, group = "plots", fillColor = colors,
                           fillOpacity = 0.55, stroke = FALSE, popup = info,
                           options = leaflet::pathOptions(className = "saywa-plot-fill")) |>
      # thin chalk-like borders, as if the plots were marked with lime
      leaflet::addPolygons(data = g, group = "plots", fill = FALSE,
                           color = "#ffffff", weight = 1.2, opacity = 0.85,
                           options = leaflet::pathOptions(className = "saywa-plot-line",
                                                          interactive = FALSE)) |>
      leaflet::addCircleMarkers(lng = isolate(pos())$lon, lat = isolate(pos())$lat, radius = 5,
                                color = "white", fillColor = "#C0392B",
                                fillOpacity = 1, weight = 2, group = "plots")

    if(isTRUE(input$show_labels)) {
      centers <- sf::st_coordinates(suppressWarnings(
        sf::st_centroid(sf::st_geometry(g))))
      proxy |>
        leaflet::addLabelOnlyMarkers(
          lng = centers[, 1], lat = centers[, 2], label = label, group = "labels",
          labelOptions = leaflet::labelOptions(noHide = TRUE, direction = "center",
                                               textOnly = TRUE,
                                               class = "saywa-plot-label")) |>
        # numbers only when the plots are big enough on screen to hold them
        leaflet::groupOptions("labels", zoomLevels = label_zoom(min(input$ancho, input$largo)):22)
    }
  })

  # vista 3D (MapLibre + relieve) ---------------------------------------------------

  observeEvent(input$map3d_click, {
    updateNumericInput(session, "lon", value = round(input$map3d_click$lng, 6))
    updateNumericInput(session, "lat", value = round(input$map3d_click$lat, 6))
  })

  observe({
    p <- pos()
    req(is.numeric(p$lat), is.numeric(p$lon),
        abs(p$lat) <= 90, abs(p$lon) <= 180)
    origin <- c(p$lon, p$lat)
    msg <- list(origin = origin, exag = input$exag3d, base = input$base_map,
                key = paste(round(p$lon, 5), round(p$lat, 5)),
                labels = character(0), var = "")

    # before a fieldbook is loaded the map still shows the place, so the
    # corner of plot 1 can be chosen with a click
    g <- tryCatch(georef(), error = function(e) NULL)

    # the colour and label columns may not be chosen yet (fieldbook just loaded)
    if(!is.null(g) && nrow(g) > 0 && isTRUE(fill_col() %in% names(g)) &&
       isTRUE(label_col() %in% names(g))) {
      fill <- fill_col()
      lv <- levels_fill()
      colors <- unname(stats::setNames(palette(), lv)[as.character(g[[fill]])])
      label <- as.character(g[[label_col()]])

      # height of the blocks: flat (painted on the ground) or a variable
      # scaled to the size of the plots, so the 3D bars stay readable
      h <- rep(0, nrow(g))
      var <- input$h3d
      if(!is.null(var) && var != "plano" && var %in% names(g) && is.numeric(g[[var]])) {
        v <- g[[var]]
        if(any(is.finite(v))) {
          rng <- range(v, na.rm = TRUE)
          top <- max(1, 0.8 * max(input$ancho, input$largo))
          h <- if(diff(rng) > 0) 0.15 * top + 0.85 * top * (v - rng[1]) / diff(rng) else rep(top / 2, length(v))
          h[!is.finite(h)] <- 0
        }
      }

      tmp <- tempfile(fileext = ".geojson")
      on.exit(unlink(tmp), add = TRUE)
      out <- sf::st_sf(color = colors, label = label, h = round(h, 3),
                       value = if(any(h > 0)) as.character(g[[var]]) else "",
                       geometry = sf::st_geometry(g))
      sf::st_write(out, tmp, driver = "GeoJSON", quiet = TRUE)
      centers <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_geometry(g))))

      msg$geojson <- paste(readLines(tmp, warn = FALSE), collapse = "\n")
      msg$labels <- if(isTRUE(input$show_labels)) label else character(0)
      msg$lng <- unname(centers[, 1])
      msg$lat <- unname(centers[, 2])
      msg$bounds <- unname(as.numeric(sf::st_bbox(g)))
      # refit the camera when the place or the size of the trial changes
      msg$key <- paste(msg$key, input$ancho, input$largo, input$calle, nrow(g))
      msg$var <- if(any(h > 0)) var else ""
      # smallest side of a plot (m): the labels hide when plots get too small on screen
      msg$plotw <- min(input$ancho, input$largo)
    }

    session$sendCustomMessage("saywa3d", msg)
  })

  # NDVI del 3D: una sola imagen de Sentinel-2 para el lugar, buscada aqui en R
  # (como la lamina NDVI); el navegador solo la usa y pone su fecha en la leyenda
  escena3d_key <- reactiveVal("")
  observe({
    p <- pos()
    req(is.numeric(p$lat), is.numeric(p$lon), identical(input$base_map, "Sentinel2.NDVI"))
    key <- paste(round(p$lon, 2), round(p$lat, 2))
    if(identical(isolate(escena3d_key()), key)) return()
    escena3d_key(key)
    session$sendCustomMessage("saywa3dbusca", list(ya = TRUE))
    isolate(escena_task$invoke(p$lon, p$lat, key, saywa_dev_path))
  })
  # in another process: here it stopped the whole app, up to 25 s. A date with the
  # point clear, as in the sheet; if it is not found in time, the one with fewer
  # clouds in the scene, and the key says it
  escena_task <- ExtendedTask$new(function(lon, lat, key, dev) {
    hace <- function(lon, lat, key, dev, hilos) {
      options(saywa.hilos = hilos)
      if(!is.null(dev) && !"saywa" %in% loadedNamespaces())
        suppressMessages(pkgload::load_all(dev, quiet = TRUE, export_all = FALSE, helpers = FALSE, attach_testthat = FALSE))
      de <- function(f) utils::getFromNamespace(f, "saywa")
      sc <- tryCatch({
        pt <- sf::st_buffer(sf::st_transform(sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326), 3857), 100)
        z <- de("saywa_s2_despejada")(sf::st_transform(pt, 4326), segundos = 25)
        if(is.null(z)) NULL else list(id = z$ids[1], fecha = format(z$fecha, "%d/%m/%Y"), nubes = z$nubes_terreno, limpia = TRUE)
      }, error = function(e) NULL)
      if(is.null(sc)) sc <- tryCatch(de("saywa_s2_escena")(lon, lat), error = function(e) NULL)
      list(key = key, sc = sc)
    }
    if(use_mirai) mirai::mirai(hace(lon, lat, key, dev, hilos), hace = hace, lon = lon, lat = lat, key = key, dev = dev, hilos = saywa_hilos_app, .timeout = 90000, .compute = saywa_pozo) else
      promises::promise_resolve(hace(lon, lat, key, NULL, 1L))
  })
  observe({
    if(!escena_task$status() %in% c("success", "error")) return()
    x <- tryCatch(escena_task$result(), error = function(e) NULL)
    if(!is.null(x) && !identical(x$key, isolate(escena3d_key()))) return()
    session$sendCustomMessage("saywa3dscene", if(is.null(x$sc)) list(id = NULL) else x$sc)
  })

  # NDVI de las ultimas fechas despejadas, recortado al terreno (tira de fechas) ----
  fechas_avisa <- tempfile("ndvi_", fileext = ".txt")
  fechas_task <- ExtendedTask$new(function(terreno, dev, avisa, previo = NULL) {
    hace <- function(terreno, dev, hilos, avisa, previo) {
      options(saywa.hilos = hilos, saywa.avisa = avisa)
      if(!is.null(dev) && !"saywa" %in% loadedNamespaces())
        suppressMessages(pkgload::load_all(dev, quiet = TRUE, export_all = FALSE, helpers = FALSE, attach_testthat = FALSE))
      # only the dates that could not be downloaded; if they fail again, what there was
      if(!is.null(previo)) return(tryCatch({
        a <- attributes(previo)
        x <- utils::getFromNamespace("saywa_fechas_indice", "saywa")(a$pol, a$fechas, a$items, "ndvi", a$bandas)
        attr(x, "desde") <- a$desde; x
      }, error = function(e) previo))
      tryCatch(utils::getFromNamespace("saywa_ndvi_fechas", "saywa")(terreno), error = function(e) list(error = conditionMessage(e)))
    }
    if(use_mirai) mirai::mirai(hace(terreno, dev, hilos, avisa, previo), hace = hace, terreno = terreno, dev = dev, hilos = saywa_hilos_app, avisa = avisa, previo = previo, .timeout = 330000, .compute = saywa_pozo) else
      promises::promise_resolve(hace(terreno, NULL, 1L, NULL, previo))
  })
  fechas_clave <- function(g) paste(round(sf::st_coordinates(g)[, 1:2], 6), collapse = " ")
  fechas_de <- reactiveVal(""); fechas_geo <- reactive({
    # the drawn field; without it, the outline of the plots
    g <- dibujo()
    # (the plot of the example is not a field: 12 m2)
    if(is.null(g) && !sin_fb()) { x <- tryCatch(georef(), error = function(e) NULL); if(!is.null(x)) g <- sf::st_convex_hull(sf::st_union(sf::st_geometry(x))) }
    if(is.null(g)) NULL else sf::st_transform(g, 4326)
  })
  # starting the helpers takes seconds: they get ready as soon as there is a field
  listos <- reactiveVal(FALSE)
  observeEvent(fechas_geo(), {
    if(listos() || saywa_hilos_app < 2 || !is.null(saywa_dev_path)) return()
    listos(TRUE)
    mirai::mirai({ options(saywa.hilos = hilos); utils::getFromNamespace("saywa_calienta", "saywa")() }, hilos = saywa_hilos_app, .timeout = 60000, .compute = saywa_pozo)
  })
  fechas_ligera <- function(x) lapply(x, function(k) k[c("fecha", "media", "cambio", "cubre", "val")])
  fechas_manda <- function(x) session$sendCustomMessage("saywafechas",
    if(!is.null(x$error)) list(error = as.character(x$error)) else list(fechas = fechas_ligera(x), faltan = length(attr(x, "faltan")), ha = attr(x, "ha"), desde = format(attr(x, "desde"), "%d/%m/%Y")))
  # another index on the same dates, only when it is asked for
  indice_de <- reactiveVal("")
  indice_task <- ExtendedTask$new(function(pol, fechas, items, indice, dev, bandas = NULL) {
    hace <- function(pol, fechas, items, indice, dev, hilos, bandas) {
      options(saywa.hilos = hilos)
      if(!is.null(dev) && !"saywa" %in% loadedNamespaces())
        suppressMessages(pkgload::load_all(dev, quiet = TRUE, export_all = FALSE, helpers = FALSE, attach_testthat = FALSE))
      tryCatch(utils::getFromNamespace("saywa_fechas_indice", "saywa")(pol, fechas, items, indice, bandas), error = function(e) list(error = conditionMessage(e)))
    }
    if(use_mirai) mirai::mirai(hace(pol, fechas, items, indice, dev, hilos, bandas), hace = hace, bandas = bandas, pol = pol, fechas = fechas, items = items, indice = indice,
                               dev = dev, hilos = saywa_hilos_app, .timeout = 240000, .compute = saywa_pozo) else
      promises::promise_resolve(hace(pol, fechas, items, indice, NULL, 1L, bandas))
  })
  fechas_hechas <- function() if(identical(fechas_task$status(), "success")) { x <- tryCatch(fechas_task$result(), error = function(e) NULL); if(length(x) && is.null(x$error)) x }
  indice_manda <- function(x) session$sendCustomMessage("saywafechas",
    if(!is.null(x$error)) list(indice = "ndre", error = as.character(x$error)) else list(indice = "ndre", mas = fechas_ligera(x), faltan = length(attr(x, "faltan"))))
  observeEvent(input$fechas_indice, {
    x <- fechas_hechas(); if(is.null(x) || identical(indice_task$status(), "running")) return()
    y <- if(identical(indice_de(), fechas_de()) && identical(indice_task$status(), "success")) tryCatch(indice_task$result(), error = function(e) NULL)
    if(length(y) && is.null(y$error) && !length(attr(y, "faltan"))) { indice_manda(y); return() }
    indice_de(fechas_de())
    indice_task$invoke(attr(x, "pol"), attr(x, "fechas"), attr(x, "items"), "ndre", saywa_dev_path, attr(y, "bandas"))
  })
  observe({
    if(!indice_task$status() %in% c("success", "error")) return()
    x <- tryCatch(indice_task$result(), error = function(e) list(error = "tard\u00f3 demasiado"))
    if(identical(isolate(indice_de()), isolate(fechas_de()))) indice_manda(x)
  })
  output$dl_zonas <- downloadHandler(
    filename = function() paste0("zonas_", input$fechas_sel$indice, "_", input$fechas_sel$fecha, ".kml"),
    content = function(file) {
      s <- input$fechas_sel
      x <- if(identical(s$indice, "ndre")) indice_task$result() else fechas_hechas()
      k <- Filter(function(z) identical(z$fecha, s$fecha), x); req(length(k) == 1)
      saywa:::saywa_zonas_kml(saywa:::saywa_zonas(k[[1]]$pack), file, format(as.Date(s$fecha), "%d/%m/%Y"), toupper(s$indice))
    })
  outputOptions(output, "dl_zonas", suspendWhenHidden = FALSE)
  observeEvent(input$fechas_go, {
    g <- fechas_geo()
    if(is.null(g)) { session$sendCustomMessage("saywafechas", list(falta = TRUE)); return() }
    if(identical(fechas_task$status(), "running")) return()
    # the same field, closed and opened again: the answer is already here
    x <- if(identical(fechas_de(), fechas_clave(g)) && identical(fechas_task$status(), "success")) tryCatch(fechas_task$result(), error = function(e) NULL)
    if(!is.null(x) && is.null(x$error)) { fechas_manda(x); return() }
    fechas_de(fechas_clave(g))
    session$sendCustomMessage("saywafechas", list(espera = TRUE))
    unlink(fechas_avisa); fechas_task$invoke(g, saywa_dev_path, fechas_avisa)
  })
  observeEvent(input$fechas_reintenta, {
    x <- fechas_hechas(); if(is.null(x) || !length(attr(x, "faltan"))) return()
    session$sendCustomMessage("saywafechas", list(espera = TRUE))
    unlink(fechas_avisa); fechas_task$invoke(fechas_geo(), saywa_dev_path, fechas_avisa, x)
  })
  # how far it goes, while it works
  observe({
    if(!identical(fechas_task$status(), "running")) return()
    invalidateLater(1000)
    a <- tryCatch(strsplit(readLines(fechas_avisa, n = 1, warn = FALSE), "|", fixed = TRUE)[[1]], error = function(e) NULL, warning = function(w) NULL)
    if(length(a) == 2) session$sendCustomMessage("saywafechas", list(avance = a[1], por = a[2]))
  })
  observe({
    if(!fechas_task$status() %in% c("success", "error")) return()
    x <- tryCatch(fechas_task$result(), error = function(e) list(error = "La b\u00fasqueda tard\u00f3 demasiado. Prueba otra vez."))
    g <- isolate(fechas_geo())
    # another field while it was working: that answer is not of this one
    if(is.null(g) || !identical(isolate(fechas_de()), fechas_clave(g))) { session$sendCustomMessage("saywafechas", list(borra = TRUE)); return() }
    fechas_manda(x)
  })
  observeEvent(fechas_geo(), {
    if(nzchar(fechas_de()) && !identical(fechas_de(), if(is.null(fechas_geo())) "" else fechas_clave(fechas_geo())))
      session$sendCustomMessage("saywafechas", list(borra = TRUE))
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # sitio: altitud (elevatr) y clima (NASA POWER) ---------------------------------

  site <- eventReactive(input$site_go, {
    validate(need(is.numeric(input$lat) && abs(input$lat) <= 90 &&
                    is.numeric(input$lon) && abs(input$lon) <= 180,
                  "Coordenadas no v\u00e1lidas."))
    withProgress(message = "Consultando altitud y clima...", value = 0.3, {
      withCallingHandlers(
        saywa::saywa_site(lon = input$lon, lat = input$lat),
        warning = function(w) {
          showNotification(conditionMessage(w), type = "warning", duration = 10)
          invokeRestart("muffleWarning")
        })
    })
  })

  output$site_info <- renderUI({
    s <- site()
    alt <- if(is.na(s$altitud)) "\u2014" else format(s$altitud, big.mark = ",")
    cl <- s$clima
    tagList(
      tags$table(class = "saywa-site-table",
                 tags$tr(tags$th(span(class = "lang-es", "Altitud"), span(class = "lang-en", "Altitude")),
                         tags$td(paste(alt, "m s.n.m."))),
                 if(!is.null(cl)) tags$tr(
                   tags$th(span(class = "lang-es", "Temperatura media"), span(class = "lang-en", "Mean temperature")),
                   tags$td(sprintf("%.1f \u00b0C (%.1f a %.1f)", mean(cl$tmed), min(cl$tmin), max(cl$tmax)))),
                 if(!is.null(cl)) tags$tr(
                   tags$th(span(class = "lang-es", "Precipitaci\u00f3n anual"), span(class = "lang-en", "Annual rainfall")),
                   tags$td(paste(format(sum(cl$pp), big.mark = ","), "mm"))),
                 if(!is.null(cl)) {
                   kg <- tryCatch(saywa::saywa_koppen(cl, lat = s$lat), error = function(e) NULL)
                   if(!is.null(kg)) tags$tr(
                     tags$th(span(class = "lang-es", "Clima (K\u00f6ppen)"), span(class = "lang-en", "Climate (K\u00f6ppen)")),
                     tags$td(paste0(kg$codigo, ", ", kg$nombre)))
                 },
                 if(!is.null(cl)) tags$tr(
                   tags$th(span(class = "lang-es", "Meses secos (P < 2T)"), span(class = "lang-en", "Dry months (P < 2T)")),
                   tags$td(sum(cl$pp < 2 * cl$tmed))),
                 if(!is.null(th <- thorn())) tags$tr(
                   tags$th(span(class = "lang-es", "Clima (Thornthwaite)"), span(class = "lang-en", "Climate (Thornthwaite)")),
                   tags$td(tags$b(th$formula), tags$br(), tags$small(th$descripcion),
                           tags$br(), tags$small(class = "text-muted",
                                                 sprintf("EP %s mm/a\u00f1o, d\u00e9ficit %s mm, exceso %s mm, Im %s",
                                                         th$indices[["ep_anual"]], th$indices[["deficit"]], th$indices[["exceso"]],
                                                         th$indices[["Im"]]))))
      ),
      if(!is.null(cl) && saywa:::saywa_climate_warning(attr(cl, "altitud_celda"), s$altitud))
        div(class = "alert alert-warning py-1 px-2 mt-2 small",
            sprintf(paste("NASA POWER promedia una celda de ~55 km con altitud media de %s m y el ensayo",
                          "est\u00e1 a %s m: en la costa o en valles puede sobrestimar la lluvia.",
                          "Para la tesis, contrasta con una estaci\u00f3n SENAMHI cercana."),
                    round(attr(cl, "altitud_celda")), s$altitud)),
      if(is.null(cl)) tags$small("NASA POWER no respondi\u00f3; intenta de nuevo.")
    )
  })

  # Thornthwaite with the same monthly normals of the climograph
  thorn <- reactive({
    s <- site(); req(s$clima)
    tryCatch(saywa::saywa_thornthwaite(s$clima, lat = input$lat), error = function(e) NULL)
  })
  output$thorn_plot <- renderPlot(width = ancho("thorn_plot"), expr = {
    th <- thorn(); req(th)
    saywa::saywa_thornthwaite_plot(th, font = input$font)
  }, res = 96)
  output$thorn_png <- downloadHandler(
    filename = function() paste0(base_name(), "_thornthwaite.png"),
    content = function(file) ggplot2::ggsave(file, saywa::saywa_thornthwaite_plot(thorn(), font = input$font),
                                             width = 16, height = 10, units = "cm", dpi = 600, bg = "white"))
  output$thorn_xlsx <- downloadHandler(
    filename = function() paste0(base_name(), "_thornthwaite.xlsx"),
    content = function(file) {
      th <- thorn()
      writexl::write_xlsx(list(balance_mensual = th$mensual,
                               indices = data.frame(indice = names(th$indices), valor = unname(th$indices)),
                               clasificacion = data.frame(formula = th$formula, descripcion = th$descripcion,
                                                          fuente = th$fuente)), file)
    })

  output$site_plot <- renderPlot(width = ancho("site_plot"), expr = {
    s <- site()
    req(s$clima)
    saywa::saywa_climate_plot(s$clima, font = input$font, altitud = s$altitud)
  }, res = 96)

  # clima del ensayo (Open-Meteo) ---------------------------------------------------

  # the reason of the last failure stays on the page (not only a notice that
  # disappears and leaves "choose the sowing date")
  clima_error <- reactiveVal(NULL)
  clima <- eventReactive(list(input$clima_go, clima_auto()), {
    req(input$clima_go > 0 || clima_auto() > 0)
    req(is.finite(input$lat), is.finite(input$lon))
    fin <- if(isTRUE(input$clima_hasta_hoy)) NULL else input$clima_cosecha
    clima_error(NULL)
    withProgress(message = "Consultando Open-Meteo...", value = 0.5, {
      tryCatch(saywa::saywa_clima(input$lat, input$lon, siembra = input$clima_siembra,
                                  cosecha = fin, tbase = input$clima_tbase),
               error = function(e) {
                 clima_error(conditionMessage(e))
                 showNotification(conditionMessage(e), type = "error", duration = 10)
                 NULL
               })
    })
  })

  output$clima_extra_plot <- renderPlot(width = ancho("clima_extra_plot"), expr = {
    x <- clima()
    validate(need(!is.null(x) && !is.null(x$campania), "Consulta el clima de la campa\u00f1a."))
    tryCatch(saywa::saywa_clima_extra_plot(x, font = input$font),
             error = function(e) validate(need(FALSE, conditionMessage(e))))
  }, res = 96)
  output$dl_extra_png <- downloadHandler(
    filename = function() paste0(base_name(), "_clima_variables.png"),
    content = function(file) ggplot2::ggsave(file, saywa::saywa_clima_extra_plot(clima(), font = input$font),
                                             width = 16, height = 12, units = "cm", dpi = 600, bg = "white"))

  # Clima opens with its answer: it is asked by itself the first time in a place
  clima_auto <- reactiveVal(0); clima_visto <- ""
  observe({
    req(identical(input$tabs, "Clima"), is.finite(input$lat), is.finite(input$lon))
    k <- paste(round(input$lat, 3), round(input$lon, 3))
    if(!identical(k, clima_visto)) { clima_visto <<- k; isolate(clima_auto(clima_auto() + 1)) }
  })

  cielo_icono <- function(x) {
    if(grepl("torment", x)) "cloud-bolt" else if(grepl("niev|graniz", x)) "snowflake" else
      if(grepl("lluv|llov|chub|aguac", x)) "cloud-showers-heavy" else if(grepl("niebla|neblina", x)) "smog" else
        if(grepl("despejado", x)) "sun" else if(grepl("parcial", x)) "cloud-sun" else "cloud"
  }
  dia_corto <- function(f, hoy) {
    if(f == hoy) return(tr("Hoy", "Today"))
    k <- as.POSIXlt(f)$wday + 1
    tagList(tr(c("Dom", "Lun", "Mar", "Mi\u00e9", "Jue", "Vie", "S\u00e1b")[k], c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")[k]), format(f, " %d"))
  }
  # what a farmer has to look at in the next 7 days, with the limit that was used
  clima_avisos <- function(p) {
    p <- utils::head(p, 7); d <- function(k) paste(format(p$fecha[k], "%d/%m"), collapse = ", ")
    out <- list()
    frio <- which(is.finite(p$tmin) & p$tmin <= 3)
    if(length(frio)) {
      m <- min(p$tmin[frio])
      out <- c(out, list(list("mal", "snowflake", if(m <= 0) tr("Helada probable", "Frost likely") else tr("Riesgo de helada", "Frost risk"),
        tr(sprintf("%s: m\u00ednima de hasta %.0f \u00b0C. En hondonadas puede bajar m\u00e1s.", d(frio), m), sprintf("%s: minimum down to %.0f \u00b0C. Hollows can be colder.", d(frio), m)))))
    }
    agua <- which(is.finite(p$lluvia) & p$lluvia >= 20)
    if(length(agua)) out <- c(out, list(list("mal", "cloud-showers-heavy", tr("Lluvia fuerte", "Heavy rain"),
        tr(sprintf("%s: hasta %.0f mm en un d\u00eda. Revisa drenajes y no abones antes.", d(agua), max(p$lluvia[agua])), sprintf("%s: up to %.0f mm in a day. Check drains and do not fertilise before.", d(agua), max(p$lluvia[agua]))))))
    calor <- which(is.finite(p$tmax) & p$tmax >= 35)
    if(length(calor)) out <- c(out, list(list("mal", "temperature-high", tr("Calor extremo", "Extreme heat"),
        tr(sprintf("%s: m\u00e1xima de hasta %.0f \u00b0C.", d(calor), max(p$tmax[calor])), sprintf("%s: maximum up to %.0f \u00b0C.", d(calor), max(p$tmax[calor]))))))
    if(!is.null(p$viento_max) && any(is.finite(p$viento_max))) {
      ok <- which(is.finite(p$viento_max) & p$viento_max <= 15 & is.finite(p$lluvia) & p$lluvia < 1)
      out <- c(out, list(if(length(ok)) list("bien", "spray-can-sparkles", tr("D\u00edas para fumigar", "Days to spray"),
        tr(paste0(d(ok), ": sin lluvia y viento m\u00e1ximo de 15 km/h. Mide el viento en el campo antes de aplicar."), paste0(d(ok), ": no rain and wind up to 15 km/h. Measure the wind in the field before spraying."))) else
        list("ojo", "wind", tr("Sin d\u00edas claros para fumigar", "No clear days to spray"),
        tr("Cada d\u00eda tiene lluvia o viento de m\u00e1s de 15 km/h. Busca las horas calmadas de la ma\u00f1ana.", "Every day has rain or wind above 15 km/h. Look for the calm hours of the morning."))))
    }
    lapply(out, function(a) div(class = paste("saywa-aviso", a[[1]]), icon(a[[2]]), div(tags$strong(a[[3]]), tags$span(a[[4]]))))
  }

  output$clima_now <- renderUI({
    x <- clima()
    if(!is.null(clima_error())) return(div(class = "saywa-aviso ojo", icon("cloud"), div(tags$strong(tr("El servicio del clima no respondi\u00f3", "The weather service did not answer")),
      tags$span(clima_error()), tags$button(type = "button", class = "btn btn-sm btn-outline-primary", onclick = "document.getElementById('clima_go').click()", tr("Probar otra vez", "Try again")))))
    req(x)
    a <- x$actual; p <- utils::head(x$pronostico, 7); hoy <- p$fecha[1]
    tagList(
      div(class = "saywa-ahora",
          div(class = "saywa-ahora-t", icon(cielo_icono(a$cielo)), div(tags$b(sprintf("%.0f \u00b0C", a$temperatura)), tags$span(a$cielo))),
          div(class = "saywa-ahora-d",
              div(icon("droplet"), tags$b(sprintf("%.0f %%", a$humedad)), tr("humedad", "humidity")),
              div(icon("cloud-rain"), tags$b(sprintf("%.1f mm", a$lluvia)), tr("lluvia", "rain")),
              div(icon("wind"), tags$b(sprintf("%.0f km/h", a$viento)), tr("viento", "wind")))),
      div(class = "saywa-avisos", clima_avisos(x$pronostico)),
      div(class = "saywa-dias", role = "list", lapply(seq_len(nrow(p)), function(i) {
        r <- p[i, ]
        div(class = "saywa-dia", role = "listitem", title = r$cielo,
            tags$span(class = "d", dia_corto(r$fecha, hoy)), icon(cielo_icono(r$cielo)),
            tags$b(sprintf("%.0f\u00b0", r$tmax)), tags$span(class = "min", sprintf("%.0f\u00b0", r$tmin)),
            tags$span(class = "ll", sprintf("%.0f mm", r$lluvia), if(!is.na(r$prob_lluvia)) tags$small(sprintf("%.0f %%", r$prob_lluvia))))
      })),
      tags$small(class = "text-muted",
                 paste0(format(a$hora, "%d/%m/%Y %H:%M"), " (hora local). Open-Meteo, pron\u00f3stico de un modelo: no es una estaci\u00f3n en tu campo."))
    )
  })

  output$clima_plot <- renderImage({
    x <- clima()
    validate(need(is.null(clima_error()), clima_error()))
    validate(need(!is.null(x) && !is.null(x$campania) && nrow(x$campania) > 1,
                  "Buscando el clima de tu campa\u00f1a..."))
    f <- tempfile(fileext = ".png")
    # same size as the download (16 x 20 cm, the text width of an A4 page),
    # so what is seen is what goes into the thesis
    ggplot2::ggsave(f, saywa::saywa_clima_plot(x, font = input$font),
                    width = 16, height = 20, units = "cm", dpi = 130, bg = "white")
    # on screen at most 560 px wide (it is a tall figure); the download keeps
    # its 16 x 20 cm at 600 dpi
    list(src = f, contentType = "image/png", alt = "clima de la campa\u00f1a",
         style = "width:100%;max-width:560px;height:auto;display:block;margin:0 auto;")
  }, deleteFile = TRUE)

  output$dl_clima_png <- downloadHandler(
    filename = function() paste0(base_name(), "_clima_campania.png"),
    content = function(file) {
      x <- clima(); req(x, x$campania)
      ggplot2::ggsave(file, saywa::saywa_clima_plot(x, font = input$font),
                      width = 16, height = 20, units = "cm", dpi = 600, bg = "white")
    })

  # vector PDF: sharp at any zoom, and editable in Inkscape or Illustrator
  output$dl_clima_pdf <- downloadHandler(
    filename = function() paste0(base_name(), "_clima_campania.pdf"),
    content = function(file) {
      x <- clima(); req(x, x$campania)
      p <- saywa::saywa_clima_plot(x, font = input$font)
      tmp <- tempfile(fileext = ".pdf")
      saywa:::saywa_pdf_device(tmp, c(16, 20), function() print(p), saywa:::saywa_font(input$font))
      file.copy(tmp, file, overwrite = TRUE)
    })

  output$dl_clima_xlsx <- downloadHandler(
    filename = function() paste0(base_name(), "_clima_campania.xlsx"),
    content = function(file) {
      x <- clima(); req(x, x$campania)
      d <- x$campania
      names(d) <- c("fecha", "tmax_C", "tmin_C", "tmed_C", "lluvia_mm", "et0_mm",
                    "grados_dia", "grados_dia_acum", "lluvia_acum_mm", "dias_despues_siembra")
      writexl::write_xlsx(list(campania = d, pronostico = x$pronostico), file)
    })

  # lamina ------------------------------------------------------------------------------

  style <- reactive({
    saywa_style(
      font = input$font, accent = input$accent, palette = palette(),
      site = input$site, focus = input$focus, river = input$river,
      arrow = if(is.null(input$flecha_color)) "#325d88" else input$flecha_color,
      arrow_type = if(is.null(input$flecha_tipo)) "curva" else input$flecha_tipo,
      norte = if(is.null(input$norte_tipo)) "flecha" else input$norte_tipo,
      marco = if(is.null(input$marco_tipo)) "simple" else input$marco_tipo,
      roads = c(nacional = input$road_n, departamental = input$road_d,
                vecinal = input$road_v)
    )
  })

  # The sheet is built in a background R process (mirai), so the app does not
  # freeze while boundaries, basemap and OpenStreetMap are downloaded, other
  # users keep working, and a server that never answers is cut at 3 minutes.
  # Without 'mirai' installed it falls back to the same code in this process.
  # own layers imported in Mapa terreno, each with its colour
  # a photo that is not a photo is said when it is chosen, not after making the sheet
  observeEvent(input$foto, {
    if(is.null(tryCatch(utils::getFromNamespace("saywa_read_image", "saywa")(input$foto$datapath), error = function(e) NULL)))
      showNotification(paste0("\"", input$foto$name, "\" no es una foto JPG o PNG que se pueda leer: la l\u00e1mina saldr\u00e1 sin ella."), type = "warning", duration = 10)
  })
  observeEvent(input$ortomosaico, {
    if(is.null(tryCatch(suppressWarnings(terra::rast(input$ortomosaico$datapath)), error = function(e) NULL)))
      showNotification(paste0("\"", input$ortomosaico$name, "\" no es un GeoTIFF que se pueda leer. Exp\u00f3rtalo de nuevo desde el programa del dron."), type = "warning", duration = 10)
  })
  capas <- reactive({
    f <- input$capas_files
    if(is.null(f) || nrow(f) == 0) return(list())
    out <- list()
    for(i in seq_len(nrow(f))) {
      # the browser keeps the original name; the extension tells the format
      path <- file.path(dirname(f$datapath[i]), f$name[i])
      file.copy(f$datapath[i], path, overwrite = TRUE)
      x <- tryCatch(saywa::saywa_read_layer(path, nombre = tools::file_path_sans_ext(f$name[i])),
                    error = function(e) {
                      showNotification(paste0(f$name[i], ": ", conditionMessage(e)),
                                       type = "error", duration = 8)
                      NULL
                    })
      if(!is.null(x)) out[[length(out) + 1]] <- x
    }
    out
  })

  output$capas_ui <- renderUI({
    k <- capas()
    if(!length(k)) return(NULL)
    pal <- c("#1f78b4", "#33a02c", "#e31a1c", "#ff7f00", "#6a3d9a", "#b15928")
    tagList(lapply(seq_along(k), function(i) {
      cols <- setdiff(names(k[[i]]$data), attr(k[[i]]$data, "sf_column"))
      div(class = "saywa-layer-row",
          tags$strong(k[[i]]$nombre),
          fluidRow(
            column(6, colourpicker::colourInput(paste0("capa_col_", i), tr("Color", "Colour"),
                                                pal[(i - 1) %% length(pal) + 1])),
            column(6, sliderInput(paste0("capa_op_", i), tr("Relleno", "Fill"), 0, 1, 0.3, 0.1))),
          selectInput(paste0("capa_lab_", i), tr("Etiqueta", "Label"),
                      c(stats::setNames("", "\u2014"), cols)))
    }))
  })

  capas_estilo <- function() {
    k <- capas()
    lapply(seq_along(k), function(i) {
      col <- input[[paste0("capa_col_", i)]]; if(is.null(col)) col <- "#1f78b4"
      op <- input[[paste0("capa_op_", i)]]; if(is.null(op)) op <- 0.3
      utils::modifyList(k[[i]], list(color = col, relleno = if(op > 0) col else NA,
                                     opacidad = op, etiqueta = input[[paste0("capa_lab_", i)]]))
    })
  }

  # notes: "lat, lon, text" one per line
  notas <- function() {
    x <- trimws(strsplit(if(is.null(input$anotaciones)) "" else input$anotaciones, "\n")[[1]])
    x <- x[nzchar(x)]
    if(!length(x)) return(NULL)
    parts <- strsplit(x, ",")
    ok <- vapply(parts, length, 1L) >= 3
    if(any(!ok)) showNotification("Anotaciones: usa 'lat, lon, texto' en cada l\u00ednea.",
                                  type = "warning", duration = 6)
    parts <- parts[ok]
    if(!length(parts)) return(NULL)
    data.frame(lat = as.numeric(vapply(parts, `[`, "", 1)),
               lon = as.numeric(vapply(parts, `[`, "", 2)),
               texto = trimws(vapply(parts, function(p) paste(p[-(1:2)], collapse = ","), "")))
  }

  # each template starts with its own panels; the user can change them
  observeEvent(input$plantilla, {
    updateCheckboxGroupInput(session, "paneles", selected = switch(input$plantilla,
                                                                   clasica = c("pais", "nivel1", "nivel2", "croquis", "leyenda", "cajetin"),
                                                                   columna = c("pais", "nivel1", "nivel2", "leyenda", "cajetin"),
                                                                   circulos = c("pais", "nivel1", "leyenda", "cajetin"),
                                                                   solo_mapa = character(0)))
  }, ignoreInit = TRUE)

  # zoom circles: "lat, lon, radius, title" per line (radius and title optional)
  lupas_df <- function() {
    txt <- trimws(strsplit(if(is.null(input$lupas)) "" else input$lupas, "\n")[[1]])
    txt <- txt[nzchar(txt)]
    if(!length(txt)) return(NULL)
    parts <- lapply(strsplit(txt, ","), trimws)
    ok <- vapply(parts, function(p) length(p) >= 2 && !anyNA(suppressWarnings(as.numeric(p[1:2]))), logical(1))
    if(any(!ok)) showNotification("Lupas: usa 'lat, lon, radio, t\u00edtulo' en cada l\u00ednea.",
                                  type = "warning", duration = 6)
    parts <- parts[ok]
    if(!length(parts)) return(NULL)
    data.frame(lat = as.numeric(vapply(parts, `[`, "", 1)),
               lon = as.numeric(vapply(parts, `[`, "", 2)),
               radio = suppressWarnings(as.numeric(vapply(parts, function(p) if(length(p) >= 3) p[3] else NA_character_, ""))),
               titulo = vapply(parts, function(p) if(length(p) >= 4) paste(p[-(1:3)], collapse = ",") else "", ""))
  }

  observeEvent(input$sheet_type, {
    if(identical(input$sheet_type, "plano") && identical(input$sheet, "L-01"))
      updateTextInput(session, "sheet", value = "P-01")
    if(!identical(input$sheet_type, "plano") && identical(input$sheet, "P-01"))
      updateTextInput(session, "sheet", value = "L-01")
  }, ignoreInit = TRUE)

  # fecha de hoy en la computadora del usuario: en la web el servidor esta en
  # hora UTC y desde las 7 p. m. (Peru) ya ponia la fecha de manana
  observeEvent(input$hoy_local, {
    if(isTRUE(input$date %in% format(Sys.Date() + (-1:1), "%d/%m/%Y")))
      updateTextInput(session, "date", value = input$hoy_local)
  }, once = TRUE)

  observeEvent(input$fechas_acabado, updateSelectInput(session, "plano_acabado", selected = input$fechas_acabado))
  fecha_vista <- function() {
    x <- fechas_hechas(); g <- fechas_geo(); f <- input$fechas_sel$fecha
    if(!is.null(x) && !is.null(g) && length(f) == 1 && identical(fechas_de(), fechas_clave(g)) &&
       f %in% vapply(x, function(z) as.character(z$fecha), "")) f
  }

  sheet_args <- function() {
    common <- list(project = input$project, author = input$author,
                   advisor = input$advisor, institution = input$institution,
                   style = style())
    if(identical(input$sheet_type, "plano")) {
      ter <- dibujo()
      # sin terreno dibujado: el contorno que encierra todas las parcelas (la
      # union de parcelas separadas no es un solo poligono)
      if(is.null(ter)) ter <- sf::st_convex_hull(sf::st_union(sf::st_geometry(georef())))
      titulo <- if(identical(input$title, "Mapa de ubicaci\u00f3n del \u00e1rea de estudio")) NULL else input$title
      return(list(tipo = "plano", common = common, plano = list(
        propietario = input$plano_propietario, medicion = input$plano_medicion,
        lugar = {
          z <- trimws(c(input$distrito, input$provincia, input$departamento)); z <- z[nzchar(z)]
          # not written: the district of the field
          if(length(z)) paste(z, collapse = ", ") else {
            ct <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_transform(sf::st_union(sf::st_geometry(ter)), 4326))))
            saywa:::saywa_distrito_de(ct[1, 1], ct[1, 2])
          }
        },
        roles = if(identical(input$plano_uso, "tesis")) c("Tesista:", "Asesor:") else c("Elaborado por:", "Revisado por:"),
        terreno = ter, title = titulo, sheet = input$sheet, date = input$date,
        fondo = if(identical(input$fondo, "topografico")) "topografico" else
          if(is.null(input$plano_fondo)) "satelital" else input$plano_fondo,
        indice = if(isTRUE(input$fondo %in% c("ndvi", "ndre", "ndmi", "ndwi", "evi", "savi", "gndvi")))
          input$fondo else NULL,
        nubes = max(0.01, if(is.null(input$plano_nubes)) 0.2 else input$plano_nubes / 100),
        clases = if(is.null(input$plano_clases)) "continuo" else input$plano_clases,
        acabado = if(is.null(input$plano_acabado)) "nitido" else input$plano_acabado,
        # the date on screen in the field map, when it is of this same field; its NDVI or
        # NDRE is already here and is not downloaded again
        fecha_indice = fecha_vista(), indice_hecho = {
          f <- fecha_vista(); x <- if(!is.null(f)) fechas_hechas()
          if(!is.null(x) && identical(input$fondo, "ndvi")) saywa:::saywa_fecha_hecha(x, f, attr(x, "items")) else
            if(!is.null(x) && identical(input$fondo, "ndre") && identical(indice_de(), fechas_de()) && identical(indice_task$status(), "success")) {
              y <- tryCatch(indice_task$result(), error = function(e) NULL)
              if(length(y) && is.null(y$error)) saywa:::saywa_fecha_hecha(y, f, attr(x, "items"))
            }
        },
        despejado = isTRUE(input$plano_despejado), indice_dron = dron_de(input$plano_dron_idx),
        ortomosaico = if(!is.null(input$ortomosaico)) input$ortomosaico$datapath else
          if(!is.null(input$dron_rgb)) input$dron_rgb$datapath else NULL)))
    }
    if(identical(input$sheet_type, "ndvi")) {
      return(list(tipo = "ndvi", georef = georef(), common = common,
                  radio = max(200, input$ndvi_radio), nubes = input$ndvi_nubes / 100, despejado = isTRUE(input$ndvi_despejado),
                  indice = input$indice))
    }
    g <- georef()
    g[[fill_col()]] <- as.character(g[[fill_col()]])
    list(tipo = "ubicacion", common = common, map = list(
      georef = g, fill = fill_col(), label = label_col(),
      title = input$title, sheet = input$sheet, date = input$date,
      qr = switch(input$qr_mode, maps = "maps", url = input$qr_url, none = NULL),
      fondo = input$fondo, distrito = input$distrito,
      provincia = input$provincia, departamento = input$departamento,
      # uploaded file: a temporary file of this server, readable by the worker
      foto = if(!is.null(input$foto)) input$foto$datapath else NULL,
      foto_pos = input$foto_pos,
      capas_extra = capas_estilo(), anotaciones = notas(),
      elementos = if(is.null(input$elementos)) character(0) else input$elementos,
      detalle = input$detalle, capas = input$capas,
      indice_estilo = if(is.null(input$indice_estilo)) "continuo" else input$indice_estilo,
      insets_estilo = if(is.null(input$insets_estilo)) "atlas" else input$insets_estilo,
      plantilla = if(is.null(input$plantilla)) "clasica" else input$plantilla,
      voltear = if(is.null(input$voltear)) "no" else input$voltear,
      paneles = if(is.null(input$paneles)) character(0) else input$paneles,
      lupas = lupas_df()))
  }

  # made in this same process, the sheet of before is let go before making the next one
  ultima <- new.env()
  sheet_task <- ExtendedTask$new(function(args) {
    args$dev_path <- saywa_dev_path
    if(use_mirai) {
      mirai::mirai(saywa_build_sheet(args), args = args,
                   saywa_build_sheet = saywa_build_sheet,
                   .timeout = sheet_timeout * 1000)
    } else {
      if(is.environment(ultima$r)) { ultima$r$plot <- NULL; gc() }
      ultima$r <- list2env(saywa_build_sheet(args), parent = emptyenv()); gc()
      promises::promise_resolve(ultima$r)
    }
  })
  if(has_task_button) bslib::bind_task_button(sheet_task, "make")

  # progress bar of the sheet: the worker writes its step in this file
  prog_path <- reactiveVal(NULL)
  prog_start <- reactiveVal(Sys.time())
  # read only while a sheet is being made: a clock of its own for each visitor, on
  # all the time, kept the server busy with many people doing nothing
  prog <- function() {
    f <- isolate(prog_path()); ini <- c("0.02", "Iniciando")
    if(is.null(f) || !file.exists(f)) return(ini)
    x <- tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8")[1], error = function(e) NA)
    if(!is.na(x) && grepl("|", x, fixed = TRUE)) strsplit(x, "|", fixed = TRUE)[[1]][1:2] else ini
  }

  output$sheet_progress <- renderUI({
    if(!use_mirai) return(NULL)
    if(!identical(sheet_task$status(), "running")) return(NULL)
    invalidateLater(1000)
    v <- prog()
    pct <- max(2, min(100, round(100 * suppressWarnings(as.numeric(v[1])))))
    seg <- round(as.numeric(difftime(Sys.time(), prog_start(), units = "secs")))
    div(class = "saywa-progress",
        div(class = "saywa-progress-top",
            span(icon("spinner", class = "fa-spin"), " ", v[2]),
            span(class = "text-muted", sprintf("%d %% \u00b7 %d s", pct, seg))),
        div(class = "saywa-progress-track", role = "progressbar",
            `aria-valuenow` = pct, `aria-valuemin` = 0, `aria-valuemax` = 100,
            div(class = "saywa-progress-bar", style = sprintf("width:%d%%", pct))),
        if(seg > 60) tags$small(class = "text-muted",
                                "La primera vez en esta computadora descarga l\u00edmites y capas; las siguientes ser\u00e1n m\u00e1s r\u00e1pidas."))
  })

  observeEvent(input$make, {
    args <- tryCatch(sheet_args(), error = function(e) NULL)
    if(is.null(args)) {
      showNotification("Ubica el ensayo en Terreno (con o sin fieldbook).",
                       type = "warning", duration = 6)
      return()
    }
    f <- tempfile("saywa_progreso_", fileext = ".txt")
    writeLines("0.02|Iniciando", f)
    prog_path(f); prog_start(Sys.time())
    args$progreso <- f
    # en la web la lamina se arma en este proceso: el avance se manda al navegador
    if(!use_mirai) args$enviar <- function(p, m)
      session$sendCustomMessage("saywa-sheet-prog", list(p = p, m = m))
    sheet_task$invoke(args)
  })

  sheet <- reactive({
    res <- tryCatch(sheet_task$result(), error = function(e) {
      if(inherits(e, "shiny.silent.error")) stop(e)
      msg <- conditionMessage(e)
      if(grepl("timed out", msg, ignore.case = TRUE)) {
        msg <- paste("Tard\u00f3 m\u00e1s de", sheet_timeout / 60, "minutos.",
                     "Prueba con fondo 'Ninguno' o sin r\u00edos y v\u00edas, y vuelve a generar.")
      }
      validate(need(FALSE, paste("No se pudo generar la l\u00e1mina:", msg)))
    })
    # a mirai error comes back as a value, not as an R error
    if(inherits(res, "errorValue") || inherits(res, "miraiError")) {
      validate(need(FALSE, paste("No se pudo generar la l\u00e1mina:",
                                 if(inherits(res, "errorValue") && unclass(res) == 5L)
                                   "el servidor de mapas no respondi\u00f3 a tiempo. Prueba con fondo 'Ninguno'."
                                 else as.character(res))))
    }
    res
  })

  # what failed in the sheet stays beside it: a notice of 8 seconds was not seen
  output$lam_avisos <- renderUI({
    req(input$make > 0)
    w <- unique(sheet()$warnings)
    if(length(w)) div(class = "saywa-avisos", lapply(w, function(z) div(class = "saywa-aviso ojo", icon("triangle-exclamation"), div(tags$span(z)))))
  })

  output$lam_hay <- reactive(isTRUE(input$make > 0))
  outputOptions(output, "lam_hay", suspendWhenHidden = FALSE)
  output$sheet_plot <- renderImage({
    req(input$make > 0)
    s <- sheet()
    f <- tempfile(fileext = ".png")
    saywa:::saywa_font(attr(s$plot, "saywa_letra"))   # made in another process
    if(!is.null(s$preview) && file.exists(s$preview)) {
      file.copy(s$preview, f)          # rendered in the background process
    } else {
      ggplot2::ggsave(f, s$plot, width = 42, height = 29.7, units = "cm",
                      dpi = 130, bg = "white")
    }
    list(src = f, contentType = "image/png", alt = "lamina",
         style = "width:100%;max-width:1000px;height:auto;display:block;margin:0 auto;")
  }, deleteFile = TRUE)

  # descargas -------------------------------------------------------------------------

  base_name <- reactive(paste0("saywa_", format(Sys.Date(), "%Y%m%d")))

  export_file <- function(format) {
    downloadHandler(
      filename = function() paste0(base_name(), ".", format),
      content = function(file) {
        # written with its real name first, so Google Earth shows that name
        dir <- tempfile(); dir.create(dir)
        out <- saywa_export(georef(), file.path(dir, base_name()), format = format,
                            label = label_col(), info = fill_col(),
                            palette = palette())
        file.copy(out, file, overwrite = TRUE)
      }
    )
  }

  output$dl_kml <- export_file("kml")
  output$dl_gpx <- export_file("gpx")
  output$dl_geojson <- export_file("geojson")

  output$dl_shp <- downloadHandler(
    filename = function() paste0(base_name(), "_shp.zip"),
    content = function(file) {
      dir <- file.path(tempdir(), "saywa_shp")
      unlink(dir, recursive = TRUE)
      dir.create(dir)
      saywa_export(georef(), file.path(dir, "parcelas"), format = "shp",
                   label = label_col(), info = fill_col())
      utils::zip(file, list.files(dir, full.names = TRUE), flags = "-j9Xq")
    }
  )

  stake <- reactive({
    saywa_stakeout(plots(), lon = input$lon, lat = input$lat,
                   angulo = input$angulo)
  })

  output$stake_table <- DT::renderDT({
    DT::datatable(stake(), rownames = FALSE,
                  options = list(pageLength = 12, scrollX = TRUE))
  })

  output$dl_stake <- downloadHandler(
    filename = function() paste0(base_name(), "_replanteo.xlsx"),
    content = function(file) writexl::write_xlsx(stake(), file)
  )

  # PNG / PDF in A3 or A4 (A4 is the A3 sheet reduced, like a photocopy)
  # SVG is always A3 and editable (Inkscape, Illustrator, PowerPoint)
  sheet_file <- function(ext) {
    downloadHandler(
      filename = function() {
        tipo <- switch(if(is.null(sheet()$tipo)) "" else sheet()$tipo,
                       ndvi = "_lamina_ndvi_", plano = "_plano_terreno_", "_lamina_")
        paste0(base_name(), tipo, if(ext == "svg") "A3_editable" else input$paper, ".", ext)
      },
      content = function(file) {
        req(input$make > 0)
        tmp <- tempfile(fileext = paste0(".", ext))
        saywa::saywa_save(sheet()$plot, tmp, paper = input$paper)
        file.copy(tmp, file, overwrite = TRUE)
      }
    )
  }

  output$dl_png <- sheet_file("png")
  output$dl_pdf <- sheet_file("pdf")
  output$dl_svg <- sheet_file("svg")

  # all the layers of the sheet in one GeoPackage, to finish it in QGIS/ArcGIS
  output$dl_gpkg <- downloadHandler(
    filename = function() paste0(base_name(), "_lamina_capas.gpkg"),
    content = function(file) {
      req(input$make > 0)
      validate(need(!is.null(attr(sheet()$plot, "saywa_layers")),
                    "Las capas solo se guardan en la l\u00e1mina de ubicaci\u00f3n."))
      tmp <- tempfile(fileext = ".gpkg")
      saywa::saywa_layers(sheet()$plot, tmp)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  # sample of the chosen font
  output$font_muestra <- renderImage({
    req(nzchar(input$font))
    aviso <- NULL
    fam <- withCallingHandlers(saywa:::saywa_font(input$font), warning = function(w) {
      aviso <<- conditionMessage(w); invokeRestart("muffleWarning") })
    if(!is.null(aviso)) showNotification(aviso, type = "warning", duration = 10)
    g <- ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0, y = c(1, 0), hjust = 0, family = fam, fontface = c("bold", "plain"), size = c(4.2, 3.4),
                        label = c("Ubicaci\u00f3n del \u00e1rea de estudio", "Parcela \u00d1-12 \u00b7 1:2 500 \u00b7 3,75 ha")) +
      ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(-0.6, 1.6), clip = "off") + ggplot2::theme_void()
    f <- tempfile(fileext = ".png")
    ggplot2::ggsave(f, g, width = 7.6, height = 1.6, units = "cm", dpi = 220, bg = "white")
    list(src = f, contentType = "image/png", alt = input$font, style = "width:100%;max-width:300px;height:auto;")
  }, deleteFile = TRUE)

  # riego (FAO-56) -------------------------------------------------------------

  kc_tab <- saywa::saywa_kc_fao()
  suelos <- saywa::saywa_suelos_fao()

  # crop -> suggested Kc of FAO-56 (always editable)
  observeEvent(list(input$riego_cultivo, input$riego_etapa), {
    k <- kc_tab[kc_tab$cultivo == input$riego_cultivo, ]
    if(nrow(k) == 0) return()
    updateNumericInput(session, "riego_kc_ini", value = k$kc_ini)
    updateNumericInput(session, "riego_kc_med", value = k$kc_med)
    updateNumericInput(session, "riego_kc_fin", value = k$kc_fin)
    for(i in 1:4) updateNumericInput(session, paste0("riego_l", i), value = k[[c("l_ini", "l_des", "l_med", "l_fin")[i]]])
    v <- switch(input$riego_etapa, ini = k$kc_ini, med = k$kc_med, fin = k$kc_fin,
                # development: FAO-56 goes linearly from Kc ini to Kc mid
                dev = round((k$kc_ini + k$kc_med) / 2, 2))
    updateNumericInput(session, "riego_kc", value = v)
  })

  # root depth and p of the crop (FAO-56 Table 22); permanent crops have no
  # stages, so they go with one Kc
  observeEvent(input$riego_cultivo, {
    k <- kc_tab[kc_tab$cultivo == input$riego_cultivo, ]
    if(nrow(k) == 0) return()
    updateNumericInput(session, "riego_zr", value = k$zr)
    updateNumericInput(session, "riego_p", value = k$p)
    updateRadioButtons(session, "riego_modo", selected = if(is.na(k$l_ini)) "etapa" else "curva")
    updateNumericInput(session, "riego_zr_ini", value = if(is.na(k$l_ini) || k$cultivo == "Arroz") NA else 0.15)
  })

  output$riego_kc_nota <- renderUI({
    k <- kc_tab[kc_tab$cultivo == input$riego_cultivo, ]
    txt <- if(nrow(k) == 0) {
      tr("Escribe los Kc de tu cultivo.", "Type the Kc of your crop.")
    } else {
      tr(paste0("Kc de FAO-56 (Cuadro 12) para clima subh\u00famedo; aj\u00fastalos a tu zona.",
                if(nzchar(k$nota)) paste0(" ", k$nota, ".") else "",
                if(!is.na(k$region)) paste0(" Las etapas son las del Cuadro 11 para ", k$region, ": c\u00e1mbialas por las de tu variedad.") else "",
                if(k$cultivo == "Arroz") " Para arroz inundado este balance no sirve: es para arroz en suelo sin l\u00e1mina de agua." else ""),
         "FAO-56 Kc (Table 12) for a sub-humid climate; adjust them to your area.")
    }
    tags$small(class = "text-muted", txt)
  })

  observeEvent(input$riego_textura, {
    k <- suelos[suelos$textura == input$riego_textura, ]
    if(nrow(k) == 0) return()
    updateNumericInput(session, "riego_cc", value = k$cc)
    updateNumericInput(session, "riego_pmp", value = k$pmp)
  })

  # suelo: SoilGrids, analisis de laboratorio y agua del suelo ------------------

  # SoilGrids in the background (like the sheet): the app keeps working while
  # ISRIC answers, and a slow server never freezes it
  suelo_job <- function(lat, lon, dev_path) {
    if(!is.null(dev_path) && !"saywa" %in% loadedNamespaces())
      suppressMessages(pkgload::load_all(dev_path, quiet = TRUE, export_all = FALSE,
                                         helpers = FALSE, attach_testthat = FALSE))
    tryCatch(list(ok = saywa::saywa_suelo(lat, lon)),
             error = function(e) list(error = conditionMessage(e)))
  }
  environment(suelo_job) <- globalenv()
  suelo_task <- ExtendedTask$new(function(lat, lon) {
    if(use_mirai) {
      mirai::mirai(suelo_job(lat, lon, dev_path), suelo_job = suelo_job, lat = lat, lon = lon,
                   dev_path = saywa_dev_path, .timeout = 200 * 1000)
    } else {
      promises::promise_resolve(suelo_job(lat, lon, saywa_dev_path))
    }
  })
  observeEvent(input$suelo_go, {
    req(is.finite(input$lat), is.finite(input$lon))
    if(identical(suelo_task$status(), "running")) return()
    suelo_task$invoke(input$lat, input$lon)
  })
  suelo_res <- reactive({
    st <- suelo_task$status()
    if(st == "success") suelo_task$result()
    else if(st == "error") list(error = "SoilGrids tard\u00f3 demasiado o fall\u00f3; intenta de nuevo m\u00e1s tarde.")
    else if(st == "running") list(running = TRUE)
    else NULL
  })
  suelo_sg <- reactive({ r <- suelo_res(); if(!is.null(r$ok)) r$ok else NULL })
  suelo_error <- reactive({
    r <- suelo_res()
    if(isTRUE(r$running)) "Consultando SoilGrids (ISRIC) en segundo plano: puedes seguir usando la app." else r$error
  })

  lab <- reactive({
    v <- function(x) if(is.null(x) || !is.finite(x)) NA_real_ else x
    a <- saywa::saywa_analisis(arena = v(input$lab_arena), limo = v(input$lab_limo),
                               arcilla = v(input$lab_arcilla), ph = v(input$lab_ph),
                               ce = v(input$lab_ce), ce_unidad = if(is.null(input$lab_ce_u)) "dS/m" else input$lab_ce_u,
                               mo = v(input$lab_mo), c_org = v(input$lab_c), n = v(input$lab_n),
                               n_unidad = if(is.null(input$lab_n_u)) "%" else input$lab_n_u,
                               p = v(input$lab_p), k2o = v(input$lab_k2o), k = v(input$lab_kppm),
                               cic = v(input$lab_cic),
                               tabla = if(is.null(input$lab_tabla)) "usda" else input$lab_tabla,
                               ca = v(input$lab_ca), mg = v(input$lab_mg), k_cam = v(input$lab_kc),
                               na = v(input$lab_na), al = v(input$lab_al), h = v(input$lab_h),
                               cice = v(input$lab_cice))
    if(nrow(a) == 0) NULL else a
  })

  # the water of the soil: the lab analysis first (measured), SoilGrids if not
  suelo_agua <- reactive({
    l <- lab()
    if(!is.null(l) && !is.null(attr(l, "agua"))) {
      w <- attr(l, "agua")
      tex <- l$clase[l$parametro == "Clase textural"]
      return(list(cc = w$cc, pmp = w$pmp, adt = w$adt_mm_m,
                  textura = if(length(tex)) tex else NA,
                  fuente = "Tu an\u00e1lisis de laboratorio, con Saxton y Rawls (2006)"))
    }
    sg <- tryCatch(suelo_sg(), error = function(e) NULL)
    if(is.null(sg)) return(NULL)
    r <- saywa::saywa_suelo_resumen(sg, hasta = 30)
    # lab without texture: SoilGrids texture with the organic matter of the lab
    mo_lab <- if(!is.null(l)) attr(l, "mo") else NA
    if(is.finite(mo_lab) && is.finite(r$sand) && is.finite(r$clay)) {
      w <- saywa::saywa_agua_suelo(r$sand, r$clay, mo_lab)
      return(list(cc = w$cc, pmp = w$pmp, adt = w$adt_mm_m, textura = r$textura,
                  fuente = paste0("Saxton y Rawls (2006) con textura de SoilGrids (0-30 cm) ",
                                  "y la materia org\u00e1nica de tu an\u00e1lisis")))
    }
    list(cc = r$cc, pmp = r$pmp, adt = r$adt_mm_m, textura = r$textura, ph = r$phh2o,
         fuente = paste0(r$fuente_agua, "; promedio 0-30 cm"))
  })

  output$suelo_resumen <- renderUI({
    w <- suelo_agua()
    # the SoilGrids error never hides the lab analysis
    err <- if(!is.null(suelo_error()))
      div(class = if(isTRUE(suelo_res()$running)) "text-muted" else "text-danger",
          if(isTRUE(suelo_res()$running)) icon("spinner", class = "fa-spin"), suelo_error())
    if(is.null(w)) {
      if(!is.null(err)) return(err)
      if(!is.null(lab())) {
        return(tags$p(class = "text-muted",
                      tr("Para el agua del suelo (Riego) falta la textura: ll\u00e9nala o presiona \"Consultar SoilGrids\" (se usar\u00e1 su textura con tu materia org\u00e1nica).",
                         "Soil water (Irrigation) needs texture: fill it in or press \"Query SoilGrids\" (its texture with your organic matter).")))
      }
      return(tags$p(class = "text-muted",
                    tr("Presiona \"Consultar SoilGrids\" o llena tu an\u00e1lisis de laboratorio.",
                       "Press \"Query SoilGrids\" or fill in your lab analysis.")))
    }
    tile <- function(valor, es, en, ic) div(class = "saywa-wx-tile", icon(ic),
                                            div(class = "saywa-wx-val", valor), div(class = "saywa-wx-lab", tr(es, en)))
    f2 <- function(x, d = 2) if(is.finite(x)) formatC(x, format = "f", digits = d) else "\u2014"
    sg0 <- tryCatch(suelo_sg(), error = function(e) NULL)
    dm <- if(!is.null(sg0)) attr(sg0, "distancia_m") else NULL
    cerca <- if(length(dm) && is.finite(dm) && dm > 0)
      div(class = "alert alert-warning py-2", icon("location-dot"),
          tr(sprintf("Tu punto cae donde SoilGrids no tiene suelo (ciudad, agua o roca): se us\u00f3 el suelo m\u00e1s cercano, a unos %s m. Para tu campo, pon el punto dentro de \u00e9l.", dm),
             sprintf("Your point falls where SoilGrids has no soil (city, water or rock): the nearest soil, about %s m away, was used. Put the point inside your field.", dm)))
    # one cell of SoilGrids is 6.25 ha: how many different values a field can have
    ha <- terreno_ha()
    una <- if(!is.null(sg0)) div(class = "saywa-nota", icon("circle-info"), tr(
      paste0(if(is.finite(ha) && ha < 6.25) sprintf("Tu terreno (%s ha) entra en una sola celda de SoilGrids (6.25 ha): este valor es el mismo para todo el lote. ", format(round(ha, 2))) else "SoilGrids da un valor cada 6.25 ha. ",
             "Sirve de referencia y para el riego, no para decidir cu\u00e1nto fertilizante o cal aplicar: para eso pon tu an\u00e1lisis en el paso 2. Toma una muestra compuesta por cada zona del NDVI (Terreno > NDVI > Zonas)."),
      paste0(if(is.finite(ha) && ha < 6.25) sprintf("Your field (%s ha) fits in one SoilGrids cell (6.25 ha): this value is the same for all of it. ", format(round(ha, 2))) else "SoilGrids gives one value every 6.25 ha. ",
             "Use it as a reference and for irrigation, not to decide fertilizer or lime: for that enter your analysis in step 2. Take one composite sample per NDVI zone (Field > NDVI > Zones).")))
    tagList(
      err, cerca, una,
      div(class = "saywa-wx saywa-wx-now saywa-wx-riego",
          tile(if(is.na(w$textura)) "\u2014" else w$textura, "Textura", "Texture", "layer-group"),
          tile(f2(w$cc), "Cap. de campo (m\u00b3/m\u00b3)", "Field capacity", "droplet"),
          tile(f2(w$pmp), "P. de marchitez (m\u00b3/m\u00b3)", "Wilting point", "leaf"),
          tile(paste(f2(w$adt, 0), "mm/m"), "Agua disponible", "Available water", "glass-water")),
      tags$small(class = "text-muted", paste("Fuente:", w$fuente)),
      div(class = "saywa-section",
          actionButton("suelo_a_riego", tr("Usar en Riego", "Use in Irrigation"),
                       icon = icon("arrow-right"), class = "btn btn-primary btn-sm")))
  })

  output$suelo_tabla <- DT::renderDT({
    sg <- tryCatch(suelo_sg(), error = function(e) NULL)
    req(sg)
    d <- data.frame(Profundidad = sg$profundidad, `Arena %` = sg$sand, `Limo %` = sg$silt,
                    `Arcilla %` = sg$clay, pH = sg$phh2o, `C org. g/kg` = sg$soc,
                    `CIC cmol/kg` = sg$cec, `Da g/cm3` = sg$bdod, `CC % vol` = sg$wv0033,
                    `PMP % vol` = sg$wv1500, check.names = FALSE)
    d$Textura <- mapply(saywa::saywa_textura, sg$sand, sg$silt, sg$clay)
    DT::datatable(d, rownames = FALSE, options = list(dom = "t", ordering = FALSE),
                  caption = paste0("SoilGrids 2.0 (ISRIC, 250 m, CC BY 4.0), por profundidad.",
                                   if(anyNA(d[2:10])) " Los vac\u00edos son datos que el servidor no devolvi\u00f3: vuelve a consultar en un rato.")) |>
      DT::formatRound(2:10, 1)
  })

  output$suelo_lab <- renderUI({
    l <- lab(); req(l)
    fmt <- function(x) ifelse(is.na(x), "", as.character(x))
    num <- function(x) ifelse(is.na(x), "", formatC(x, format = "fg", digits = 4, flag = "#"))
    num <- function(x) ifelse(is.na(x), "", sub("\\.?0+$", "", formatC(round(x, 3), format = "f", digits = 3)))
    tagList(
      tags$h6(class = "saywa-wx-h", tr("Tu an\u00e1lisis", "Your analysis")),
      tags$table(class = "table table-sm",
                 tags$thead(tags$tr(tags$th("Par\u00e1metro"), tags$th("Valor"), tags$th("Clase"), tags$th("Fuente"))),
                 tags$tbody(lapply(seq_len(nrow(l)), function(i) tags$tr(
                   tags$td(l$parametro[i]), tags$td(paste(num(l$valor[i]), l$unidad[i])),
                   tags$td(fmt(l$clase[i])), tags$td(tags$small(fmt(l$fuente[i]))))))))
  })

  # liming: aluminium saturation down to what the crop tolerates
  encalar <- function(al, ca, mg) {
    if(!isTRUE(is.finite(input$enc_ras))) return(NULL)
    da <- input$enc_da
    if(!isTRUE(is.finite(da))) {
      sg <- tryCatch(suelo_sg(), error = function(e) NULL)
      da <- if(!is.null(sg)) saywa::saywa_suelo_resumen(sg, hasta = max(5, min(60, input$enc_prof)))$bdod else NA
    }
    if(!isTRUE(is.finite(da))) return("Falta la densidad aparente: escr\u00edbela o consulta SoilGrids.")
    tryCatch(cbind(saywa::saywa_encalado(al, ca, mg, ras = input$enc_ras, da = da, profundidad = input$enc_prof,
                                         prnt = input$enc_prnt), da = da),
             error = function(e) conditionMessage(e))
  }
  output$enc_res <- renderUI({
    ok <- vapply(c(input$lab_al, input$lab_ca, input$lab_mg), function(v) isTRUE(is.finite(v)), logical(1))
    if(length(ok) < 3 || !all(ok)) return(tags$small(class = "text-muted", "Llena Al, Ca y Mg en el an\u00e1lisis de laboratorio."))
    r <- encalar(input$lab_al, input$lab_ca, input$lab_mg)
    if(is.null(r)) return(tags$small(class = "text-muted", "Escribe la saturaci\u00f3n de aluminio que tolera tu cultivo."))
    if(is.character(r)) return(div(class = "text-danger", r))
    if(r$caco3_t_ha == 0) return(tags$p(sprintf(
      "No hace falta encalar por aluminio: la saturaci\u00f3n es %.0f %% y tu cultivo tolera %.0f %%.", r$saturacion, input$enc_ras)))
    tagList(
      tags$p(class = "mb-1", tags$b(sprintf("%.1f t/ha de tu cal", r$producto_t_ha)),
             sprintf(" (%.1f t/ha de CaCO3 puro) para bajar el aluminio de %.0f %% a %.0f %%.", r$caco3_t_ha, r$saturacion, input$enc_ras)),
      tags$small(class = "text-muted",
                 sprintf("%.2f meq Ca/100 g, factor %.1f, densidad %.2f g/cm\u00b3%s, %g cm. Es una estimaci\u00f3n: conf\u00edrmala con una prueba en campo.",
                         r$meq_ca, r$factor, r$da, if(isTRUE(is.finite(input$enc_da))) "" else " (SoilGrids)", input$enc_prof)))
  })

  # several samples ---------------------------------------------------------
  lote <- reactive({
    f <- lote_arch(); req(f)
    x <- tryCatch({
      if(grepl("\\.csv$", f$name, ignore.case = TRUE)) saywa:::saywa_leer_csv(f$datapath)
      else readxl::read_excel(f$datapath)
    }, error = function(e) NULL)
    validate(need(!is.null(x) && nrow(x) > 0, "No se pudo leer el archivo: usa la plantilla."))
    r <- saywa::saywa_analisis_lote(x,
                               tabla = if(is.null(input$lab_tabla)) "usda" else input$lab_tabla,
                               ce_unidad = if(is.null(input$lab_ce_u)) "dS/m" else input$lab_ce_u,
                               n_unidad = if(is.null(input$lab_n_u)) "%" else input$lab_n_u)
    # lime of each sample, when the tolerance of the crop is given
    k <- c("Al cambiable", "Ca cambiable", "Mg cambiable")
    if(all(k %in% names(r$valores))) {
      e <- encalar(r$valores[[k[1]]], r$valores[[k[2]]], r$valores[[k[3]]])
      if(is.data.frame(e)) r$valores[["Cal (t/ha)"]] <- e$producto_t_ha
    }
    r
  })
  output$lote_nota <- renderUI({
    r <- lote()
    tagList(
      if(length(r$avisos)) div(class = "alert alert-warning py-2", tags$ul(class = "mb-0", lapply(r$avisos, tags$li))),
      tags$small(class = "text-muted",
                 sprintf("%d muestras. Cada celda: valor (clase). Las clases usan la tabla elegida en el an\u00e1lisis de laboratorio.",
                         nrow(r$valores))))
  })
  output$lote_tabla <- DT::renderDT({
    r <- lote(); v <- r$valores; cl <- r$clases
    show <- v
    for(p in setdiff(names(v), "muestra")) {
      val <- if(is.numeric(v[[p]])) sub("\\.?0+$", "", formatC(round(v[[p]], 3), format = "f", digits = 3)) else v[[p]]
      val[is.na(v[[p]])] <- ""
      if(p %in% names(cl) && p != "Clase textural") {
        k <- cl[[p]]; val <- ifelse(is.na(k), val, paste0(val, " (", k, ")"))
      }
      show[[p]] <- val
    }
    DT::datatable(show, rownames = FALSE,
                  options = list(dom = "t", ordering = FALSE, scrollX = TRUE, pageLength = 100))
  })
  output$lote_plantilla <- downloadHandler(
    filename = "plantilla_suelo_saywa.xlsx",
    content = function(file) saywa::saywa_plantilla_suelo(file))
  output$lote_xlsx <- downloadHandler(
    filename = function() paste0(base_name(), "_suelo_muestras.xlsx"),
    content = function(file) {
      r <- lote()
      writexl::write_xlsx(list(valores = r$valores, clases = r$clases), file)
    })

  output$suelo_xlsx <- downloadHandler(
    filename = function() paste0(base_name(), "_suelo.xlsx"),
    content = function(file) {
      out <- list()
      sg <- tryCatch(suelo_sg(), error = function(e) NULL)
      if(!is.null(sg)) out$soilgrids <- sg
      if(!is.null(lab())) out$laboratorio <- as.data.frame(lab())
      if(!length(out)) out$suelo <- data.frame(nota = "Sin datos de suelo")
      writexl::write_xlsx(out, file)
    })

  observeEvent(input$suelo_a_riego, {
    w <- suelo_agua(); req(w, is.finite(w$cc), is.finite(w$pmp))
    updateSelectInput(session, "riego_textura", selected = "Desde la pesta\u00f1a Suelo")
    updateNumericInput(session, "riego_cc", value = round(w$cc, 3))
    updateNumericInput(session, "riego_pmp", value = round(w$pmp, 3))
    updateNavbarPage(session, "tabs", selected = "Riego")
    showNotification(sprintf("Riego usa CC = %.2f y PMP = %.2f m\u00b3/m\u00b3 (%s).",
                             w$cc, w$pmp, w$fuente), type = "message", duration = 8)
  })

  observeEvent(input$riego_sistema, {
    ef <- c(goteo = 0.9, aspersion = 0.75, gravedad = 0.6)[input$riego_sistema]
    if(!is.na(ef)) updateNumericInput(session, "riego_ef", value = unname(ef))
  })

  # "15/12/2026 20" or "2026-12-15, 20 mm", one irrigation per line
  leer_riegos <- function(txt) {
    l <- trimws(strsplit(if(is.null(txt)) "" else txt, "\n")[[1]]); l <- l[nzchar(l)]
    if(!length(l)) return(NULL)
    f <- sub("^([0-9/-]+).*$", "\\1", l)
    mm <- saywa:::saywa_num(sub(" *mm *$", "", sub("^[0-9/-]+[ ,;:\t]+", "", l), ignore.case = TRUE))
    fe <- as.Date(vapply(f, function(z) as.numeric(as.Date(z, tryFormats = c("%d/%m/%Y", "%Y-%m-%d", "%d-%m-%Y"), optional = TRUE)),
                         numeric(1)), origin = "1970-01-01")
    mal <- is.na(fe) | is.na(mm) | mm < 0 | fe < as.Date("2000-01-01")
    validate(need(!any(mal), paste0("No se entiende este riego: \"", l[mal][1], "\". Escribe fecha y mm, por ejemplo 15/12/2026 20.")))
    data.frame(fecha = unname(fe), mm = mm)
  }

  riego <- eventReactive(input$riego_go, {
    validate(need(is.numeric(input$lat) && is.numeric(input$lon),
                  "Ubica el ensayo en Terreno."),
             need(is.finite(input$riego_zr) && input$riego_zr > 0,
                  "Indica la profundidad de ra\u00edces (m)."))
    curva <- identical(input$riego_modo, "curva")
    etapas <- c(input$riego_l1, input$riego_l2, input$riego_l3, input$riego_l4)
    if(curva) validate(need(all(is.finite(etapas) & etapas > 0),
                            "Para la curva de Kc indica la duraci\u00f3n de las cuatro etapas (d\u00edas)."))
    siembra <- input$riego_siembra
    hoy <- saywa:::saywa_hoy(input$lon)
    anota <- identical(input$riego_pasado, "hechos")
    hechos <- if(anota) leer_riegos(input$riego_hechos) else NULL

    wx <- withProgress(message = "Consultando ETo y lluvia (Open-Meteo)...", value = 0.3, {
      tryCatch(saywa::saywa_clima(input$lat, input$lon,
                                  siembra = if(siembra <= hoy) siembra else NULL,
                                  cosecha = hoy, dias = 16),
               error = function(e) e)
    })
    if(inherits(wx, "error")) validate(need(FALSE, paste("Open-Meteo:", conditionMessage(wx))))

    keep <- c("fecha", "et0", "lluvia", "fuente")
    pasado <- if(!is.null(wx$campania)) wx$campania[, keep] else NULL
    futuro <- wx$pronostico[, keep]
    if(!is.null(pasado)) futuro <- futuro[futuro$fecha > max(pasado$fecha), ]
    futuro <- futuro[futuro$fecha >= siembra, ]
    d <- rbind(pasado, futuro)
    validate(need(!is.null(d) && nrow(d) > 0, "No hay datos de ETo para esas fechas."))

    # whole cycle: after the forecast, the 10-year average up to harvest
    series <- NULL; conocido <- d; normal_falla <- ""; sin_normal <- NULL
    ciclo <- if(curva && all(is.finite(etapas))) sum(etapas) else input$riego_ciclo
    if(is.numeric(ciclo) && is.finite(ciclo) && ciclo > 0) {
      fin_ciclo <- siembra + ciclo - 1
      if(fin_ciclo > max(d$fecha)) {
        nor <- withProgress(message = "Clima de los \u00faltimos 10 a\u00f1os para el resto del ciclo (ERA5)...", value = 0.6,
                            tryCatch(saywa::saywa_clima_normal(input$lat, input$lon, max(d$fecha) + 1, fin_ciclo),
                                     error = function(e) { normal_falla <<- conditionMessage(e); NULL }))
        if(is.null(nor)) {
          # it stays in the results, not only in a notice that goes away
          sin_normal <- paste0("El plan llega solo hasta el pron\u00f3stico (", format(max(d$fecha), "%d/%m/%Y"),
                               "), no hasta la cosecha: no se pudo traer el clima de los \u00faltimos 10 a\u00f1os",
                               if(nzchar(normal_falla)) paste0(" (", normal_falla, ")") else "", ". Espera un minuto y vuelve a calcular.")
        } else { d <- rbind(d, nor[, keep]); series <- attr(nor, "series") }
      }
      d <- d[d$fecha <= fin_ciclo, , drop = FALSE]
    }

    arg <- list(
      siembra = siembra,
      kc = if(curva) c(input$riego_kc_ini, input$riego_kc_med, input$riego_kc_fin) else input$riego_kc,
      etapas = if(curva) etapas else NULL,
      cc = input$riego_cc, pmp = input$riego_pmp, zr = input$riego_zr, p = input$riego_p,
      eficiencia = input$riego_ef, area_ha = input$riego_area, caudal_m3h = input$riego_caudal,
      zr_ini = if(curva && isTRUE(is.finite(input$riego_zr_ini))) input$riego_zr_ini else NULL,
      riegos = hechos, planificar_desde = if(anota) hoy else NULL, hoy = hoy)
    aviso <- character(0)
    x <- tryCatch(withCallingHandlers(do.call(saywa::saywa_riego, c(list(d), arg)), warning = function(w) {
      aviso <<- c(aviso, conditionMessage(w)); invokeRestart("muffleWarning") }),
      error = function(e) validate(need(FALSE, conditionMessage(e))))
    x$avisos <- c(sin_normal, aviso,
      if(!curva && !is.na(kc_tab$l_ini[match(input$riego_cultivo, kc_tab$cultivo)]) && nrow(d) > 45)
        sprintf("Usaste un solo Kc (%.2f) para %d d\u00edas. En %s el Kc cambia mucho durante el ciclo: usa la curva por etapas.",
                input$riego_kc, nrow(d), tolower(input$riego_cultivo)))
    if(!is.null(series))
      x$anios <- tryCatch(do.call(saywa::saywa_riego_anios, c(list(conocido, series), arg)), error = function(e) NULL)
    x
  })

  # the field in use, above every tab: what is known of it so far
  ndvi_ultimo <- reactiveVal(NULL); riego_proximo <- reactiveVal(NULL)
  observeEvent(fechas_task$status(), {
    if(!identical(fechas_task$status(), "success")) return()
    x <- tryCatch(fechas_task$result(), error = function(e) NULL)
    if(length(x) && is.null(x$error)) ndvi_ultimo(list(v = x[[length(x)]]$media, f = as.Date(x[[length(x)]]$fecha), de = fechas_de()))
  })
  donde <- function() paste(round(input$lat, 3), round(input$lon, 3))
  observeEvent(riego(), riego_proximo(list(f = riego()$resumen$proximo, de = donde())))
  terreno_ha <- reactive({
    g <- dibujo(); if(is.null(g)) return(NA_real_)
    s2 <- suppressMessages(sf::sf_use_s2(!requireNamespace("lwgeom", quietly = TRUE))); on.exit(suppressMessages(sf::sf_use_s2(s2)))
    as.numeric(sf::st_area(g)) / 1e4
  })
  # the area of the irrigation is that of the field, while nobody writes another
  area_puesta <- NA_real_
  observeEvent(terreno_ha(), {
    if(is.finite(terreno_ha()) && (!isTRUE(is.finite(input$riego_area)) || isTRUE(abs(input$riego_area - area_puesta) < 1e-6))) {
      area_puesta <<- round(terreno_ha(), 3); updateNumericInput(session, "riego_area", value = area_puesta)
    }
  })
  output$franja <- renderUI({
    ha <- terreno_ha(); g <- dibujo(); n <- ndvi_ultimo(); r <- riego_proximo()
    lugar <- if(nzchar(trimws(if(is.null(input$place)) "" else input$place))) input$place else sprintf("%.4f, %.4f", input$lat, input$lon)
    dato <- function(es, en, v) div(class = "saywa-franja-d", tags$span(tr(es, en)), tags$b(v))
    tagList(
      div(class = "saywa-franja-n", icon("location-dot"), tags$b(lugar)),
      if(is.finite(ha)) dato("Terreno", "Field", paste(format(round(ha, 2), nsmall = 2), "ha")) else
        if(sin_fb()) div(class = "saywa-franja-d", tags$span(tr("Todav\u00eda no marcaste tu terreno", "You have not marked your field yet"))),
      if(!is.null(n) && !is.null(g) && identical(n$de, fechas_clave(sf::st_transform(g, 4326)))) dato("NDVI", "NDVI", paste0(format(n$v, nsmall = 2, digits = 2), " (", format(n$f, "%d/%m"), ")")),
      if(!is.null(r) && identical(r$de, donde())) dato("Pr\u00f3ximo riego", "Next irrigation", if(is.na(r$f)) "\u2014" else format(r$f, "%d/%m/%Y")),
      tags$button(type = "button", class = "btn btn-sm btn-outline-primary", onclick = "saywaGo('Terreno')",
                  if(is.finite(ha)) tr("Cambiar", "Change") else tr("Marcar mi terreno", "Mark my field")))
  })

  output$riego_hoy <- renderUI({
    if(input$riego_go < 1) return(div(class = "saywa-vacio", icon("droplet"), div(tags$strong(tr("\u00bfCu\u00e1ndo y cu\u00e1nto regar?", "When and how much to irrigate?")),
      tags$span(tr("Elige tu cultivo y la fecha de siembra, y pulsa Calcular riego.", "Choose your crop and the sowing date, and press Compute irrigation.")))))
    x <- riego(); cal <- x$calendario; hoy <- saywa:::saywa_hoy(input$lon); f <- x$resumen$proximo
    if(is.na(f)) return(div(class = "saywa-vacio", icon("circle-check"), div(tags$strong(tr("No hace falta regar", "No need to irrigate")),
      tags$span(tr("Con la lluvia prevista, el suelo no llega al punto de riego en este periodo.", "With the expected rain the soil does not reach the irrigation point in this period.")))))
    k <- cal[cal$fecha == f, ][1, ]; names(k)[1:8] <- c("fecha", "dds", "riego", "fuente", "neto", "bruto", "vol", "horas"); dias <- as.numeric(f - hoy)
    cuando <- if(dias <= 0) tr("Riega hoy", "Irrigate today") else if(dias == 1) tr("Riega ma\u00f1ana", "Irrigate tomorrow") else
      tr(sprintf("Riega el %s", format(f, "%d/%m/%Y")), sprintf("Irrigate on %s", format(f, "%d/%m/%Y")))
    tagList(
      div(class = "saywa-ahora",
          div(class = "saywa-ahora-t", icon("droplet"), div(tags$b(cuando), tags$span(if(dias > 1) tr(sprintf("faltan %d d\u00edas", dias), sprintf("in %d days", dias))))),
          div(class = "saywa-ahora-d",
              div(tags$b(sprintf("%.0f mm", k$bruto)), tr("l\u00e1mina a aplicar", "depth to apply")),
              if(is.finite(k$vol)) div(tags$b(paste(format(round(k$vol), big.mark = " "), "m\u00b3")), tr("volumen", "volume")),
              if(is.finite(k$horas)) div(tags$b(sprintf("%.1f h", k$horas)), tr("de riego", "of irrigation")),
              if(is.finite(k$vol) && isTRUE(input$riego_costo > 0)) div(tags$b(paste("S/", format(round(k$vol * input$riego_costo, 2), nsmall = 2, big.mark = " "))), tr("de agua", "of water")))),
      if(dias > 16) tags$small(class = "text-muted", tr("Esa fecha est\u00e1 m\u00e1s all\u00e1 del pron\u00f3stico: sale de un a\u00f1o t\u00edpico. Vuelve a calcular cada semana.", "That date is beyond the forecast: it comes from a typical year. Compute again every week.")))
  })

  output$riego_resumen <- renderUI({
    x <- riego(); r <- x$resumen
    caja <- function(valor, es, en, ic) {
      div(class = "saywa-wx-tile", icon(ic), div(class = "saywa-wx-val", valor),
          div(class = "saywa-wx-lab", tr(es, en)))
    }
    mm <- function(v) paste(format(round(v), big.mark = " "), "mm")
    an <- x$anios
    tagList(
    if(length(x$avisos)) div(class = "alert alert-warning py-2", tags$ul(class = "mb-0", lapply(x$avisos, tags$li))),
    if(r$dias_estres > 0) div(class = "alert alert-warning py-2",
      sprintf("Con los riegos que anotaste el cultivo pas\u00f3 %d d\u00eda(s) con falta de agua: us\u00f3 %.0f mm de los %.0f que necesitaba.",
              r$dias_estres, r$etc_real, r$etc)),
    div(class = "saywa-wx saywa-wx-now saywa-wx-riego",
        caja(mm(r$etc), "ETc del periodo", "Period ETc", "sun-plant-wilt"),
        caja(mm(r$lluvia_efectiva), "Lluvia efectiva", "Effective rain", "cloud-rain"),
        caja(mm(r$riego_neto), "Riego neto", "Net irrigation", "droplet"),
        caja(mm(r$riego_bruto), "Riego bruto", "Gross irrigation", "faucet-drip"),
        caja(if(is.finite(r$volumen_m3)) paste(format(round(r$volumen_m3), big.mark = " "), "m\u00b3") else "\u2014",
             "Volumen (indica el \u00e1rea)", "Volume (give the area)", "water"),
        caja(sprintf("%d", sum(x$calendario[[3]] == "Por hacer")), "Riegos por hacer", "Irrigations to do", "calendar-check")),
    if(!is.null(an) && nrow(an) > 2) tags$p(class = "small",
      sprintf("Seg\u00fan el clima de cada a\u00f1o (%d-%d), el riego bruto del ciclo ir\u00eda de %.0f a %.0f mm (mediana %.0f). El plan usa un a\u00f1o t\u00edpico; para dimensionar un reservorio mira el valor alto.",
              min(an$anio), max(an$anio), min(an$riego_bruto), max(an$riego_bruto), stats::median(an$riego_bruto))),
    if(!identical(isolate(input$riego_pasado), "hechos") && any(x$diario$riego == "Supuesto")) tags$p(class = "small text-muted",
      "Los riegos anteriores a hoy son supuestos: el pr\u00f3ximo riego vale si de verdad regaste esos d\u00edas. Si no, anota los tuyos en \"Riegos anteriores\"."))
  })

  output$riego_plot <- renderImage({
    x <- riego()
    f <- tempfile(fileext = ".png")
    ggplot2::ggsave(f, saywa::saywa_riego_plot(x, font = input$font),
                    width = 16, height = 13, units = "cm", dpi = 130, bg = "white")
    list(src = f, contentType = "image/png", alt = "riego",
         style = "width:100%;max-width:680px;height:auto;display:block;margin:0 auto;")
  }, deleteFile = TRUE)

  output$riego_cal <- DT::renderDT({
    cal <- riego()$calendario
    validate(need(nrow(cal) > 0, "Sin riegos en el periodo: la lluvia cubri\u00f3 la demanda o el suelo no lleg\u00f3 a la AFA."))
    cal$fecha <- format(cal$fecha, "%d/%m/%Y")
    names(cal) <- c("Fecha", "DDS", "Riego", "Fuente del dato", "Neto (mm)", "Bruto (mm)", "Volumen (m\u00b3)", "Horas")
    DT::datatable(cal, rownames = FALSE, options = list(dom = "tp", pageLength = 10)) |>
      DT::formatRound(5:8, 1)
  })

  output$dl_riego_png <- downloadHandler(
    filename = function() paste0(base_name(), "_riego.png"),
    content = function(file) {
      ggplot2::ggsave(file, saywa::saywa_riego_plot(riego(), font = input$font),
                      width = 16, height = 13, units = "cm", dpi = 600, bg = "white")
    })

  output$dl_riego_xlsx <- downloadHandler(
    filename = function() paste0(base_name(), "_riego.xlsx"),
    content = function(file) {
      x <- riego()
      pr <- x$parametros
      par <- data.frame(
        parametro = c("Siembra", "Kc", "Etapas (d\u00edas)", "Capacidad de campo (m3/m3)",
                      "Punto de marchitez (m3/m3)", "Ra\u00edces (m)", "p", "ADT (mm)", "AFA (mm)",
                      "Eficiencia", "\u00c1rea (ha)", "Caudal (m3/h)", "Fuente ETo", "M\u00e9todo"),
        valor = c(format(pr$siembra), paste(pr$kc, collapse = " / "),
                  if(is.null(pr$etapas)) "-" else paste(pr$etapas, collapse = " / "),
                  pr$cc, pr$pmp, pr$zr, pr$p, round(pr$adt, 1), round(pr$afa, 1), pr$eficiencia,
                  pr$area_ha, pr$caudal_m3h, "Open-Meteo (ERA5 y pron\u00f3stico)",
                  "Balance h\u00eddrico diario FAO-56 (Allen et al., 1998)"))
      writexl::write_xlsx(Filter(Negate(is.null), list(calendario = x$calendario, balance_diario = x$diario,
                                                       segun_cada_anio = x$anios, parametros = par)), file)
    })

  # project (.saywa): everything filled in, the drawn field and the uploaded
  # files, in one file that stays on the user's computer --------------------

  proyecto_ids <- c(
    "lat", "lon", "base_map", "esquinas", "ancho", "largo", "calle", "angulo", "show_labels",
    "h3d", "exag3d", "title", "project", "institution", "author", "advisor", "distrito",
    "provincia", "departamento", "foto_pos", "sheet", "date", "qr_mode", "qr_url", "plantilla", "flecha_tipo", "flecha_color", "norte_tipo", "marco_tipo",
    "paneles", "voltear", "lupas", "fondo", "indice_estilo", "insets_estilo", "detalle", "capas",
    "font", "accent", "site", "focus", "river", "road_n", "road_d", "road_v", "elementos",
    "anotaciones", "sheet_type", "indice", "ndvi_radio", "ndvi_nubes", "ndvi_despejado", "plano_despejado", "plano_uso", "plano_propietario", "plano_medicion", "paper",
    "clima_siembra", "clima_cosecha", "clima_hasta_hoy", "clima_tbase",
    "lab_tabla", "lab_ph", "lab_ce", "lab_ce_u", "lab_mo", "lab_c", "lab_n", "lab_n_u", "lab_p",
    "lab_k2o", "lab_kppm", "lab_cic", "lab_ca", "lab_mg", "lab_kc", "lab_na", "lab_al", "lab_h",
    "lab_cice", "enc_ras", "enc_da", "enc_prof", "enc_prnt", "lab_arena", "lab_limo", "lab_arcilla",
    "riego_cultivo", "riego_siembra", "riego_ciclo", "riego_modo", "riego_etapa", "riego_kc",
    "riego_kc_ini", "riego_kc_med", "riego_kc_fin", "riego_l1", "riego_l2", "riego_l3",
    "riego_l4", "riego_textura", "riego_cc", "riego_pmp", "riego_zr", "riego_p",
    "riego_sistema", "riego_ef", "riego_area", "riego_caudal", "riego_costo", "riego_zr_ini", "riego_pasado", "riego_hechos",
    "source", "gsheet_url", "gsheet_tab", "col_rows", "col_cols", "col_label", "col_fill")

  output$proy_save <- downloadHandler(
    filename = function() {
      nm <- trimws(if(is.null(input$title)) "" else input$title)
      nm <- gsub("[^A-Za-z0-9_-]+", "_", iconv(nm, to = "ASCII//TRANSLIT"))
      nm <- substr(gsub("^_+|_+$", "", nm), 1, 40)
      paste0(if(nzchar(nm) && !is.na(nm)) nm else "saywa_proyecto", "_", format(Sys.Date()), ".saywa")
    },
    content = function(file) {
      vals <- lapply(proyecto_ids, function(id) {
        v <- isolate(input[[id]])
        if(is.null(v) && id %in% c("paneles", "elementos")) character(0) else v
      })
      names(vals) <- proyecto_ids
      vals <- vals[!vapply(vals, is.null, logical(1))]
      saywa::saywa_proyecto_guardar(file, inputs = vals, terreno = isolate(dibujo()),
                                    archivos = list(file = isolate(fb_file()), lote_file = isolate(lote_arch())))
    })

  # the values go twice: the second time, a little later, puts back what other
  # fields changed on their own (panels of a template, columns of a fieldbook,
  # water of a soil texture)
  proy_pend <- reactiveVal(NULL)
  aplicar_inputs <- function(v) {
    for(id in intersect(names(v), proyecto_ids)) {
      x <- v[[id]]
      if(length(x) == 1 && is.na(x)) x <- ""
      # a font typed by hand is not in the list: it goes in with the value
      if(id == "font" && nzchar(x[1])) {
        updateSelectizeInput(session, "font", choices = c(letra_opciones, if(!x %in% unlist(letra_opciones)) list("Del proyecto" = as.list(stats::setNames(x, x)))), selected = x)
        next
      }
      session$sendInputMessage(id, list(value = x))
    }
  }
  observe({
    p <- proy_pend(); req(p)
    if(Sys.time() < p$cuando) { invalidateLater(300); return() }
    proy_pend(NULL)
    aplicar_inputs(p$inputs)
  })

  observeEvent(input$proy_open, {
    f <- input$proy_open
    p <- tryCatch(saywa::saywa_proyecto_leer(f$datapath), error = function(e) e)
    if(inherits(p, "error"))
      return(showNotification(conditionMessage(p), type = "error", duration = 8))
    if(!is.null(p$archivos$file)) fb_file(p$archivos$file)
    if(!is.null(p$archivos$lote_file)) lote_arch(p$archivos$lote_file)
    dibujo(p$terreno)
    aplicar_inputs(p$inputs)
    proy_pend(list(inputs = p$inputs, cuando = Sys.time() + 2.5))
    lat <- suppressWarnings(as.numeric(p$inputs$lat)); lon <- suppressWarnings(as.numeric(p$inputs$lon))
    if(length(lat) && length(lon) && is.finite(lat) && is.finite(lon))
      session$sendCustomMessage("saywa3dfly", list(lon = lon, lat = lat,
                                                   zoom = if(is.null(p$terreno)) 15 else 17))
    showNotification(paste0("Proyecto abierto: ", f$name,
                            if(!is.na(p$creado)) paste0(" (guardado el ", p$creado, ")") else "", "."),
                     type = "message", duration = 6)
  })

  # -------------------------------------------------------------------------
  # Dron: altura del dosel por parcela desde DSM + DTM (CHM = DSM - DTM)
  # -------------------------------------------------------------------------

  # what the photos of the flight are: bands and camera. The one of the map sheet
  # ("Foto del dron" in Mapa terreno) serves as well
  dron_leer <- function(f, asigna) {
    if(is.null(f)) return(NULL)
    tryCatch({
      b <- saywa::saywa_dron_bandas(f$datapath, f$name)
      if(isTRUE(b$faltan) && !is.null(asigna)) {
        v <- vapply(seq_len(nrow(b$capas)), function(i) { z <- input[[paste0(asigna, i)]]; if(is.null(z)) "" else z }, "")
        if(all(nzchar(v))) {
          b2 <- saywa::saywa_dron_bandas(f$datapath, f$name, bandas = v)
          if(!b2$faltan) b2$asignada <- TRUE
          b2$capas0 <- b$capas; b <- b2
        } else b$capas0 <- b$capas
      }
      b
    }, error = function(e) list(error = conditionMessage(e)))
  }
  dron_rgb <- reactive(dron_leer(if(!is.null(input$dron_rgb)) input$dron_rgb else input$ortomosaico, "dron_b_rgb_"))
  # the example: a real flight, with its own field. It does not touch the one of the user
  dron_ej <- reactiveVal(FALSE)
  ej_tif <- system.file("extdata", "vuelo_ejemplo.tif", package = "saywa")
  ej_area <- sf::st_sf(plots = "Terreno", geometry = sf::st_sfc(sf::st_polygon(list(cbind(
    c(-76.9478630, -76.9478989, -76.9479557, -76.9479781, -76.9479435, -76.9475363, -76.9474609, -76.9474108, -76.9473446, -76.9474058, -76.9476005, -76.9478630),
    c(-12.0792732, -12.0792668, -12.0791299, -12.0789228, -12.0788940, -12.0787544, -12.0787592, -12.0788320, -12.0790610, -12.0791227, -12.0792040, -12.0792732)))), crs = 4326))
  observeEvent(input$dron_ejemplo, { removeNotification("dron_falta"); updateRadioButtons(session, "dron_tipo", selected = "ms"); dron_ej(TRUE) })
  observeEvent(list(input$dron_ms, input$dron_rgb, input$dron_dsm, input$dron_dtm), dron_ej(FALSE), ignoreInit = TRUE)
  dron_ms <- reactive(if(dron_ej()) dron_leer(list(datapath = ej_tif, name = "vuelo_ejemplo.tif"), NULL) else dron_leer(input$dron_ms, "dron_b_ms_"))
  dron_cargado <- reactive(dron_ej() || !is.null(input$dron_ms) || !is.null(input$dron_rgb) || !is.null(input$ortomosaico) || (!is.null(input$dron_dsm) && !is.null(input$dron_dtm)))
  output$dron_listo <- reactive(dron_ej() || (isTRUE(input$dron_go > 0) && dron_cargado()))
  outputOptions(output, "dron_listo", suspendWhenHidden = FALSE)

  # bands to be told when the file does not say them. Built only from the files, so
  # choosing one does not redraw the others
  output$dron_camara <- renderUI({
    uno <- function(f, asigna, tit) {
      if(is.null(f)) return(NULL)
      b <- tryCatch(saywa::saywa_dron_bandas(f$datapath, f$name), error = function(e) list(error = conditionMessage(e)))
      if(!is.null(b$error)) return(div(class = "text-danger small", b$error))
      nb <- c(azul = "azul", verde = "verde", rojo = "rojo", borde_rojo = "borde rojo", nir = "infrarrojo")
      if(!b$faltan) {
        hay <- intersect(names(nb), b$capas$banda)
        return(div(class = "small text-muted mb-2", icon("check"), sprintf(" %s: c\u00e1mara %s (%s).", tit,
                   if(b$camara == "rgb") "RGB" else "multiespectral", paste(nb[hay], collapse = ", "))))
      }
      div(class = "border rounded bg-light p-2 mb-2",
          tags$small("El archivo no dice qu\u00e9 banda es cada capa. Ind\u00edcalo (mira el reporte del vuelo):"),
          lapply(seq_len(nrow(b$capas)), function(i) selectInput(paste0(asigna, i), b$capas$nombre[i],
            c("Elige..." = "", stats::setNames(names(nb), nb), "otra (no usar)" = "otra"),
            selected = if(is.na(b$capas$banda[i]) || sum(b$capas$banda %in% b$capas$banda[i]) > 1) "" else b$capas$banda[i])))
    }
    tagList(uno(if(!is.null(input$dron_rgb)) input$dron_rgb else input$ortomosaico, "dron_b_rgb_", "Foto normal"),
            if(!dron_ej()) uno(input$dron_ms, "dron_b_ms_", "Multiespectral"),
            if(dron_ej()) div(class = "small text-muted mb-2", icon("check"), " Ejemplo: vuelo real con Mavic 3M en La Molina, Lima. Datos: Huaman\u00ed Unoc (2026), CC BY 4.0."),
            if(!is.null(input$dron_dsm)) div(class = "small text-muted mb-2", icon("check"), " DSM cargado."),
            if(!is.null(input$dron_dtm)) div(class = "small text-muted mb-2", icon("check"), " DTM cargado."))
  })

  # the indices that these cameras can give; the multispectral ones first
  observe({
    x <- saywa::saywa_dron_indices()
    op <- function(b, pre, ids) {
      ids <- intersect(ids, b$indices)
      if(!length(ids)) return(character(0))
      k <- match(ids, x$id)
      stats::setNames(paste0(pre, ids), sprintf("%s: %s", x$sigla[k], x$que[k]))
    }
    a <- op(dron_ms(), "ms:", x$id[x$camara == "multiespectral"])
    b <- op(dron_rgb(), "rgb:", x$id[x$camara == "rgb"])
    # only the multispectral file, but with blue, green and red in it
    if(!length(b)) b <- op(dron_ms(), "ms:", x$id[x$camara == "rgb"])
    ch <- Filter(length, list("C\u00e1mara multiespectral" = as.list(a), "C\u00e1mara normal (RGB)" = as.list(b)))
    todo <- unlist(ch, use.names = FALSE)
    s1 <- isolate(input$dron_indice); s2 <- isolate(input$plano_dron_idx)
    updateSelectInput(session, "dron_indice", choices = if(length(ch)) ch else c("Sube una foto y presiona Analizar vuelo" = ""),
                      selected = if(isTRUE(s1 %in% todo)) s1 else if(length(todo)) todo[1] else "")
    updateSelectInput(session, "plano_dron_idx", choices = c(list("No: usar el sat\u00e9lite" = ""), ch),
                      selected = if(isTRUE(s2 %in% todo)) s2 else "")
  })
  dron_de <- function(v) {
    if(is.null(v) || !nzchar(v)) return(NULL)
    b <- if(startsWith(v, "ms:")) dron_ms() else dron_rgb()
    if(is.null(b) || !is.null(b$error) || isTRUE(b$faltan)) return(NULL)
    list(archivos = b, indice = sub("^.*:", "", v))
  }

  # plots of the design, or the drawn field when there is no design
  dron_area <- reactive({
    if(dron_ej()) return(ej_area)
    if(sin_fb() && !is.null(dibujo())) return(sf::st_sf(plots = "Terreno", geometry = sf::st_geometry(dibujo())))
    g <- tryCatch(georef(), error = function(e) NULL)
    if(is.null(g) || !nrow(g)) NULL else g
  })

  observeEvent(input$dron_go, {
    if(is.null(dron_area())) showNotification("Primero ubica tu terreno en Terreno (dib\u00fajalo o crea el dise\u00f1o con parcelas).", type = "warning", duration = 9)
    else if(is.null(dron_rgb()) && is.null(dron_ms()) && (is.null(input$dron_dsm) || is.null(input$dron_dtm)))
      showNotification("No hay ning\u00fan archivo cargado. Marca qu\u00e9 archivo tienes, pulsa el bot\u00f3n Elegir y espera a que la barra azul se llene.", type = "error", duration = 20, id = "dron_falta")
  })

  dron_umbral <- debounce(reactive(input$dron_umbral), 700)
  dron_idx <- reactive({
    req(dron_ej() || input$dron_go > 0)
    d <- dron_de(input$dron_indice); g <- dron_area(); req(d, g)
    withProgress(message = "Calculando el \u00edndice con la foto...", value = 0.5, {
      tryCatch(saywa::saywa_dron_indice(g, d$archivos, d$indice, umbral = if(isTRUE(is.finite(dron_umbral()))) dron_umbral() else NULL),
               error = function(e) { showNotification(paste("No se pudo calcular el \u00edndice:", conditionMessage(e)), type = "error", duration = 12); NULL })
    })
  })
  dron_idx_tab <- reactive({
    x <- dron_idx(); req(x)
    withCallingHandlers(saywa::saywa_dron_indice_parcelas(x, borde = if(nrow(x$area) == 1) 0 else 0.25), warning = function(w) {
      showNotification(conditionMessage(w), type = "warning", duration = 10); invokeRestart("muffleWarning") })
  })
  output$dron_idx_resumen <- renderUI({
    x <- dron_idx(); m <- dron_idx_tab(); req(x, m)
    tagList(
      tags$p(class = "mt-1 mb-1", sprintf("%s promedio %.2f; solo plantas %.2f. Suelo cubierto: %.0f %%.", x$info$sigla,
                                     mean(m[[2]], na.rm = TRUE), mean(m[[3]], na.rm = TRUE), mean(m$cobertura_foto, na.rm = TRUE))),
      tags$small(class = "text-muted", sprintf("Planta = %s mayor que %.2f (%s). Mira \"Solo las plantas\": si se pierden hojas, baja el l\u00edmite; si entra suelo, s\u00fabelo.",
                                               x$umbral_de, x$umbral, if(x$automatico) "calculado de tu foto" else "puesto por ti")),
      if(length(x$avisos)) div(class = "border rounded bg-light text-dark small py-2 px-2 my-2", lapply(x$avisos, tags$div)))
  })
  dron_idx_alto <- function(x) {
    e <- terra::ext(x$indice); max(8, min(24, 15 * (e[4] - e[3]) / (e[2] - e[1]))) + 2.6
  }
  output$dron_idx_plot <- renderImage({
    x <- dron_idx(); req(x)
    f <- tempfile(fileext = ".png")
    ggplot2::ggsave(f, saywa::saywa_dron_indice_plot(x, input$dron_vista, font = input$font), width = 17, height = dron_idx_alto(x),
                    units = "cm", dpi = 130, bg = "white")
    list(src = f, contentType = "image/png", alt = "indice", style = "width:100%;max-width:720px;height:auto;display:block;margin:0 auto;")
  }, deleteFile = TRUE)
  output$dl_dron_idx_png <- downloadHandler(
    filename = function() paste0("dron_", sub("^.*:", "", input$dron_indice), ".png"),
    content = function(file) {
      x <- dron_idx(); req(x)
      ggplot2::ggsave(file, saywa::saywa_dron_indice_plot(x, input$dron_vista, font = input$font), width = 17, height = dron_idx_alto(x),
                      units = "cm", dpi = 600, bg = "white")
    })

  # the photo or the index on the 3D map of Terreno
  dron_dir <- file.path(tempdir(), "saywa_dron"); dir.create(dron_dir, showWarnings = FALSE)
  addResourcePath("saywa_dron", dron_dir)
  observe({
    capa <- input$dron_capa3d
    if(is.null(capa) || capa == "nada") { session$sendCustomMessage("saywa3ddron", list(url = NULL)); return() }
    im <- withProgress(message = "Preparando la foto para el 3D...", value = 0.5, tryCatch({
      if(capa == "indice") { x <- dron_idx(); saywa:::saywa_dron_imagen(NULL, x = x) } else {
        b <- dron_rgb()
        if(is.null(b) || !is.null(b$error) || isTRUE(b$faltan)) b <- dron_ms()
        if(is.null(b) || !is.null(b$error) || isTRUE(b$faltan)) stop("sube la foto del dron.")
        saywa:::saywa_dron_imagen(b, dron_area())
      }
    }, shiny.silent.error = function(e) NULL,
    error = function(e) { showNotification(paste("No se pudo poner en el 3D:", conditionMessage(e)), type = "warning", duration = 9); NULL }))
    if(is.null(im)) { session$sendCustomMessage("saywa3ddron", list(url = NULL)); return() }
    # a name that cannot be guessed: on the web, other people use the same server
    n <- paste0(paste(sample(c(letters, 0:9), 24, TRUE), collapse = ""), ".png")
    file.copy(im$archivo, file.path(dron_dir, n)); unlink(im$archivo)
    session$onSessionEnded(function() unlink(file.path(dron_dir, n)))
    session$sendCustomMessage("saywa3ddron", list(url = paste0("saywa_dron/", n), esquinas = im$esquinas))
  })
  observeEvent(input$dron_ver3d, {
    if(identical(input$dron_capa3d, "nada")) updateRadioButtons(session, "dron_capa3d", selected = "foto")
    updateNavbarPage(session, "tabs", selected = "Terreno")
  })

  # relief of the flight itself (DSM) with the photo on top
  if(requireNamespace("rgl", quietly = TRUE)) output$dron_sup <- rgl::renderRglwidget({
    req(input$dron_sup_go > 0)
    isolate({
      validate(need(!is.null(input$dron_dsm), "Sube el DSM del vuelo para ver su relieve."))
      b <- dron_rgb(); if(is.null(b) || !is.null(b$error) || isTRUE(b$faltan)) b <- dron_ms()
      if(!is.null(b) && !all(c("rojo", "verde", "azul") %in% b$capas$banda)) b <- NULL
      withProgress(message = "Armando el relieve...", value = 0.5,
        tryCatch(saywa::saywa_dron_superficie(input$dron_dsm$datapath, b, dron_area(), exageracion = max(0.1, input$dron_exag)),
                 error = function(e) validate(need(FALSE, conditionMessage(e)))))
    })
  })

  dron_res <- eventReactive(list(input$dron_go, dron_ej()), {
    if(dron_ej()) return(NULL)
    if(is.null(input$dron_dsm) || is.null(input$dron_dtm)) return(NULL)
    g <- dron_area(); req(g)
    res <- if(is.numeric(input$dron_res) && input$dron_res > 0) input$dron_res else 0.10
    withProgress(message = "Calculando la altura del dosel...", value = 0.5, {
      tryCatch(
        saywa::saywa_dron(g, dsm = input$dron_dsm$datapath, dtm = input$dron_dtm$datapath, res = res),
        error = function(e) {
          showNotification(paste("No se pudo calcular la altura:", conditionMessage(e)),
                           type = "error", duration = 12)
          NULL
        })
    })
  })

  # tabla: metricas por parcela, unidas al libro de campo cuando existe
  dron_tab <- reactive({
    d <- dron_res()
    a <- if(!is.null(d)) saywa::saywa_dron_metrics(d)
    x <- if(!is.null(dron_de(input$dron_indice))) dron_idx_tab()
    if(!is.null(a)) names(a)[names(a) == "cobertura"] <- "cobertura_altura"
    m <- if(is.null(a)) x else if(is.null(x)) a else merge(a[names(a) != "n"], x, by = "plots", sort = FALSE)
    req(m)
    fb <- if(sin_fb() || dron_ej()) NULL else tryCatch(as.data.frame(fieldbook()), error = function(e) NULL)
    if(!is.null(fb) && "plots" %in% names(fb)) {
      fb$plots <- as.character(fb$plots); m$plots <- as.character(m$plots)
      # a flight analysed again replaces its columns
      extra <- setdiff(names(fb), names(m))
      m <- merge(fb[, c("plots", extra), drop = FALSE], m, by = "plots", all.y = TRUE, sort = FALSE)
    }
    m
  })
  # the table of the flight becomes the field book: ANOVA of the index or the height
  observeEvent(input$dron_a_anova, {
    m <- tryCatch(dron_tab(), error = function(e) NULL)
    if(is.null(m) || sin_fb()) {
      showNotification("Para el ANOVA hacen falta las parcelas con sus tratamientos (Dise\u00f1o experimental) y el vuelo analizado.", type = "warning", duration = 9)
      return()
    }
    f <- tempfile("vuelo_", fileext = ".xlsx")
    writexl::write_xlsx(list(fb = m), f)
    session$sendInputMessage("source", list(value = "excel"))
    session$sendInputMessage("gsheet_tab", list(value = "fb"))
    fb_file(list(name = "libro_con_vuelo.xlsx", datapath = f))
    updateNavbarPage(session, "tabs", selected = "Diseno")
    showNotification("El \u00edndice y la altura ya son columnas de tu libro de campo: elige la variable y presiona Analizar.", type = "message", duration = 9)
  })

  output$dron_resumen <- renderUI({
    d <- dron_res()
    if(is.null(d)) return(tags$small(class = "text-muted", "Necesita el DSM y el DTM del vuelo."))
    m <- saywa::saywa_dron_metrics(d)
    ok <- stats::na.omit(m$altura_media)
    tags$p(class = "mt-1",
           sprintf("%d parcelas \u00b7 altura media %.2f m \u00b7 m\u00e1xima %.2f m \u00b7 cobertura media %.0f %%",
                   nrow(m), mean(ok), max(m$altura_max, na.rm = TRUE), mean(m$cobertura, na.rm = TRUE)))
  })

  # alto del PNG proporcional al area, para que el mapa no deje margen blanco
  dron_alto <- function(d) {
    ce <- terra::ext(d$chm)
    asp <- (terra::ymax(ce) - terra::ymin(ce)) / (terra::xmax(ce) - terra::xmin(ce))
    max(8, min(24, 13.5 * asp)) + 2.6
  }

  output$dron_plot <- renderImage({
    d <- dron_res(); req(d)
    f <- tempfile(fileext = ".png")
    ggplot2::ggsave(f, saywa::saywa_dron_plot(d), width = 17, height = dron_alto(d),
                    units = "cm", dpi = 130, bg = "white")
    list(src = f, contentType = "image/png", alt = "dron",
         style = "width:100%;max-width:720px;height:auto;display:block;margin:0 auto;")
  }, deleteFile = TRUE)

  output$dron_tabla <- DT::renderDT({
    m <- dron_tab(); req(m)
    DT::datatable(m, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE, dom = if(nrow(m) > 10) "tp" else "t",
                                                              language = list(paginate = list(previous = "Anterior", `next` = "Siguiente")))) |>
      DT::formatRound(names(m)[grepl("^(altura|cobertura)|_(media|plantas|de)$", names(m)) & vapply(m, is.numeric, logical(1))], 2)
  })

  output$dl_dron_png <- downloadHandler(
    filename = function() "altura_dosel.png",
    content = function(file) {
      d <- dron_res(); req(d)
      ggplot2::ggsave(file, saywa::saywa_dron_plot(d), width = 17, height = dron_alto(d),
                      units = "cm", dpi = 600, bg = "white")
    })

  output$dl_dron_xlsx <- downloadHandler(
    filename = function() "vuelo_por_parcela.xlsx",
    content = function(file) {
      m <- dron_tab(); req(m)
      writexl::write_xlsx(list(vuelo = m), file)
    })

  # -------------------------------------------------------------------------
  # Cartografia: mapa de uso de suelo / cartografia basica desde shapefiles o gdb
  # -------------------------------------------------------------------------
  carto_src <- reactiveVal(NULL)    # carpeta con las capas descomprimidas
  carto_capas <- reactiveVal(NULL)  # data.frame de capas disponibles

  observeEvent(input$carto_zip, {
    req(input$carto_zip)
    # en shinyapps.io una geodatabase de un departamento tumba la app: tope de 100 MB
    if (identical(Sys.getenv("R_CONFIG_ACTIVE"), "shinyapps") &&
        isTRUE(input$carto_zip$size > 100 * 1024^2)) {
      showNotification(paste("El .zip pesa", round(input$carto_zip$size / 1024^2),
                             "MB. En la web el l\u00edmite es 100 MB: recorta tus capas a tu zona",
                             "o usa SAYWA instalado en R (sin l\u00edmite)."),
                       type = "error", duration = 15)
      carto_src(NULL); carto_capas(NULL); return()
    }
    d <- file.path(tempdir(), paste0("carto_", as.integer(stats::runif(1, 1, 1e6))))
    dir.create(d, showWarnings = FALSE)
    carto_mia(FALSE)
    ok <- tryCatch({ utils::unzip(input$carto_zip$datapath, exdir = d); TRUE },
                   error = function(e) FALSE)
    if (!ok) {
      showNotification("No se pudo descomprimir el .zip.", type = "error", duration = 8)
      carto_src(NULL); carto_capas(NULL); return()
    }
    # terra tarda unos segundos en cargar: mejor ahora que al elegir una capa
    requireNamespace("terra", quietly = TRUE)
    cap <- tryCatch(saywa::saywa_carto_capas(d), error = function(e) {
      showNotification(paste("No se encontraron capas:", conditionMessage(e)),
                       type = "error", duration = 10); NULL })
    carto_src(if (is.null(cap)) NULL else d)
    carto_capas(cap)
  })

  # without any file: the districts of the province of the field (INEI, geoperu)
  observeEvent(input$carto_mio, {
    x <- withProgress(message = "Buscando tu provincia...", value = 0.5, tryCatch({
      s2 <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(s2)))
      p <- sf::st_transform(sf::st_as_sf(as.data.frame(geoperu::peru)), 4326)
      k <- suppressMessages(sf::st_intersects(sf::st_sfc(sf::st_point(c(input$lon, input$lat)), crs = 4326), p))[[1]][1]
      if(is.na(k)) stop("Tu punto est\u00e1 fuera del Per\u00fa: sube tus capas en un .zip.")
      p <- p[p$provincia == p$provincia[k] & p$departamento == p$departamento[k], ]
      d <- tempfile("carto_"); dir.create(d)
      esc <- function(z, n) sf::st_write(z, file.path(d, paste0(n, ".shp")), quiet = TRUE, layer_options = "ENCODING=UTF-8")
      esc(p["distrito"], "distritos")
      esc(sf::st_sf(nombre = p$provincia[1], geometry = suppressMessages(sf::st_union(sf::st_make_valid(sf::st_geometry(p))))), "limite")
      list(dir = d, capas = saywa::saywa_carto_capas(d), prov = p$provincia[1], dep = p$departamento[1])
    }, error = function(e) e))
    if(inherits(x, "error")) return(showNotification(conditionMessage(x), type = "warning", duration = 8))
    carto_src(x$dir); carto_mia(TRUE); carto_capas(x$capas)
    nom <- function(z) tools::toTitleCase(tolower(z))
    updateTextInput(session, "carto_titulo", value = paste("Distritos de la provincia de", nom(x$prov)))
    updateTextInput(session, "carto_sub", value = nom(x$dep))
    updateTextInput(session, "carto_fuente", value = "INEI (paquete geoperu)")
    showNotification("Listo: pulsa Generar mapa.", type = "message", duration = 6)
  })
  carto_mia <- reactiveVal(FALSE)
  output$carto_roles <- renderUI({
    cap <- carto_capas(); req(cap)
    pols <- cap$capa[grepl("Polygon|POLYGON", cap$geometria)]
    lins <- cap$capa[grepl("Line|LINE", cap$geometria)]
    pts  <- cap$capa[grepl("Point|POINT", cap$geometria)]
    sel <- function(x) c(stats::setNames("", "(ninguna)"),
                         stats::setNames(x, x))
    # the boundary is never water, a river or a land use: chosen there it painted all the map
    mia <- isTRUE(carto_mia())
    otras <- if(mia) character(0) else pols[!grepl("^limit|ambit", pols, ignore.case = TRUE)]
    tagList(
      tags$hr(),
      tags$small(class = "text-muted fw-bold", tr("Asigna cada capa:", "Assign each layer:")),
      selectInput("carto_limite", tr("L\u00edmite / \u00e1mbito", "Boundary"),
                  choices = sel(pols),
                  selected = {
                    l0 <- pols[grepl("limit|ambit|predio|parcela|area", pols, ignore.case = TRUE)]
                    if (length(l0)) l0[1] else if (length(pols)) pols[1] else ""
                  }),
      selectInput("carto_div", tr("Divisiones", "Divisions"), choices = sel(pols), selected = if(isTRUE(carto_mia()) && "distritos" %in% pols) "distritos" else ""),
      conditionalPanel("input.carto_div !== ''",
        selectInput("carto_div_campo", tr("Nombre de cada divisi\u00f3n", "Name of each division"),
                    choices = NULL)),
      selectInput("carto_uso", tr("Uso de suelo / parcelas", "Land use / plots"), choices = sel(if(mia) "distritos" else otras), selected = if(mia) "distritos" else ""),
      conditionalPanel("input.carto_uso !== ''",
        selectInput("carto_uso_campo", tr("Clase de uso (campo)", "Land-use class (field)"),
                    choices = NULL),
        checkboxInput("carto_uso_etq", tr("Escribir clase y ha en el mapa (hasta 40 pol\u00edgonos)",
                                          "Write class and ha on the map (up to 40 polygons)"), !mia)),
      if(!mia) tagList(
      selectInput("carto_agua", tr("Masas de agua", "Water bodies"), choices = sel(otras)),
      selectInput("carto_rios", tr("R\u00edos / drenajes", "Rivers"),
                  choices = sel(c(lins, otras))),
      selectInput("carto_vias", tr("V\u00edas", "Roads"), choices = sel(lins)),
      conditionalPanel("input.carto_vias !== ''",
        selectInput("carto_vias_campo", tr("Tipo de v\u00eda (campo)", "Road type (field)"),
                    choices = NULL)),
      selectInput("carto_pob", tr("Centros poblados", "Towns"), choices = sel(pts)),
      conditionalPanel("input.carto_pob !== ''",
        selectInput("carto_pob_campo", tr("Nombre del poblado", "Town name"), choices = NULL),
        selectInput("carto_pob_cat", tr("Filtrar por (campo)", "Filter by (field)"), choices = NULL),
        selectizeInput("carto_pob_val", tr("Mostrar solo", "Show only"), choices = NULL,
                       multiple = TRUE, options = list(placeholder = "todos")),
        checkboxInput("carto_pob_etq", tr("Escribir sus nombres (hasta 60)", "Write their names (up to 60)"),
                      FALSE)))
    )
  })

  # campos de cada capa elegida; se propone el que parece nombre o tipo
  carto_campos <- function(capa) {
    d <- carto_src()
    if (is.null(d) || is.null(capa) || !nzchar(capa)) return(character(0))
    tryCatch(saywa::saywa_carto_campos(d, capa, ejemplo = TRUE), error = function(e) character(0))
  }
  adivina <- function(f, pat) { k <- grep(pat, f, ignore.case = TRUE); if (length(k)) unname(f[k[1]]) else "" }
  uso_patron <- "USO|^DISTRITO$|COBERT|CULTIVO|CLASE|LEYENDA|CATEG|TIPO|DESCR|^NOM"
  observeEvent(input$carto_div, {
    f <- carto_campos(input$carto_div)
    updateSelectInput(session, "carto_div_campo", choices = c(stats::setNames("", "(sin nombres)"),
                                                              f),
                      selected = adivina(f, "^NOM|NAME|NOMB|^DISTRITO$"))
  }, ignoreNULL = TRUE)
  observeEvent(input$carto_uso, {
    f <- carto_campos(input$carto_uso)
    updateSelectInput(session, "carto_uso_campo", choices = f,
                      selected = adivina(f, uso_patron))
  }, ignoreNULL = TRUE)
  observeEvent(input$carto_vias, {
    f <- carto_campos(input$carto_vias)
    updateSelectInput(session, "carto_vias_campo", choices = c(stats::setNames("", "(un solo color)"),
                                                               f),
                      selected = adivina(f, "NIVVIA|TIPO|CLASE|JERAR|CATEG"))
  }, ignoreNULL = TRUE)
  observeEvent(input$carto_pob, {
    f <- carto_campos(input$carto_pob)
    updateSelectInput(session, "carto_pob_campo", choices = f, selected = adivina(f, "^NOM|NAME|NOMB"))
    updateSelectInput(session, "carto_pob_cat", choices = c(stats::setNames("", "(no filtrar)"),
                                                            f),
                      selected = adivina(f, "CATEG|CATG|CAPITAL|JERAR"))
  }, ignoreNULL = TRUE)
  observeEvent(list(input$carto_pob, input$carto_pob_cat), {
    v <- character(0)
    if (!is.null(input$carto_pob_cat) && nzchar(input$carto_pob_cat)) {
      u <- tryCatch(saywa::saywa_carto_valores(carto_src(), input$carto_pob, input$carto_pob_cat),
                    error = function(e) character(0))
      if (length(u) <= 50) v <- u
    }
    updateSelectizeInput(session, "carto_pob_val", choices = v, selected = character(0))
  }, ignoreInit = TRUE)

  carto_map <- eventReactive(input$carto_go, {
    d <- carto_src()
    if (is.null(d)) {
      showNotification("Primero sube un .zip con tus capas.", type = "warning", duration = 7)
      return(NULL)
    }
    lim <- input$carto_limite
    if (is.null(lim) || !nzchar(lim)) {
      showNotification("Elige la capa del l\u00edmite / \u00e1mbito.", type = "warning", duration = 7)
      return(NULL)
    }
    nz <- function(x) if (!is.null(x) && nzchar(x)) x else NULL
    # a layer has one role: the boundary, or the one already used, is not painted as water
    agua <- nz(input$carto_agua); rios <- nz(input$carto_rios)
    if(isTRUE(carto_mia())) agua <- rios <- NULL
    ya <- c(lim, nz(input$carto_div), nz(input$carto_uso))
    if(any(c(agua, rios) %in% ya)) {
      showNotification("Esa capa ya es el l\u00edmite, las divisiones o el uso: no se pint\u00f3 como agua ni como r\u00edo.", type = "warning", duration = 10)
      if(any(agua %in% ya)) agua <- NULL
      if(any(rios %in% ya)) rios <- NULL
    }
    # si la lista de campos aun no llego al navegador, se usa el campo propuesto
    uso_campo <- nz(input$carto_uso_campo)
    if (!is.null(nz(input$carto_uso))) {
      f <- carto_campos(input$carto_uso)
      if (is.null(uso_campo) || !uso_campo %in% f) uso_campo <- nz(adivina(f, uso_patron))
      if (is.null(uso_campo)) {
        showNotification("Elige el campo con la clase de uso de suelo.", type = "warning", duration = 8)
        return(NULL)
      }
    }
    withProgress(message = "Generando el mapa cartogr\u00e1fico...", value = 0.5, {
      tryCatch(withCallingHandlers(
        saywa::saywa_carto(
          d, limite = lim,
          divisiones = nz(input$carto_div), div_campo = nz(input$carto_div_campo),
          agua = agua,
          rios = rios,
          vias = nz(input$carto_vias), vias_campo = nz(input$carto_vias_campo),
          poblados = nz(input$carto_pob), pob_campo = nz(input$carto_pob_campo),
          pob_cat = nz(input$carto_pob_cat),
          pob_valores = if (length(input$carto_pob_val)) input$carto_pob_val else NULL,
          pob_etiquetar = isTRUE(input$carto_pob_etq),
          uso = nz(input$carto_uso), uso_campo = uso_campo,
          uso_etiquetar = isTRUE(input$carto_uso_etq),
          titulo = input$carto_titulo, subtitulo = input$carto_sub,
          autor = input$carto_autor, lamina = input$carto_lamina,
          fecha = if (is.null(input$hoy_local)) format(Sys.Date(), "%d/%m/%Y") else input$hoy_local,
          institucion = input$carto_inst, escala = input$carto_escala,
          fuente_txt = input$carto_fuente, font = input$carto_font,
          norte = if(is.null(input$carto_norte)) "flecha" else input$carto_norte,
          diseno = if(is.null(input$carto_marco)) "simple" else input$carto_marco),
        message = function(m) {
          if (startsWith(conditionMessage(m), "SAYWA: ")) {
            showNotification(sub("^SAYWA: ", "", conditionMessage(m)), type = "warning", duration = 10)
            invokeRestart("muffleMessage")
          }
        }),
        error = function(e) {
          showNotification(paste("No se pudo generar:", conditionMessage(e)),
                           type = "error", duration = 12); NULL })
    })
  })

  output$carto_plot <- renderImage({
    m <- carto_map(); req(m)
    f <- tempfile(fileext = ".png")
    # hoja A3 completa, como la descarga
    ggplot2::ggsave(f, m, width = 42, height = 29.7, units = "cm", dpi = 90, bg = "white")
    list(src = f, contentType = "image/png", alt = "carto",
         style = "width:100%;max-width:1400px;height:auto;display:block;margin:0 auto;")
  }, deleteFile = TRUE)

  output$dl_carto_png <- downloadHandler(
    filename = function() "mapa_cartografia.png",
    content = function(file) {
      m <- carto_map(); req(m)
      saywa::saywa_save(m, file, paper = "A3")
    })

  output$dl_carto_pdf <- downloadHandler(
    filename = function() "mapa_cartografia.pdf",
    content = function(file) {
      m <- carto_map(); req(m)
      saywa::saywa_save(m, file, paper = "A3")
    })
}
