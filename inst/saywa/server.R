# -------------------------------------------------------------------------
# SAYWA app: server
# -------------------------------------------------------------------------

library(shiny)
library(saywa)

# background process for the map sheet --------------------------------------

use_mirai <- requireNamespace("mirai", quietly = TRUE)
has_task_button <- utils::packageVersion("bslib") >= "0.7.0"
sheet_timeout <- getOption("saywa.sheet_timeout", 180)   # seconds

if(use_mirai) {
  mirai::daemons(1)                      # one worker is enough on shinyapps.io
  shiny::onStop(function() mirai::daemons(0))
}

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

  warnings <- character(0)
  plot <- withCallingHandlers(
    if(identical(args$tipo, "ndvi")) {
      x <- saywa::saywa_ndvi(args$georef, radio = args$radio, nubes = args$nubes,
                             indice = if(is.null(args$indice)) "ndvi" else args$indice)
      do.call(saywa::saywa_ndvi_map, c(list(x), args$common))
    } else {
      do.call(saywa::saywa_map, c(args$map, args$common))
    },
    warning = function(w) {
      if(!font_warning(w)) warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  preview <- tempfile(fileext = ".png")
  withCallingHandlers(
    ggplot2::ggsave(preview, plot, width = 42, height = 29.7, units = "cm",
                    dpi = 72, bg = "white",
                    device = if(requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"),
    warning = function(w) if(font_warning(w)) invokeRestart("muffleWarning"))
  list(plot = plot, preview = preview, warnings = warnings, tipo = args$tipo)
}
# only base R and saywa inside: the worker does not need this file's objects
environment(saywa_build_sheet) <- globalenv()

function(input, output, session) {

  # first zoom where a plot of `lado` metres is ~30 px wide on screen
  label_zoom <- function(lado) {
    m_px <- function(z) 156543 * cos(isolate(input$lat) * pi / 180) / 2^z
    z <- which(lado / m_px(0:22) >= 30)
    if(length(z)) max(min(z) - 1, 15) else 22
  }

  # fieldbook ---------------------------------------------------------------

  fieldbook <- reactive({

    input$fb_reload   # "Actualizar" vuelve a leer el Sheet o el Excel

    fb <- switch(
      input$source,
      excel = {
        req(input$file)
        path <- input$file$datapath
        if(grepl("\\.csv$", input$file$name, ignore.case = TRUE)) {
          utils::read.csv(path)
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
        req(input$file)
        path <- input$file$datapath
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
                      choices = c(stats::setNames("plano", "Planas / Flat"),
                                  stats::setNames(num, num)),
                      selected = "plano")
  })

  observeEvent(input$go_field, {
    updateNavbarPage(session, "tabs", selected = "Terreno")
  })

  observeEvent(input$go_lab, {
    updateNavbarPage(session, "tabs", selected = "Laboratorio")
  })

  # nothing loaded yet: show what to do instead of an empty table
  has_fb <- reactive({
    if(identical(input$source, "excel")) !is.null(input$file) else nzchar(trimws(input$gsheet_url))
  })

  output$fb_empty <- renderUI({
    req(!has_fb())
    div(class = "saywa-empty",
        icon("table"),
        p(span(class = "lang-es", "Pega el link de tu Google Sheet o sube tu Excel para ver aqu\u00ed el fieldbook."),
          span(class = "lang-en", "Paste your Google Sheet link or upload your Excel to see the fieldbook here.")))
  })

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

  fb_ready <- reactive({
    fb <- fieldbook()
    req(input$col_rows %in% names(fb), input$col_cols %in% names(fb))
    num <- function(x) suppressWarnings(as.numeric(as.character(x)))
    fb$rows <- num(fb[[input$col_rows]])
    fb$cols <- num(fb[[input$col_cols]])
    ok <- function(v) !anyNA(v) && all(v >= 1) && all(v == round(v))
    validate(need(nrow(fb) > 0, "El fieldbook est\u00e1 vac\u00edo."),
             need(ok(fb$rows) && ok(fb$cols),
                  "Filas y columnas deben ser n\u00fameros enteros desde 1, sin celdas vac\u00edas. Revisa qu\u00e9 columnas elegiste."))
    if(anyDuplicated(paste(fb$rows, fb$cols))) {
      showNotification("Hay parcelas con la misma fila y columna: se dibujar\u00e1n encimadas. Revisa las columnas elegidas.",
                       type = "warning", id = "dup_pos", duration = 8)
    }
    fb
  })

  # plots in meters and on the map ----------------------------------------------

  plots <- reactive({
    req(input$ancho > 0, input$largo > 0, input$calle >= 0)
    saywa_plots(fb_ready(), ancho = input$ancho, largo = input$largo,
                calle = input$calle)
  })

  # typing a coordinate or moving the angle redrew the 2D and 3D maps on every
  # keystroke and froze Terreno: wait until the value stops changing
  pos <- debounce(reactive(list(lon = input$lon, lat = input$lat,
                                angulo = input$angulo)), 500)

  georef <- reactive({
    p <- pos()
    req(is.numeric(p$lon), is.numeric(p$lat), abs(p$lat) <= 90, abs(p$lon) <= 180)
    saywa_georef(plots(), lon = p$lon, lat = p$lat, angulo = p$angulo)
  })

  # treatment colors ---------------------------------------------------------------

  levels_fill <- reactive({
    req(input$col_fill %in% names(fb_ready()))
    sort(unique(as.character(fb_ready()[[input$col_fill]])))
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
  }

  observeEvent(input$coords_go, {
    nums <- suppressWarnings(as.numeric(regmatches(
      input$coords_paste, gregexpr("-?[0-9]+\\.?[0-9]*", input$coords_paste))[[1]]))
    if(length(nums) < 2 || anyNA(nums[1:2])) {
      showNotification("Pega las coordenadas como: -6.2318, -77.8712", type = "error")
      return()
    }
    go_to(lat = nums[1], lon = nums[2])
  })

  observeEvent(input$place_go, {
    req(nzchar(input$place))
    # Peru first: a bare district name ("churuja") finds the Peruvian place
    url <- paste0("https://nominatim.openstreetmap.org/search?format=json&limit=1",
                  "&countrycodes=pe&accept-language=es&q=",
                  utils::URLencode(input$place, reserved = TRUE))
    # Nominatim asks for an identifying User-Agent; 10 s so the app never hangs
    res <- tryCatch({
      h <- curl::new_handle(timeout = 10, connecttimeout = 5,
                            useragent = "saywa R package (github.com/bryanchavez03/saywa)")
      r <- curl::curl_fetch_memory(url, handle = h)
      if(r$status_code != 200) stop("HTTP ", r$status_code)
      jsonlite::fromJSON(rawToChar(r$content))
    }, error = function(e) NULL)
    if(is.null(res) || length(res) == 0 || NROW(res) == 0) {
      showNotification("No se encontr\u00f3 el lugar. Prueba con distrito y regi\u00f3n.",
                       type = "warning")
      return()
    }
    showNotification(paste("\u2713", res$display_name[1]), type = "message", duration = 4)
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
        "El punto est\u00e1 fuera del Per\u00fa. En Per\u00fa la latitud va de 0 a -18 y la longitud de -69 a -81.",
        type = "warning", id = "coords_warn")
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
    fill <- input$col_fill
    lv <- levels_fill()
    colors <- unname(stats::setNames(palette(), lv)[as.character(g[[fill]])])
    label <- as.character(g[[input$col_label]])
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

    if(!is.null(g) && nrow(g) > 0) {
      fill <- input$col_fill
      lv <- levels_fill()
      colors <- unname(stats::setNames(palette(), lv)[as.character(g[[fill]])])
      label <- as.character(g[[input$col_label]])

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
          tags$td(sum(cl$pp < 2 * cl$tmed)))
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

  output$site_plot <- renderPlot({
    s <- site()
    req(s$clima)
    saywa::saywa_climate_plot(s$clima, font = input$font, altitud = s$altitud)
  }, res = 96)

  # clima del ensayo (Open-Meteo) ---------------------------------------------------

  clima <- eventReactive(input$clima_go, {
    req(is.finite(input$lat), is.finite(input$lon))
    fin <- if(isTRUE(input$clima_hasta_hoy)) NULL else input$clima_cosecha
    withProgress(message = "Consultando Open-Meteo...", value = 0.5, {
      tryCatch(saywa::saywa_clima(input$lat, input$lon, siembra = input$clima_siembra,
                                  cosecha = fin, tbase = input$clima_tbase),
               error = function(e) {
                 showNotification(conditionMessage(e), type = "error", duration = 10)
                 NULL
               })
    })
  })

  output$clima_now <- renderUI({
    x <- clima()
    req(x)
    a <- x$actual
    tile <- function(valor, etiqueta, ico) {
      div(class = "saywa-wx-tile", icon(ico),
          div(class = "saywa-wx-val", valor), div(class = "saywa-wx-lab", etiqueta))
    }
    tagList(
      div(class = "saywa-wx-now",
          tile(sprintf("%.1f \u00b0C", a$temperatura), a$cielo, "temperature-half"),
          tile(sprintf("%s %%", a$humedad), "humedad", "droplet"),
          tile(sprintf("%.1f mm", a$lluvia), "lluvia ahora", "cloud-rain"),
          tile(sprintf("%.0f km/h", a$viento), "viento", "wind")),
      tags$small(class = "text-muted",
                 paste0("Actualizado: ", format(a$hora, "%d/%m/%Y %H:%M"),
                        " (hora local). Fuente: Open-Meteo.")),
      tags$h6(class = "saywa-wx-h", "Pron\u00f3stico"),
      tags$table(class = "table table-sm saywa-wx-table",
        tags$thead(tags$tr(tags$th("D\u00eda"), tags$th("M\u00e1x"), tags$th("M\u00edn"),
                           tags$th("Lluvia"), tags$th("Prob."), tags$th("Cielo"))),
        tags$tbody(lapply(seq_len(nrow(x$pronostico)), function(i) {
          r <- x$pronostico[i, ]
          tags$tr(tags$td(format(r$fecha, "%d/%m")),
                  tags$td(sprintf("%.0f\u00b0", r$tmax)), tags$td(sprintf("%.0f\u00b0", r$tmin)),
                  tags$td(sprintf("%.1f mm", r$lluvia)),
                  tags$td(if(is.na(r$prob_lluvia)) "-" else paste0(r$prob_lluvia, " %")),
                  tags$td(r$cielo))
        })))
    )
  })

  output$clima_plot <- renderImage({
    x <- clima()
    validate(need(!is.null(x) && !is.null(x$campania) && nrow(x$campania) > 1,
                  "Elige la fecha de siembra y presiona \"Consultar clima\"."))
    f <- tempfile(fileext = ".png")
    # same size as the download (16 x 20 cm, the text width of an A4 page),
    # so what is seen is what goes into the thesis
    ggplot2::ggsave(f, saywa::saywa_clima_plot(x, font = input$font),
                    width = 16, height = 20, units = "cm", dpi = 130, bg = "white")
    list(src = f, contentType = "image/png", alt = "clima de la campa\u00f1a",
         style = "width:100%;height:auto;display:block;")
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
      saywa:::saywa_pdf_device(tmp, c(16, 20), function() print(p))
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

  # laboratorio: macetas, placas Petri, bandejas -------------------------------------

  observeEvent(fieldbook(), {
    cols <- names(fieldbook())
    blk <- intersect(c("block", "bloque", "rep", "repeticion"), cols)
    updateSelectInput(session, "lab_block", choices = cols,
                      selected = if(length(blk)) blk[1] else cols[1])
  })

  # typical sizes when the unit changes
  observeEvent(input$lab_unit, {
    d <- switch(input$lab_unit, maceta = c(20, 20, 10), placa = c(9, 9, 2), bandeja = c(28, 54, 5))
    updateNumericInput(session, "lab_w", value = d[1])
    updateNumericInput(session, "lab_l", value = d[2])
    updateNumericInput(session, "lab_s", value = d[3])
  }, ignoreInit = TRUE)

  lab <- reactive({
    req(input$lab_w > 0, input$lab_s >= 0)
    blk <- if(isTRUE(input$lab_by_block) && isTruthy(input$lab_block)) input$lab_block else NULL
    withCallingHandlers(
      saywa::saywa_lab(fb_ready(), unidad = input$lab_unit, ancho = input$lab_w,
                       largo = input$lab_l, separacion = input$lab_s, bloque = blk),
      warning = function(w) {
        showNotification(conditionMessage(w), type = "warning", duration = 8)
        invokeRestart("muffleWarning")
      })
  })

  lab_plot <- reactive({
    lv <- levels_fill()
    saywa::saywa_lab_plot(lab(), fill = input$col_fill, label = input$col_label,
                          title = if(nzchar(input$lab_title)) input$lab_title else NULL,
                          lugar = input$lab_place, palette = palette(),
                          font = input$font)
  })

  # the preview is the same A4 image that is downloaded, scaled to the panel:
  # with renderPlot the drawing was stretched to the panel and looked distorted
  sheet_image <- function(plot, width, height, dpi, alt) {
    f <- tempfile(fileext = ".png")
    ggplot2::ggsave(f, plot, width = width, height = height, units = "cm",
                    dpi = dpi, bg = "white")
    list(src = f, contentType = "image/png", alt = alt,
         style = "width:100%;height:auto;display:block;")
  }

  output$lab_plot <- renderImage(sheet_image(lab_plot(), 29.7, 21, 110, "croquis"),
                                 deleteFile = TRUE)

  output$dl_lab_pdf <- downloadHandler(
    filename = function() paste0(base_name(), "_croquis_", input$lab_unit, ".pdf"),
    content = function(file) {
      tmp <- tempfile(fileext = ".pdf")
      saywa:::saywa_pdf_device(tmp, c(29.7, 21), function() print(lab_plot()))
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$dl_lab_png <- downloadHandler(
    filename = function() paste0(base_name(), "_croquis_", input$lab_unit, ".png"),
    content = function(file) {
      ggplot2::ggsave(file, lab_plot(), width = 29.7, height = 21, units = "cm",
                      dpi = 300, device = "png", bg = "white")
    }
  )

  output$dl_lab_xlsx <- downloadHandler(
    filename = function() paste0(base_name(), "_ubicacion_", input$lab_unit, ".xlsx"),
    content = function(file) {
      d <- sf::st_drop_geometry(lab())
      keep <- unique(c(intersect(c("qrcode", input$col_label, input$col_fill), names(d)),
                       if(isTRUE(input$lab_by_block)) input$lab_block,
                       "rows", "cols", "x_cm", "y_cm"))
      writexl::write_xlsx(list(ubicacion = d[, keep, drop = FALSE]), file)
    }
  )

  # lamina ------------------------------------------------------------------------------

  style <- reactive({
    saywa_style(
      font = input$font, accent = input$accent, palette = palette(),
      site = input$site, focus = input$focus, river = input$river,
      roads = c(nacional = input$road_n, departamental = input$road_d,
                vecinal = input$road_v)
    )
  })

  # The sheet is built in a background R process (mirai), so the app does not
  # freeze while boundaries, basemap and OpenStreetMap are downloaded, other
  # users keep working, and a server that never answers is cut at 3 minutes.
  # Without 'mirai' installed it falls back to the same code in this process.
  sheet_args <- function() {
    common <- list(project = input$project, author = input$author,
                   advisor = input$advisor, institution = input$institution,
                   style = style())
    if(identical(input$sheet_type, "ndvi")) {
      return(list(tipo = "ndvi", georef = georef(), common = common,
                  radio = max(200, input$ndvi_radio), nubes = input$ndvi_nubes / 100,
                  indice = input$indice))
    }
    g <- georef()
    g[[input$col_fill]] <- as.character(g[[input$col_fill]])
    list(tipo = "ubicacion", common = common, map = list(
      georef = g, fill = input$col_fill, label = input$col_label,
      title = input$title, sheet = input$sheet, date = input$date,
      qr = switch(input$qr_mode, maps = "maps", url = input$qr_url, none = NULL),
      fondo = input$fondo, distrito = input$distrito,
      provincia = input$provincia, departamento = input$departamento,
      # uploaded file: a temporary file of this server, readable by the worker
      foto = if(!is.null(input$foto)) input$foto$datapath else NULL,
      foto_pos = input$foto_pos,
      detalle = input$detalle, capas = input$capas))
  }

  sheet_task <- ExtendedTask$new(function(args) {
    if(use_mirai) {
      mirai::mirai(saywa_build_sheet(args), args = args,
                   saywa_build_sheet = saywa_build_sheet,
                   .timeout = sheet_timeout * 1000)
    } else {
      promises::promise_resolve(saywa_build_sheet(args))
    }
  })
  if(has_task_button) bslib::bind_task_button(sheet_task, "make")

  observeEvent(input$make, {
    args <- tryCatch(sheet_args(), error = function(e) NULL)
    if(is.null(args)) {
      showNotification("Primero carga el fieldbook y ubica el ensayo en Terreno.",
                       type = "warning", duration = 6)
      return()
    }
    sheet_task$invoke(args)
  })

  sheet <- reactive({
    res <- tryCatch(sheet_task$result(), error = function(e) {
      if(inherits(e, "shiny.silent.error")) stop(e)
      msg <- conditionMessage(e)
      if(grepl("timed out", msg, ignore.case = TRUE)) {
        msg <- paste("Tardó más de", sheet_timeout / 60, "minutos.",
                     "Prueba con fondo 'Ninguno' o sin ríos y vías, y vuelve a generar.")
      }
      validate(need(FALSE, paste("No se pudo generar la lámina:", msg)))
    })
    # a mirai error comes back as a value, not as an R error
    if(inherits(res, "errorValue") || inherits(res, "miraiError")) {
      validate(need(FALSE, paste("No se pudo generar la lámina:",
                                 if(inherits(res, "errorValue") && unclass(res) == 5L)
                                   "el servidor de mapas no respondió a tiempo. Prueba con fondo 'Ninguno'."
                                 else as.character(res))))
    }
    res
  })

  observeEvent(sheet(), {
    for(w in unique(sheet()$warnings)) {
      showNotification(w, type = "warning", duration = 8)
    }
  })

  output$sheet_plot <- renderImage({
    validate(need(input$make > 0, "Presiona \"Generar lámina\"."))
    s <- sheet()
    f <- tempfile(fileext = ".png")
    if(!is.null(s$preview) && file.exists(s$preview)) {
      file.copy(s$preview, f)          # rendered in the background process
    } else {
      ggplot2::ggsave(f, s$plot, width = 42, height = 29.7, units = "cm",
                      dpi = 72, bg = "white")
    }
    list(src = f, contentType = "image/png", alt = "lamina",
         style = "width:100%;height:auto;display:block;")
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
                            label = input$col_label, info = input$col_fill,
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
                   label = input$col_label, info = input$col_fill)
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
        tipo <- if(identical(sheet()$tipo, "ndvi")) "_lamina_ndvi_" else "_lamina_"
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
}
