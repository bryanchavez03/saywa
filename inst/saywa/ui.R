# -------------------------------------------------------------------------
# SAYWA app: ui (portal layout of TARPUY, intro cards in the style of TOCAPU)
# Bilingual: every visible text is written with tr("espanol", "english");
# the ES / EN switch in the navbar shows one language and hides the other.
# -------------------------------------------------------------------------

library(shiny)
library(shinydashboard)

# text in two languages ---------------------------------------------------

# tr() and tr_html() are in global.R, shared by ui.R and server.R

logo <- function(img, link, label, height = "80px") {
  HTML(paste0(
    '<div style="width:100%; margin:auto;">',
    '<p style="text-align:center">',
    '<a target="_blank" href="', link, '">',
    '<img src="', img, '" style="height:', height, '" title="', label, '"></a>',
    '<span style="display:block;"><small>', label, '</small></span>',
    '</p></div>'
  ))
}

card <- function(title, icon_name, ...) {
  div(class = "saywa-card",
      div(class = "saywa-card-title", icon(icon_name), title),
      ...)
}

hoy <- format(Sys.Date(), "%d/%m/%Y")

lang_js <- "
(function () {
  function setLang(l) {
    document.documentElement.setAttribute('data-lang', l);
    try { localStorage.setItem('saywa-lang', l); } catch (e) {}
    document.querySelectorAll('.saywa-lang-btn').forEach(function (b) {
      b.classList.toggle('active', b.dataset.lang === l);
    });
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('lang', l);
  }
  function startLang() {
    var l = (navigator.language || 'es').slice(0, 2) === 'es' ? 'es' : 'en';
    try { l = localStorage.getItem('saywa-lang') || l; } catch (e) {}
    return l;
  }
  document.addEventListener('click', function (e) {
    var b = e.target.closest('.saywa-lang-btn');
    if (b) { e.preventDefault(); setLang(b.dataset.lang); }
  });
  document.addEventListener('DOMContentLoaded', function () { setLang(startLang()); });
  document.addEventListener('shiny:connected', function () { setLang(startLang()); });
})();
"

# designs of the frame and of the north, chosen by their drawing
dibujos_input <- function(id, titulo, op, nota = NULL) div(class = "saywa-dibujos",
  radioButtons(id, titulo, inline = TRUE, choiceValues = vapply(op, `[[`, "", 1),
               choiceNames = lapply(op, function(o) span(class = "d", HTML(paste0("<svg viewBox='0 0 40 40' aria-hidden='true'>", o[[3]], "</svg>")), span(o[[2]])))),
  if(!is.null(nota)) tags$small(class = "text-muted d-block mb-2", nota))
marco_input <- function(id) dibujos_input(id, tr("Dise\u00f1o del marco", "Frame design"), list(
  list("simple", tr("Simple", "Simple"), "<rect x='4' y='4' width='32' height='32' fill='#fff' stroke='#111' stroke-width='1.6'/>"),
  list("doble", tr("Doble", "Double"), "<rect x='4' y='4' width='32' height='32' fill='#fff' stroke='#111' stroke-width='2'/><rect x='8' y='8' width='24' height='24' fill='none' stroke='#111' stroke-width='.8'/>"),
  list("cebra", tr("Cebra", "Zebra"), "<rect x='4' y='4' width='32' height='32' fill='#fff' stroke='#111'/><rect x='6' y='6' width='28' height='28' fill='none' stroke='#111' stroke-width='4' stroke-dasharray='7 7'/><rect x='8' y='8' width='24' height='24' fill='#fff' stroke='#111' stroke-width='.8'/>"),
  list("antiguo", tr("Antiguo", "Old map"), "<rect x='4' y='4' width='32' height='32' fill='#F3E6C8' stroke='#5B3A1E' stroke-width='1.4'/><rect x='9' y='9' width='22' height='22' fill='#fff' stroke='#5B3A1E'/><path d='M4 4h5v5H4zM31 4h5v5h-5zM4 31h5v5H4zM31 31h5v5h-5z' fill='#C9A07A' stroke='#5B3A1E' stroke-width='.8'/>"),
  list("esquinas", tr("Esquinas", "Corners"), "<rect x='4' y='4' width='32' height='32' fill='#fff' stroke='#111'/><path d='M5.5 14V5.5H14M26 5.5h8.5V14M34.5 26v8.5H26M14 34.5H5.5V26' fill='none' stroke='#C0392B' stroke-width='3'/>")))
norte_input <- function(id) dibujos_input(id, tr("Dise\u00f1o del norte", "North design"), list(
  list("flecha", tr("Flecha", "Arrow"), "<path d='M20 5v23l-9 7z' fill='#fff' stroke='#222'/><path d='M20 5v23l9 7z' fill='#222' stroke='#222'/>"),
  list("rosa", tr("Rosa N-S-E-O", "Rose N-S-E-W"), "<circle cx='20' cy='20' r='8' fill='none' stroke='#222'/><path d='M20 9l2.6 8.4L31 20l-8.4 2.6L20 31l-2.6-8.4L9 20l8.4-2.6z' fill='#222'/><g font-size='8' font-weight='700' text-anchor='middle' fill='#222'><text x='20' y='7.5'>N</text><text x='20' y='39'>S</text><text x='36' y='23'>E</text><text x='4' y='23'>O</text></g>"),
  list("cruz", tr("Cruz N-S-E-O", "Cross N-S-E-W"), "<path d='M20 30V12M10 20h20' stroke='#222' stroke-width='1.5'/><path d='M20 8l3 7-3-1.6L17 15z' fill='#222'/><g font-size='8' font-weight='700' text-anchor='middle' fill='#222'><text x='20' y='7'>N</text><text x='20' y='39'>S</text><text x='35' y='23'>E</text><text x='5' y='23'>O</text></g>"),
  list("circulo", tr("C\u00edrculo", "Circle"), "<circle cx='20' cy='20' r='14' fill='#fff' stroke='#222' stroke-width='1.6'/><path d='M20 9l6 20-6-4.5L14 29z' fill='#222'/>")))

saywa_ui <- navbarPage(
  title = HTML(
    '<strong><a target="_blank" href="https://github.com/bryanchavez03/saywa">SAY<span class="saywa-red">WA</span></a></strong>'
  ),
  windowTitle = "Saywa \u2022 app",
  selected = "Intro",
  theme = bslib::bs_theme(version = 5, bootswatch = "sandstone",
                          primary = "#325d88",
                          "link-color" = "#325d88",
                          "link-hover-color" = "#22415f"),
  position = "fixed-top",
  collapsible = TRUE,
  id = "tabs",

  header = tagList(tags$head(
    tags$meta(name = "viewport",
              content = "width=device-width, initial-scale=1, viewport-fit=cover"),
    tags$link(rel = "shortcut icon", href = "saywa_hex.png"),
    # ?v= changes when the file changes, so browsers never keep an old copy
    tags$link(rel = "stylesheet", type = "text/css",
              href = paste0("saywa.css?v=", as.integer(file.mtime(file.path("www", "saywa.css"))))),
    tags$script(HTML(lang_js)),
    # 3D view (Google Earth style): MapLibre GL with terrain
    # it comes from a CDN; if unpkg is blocked (university or company networks)
    # it is loaded from jsDelivr, and if both fail Terreno uses the 2D map
    tags$script(HTML("
      window.saywaMl = { failed: false };
      window.saywaMlFallback = function () {
        var css = document.createElement('link');
        css.rel = 'stylesheet';
        css.href = 'https://cdn.jsdelivr.net/npm/maplibre-gl@4.7.1/dist/maplibre-gl.css';
        document.head.appendChild(css);
        var js = document.createElement('script');
        js.src = 'https://cdn.jsdelivr.net/npm/maplibre-gl@4.7.1/dist/maplibre-gl.js';
        js.onload = function () { if (window.saywa3dRetry) window.saywa3dRetry(); };
        js.onerror = function () {
          window.saywaMl.failed = true;
          if (window.saywa3dFallback) window.saywa3dFallback();
        };
        document.head.appendChild(js);
      };
    ")),
    # the way to the image servers is opened before the map is
    lapply(c("https://server.arcgisonline.com", "https://services.arcgisonline.com", "https://tiles.mapterhorn.com", "https://sentinel.arcgis.com"),
           function(u) tags$link(rel = "preconnect", href = u, crossorigin = "anonymous")),
    tags$link(rel = "stylesheet",
              href = "https://unpkg.com/maplibre-gl@4.7.1/dist/maplibre-gl.css"),
    tags$script(src = "https://unpkg.com/maplibre-gl@4.7.1/dist/maplibre-gl.js",
                onerror = "saywaMlFallback()"),
    tags$script(src = paste0("saywa3d.js?v=", as.integer(file.mtime(file.path("www", "saywa3d.js"))))),
    tags$link(rel = "stylesheet", type = "text/css",
              href = paste0("saywa_taller.css?v=", as.integer(file.mtime(file.path("www", "saywa_taller.css"))))),
    tags$script(src = paste0("saywa_taller.js?v=", as.integer(file.mtime(file.path("www", "saywa_taller.js"))))),
    # bar of the phone (saywa_taller.css shows it only there)
    tags$script(src = paste0("saywa_ui.js?v=", as.integer(file.mtime(file.path("www", "saywa_ui.js")))))
  ),
  # the field in use, on every tab but Inicio and Terreno (saywa_taller.js)
  div(id = "saywa-franja", class = "saywa-franja", uiOutput("franja"))),


  # -------------------------------------------------------------------------
  # Panel inicio: que es SAYWA, tutorial, accesos, recientes, novedades
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("Inicio", "Intro"),
    value = "Intro",
    icon = icon("home"),

    div(
      class = "saywa-home",

      # welcome: what SAYWA is and the three ways to start
      div(
        class = "saywa-welcome",
        tags$img(src = "saywa_hex.png", class = "saywa-welcome-logo", alt = "SAYWA"),
        div(
          class = "saywa-welcome-text",
          h1(tr("Bienvenido a SAYWA", "Welcome to SAYWA")),
          p(class = "lead", tr("Del dise\u00f1o experimental al terreno: ubica tu ensayo, arma la l\u00e1mina y conoce el clima, el suelo y el riego de tu campo.",
                               "From the experimental design to the field: place your trial, build the map sheet and know the weather, soil and irrigation of your field.")),
          div(
            class = "saywa-welcome-btns",
            tags$button(type = "button", class = "btn btn-primary btn-lg", onclick = "saywaGo('Terreno')",
                        icon("play"), tr(" Empezar", " Start")),
            # opens the same file picker as "Abrir proyecto" in the navbar
            tags$label(`for` = "proy_open", class = "btn btn-outline-primary btn-lg mb-0",
                       icon("folder-open"), tr(" Abrir mi proyecto", " Open my project"))
          )
        )
      ),

      h3(class = "saywa-home-h", tr("Empieza en 3 pasos", "Start in 3 steps")),
      div(
        class = "saywa-cards saywa-cards-3",
        tags$button(type = "button", class = "saywa-card", onclick = "saywaGo('Terreno')",
                    icon("location-dot"), tags$strong(tr("1. Ubica tu campo", "1. Place your field")),
                    tags$span(tr("Pega las coordenadas y dibuja tu terreno sobre el sat\u00e9lite.", "Paste the coordinates and draw your field on the satellite image."))),
        tags$button(type = "button", class = "saywa-card", onclick = "saywaGo('Lamina')",
                    icon("map"), tags$strong(tr("2. Arma tu l\u00e1mina", "2. Build your map sheet")),
                    tags$span(tr("Mapa de ubicaci\u00f3n listo para la tesis o el informe.", "A location map ready for the thesis or report."))),
        tags$button(type = "button", class = "saywa-card", onclick = "saywaGo('Clima')",
                    icon("cloud-sun-rain"), tags$strong(tr("3. Analiza tu campo", "3. Analyse your field")),
                    tags$span(tr("Clima, suelo y riego del lugar, con sus descargas.", "Weather, soil and irrigation of the site, with downloads.")))
      ),

      h3(class = "saywa-home-h", tr("Video tutorial", "Video tutorial")),
      div(class = "saywa-home-video", uiOutput("tutorial_video")),

      fluidRow(
        box(
          title = tr("Proyectos recientes", "Recent projects"),
          width = 4, solidHeader = TRUE, status = "primary",
          # filled by saywa_ui.js from this browser's history
          div(id = "saywa-recent", class = "saywa-recent",
              tags$small(class = "text-muted",
                         tr("Aqu\u00ed aparecer\u00e1n los fieldbooks que abras.",
                            "The fieldbooks you open will appear here.")))
        ),
        box(
          title = tr("Novedades", "What's new"),
          width = 4, solidHeader = TRUE, status = "primary",
          div(class = "saywa-news", uiOutput("news"))
        ),
        box(
          title = tr("C\u00f3mo citar", "How to cite"),
          width = 4, solidHeader = TRUE, status = "primary",
          uiOutput("cita"),
          tags$p(class = "small mt-2",
                 tags$a(href = "https://github.com/bryanchavez03/saywa", target = "_blank",
                        icon("github"), " github.com/bryanchavez03/saywa")),
          div(class = "saywa-home-logos",
              logo("https://inkaverse.com/img/tarpuy.png",
                   "https://inkaverse.shinyapps.io/tarpuy/", "Tarpuy", height = "46px"),
              logo("https://inkaverse.com/img/yupana.png",
                   "https://inkaverse.shinyapps.io/yupana/", "Yupana", height = "46px"),
              logo("https://huito.inkaverse.com/logo.png",
                   "https://huito.inkaverse.com/", "Huito", height = "46px"))
        )
      ),

      div(
        class = "saywa-info saywa-hero",
        div(
          class = "saywa-hero-text",
          h2(class = "saywa-info-title",
             tr("\u00bfQu\u00e9 es una saywa?", "What is a saywa?")),
          tr_html(
            "<p>Las <em>saywas</em> son mojones de piedra que en el mundo andino
             se levantaban a lo largo de los caminos del Qhapaq \u00d1an para
             marcar rutas, distancias y l\u00edmites de tierras. Guaman Poma
             las dibuj\u00f3 hacia 1615 junto al gobernador de los caminos
             reales, que se\u00f1ala a un trabajador con una vara en la mano.</p>
             <p>Saywa toma ese sentido: marcar en el terreno lo que se dise\u00f1\u00f3 en
             el papel. Complementa a <strong>Tarpuy</strong>, del ecosistema
             inkaverse: cada parcela del libro de campo se convierte en un punto
             real que se puede replantear, compartir y citar.</p>
             <p><strong>El problema que resuelve:</strong> el croquis de un ensayo
             no tiene coordenadas, las parcelas se marcan a ojo y la ubicaci\u00f3n
             no queda documentada para la tesis ni para repetir el experimento.</p>",
            "<p><em>Saywas</em> are stone markers that Andean peoples raised
             along the roads of the Qhapaq \u00d1an to mark routes, distances
             and land boundaries. Guaman Poma drew them around 1615 next to
             the governor of the royal roads, who points at a worker holding
             a staff.</p>
             <p>Saywa takes that meaning: marking on the ground what was designed
             on paper. It complements <strong>Tarpuy</strong>, from the inkaverse
             ecosystem: every plot of the fieldbook becomes a real point that can
             be staked out, shared and cited.</p>
             <p><strong>The problem it solves:</strong> a trial sketch has no
             coordinates, plots are laid out by eye, and the location is not
             documented for the thesis or for repeating the experiment.</p>"
          )
        ),
        tags$figure(
          class = "saywa-hero-figure",
          tags$img(src = "saywa_guaman_poma.jpg",
                   alt = "Guaman Poma, gobernador de los caminos reales"),
          tags$figcaption(
            tr("Felipe Guaman Poma de Ayala, Nueva cor\u00f3nica y buen gobierno
                (c. 1615). Det Kongelige Bibliotek, Copenhague. Dominio p\u00fablico.",
               "Felipe Guaman Poma de Ayala, Nueva cor\u00f3nica y buen gobierno
                (c. 1615). Royal Danish Library, Copenhagen. Public domain.")
          )
        )
      ),

      # examples of map sheets made with SAYWA (www/galeria/lamina_*.png|jpg)
      uiOutput("galeria_laminas")
    )
  ),

  # -------------------------------------------------------------------------
  # Panel terreno
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("Terreno", "Field"),
    value = "Terreno",
    icon = icon("map-location-dot"),
    div(id = "taller", class = "saywa-taller",
      # left: what the field is (place, corners, plots)
      tags$aside(id = "taller-izq", class = "saywa-panel saywa-panel-izq",
        card(tr(" Ubicaci\u00f3n", " Location"), "location-dot",
             tags$small(tr("Escribe el nombre del lugar y elige una sugerencia, o pon las coordenadas: el otro dato se llena solo. Tambi\u00e9n puedes hacer clic en el mapa, en la esquina de la parcela 1.",
                           "Type the name of the place and choose a suggestion, or write the coordinates: the other one fills in by itself. You can also click on the map, at the corner of plot 1.")),
             div(class = "saywa-inline",
                 textInput("place", NULL, placeholder = "Neshuya, Chachapoyas, Madrid..."),
                 actionButton("place_go", NULL, icon = icon("magnifying-glass"))),
             # one field for the coordinates (latitude, longitude, as Google Maps
             # copies them); it also shows the point chosen with search or click
             tags$label(class = "control-label", `for` = "coords_paste",
                        tr("Latitud, longitud", "Latitude, longitude")),
             div(class = "saywa-inline",
                 textInput("coords_paste", NULL,
                           value = "-6.2318, -77.8712", placeholder = "-6.2318, -77.8712"),
                 actionButton("coords_go", NULL, icon = icon("location-arrow"),
                              title = "Ir al lugar")),
             # the values the rest of the app reads (hidden: no second entry)
             div(style = "display:none;",
                 numericInput("lat", NULL, -6.2318, step = 0.0001),
                 numericInput("lon", NULL, -77.8712, step = 0.0001)),
             # GPS of the phone (saywa_taller.js)
             div(class = "saywa-gps",
                 tags$button(type = "button", id = "gps-aqui", class = "btn btn-outline-primary btn-sm",
                             icon("location-crosshairs"), tr(" Usar mi ubicaci\u00f3n", " Use my location")))),
        # the field from corners taken on the ground or from a file
        card(tr(" Mi terreno", " My field"), "draw-polygon",
             tags$p(class = "text-muted",
                    tr("Dib\u00fajalo en el mapa (\"Dibujar\"), pega las esquinas o sube un archivo.",
                       "Draw it on the map (\"Draw\"), paste the corners or upload a file.")),
             textAreaInput("esquinas", tr("Esquinas (una por l\u00ednea: lat, lon, o UTM)", "Corners (one per line: lat, lon, or UTM)"),
                           rows = 4, placeholder = "-6.231512, -77.871603\n-6.231498, -77.870981\n-6.232105, -77.870962\n-6.232120, -77.871590"),
             actionButton("esquinas_go", tr("Dibujar con estos puntos", "Draw from these points"),
                          icon = icon("location-dot"), class = "btn btn-primary btn-sm"),
             div(class = "saywa-gps",
                 tags$button(type = "button", id = "gps-esquina", class = "btn btn-outline-primary btn-sm",
                             icon("person-walking"), tr(" Marcar esquina con GPS", " Mark corner with GPS")),
                 div(id = "gps-info", class = "saywa-gps-info", `aria-live` = "polite")),
             div(class = "saywa-section",
                 fileInput("terreno_file", tr("O sube un archivo", "Or upload a file"),
                           accept = c(".kml", ".gpx", ".geojson", ".json", ".gpkg", ".zip"),
                           buttonLabel = tr("Elegir", "Browse"), placeholder = "KML, GPX, GeoJSON, GPKG, SHP (.zip)"),
                 checkboxInput("terreno_todos", tr("Juntar todos los pol\u00edgonos del archivo en un solo contorno", "Join all the polygons of the file in one outline"), FALSE)),
             tags$small(class = "text-muted",
                        tr("En UTM (WGS 84), escribe la zona en la primera l\u00ednea (18S) y despu\u00e9s este y norte: 393012 8966200. ",
                           "In UTM (WGS 84), write the zone in the first line (18S) and then easting and northing: 393012 8966200. "),
                        tr("Copia cada esquina de Google Maps (mant\u00e9n presionado el punto) o usa el KML de una app de medici\u00f3n de terrenos.",
                           "Copy each corner from Google Maps (long-press the spot) or use the KML of a field measuring app."))),
        card(tr(" Parcelas", " Plots"), "pen-ruler",
             fluidRow(
               column(4, numericInput("ancho", tr("Ancho (m)", "Width (m)"), 3, min = 0.1, step = 0.5)),
               column(4, numericInput("largo", tr("Largo (m)", "Length (m)"), 4, min = 0.1, step = 0.5)),
               column(4, numericInput("calle", tr("Calle (m)", "Alley (m)"), 1, min = 0, step = 0.5))
             ),
             sliderInput("angulo", tr("\u00c1ngulo respecto al norte (\u00b0)", "Angle from north (\u00b0)"),
                         min = -180, max = 180, value = 0, step = 1),
             tags$small(class = "text-muted",
                        tr("Es el norte del mapa (cuadr\u00edcula UTM). Con br\u00fajula, corrige antes la declinaci\u00f3n magn\u00e9tica de tu zona.",
                           "It is the north of the map (UTM grid). With a compass, correct the magnetic declination of your place first.")),
             checkboxInput("show_labels", tr("Mostrar n\u00famero de parcela", "Show plot number"), TRUE),
             tags$small(class = "text-muted",
                        tr("Sin fieldbook, saywa usa un solo rect\u00e1ngulo: el \u00e1rea de estudio, con este ancho y largo desde la esquina de las coordenadas.",
                           "Without a fieldbook, saywa uses one rectangle: the study area, with this width and length from the corner at the coordinates.")))
      ),
      # centre: the map, with its tools above and the coordinates below
      div(class = "saywa-taller-mapa saywa-card--map",
            div(class = "saywa-view-bar",
                tags$button(type = "button", class = "btn btn-sm saywa-ver-panel", `data-panel` = "taller-izq", title = "Mostrar u ocultar el panel del terreno",
                            icon("sliders"), tr(" Terreno", " Field")),
                div(class = "btn-group saywa-view-btns", role = "group",
                    tags$button(type = "button", class = "btn btn-outline-primary btn-sm",
                                onclick = "saywa3dView('tilt')",
                                icon("cube"), tr(" Vista 3D", " 3D view")),
                    tags$button(type = "button", class = "btn btn-outline-primary btn-sm",
                                onclick = "saywa3dView('top')",
                                icon("arrow-down"), tr(" Arriba", " Top")),
                    tags$button(type = "button", id = "gps-mapa", class = "btn btn-outline-primary btn-sm solo-cel",
                                icon("location-crosshairs"), tr(" Mi ubicaci\u00f3n", " My location")),
                    tags$button(type = "button", id = "saywa3d-info",
                                class = "btn btn-outline-primary btn-sm",
                                onclick = "saywa3dInfo()",
                                icon("circle-info"), tr(" Datos", " Identify")),
                    tags$button(type = "button", id = "saywa3d-measure",
                                class = "btn btn-outline-primary btn-sm",
                                onclick = "saywa3dMeasure()",
                                icon("ruler"), tr(" Medir", " Measure")),
                    tags$button(type = "button", id = "saywa3d-draw",
                                class = "btn btn-outline-primary btn-sm",
                                onclick = "saywa3dDraw()",
                                icon("draw-polygon"), tr(" Dibujar", " Draw")),
                    tags$button(type = "button", id = "saywa3d-change",
                                class = "btn btn-outline-primary btn-sm",
                                onclick = "saywa3dEdit()",
                                icon("pen-to-square"), tr(" Editar", " Edit")),
                    tags$button(type = "button", class = "btn btn-outline-primary btn-sm solo-pc",
                                onclick = "saywa3dPhoto()",
                                title = "Guardar la vista como imagen", `aria-label` = "Foto de la vista",
                                icon("camera"), tr(" Foto", " Photo"))),
                tags$button(type = "button", class = "btn btn-sm saywa-ver-panel saywa-ver-fechas",
                            icon("calendar-days"), tr(" NDVI", " NDVI")),
                tags$button(type = "button", class = "btn btn-primary btn-sm saywa-a-lamina", onclick = "saywaGo('Lamina')",
                            icon("file-image"), tr(" L\u00e1mina", " Sheet")),
                tags$button(type = "button", class = "btn btn-sm saywa-ver-panel saywa-ver-capas", `data-panel` = "taller-der", title = "Mostrar u ocultar las capas",
                            icon("layer-group"), tr(" Capas", " Layers"))),
            div(id = "map3d", class = "saywa-map3d"),
            # NDVI of the field, date by date (saywa_taller.js)
            div(id = "taller-fechas", class = "saywa-fechas", role = "region", `aria-label` = "NDVI"),
            div(style = "position:absolute;left:-9999px;", `aria-hidden` = "true", downloadLink("dl_zonas", "KML", tabindex = "-1")),
            uiOutput("dibujo_info"),
            # 2D map (leaflet, comes with R): used when the 3D view cannot load
            div(id = "map2d", class = "saywa-map2d", style = "display:none;",
                div(class = "saywa-map2d-note",
                    tr("No se pudo cargar la vista 3D (sin WebGL o la red bloquea el servidor del mapa). Se muestra el mapa 2D.",
                       "The 3D view could not load (no WebGL or the network blocks the map server). Showing the 2D map.")),
                leaflet::leafletOutput("map", height = "640px")),
            div(id = "taller-estado", class = "saywa-estado"),
            div(id = "taller-hoja", class = "saywa-hoja-btns",
                tags$button(type = "button", class = "btn btn-sm", `data-panel` = "taller-izq", icon("draw-polygon"), tr(" Terreno", " Field")),
                tags$button(type = "button", class = "btn btn-sm", `data-panel` = "taller-der", icon("layer-group"), tr(" Capas", " Layers")),
                tags$button(type = "button", class = "btn btn-sm saywa-ver-fechas", icon("calendar-days"), tr(" NDVI", " NDVI")))
      ),
      # right: layers and how each one looks
      tags$aside(id = "taller-der", class = "saywa-panel saywa-panel-der",
        card(tr(" Capas", " Layers"), "layer-group",
             div(id = "taller-capas", class = "saywa-capas"),
             tags$small(class = "text-muted", tr("Toca el nombre de una capa para cambiar c\u00f3mo se ve.", "Touch the name of a layer to change how it looks."))),
        card(tr(" Simbolog\u00eda", " Symbology"), "palette",
             div(id = "taller-simbologia", class = "saywa-simbologia")),
        card(tr(" Vista 3D", " 3D view"), "mountain",
             selectInput("h3d", tr("Altura de parcelas", "Plot height"),
                         choices = c("Planas" = "plano"), width = "100%"),
             sliderInput("exag3d", tr("Relieve \u00d7", "Relief \u00d7"),
                         min = 1, max = 3, value = 1.5, step = 0.5, width = "100%"),
             # light mode for slower computers (saywa3d.js turns it on by itself)
             tags$button(type = "button", id = "saywa3d-light",
                         class = "btn btn-outline-primary btn-sm saywa-light-btn",
                         onclick = "saywa3dLight()",
                         title = "Menos detalle y sin efectos: m\u00e1s r\u00e1pido en computadoras con pocos recursos",
                         icon("feather"), tr(" Liviano", " Light"))),
        card(tr(" Mapa base", " Basemap"), "earth-americas",
             radioButtons("base_map", NULL,
                          choiceNames = list(tr("Sat\u00e9lite", "Satellite"),
                                             tr("Topogr\u00e1fico", "Topographic"),
                                             tr("NDVI", "NDVI")),
                          choiceValues = c("Esri.WorldImagery", "Esri.WorldTopoMap", "Sentinel2.NDVI")),
            # image of another date (Esri Wayback), to compare with the current one
            div(class = "saywa-wayback",
                tags$label(`for` = "saywa3d-wayback", tr("Imagen:", "Image:")),
                tags$select(id = "saywa3d-wayback", class = "form-select form-select-sm",
                            onfocus = "saywa3dWaybackLoad()", onmousedown = "saywa3dWaybackLoad()",
                            onchange = "saywa3dWaybackSet(this.value)",
                            tags$option(value = "", "Imagen actual (elige otra fecha)")),
                tags$button(type = "button", class = "btn btn-outline-primary btn-sm",
                            title = "Alternar con la imagen actual", onclick = "saywa3dWaybackSwap()",
                            HTML("&#8644;")))
        ),
        div(class = "saywa-taller-nota", tags$small(class = "saywa-map3d-note",
                       tr("Clic en el mapa: esquina de la parcela 1. Clic derecho y arrastrar (o Ctrl + arrastrar): inclinar y girar. Relieve: Mapterhorn (Copernicus DEM, ~30 m); imagen: Esri.",
                          "Click the map: corner of plot 1. Right-drag (or Ctrl + drag): tilt and rotate. Relief: Mapterhorn (Copernicus DEM, ~30 m); imagery: Esri.")))
      )
    )
  ),

  # -------------------------------------------------------------------------
  # Panel mapa terreno: la lamina (editor cartografico) y todas las descargas
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("Mapa terreno", "Field map"),
    value = "Lamina",
    icon = icon("map"),
    fluidRow(
      column(
        width = 4,
        div(class = "saywa-card saywa-pasos",
tags$details(class = "saywa-paso", open = NA, tags$summary(span(class = "n", "1"), tr("Qu\u00e9 l\u00e1mina quieres", "Which sheet")),
div(class = "saywa-paso-c",
selectInput("sheet_type", tr("Tipo de l\u00e1mina", "Sheet type"),
                                     choices = c("L\u00e1mina de ubicaci\u00f3n (pa\u00eds, regi\u00f3n, distrito)" = "ubicacion",
                                                 "Mapa del campo con un \u00edndice (NDVI, NDRE, NDMI, NDWI)" = "ndvi",
                                                 "Plano de mi terreno (v\u00e9rtices, \u00e1rea y coordenadas)" = "plano"),
                                     width = "100%"),
conditionalPanel("input.sheet_type == 'plano'",
                              tags$small(tr("Usa el terreno dibujado en Terreno (o sus esquinas). Fondo: la imagen sat\u00e9lite, o la foto del dron si la subes. Si en Fondo eliges un \u00edndice (NDVI, NDRE, NDMI...), se dibuja recortado al terreno con sus clases y hect\u00e1reas.",
                                            "Uses the field drawn in Field (or its corners). Background: satellite image, or the drone photo if you upload it. If you choose an index (NDVI, NDRE, NDMI...) in Background, it is drawn clipped to the field with its classes and hectares.")),
                              fluidRow(
                                column(6, selectInput("plano_uso", tr("L\u00e1mina para", "Sheet for"),
                                                      c("Trabajo profesional" = "profesional", "Tesis" = "tesis"))),
                                column(6, textInput("plano_propietario", tr("Propietario (opcional)", "Owner (optional)"), ""))),
                              selectInput("plano_medicion", tr("C\u00f3mo mediste las esquinas", "How the corners were measured"),
                                          c("No indicar" = "", "GPS diferencial (RTK)" = "GPS diferencial (RTK)",
                                            "GPS navegador" = "GPS navegador: medidas referenciales",
                                            "Celular" = "Celular: medidas referenciales",
                                            "Dibujado sobre la imagen" = "Trazado sobre imagen: medidas referenciales")),
                              fileInput("ortomosaico", tr("Foto del dron (ortomosaico GeoTIFF, opcional)", "Drone photo (orthomosaic GeoTIFF, optional)"),
                                        accept = c(".tif", ".tiff"), buttonLabel = tr("Elegir", "Browse"),
                                        placeholder = "Ninguno: imagen sat\u00e9lite"),
                              selectInput("plano_fondo", tr("Imagen de fondo", "Background image"),
                                          choices = c("Sat\u00e9lite Esri (m\u00e1s n\u00edtida; fecha no indicada)" = "satelital",
                                                      "Sentinel-2 del mismo d\u00eda que el \u00edndice (10 m)" = "sentinel")),
                              fluidRow(
                                column(7, selectInput("plano_clases", tr("Colores del \u00edndice", "Index colours"),
                                                      choices = c("Rojo a verde, con histograma y zonas" = "continuo",
                                                                  "Fijas (para comparar fechas)" = "fijas",
                                                                  "Del terreno (para ver zonas)" = "terreno"))),
                                column(5, numericInput("plano_nubes", tr("Nubes m\u00e1x. (%)", "Max. clouds (%)"),
                                                       20, min = 1, max = 100, step = 5))),
                              selectInput("plano_acabado", tr("C\u00f3mo se pinta", "How it is painted"),
                                          choices = c("N\u00edtido, con la textura de la foto" = "nitido", "Suave" = "suave", "Celdas del sat\u00e9lite, sin suavizar" = "pixel")),
                              checkboxInput("plano_despejado", tr("Buscar la imagen m\u00e1s reciente con MI terreno sin nubes", "Find the latest image with MY field free of clouds"), TRUE),
                              tags$small(style = "display:block;margin-bottom:.4rem", tags$b(tr("Si abriste NDVI en Mapa terreno, el plano usa la fecha que elegiste ah\u00ed.", "If you opened NDVI in the field map, the sheet uses the date you chose there."))),
                              tags$small(tr("Revisa el mapa de nubes de la ESA sobre tu terreno, aunque el resto de la imagen est\u00e9 nublado (puede tardar cerca de un minuto). Si no hay ninguna despejada, usa el % de nubes de arriba.",
                                            "Checks the ESA cloud map over your field, even if the rest of the image is cloudy (it may take about a minute). If none is clear, the % above is used.")),
                              selectInput("plano_dron_idx", tr("O \u00edndice con la foto del dron", "Or index from the drone photo"),
                                          choices = c("No: usar el sat\u00e9lite" = ""))),
conditionalPanel("input.sheet_type == 'ndvi'",
                              selectInput("indice", tr("\u00cdndice", "Index"),
                                          choices = c("NDVI \u2013 vigor de la vegetaci\u00f3n" = "ndvi",
                                                      "NDRE \u2013 clorofila y nitr\u00f3geno" = "ndre",
                                                      "NDMI \u2013 humedad de la vegetaci\u00f3n" = "ndmi",
                                                      "NDWI \u2013 agua y encharcamiento" = "ndwi",
                                                      "EVI \u2013 vigor en cultivos densos" = "evi",
                                                      "SAVI \u2013 vigor con suelo visible" = "savi",
                                                      "GNDVI \u2013 clorofila y nitr\u00f3geno" = "gndvi")),
                              fluidRow(
                                column(6, numericInput("ndvi_radio", tr("Metros alrededor del ensayo", "Meters around the trial"),
                                                       500, min = 200, max = 5000, step = 100)),
                                column(6, numericInput("ndvi_nubes", tr("Nubes m\u00e1ximas (%)", "Max. clouds (%)"),
                                                       10, min = 1, max = 100, step = 5))),
                              checkboxInput("ndvi_despejado", tr("Buscar la m\u00e1s reciente con mi ensayo sin nubes", "Find the latest with my trial free of clouds"), TRUE),
                              tags$small(tr("Sentinel-2 (ESA), 10-20 m, la escena m\u00e1s reciente con pocas nubes.",
                                            "Sentinel-2 (ESA), 10-20 m, the latest scene with few clouds."))))),
tags$details(class = "saywa-paso", tags$summary(span(class = "n", "2"), tr("Tus datos", "Your data")),
div(class = "saywa-paso-c",
textInput("title", tr("T\u00edtulo", "Title"), "Mapa de ubicaci\u00f3n del \u00e1rea de estudio"),
             textAreaInput("project", tr("Proyecto", "Project"), "", rows = 2),
             textInput("institution", tr("Instituci\u00f3n", "Institution"), ""),
             textInput("author", tr("Tesista / elaborado por", "Author"), ""),
             textInput("advisor", tr("Asesor / revisado por", "Advisor"), ""),
             # names shown on the sheet; empty = INEI name. The boundaries and
             # the highlighted units do not change
             tags$strong(tr("Nombres en la l\u00e1mina", "Names on the sheet")),
             tags$small(class = "d-block text-muted mb-1",
                        tr("Vac\u00edo = nombre oficial (INEI en el Per\u00fa). Solo cambia el texto, no los l\u00edmites.",
                           "Empty = official name (INEI in Peru). Only the text changes, not the boundaries.")),
             textInput("distrito", tr("Distrito", "District"), "",
                       placeholder = "vac\u00edo = nombre oficial"),
             textInput("provincia", tr("Provincia", "Province"), "",
                       placeholder = "vac\u00edo = nombre oficial"),
             textInput("departamento", tr("Departamento", "Department"), "",
                       placeholder = "vac\u00edo = nombre oficial"),
             # photo of the trial pasted on the main map, as in ArcGIS layouts
             fileInput("foto", tr("Foto del ensayo (opcional)", "Trial photo (optional)"),
                       accept = c(".jpg", ".jpeg", ".png", "image/jpeg", "image/png"),
                       buttonLabel = tr("Elegir foto", "Choose photo"),
                       placeholder = "JPG o PNG"),
             selectInput("foto_pos", tr("Posici\u00f3n de la foto", "Photo position"),
                         choices = c("Autom\u00e1tica (lejos del ensayo)" = "auto",
                                     "Arriba a la izquierda" = "arriba_izq",
                                     "Arriba a la derecha" = "arriba_der",
                                     "Abajo a la izquierda" = "abajo_izq",
                                     "Abajo a la derecha" = "abajo_der")),
             fluidRow(
               column(6, textInput("sheet", tr("L\u00e1mina", "Sheet"), "L-01")),
               column(6, textInput("date", tr("Fecha", "Date"), hoy))
             ))),
tags$details(class = "saywa-paso", tags$summary(span(class = "n", "3"), tr("Fondo y letra", "Background and font")),
div(class = "saywa-paso-c",
radioButtons("fondo", tr("Fondo", "Basemap"),
                          choiceNames = list(tr("Topogr\u00e1fico", "Topographic"),
                                             tr("Relieve", "Relief"),
                                             tr("Sat\u00e9lite", "Satellite"),
                                             tr("Altitud (colores + sombreado)", "Altitude (colours + shading)"),
                                             tr("Pendiente (8 clases, %)", "Slope (8 classes, %)"),
                                             tr("NDVI: vigor (Sentinel-2)", "NDVI: vigour (Sentinel-2)"),
                                             tr("NDRE: clorofila (Sentinel-2)", "NDRE: chlorophyll (Sentinel-2)"),
                                             tr("NDMI: humedad de la vegetaci\u00f3n", "NDMI: vegetation moisture"),
                                             tr("NDWI: agua y encharcamiento", "NDWI: water"),
                                             tr("EVI: vigor en cultivos densos", "EVI: vigour of dense crops"),
                                             tr("SAVI: vigor con suelo visible", "SAVI: vigour with bare soil"),
                                             tr("GNDVI: clorofila y nitr\u00f3geno", "GNDVI: chlorophyll and nitrogen"),
                                             tr("VHI: sequ\u00eda (NOAA, 4 km)", "VHI: drought (NOAA, 4 km)"),
                                             tr("Color falso Agricultura (Sentinel-2)", "False colour Agriculture (Sentinel-2)"),
                                             tr("Infrarrojo color (Sentinel-2)", "Colour infrared (Sentinel-2)"),
                                             tr("Ninguno", "None")),
                          choiceValues = c("topografico", "relieve", "satelital", "altitud", "pendiente",
                                           "ndvi", "ndre", "ndmi", "ndwi", "evi", "savi", "gndvi", "vhi",
                                           "agricultura", "infrarrojo", "ninguno"), selected = "satelital"),
             conditionalPanel("['ndvi','ndre','ndmi','ndwi','evi','savi','gndvi'].indexOf(input.fondo) >= 0",
                              radioButtons("indice_estilo", tr("Estilo del \u00edndice", "Index style"), inline = TRUE,
                                           choiceNames = list(tr("Continuo (degradado)", "Stretched (ramp)"),
                                                              tr("Clases", "Classes")),
                                           choiceValues = c("continuo", "clases"))),
             conditionalPanel("input.sheet_type == 'ubicacion'",
             radioButtons("insets_estilo", tr("Mapas del pa\u00eds, departamento y provincia", "Country, department and province maps"), inline = TRUE,
                          choiceNames = list(tr("Real (sat\u00e9lite, relieve y r\u00edos)", "Real (satellite, relief and rivers)"),
                                             tr("Atlas (colores)", "Atlas (colours)"),
                                             tr("Gris", "Grey")),
                          choiceValues = c("satelite", "atlas", "gris"))),
             marco_input("marco_tipo"),
             norte_input("norte_tipo"),
             checkboxInput("detalle", tr("L\u00edmites completos del INEI (solo Per\u00fa)", "Full INEI boundaries (Peru only)"), TRUE),
             checkboxInput("capas", tr("R\u00edos y v\u00edas (OpenStreetMap)", "Rivers and roads (OpenStreetMap)"), TRUE),
             letra_input("font"),
             imageOutput("font_muestra", height = "auto"),
             tags$small(class = "text-muted",
                        tr("Elige una o escribe el nombre de cualquier letra de fonts.google.com. La misma se usa en los gr\u00e1ficos de Clima y Riego.",
                           "Choose one or type the name of any font of fonts.google.com. It is also used in the Climate and Irrigation charts.")))),
tags$details(class = "saywa-paso", tags$summary(span(class = "n", "4"), tr("Plantilla y paneles", "Template and panels")),
div(class = "saywa-paso-c",
selectInput("plantilla", tr("Plantilla", "Template"),
                         choices = c("Cl\u00e1sica (mapas en dos columnas)" = "clasica",
                                     "Columna (mapa grande + columna a la derecha)" = "columna",
                                     "C\u00edrculos de zoom (lupas y foto)" = "circulos",
                                     "Solo mapa (por ejemplo solo el NDVI)" = "solo_mapa"),
                         width = "100%"),
             checkboxGroupInput("paneles", tr("Paneles", "Panels"),
                                choiceNames = list(tr("Pa\u00eds", "Country"),
                                                   tr("Departamento / nivel 1", "Department / level 1"),
                                                   tr("Provincia / nivel 2", "Province / level 2"),
                                                   tr("Croquis del ensayo", "Trial layout"),
                                                   tr("Leyenda", "Legend"),
                                                   tr("Cajet\u00edn", "Title block")),
                                choiceValues = c("pais", "nivel1", "nivel2", "croquis", "leyenda", "cajetin"),
                                selected = c("pais", "nivel1", "nivel2", "croquis", "leyenda", "cajetin")),
             selectInput("voltear", tr("Posici\u00f3n de los mapas de ubicaci\u00f3n", "Location maps position"),
                         choices = c("Derecha (normal)" = "no", "Izquierda" = "horizontal",
                                     "Abajo (cajet\u00edn arriba)" = "vertical", "Izquierda y abajo" = "ambos"),
                         width = "100%"),
             fluidRow(
               column(7, selectInput("flecha_tipo", tr("Flechas entre mapas", "Arrows between maps"),
                                     choices = c("Curva" = "curva", "Recta" = "recta", "En \u00e1ngulo" = "angulo", "Fina" = "fina", "Sin flechas" = "ninguna"), width = "100%")),
               column(5, colourpicker::colourInput("flecha_color", tr("Color", "Colour"), "#325D88"))),
             tags$small(class = "text-muted d-block mb-2", tr("Cada flecha busca su camino sin pisar mapas ni nombres.", "Each arrow finds its way without touching maps or names.")),
             conditionalPanel("input.plantilla == 'circulos'",
                              textAreaInput("lupas", tr("Lupas (una por l\u00ednea: lat, lon, radio en m, t\u00edtulo)",
                                                        "Zoom circles (one per line: lat, lon, radius m, title)"),
                                            rows = 2, placeholder = "-6.2318, -77.8712, 150, Parcela A"),
                              tags$small(class = "text-muted",
                                         tr("Vac\u00edo = una lupa sobre el ensayo. Hasta 2 lupas; la foto del ensayo va en un c\u00edrculo.",
                                            "Empty = one zoom on the trial. Up to 2; the trial photo goes in a circle."))),
tags$details(class = "saywa-mas", tags$summary(tr("C\u00f3digo QR", "QR code")),
radioButtons("qr_mode", NULL,
                          choiceNames = list(tr("Ubicaci\u00f3n (Google Maps)", "Location (Google Maps)"),
                                             tr("Enlace propio", "Custom link"),
                                             tr("Sin QR", "No QR")),
                          choiceValues = c("maps", "url", "none")),
             conditionalPanel("input.qr_mode == 'url'",
                              textInput("qr_url", NULL, placeholder = "https://"))))),
tags$details(class = "saywa-paso", tags$summary(span(class = "n", "5"), tr("Colores, capas y notas", "Colours, layers and notes")),
div(class = "saywa-paso-c",
fluidRow(
               column(6, colourpicker::colourInput("accent", tr("Acento", "Accent"), "#C0392B")),
               column(6, colourpicker::colourInput("site", tr("\u00c1rea de estudio", "Study area"), "#FE6673")),
               column(6, colourpicker::colourInput("focus", tr("Resaltado", "Highlight"), "#F3BB00")),
               column(6, colourpicker::colourInput("river", tr("R\u00edos", "Rivers"), "#3B8BD0")),
               column(4, colourpicker::colourInput("road_n", tr("V\u00eda nac.", "Nat. road"), "#E4572E")),
               column(4, colourpicker::colourInput("road_d", tr("V\u00eda dep.", "Reg. road"), "#F2C14E")),
               column(4, colourpicker::colourInput("road_v", tr("V\u00eda vec.", "Local road"), "#595959"))
             ),
             tags$strong(tr("Tratamientos", "Treatments")),
             uiOutput("palette_ui"),
checkboxGroupInput("elementos", tr("Elementos del mapa", "Map elements"),
                                choiceNames = list(tr("Flecha norte", "North arrow"),
                                                   tr("Escala", "Scale bar"),
                                                   tr("Cuadr\u00edcula de coordenadas", "Coordinate grid"),
                                                   tr("Etiqueta del \u00e1rea de estudio", "Study area label")),
                                choiceValues = c("norte", "escala", "cuadricula", "etiqueta"),
                                selected = c("norte", "escala", "cuadricula", "etiqueta")),
             fileInput("capas_files", tr("Capas propias", "Own layers"), multiple = TRUE,
                       accept = c(".zip", ".shp", ".gpkg", ".geojson", ".json", ".kml"),
                       buttonLabel = tr("Importar", "Import"),
                       placeholder = "SHP (.zip), GPKG, GeoJSON, KML"),
             uiOutput("capas_ui"),
             textAreaInput("anotaciones", tr("Anotaciones (lat, lon, texto)", "Notes (lat, lon, text)"),
                           rows = 3, placeholder = "-6.2318, -77.8712, Pozo de agua"),
             tags$small(class = "text-muted",
                        tr("Una anotaci\u00f3n por l\u00ednea. Las capas propias tambi\u00e9n se guardan en el .gpkg de la l\u00e1mina.",
                           "One note per line. Own layers are also saved in the .gpkg of the sheet."))))
        )
      ),
      column(
        width = 8,
        div(class = "saywa-card saywa-vista",
            div(class = "saywa-cab", h2(tr("Tu l\u00e1mina", "Your sheet")), if(utils::packageVersion("bslib") >= "0.7.0") {
                 bslib::input_task_button("make", tr("Generar l\u00e1mina", "Build map sheet"),
                                          icon = icon("rotate"),
                                          label_busy = tr("Generando...", "Building..."),
                                          class = "btn btn-primary saywa-cta")
               } else {
                 actionButton("make", tr("Generar l\u00e1mina", "Build map sheet"),
                              icon = icon("rotate"), class = "btn btn-primary saywa-cta")
               }),
            div(class = "saywa-web-wait", icon("spinner", class = "fa-spin"),
                tr(" Generando la l\u00e1mina: puede tardar unos minutos, no recargues la p\u00e1gina.",
                   " Building the map sheet: it can take a few minutes, do not reload the page.")),
            uiOutput("sheet_progress"),
            conditionalPanel("!output.lam_hay", class = "saywa-muestra",
              tags$img(src = "galeria/lamina_clasica_humedad.jpg", alt = ""),
              div(tags$strong(tr("As\u00ed puede quedar", "It can look like this")),
                  tags$span(tr("Elige el tipo de l\u00e1mina y pulsa Generar. Lo dem\u00e1s ya viene listo: c\u00e1mbialo solo si lo necesitas.", "Choose the kind of sheet and press Build. The rest is ready: change it only if you need to.")))),
            uiOutput("lam_avisos"),
            div(class = "saywa-sheet-img", imageOutput("sheet_plot", height = "auto")),
            conditionalPanel("output.lam_hay",
              div(class = "saywa-baja", radioButtons("paper", tr("Tama\u00f1o", "Paper size"), inline = TRUE,
                                  choiceNames = list(tr("A3 (original)", "A3 (original)"),
                                                     tr("A4 (reducida)", "A4 (reduced)")),
                                  choiceValues = c("A3", "A4")),
                     downloadButton("dl_png", "PNG (300 dpi)", class = "saywa-btn btn-outline-primary"),
                     downloadButton("dl_pdf", "PDF", class = "saywa-btn btn-outline-primary"),
                     
                     tags$strong(tr("Para editar la l\u00e1mina", "To edit the map sheet")),
                     downloadButton("dl_svg", tr("SVG editable A3 (Inkscape, Illustrator, PowerPoint)",
                                                 "Editable SVG A3 (Inkscape, Illustrator, PowerPoint)"),
                                    class = "saywa-btn btn-outline-primary"),
                     downloadButton("dl_gpkg", tr("Capas de la l\u00e1mina (QGIS / ArcGIS, .gpkg)",
                                                  "Sheet layers (QGIS / ArcGIS, .gpkg)"),
                                    class = "saywa-btn btn-outline-primary"),
                     tags$small(tr("En el SVG los textos siguen siendo texto: mueve recuadros, cambia t\u00edtulos o agrega logos. El PDF A3 tambi\u00e9n es vectorial.",
                                   "In the SVG the texts stay as text: move boxes, change titles or add logos. The A3 PDF is vector too."))))),
        div(class = "saywa-card",
            div(class = "saywa-cab", h2(tr("Ll\u00e9valo al campo o a tu SIG", "Take it to the field or your GIS"))),
            div(class = "saywa-baja", downloadButton("dl_kml", "KML (Google Earth)", class = "saywa-btn btn-outline-primary"),
                     downloadButton("dl_gpx", "GPX (GPS)", class = "saywa-btn btn-outline-primary"),
                     downloadButton("dl_stake", tr("Tabla de replanteo (Excel)", "Stake-out table (Excel)"),
                                    class = "saywa-btn btn-outline-primary"),
downloadButton("dl_shp", "Shapefile (QGIS / ArcGIS)", class = "saywa-btn btn-outline-primary"),
                     downloadButton("dl_geojson", "GeoJSON (web)", class = "saywa-btn btn-outline-primary")),
            tags$details(class = "saywa-mas", tags$summary(tr("Tabla de replanteo", "Stake-out table")),
DT::DTOutput("stake_table")))
      )
    )
  ),

  # -------------------------------------------------------------------------
  # Panel clima: historico de referencia (NASA POWER) y tiempo de la campana
  # (Open-Meteo: observado, reanalisis y pronostico)
  # -------------------------------------------------------------------------
  navbarMenu(
    title = tr("Sitio", "Site"),
    icon = icon("seedling"),
  tabPanel(
    title = tr("Clima", "Weather"),
    value = "Clima",
    icon = icon("cloud-sun-rain"),
    div(class = "saywa-hoja",
      # the answer first: today, what to watch, and the next days
      div(class = "saywa-card saywa-hoy", uiOutput("clima_now")),
      div(class = "saywa-card",
          div(class = "saywa-cab", h2(tr("Campa\u00f1a", "Season")),
              div(class = "saywa-cab-btn",
                  downloadButton("dl_clima_png", "PNG 600 dpi", class = "btn-sm btn-outline-primary"),
                  downloadButton("dl_clima_pdf", "PDF", class = "btn-sm btn-outline-primary"),
                  downloadButton("dl_clima_xlsx", tr("Datos (Excel)", "Data (Excel)"),
                                 class = "btn-sm btn-outline-primary"))),
          tags$details(class = "saywa-mas", id = "clima-ajustes",
            tags$summary(tr("Cambiar fechas y cultivo", "Change dates and crop")),
            div(class = "saywa-campos",
              dateInput("clima_siembra", tr("Siembra", "Sowing"), value = Sys.Date() - 90, format = "dd/mm/yyyy", language = "es"),
              dateInput("clima_cosecha", tr("Cosecha", "Harvest"), value = Sys.Date(), format = "dd/mm/yyyy", language = "es"),
              div(numericInput("clima_tbase", tr("Temperatura base (\u00b0C)", "Base temperature (\u00b0C)"), 10, min = 0, max = 20, step = 1),
                  tags$small(class = "text-muted",
                             tr("Arroz y ma\u00edz 10; papa, trigo y cebada 5; quinua 3.",
                                "Rice and maize 10; potato, wheat and barley 5; quinoa 3.")))),
            checkboxInput("clima_hasta_hoy", tr("Hasta hoy (campa\u00f1a en curso)", "Until today (ongoing season)"), TRUE),
            actionButton("clima_go", tr("Actualizar", "Update"),
                         icon = icon("rotate"), class = "btn btn-primary saywa-cta")),
          div(class = "saywa-sheet-img", imageOutput("clima_plot", height = "auto")),
          tags$details(class = "saywa-mas",
            tags$summary(tr("Humedad, radiaci\u00f3n, viento y presi\u00f3n", "Humidity, radiation, wind and pressure")),
            div(class = "saywa-chart", plotOutput("clima_extra_plot", height = "320px")),
            downloadButton("dl_extra_png", "PNG 600 dpi", class = "btn-sm btn-outline-primary"))),
      div(class = "saywa-card",
          div(class = "saywa-cab", h2(tr("Clima normal del lugar", "Normal climate of the place")),
              actionButton("site_go", tr("Consultar", "Query"), icon = icon("mountain-sun"), class = "btn btn-outline-primary btn-sm")),
          tags$p(class = "text-muted",
                 tr("Altitud, climograma y clasificaci\u00f3n clim\u00e1tica (K\u00f6ppen y Thornthwaite), para el cap\u00edtulo de \u00e1rea de estudio de una tesis. NASA POWER y Copernicus DEM.",
                    "Altitude, climograph and climate classification (K\u00f6ppen and Thornthwaite), for the study area chapter of a thesis. NASA POWER and Copernicus DEM.")),
          conditionalPanel("input.site_go > 0",
            div(class = "saywa-dos",
                div(class = "saywa-site-table", uiOutput("site_info")),
                div(div(class = "saywa-chart", plotOutput("site_plot", height = "340px")),
                    div(class = "saywa-chart", plotOutput("thorn_plot", height = "320px")),
                    downloadButton("thorn_png", "PNG 600 dpi", class = "btn btn-outline-primary btn-sm"),
                    downloadButton("thorn_xlsx", "Balance (Excel)", class = "btn btn-outline-primary btn-sm")))))
    )
  ),

  # -------------------------------------------------------------------------
  # Panel suelo: SoilGrids, analisis de laboratorio y agua del suelo
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("Suelo", "Soil"),
    value = "Suelo",
    icon = icon("mountain"),
    fluidRow(
      column(
        width = 4,
        div(class = "saywa-card saywa-pasos",
tags$details(class = "saywa-paso", open = NA, tags$summary(span(class = "n", "1"), tr("Consulta el suelo del lugar", "Query the soil of the place")),
div(class = "saywa-paso-c",
tags$p(class = "text-muted",
                    tr("Estimaci\u00f3n de SoilGrids 2.0 (ISRIC, 250 m) en el punto del ensayo. Es un modelo global: para decidir usa tu an\u00e1lisis de laboratorio.",
                       "SoilGrids 2.0 estimate (ISRIC, 250 m) at the trial point. A global model: decide with your lab analysis.")),
             actionButton("suelo_go", tr("Consultar SoilGrids", "Query SoilGrids"),
                          icon = icon("magnifying-glass"), class = "btn btn-primary saywa-cta"))),
tags$details(class = "saywa-paso", tags$summary(span(class = "n", "2"), tr("Pon tu an\u00e1lisis de laboratorio", "Enter your lab analysis")),
div(class = "saywa-paso-c",
tags$p(class = "text-muted",
                    tr("Con los campos del informe de tu laboratorio. Llena lo que tengas; usa punto decimal (4.07).",
                       "With the fields of your lab report. Fill in what you have; use a decimal point (4.07).")),
             selectInput("lab_tabla", tr("Tabla de interpretaci\u00f3n", "Interpretation table"),
                         choices = c("Solo tablas internacionales (USDA)" = "usda",
                                     "LABISAG - UNTRM (Chachapoyas)" = "labisag"), width = "100%"),
tags$details(class = "saywa-mas", open = NA, tags$summary(tr("pH, materia org\u00e1nica, N, P y K", "pH, organic matter, N, P and K")),
fluidRow(
               column(4, numericInput("lab_ph", "pH", NA, min = 0, max = 14, step = 0.01)),
               column(4, numericInput("lab_ce", "CE", NA, min = 0, step = 0.01)),
               column(4, selectInput("lab_ce_u", tr("Unidad CE", "EC unit"), c("dS/m", "mS/m")))),
             fluidRow(
               column(4, numericInput("lab_mo", "MO (%)", NA, min = 0, step = 0.01)),
               column(4, numericInput("lab_c", tr("C org. (%)", "Org. C (%)"), NA, min = 0, step = 0.001)),
               column(4, numericInput("lab_n", "N", NA, min = 0, step = 0.001))),
             fluidRow(
               column(4, selectInput("lab_n_u", tr("Unidad N", "N unit"), c("%", "mg/g"))),
               column(4, numericInput("lab_p", "P (ppm)", NA, min = 0, step = 0.01)),
               column(4, numericInput("lab_k2o", "K\u2082O (ppm)", NA, min = 0, step = 0.01))),
             fluidRow(
               column(4, numericInput("lab_kppm", "K (ppm)", NA, min = 0, step = 0.01)),
               column(4, numericInput("lab_cic", tr("CIC", "CEC"), NA, min = 0, step = 0.01)))),
tags$details(class = "saywa-mas", tags$summary(tr("Cationes cambiables (meq/100 g)", "Exchangeable cations (meq/100 g)")),
fluidRow(
               column(4, numericInput("lab_ca", "Ca", NA, min = 0, step = 0.001)),
               column(4, numericInput("lab_mg", "Mg", NA, min = 0, step = 0.001)),
               column(4, numericInput("lab_kc", "K", NA, min = 0, step = 0.001))),
             fluidRow(
               column(4, numericInput("lab_na", "Na", NA, min = 0, step = 0.001)),
               column(4, numericInput("lab_al", "Al", NA, min = 0, step = 0.001)),
               column(4, numericInput("lab_h", "H", NA, min = 0, step = 0.001))),
             fluidRow(
               column(6, numericInput("lab_cice", tr("CICe (vac\u00edo = suma)", "ECEC (empty = sum)"),
                                      NA, min = 0, step = 0.001)))),
tags$details(class = "saywa-mas", tags$summary(tr("Textura (si tu informe la trae)", "Texture (if your report has it)")),
fluidRow(
               column(4, numericInput("lab_arena", tr("Arena (%)", "Sand (%)"), NA, min = 0, max = 100, step = 1)),
               column(4, numericInput("lab_limo", tr("Limo (%)", "Silt (%)"), NA, min = 0, max = 100, step = 1)),
               column(4, numericInput("lab_arcilla", tr("Arcilla (%)", "Clay (%)"), NA, min = 0, max = 100, step = 1)))),
tags$small(class = "text-muted",
                        tr("La app calcula CICe, % de bases, % de acidez y % de saturaci\u00f3n de aluminio como tu laboratorio. Sin textura, el agua del suelo usa la textura de SoilGrids con tu MO.",
                           "The app computes ECEC, % bases, % acidity and % Al saturation as your lab does. Without texture, soil water uses SoilGrids texture with your OM.")))),
tags$details(class = "saywa-paso", tags$summary(span(class = "n", "3"), tr("Calcula la cal", "Work out the lime")),
div(class = "saywa-paso-c",
tags$p(class = "small text-muted",
                    tr("Baja la saturaci\u00f3n de aluminio hasta la que tolera tu cultivo. Necesita Al, Ca y Mg del an\u00e1lisis. La tolerancia depende de la especie y la variedad: b\u00fascala para la tuya.",
                       "Lowers aluminium saturation to what your crop tolerates. Needs Al, Ca and Mg from the analysis.")),
             fluidRow(
               column(3, numericInput("enc_ras", tr("Al que tolera el cultivo (%)", "Al the crop tolerates (%)"), NA, min = 0, max = 95, step = 5)),
               column(3, numericInput("enc_da", tr("Densidad aparente (g/cm\u00b3)", "Bulk density (g/cm\u00b3)"), NA, min = 0.2, max = 2, step = 0.05)),
               column(3, numericInput("enc_prof", tr("Profundidad (cm)", "Depth (cm)"), 20, min = 5, max = 60, step = 5)),
               column(3, numericInput("enc_prnt", tr("PRNT de tu cal (%)", "ECCE of your lime (%)"), 100, min = 10, max = 180, step = 5))),
             uiOutput("enc_res")))
        )
      ),
      column(
        width = 8,
        div(class = "saywa-card", div(class = "saywa-cab", h2(tr("Tu suelo", "Your soil"))),
             uiOutput("suelo_resumen"),
             DT::DTOutput("suelo_tabla"),
             uiOutput("suelo_lab"),
             div(class = "saywa-section",
                 downloadButton("suelo_xlsx", tr("Datos (Excel)", "Data (Excel)"),
                                class = "btn btn-outline-primary btn-sm"))),
        div(class = "saywa-card", tags$details(class = "saywa-mas solo", tags$summary(tr("Interpretar varias muestras a la vez (Excel)", "Interpret several samples at once (Excel)")),
tags$p(class = "text-muted",
                    tr("Una muestra por fila (zonas, parcelas). Usa la tabla de interpretaci\u00f3n y las unidades elegidas en el an\u00e1lisis de laboratorio.",
                       "One sample per row. Uses the interpretation table and units chosen in the lab analysis.")),
             fluidRow(
               column(7, fileInput("lote_file", NULL, accept = c(".xlsx", ".xls", ".csv"),
                                   buttonLabel = tr("Subir Excel", "Upload Excel"),
                                   placeholder = ".xlsx o .csv")),
               column(5, downloadButton("lote_plantilla", tr("Plantilla", "Template"),
                                        class = "btn btn-outline-primary btn-sm"),
                      downloadButton("lote_xlsx", tr("Resultados", "Results"),
                                     class = "btn btn-outline-primary btn-sm"))),
             uiOutput("lote_nota"),
             DT::DTOutput("lote_tabla"))))
    )
  ),

  # -------------------------------------------------------------------------
  # Panel riego: planificacion hidrica con FAO-56
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("Riego", "Irrigation"),
    value = "Riego",
    icon = icon("droplet"),
    fluidRow(
      column(
        width = 3,
        card(tr(" Cultivo", " Crop"), "seedling",
             selectInput("riego_cultivo", tr("Cultivo (Kc de FAO-56)", "Crop (FAO-56 Kc)"),
                         choices = c(saywa::saywa_kc_fao()$cultivo, "Personalizado")),
             dateInput("riego_siembra", tr("Siembra o trasplante", "Sowing or transplant"),
                       value = Sys.Date() - 30, format = "dd/mm/yyyy", language = "es"),
             selectInput("riego_textura", tr("Textura (FAO-56, Cuadro 19)", "Texture (FAO-56, Table 19)"),
                         choices = c(saywa::saywa_suelos_fao()$textura, "Mis datos de laboratorio",
                                     "Desde la pesta\u00f1a Suelo"), selected = "Franco"),
             selectInput("riego_sistema", tr("Sistema", "System"),
                         choices = c("Goteo" = "goteo", "Aspersi\u00f3n" = "aspersion",
                                     "Gravedad (surcos)" = "gravedad", "Otro" = "otro")),
             div(class = "saywa-campos",
                 numericInput("riego_area", tr("\u00c1rea (ha)", "Area (ha)"), NA, min = 0, step = 0.1),
                 numericInput("riego_caudal", tr("Caudal (m\u00b3/h)", "Flow (m\u00b3/h)"), NA, min = 0, step = 1)),
             tags$small(class = "text-muted", tr("Con el \u00e1rea y el caudal salen los m\u00b3 y las horas de riego.", "With the area and the flow you get the m\u00b3 and the hours.")),
             div(style = "margin:12px 0",
                 actionButton("riego_go", tr("Calcular riego", "Compute irrigation"),
                              icon = icon("droplet"), class = "btn btn-primary saywa-cta w-100")),
             tags$details(class = "saywa-mas", tags$summary(tr("Riegos que ya hice", "Irrigations already done")),
             tags$h6(class = "saywa-wx-h", tr("Riegos anteriores a hoy", "Irrigations before today")),
             radioButtons("riego_pasado", NULL,
                          choiceNames = list(tr("Suponer que regu\u00e9 a tiempo", "Assume I irrigated in time"),
                                             tr("Usar los que hice (o ninguno)", "Use the ones I did (or none)")),
                          choiceValues = c("plan", "hechos")),
             conditionalPanel("input.riego_pasado == 'hechos'",
                              textAreaInput("riego_hechos", tr("Fecha y mm aplicados, uno por l\u00ednea", "Date and mm applied, one per line"),
                                            rows = 3, placeholder = "15/12/2026 20"))),
             tags$details(class = "saywa-mas", tags$summary(tr("Cultivo: Kc y etapas", "Crop: Kc and stages")),
             conditionalPanel("input.riego_modo == 'etapa'",
             numericInput("riego_ciclo", tr("Duraci\u00f3n del ciclo (d\u00edas, opcional)",
                                            "Cycle length (days, optional)"), NA, min = 20, max = 400, step = 1)),
             tags$small(class = "text-muted",
                        tr("Con la duraci\u00f3n, el plan llega a la cosecha: despu\u00e9s del pron\u00f3stico usa los d\u00edas reales de un a\u00f1o t\u00edpico de los \u00faltimos 10 (ERA5). Con la curva de Kc, el ciclo es la suma de las etapas.",
                           "With the length the plan reaches harvest: after the forecast it uses the real days of a typical year of the last 10 (ERA5). With the Kc curve, the sum of the stages.")),
             radioButtons("riego_modo", NULL,
                          choiceNames = list(tr("Kc de la etapa actual", "Kc of the current stage"),
                                             tr("Curva de Kc por etapas", "Kc curve by stages")),
                          choiceValues = c("etapa", "curva"), selected = "curva"),
             conditionalPanel("input.riego_modo == 'etapa'",
                              fluidRow(
                                column(7, selectInput("riego_etapa", tr("Etapa", "Stage"),
                                                      choices = c("Inicial" = "ini", "Desarrollo" = "dev",
                                                                  "Mediados" = "med", "Final" = "fin"))),
                                column(5, numericInput("riego_kc", "Kc", 0.3, min = 0.1, max = 1.5, step = 0.05)))),
             conditionalPanel("input.riego_modo == 'curva'",
                              fluidRow(
                                column(4, numericInput("riego_kc_ini", "Kc ini", 0.3, min = 0.1, max = 1.5, step = 0.05)),
                                column(4, numericInput("riego_kc_med", "Kc med", 1.2, min = 0.1, max = 1.5, step = 0.05)),
                                column(4, numericInput("riego_kc_fin", "Kc fin", 0.6, min = 0.1, max = 1.5, step = 0.05))),
                              tags$small(class = "text-muted",
                                         tr("Duraci\u00f3n de cada etapa en d\u00edas (FAO-56, Cuadro 11, o la de tu variedad):",
                                            "Length of each stage in days (FAO-56, Table 11, or your variety's):")),
                              fluidRow(
                                column(6, numericInput("riego_l1", tr("Inicial", "Ini"), NA, min = 1)),
                                column(6, numericInput("riego_l2", tr("Desarrollo", "Dev"), NA, min = 1)),
                                column(6, numericInput("riego_l3", tr("Mediados", "Mid"), NA, min = 1)),
                                column(6, numericInput("riego_l4", tr("Final", "Late"), NA, min = 1)))),
             uiOutput("riego_kc_nota")),
             tags$details(class = "saywa-mas", tags$summary(tr("Suelo y ra\u00edces", "Soil and roots")),
             fluidRow(
               column(6, numericInput("riego_cc", tr("Cap. de campo (m\u00b3/m\u00b3)", "Field cap. (m\u00b3/m\u00b3)"),
                                      0.25, min = 0.01, max = 0.8, step = 0.01)),
               column(6, numericInput("riego_pmp", tr("P. marchitez (m\u00b3/m\u00b3)", "Wilting p. (m\u00b3/m\u00b3)"),
                                      0.12, min = 0, max = 0.6, step = 0.01))),
             fluidRow(
               column(6, numericInput("riego_zr", tr("Ra\u00edces (m)", "Roots (m)"), NA, min = 0.05, step = 0.05)),
               column(6, numericInput("riego_p", tr("Fracci\u00f3n p", "Fraction p"), 0.5, min = 0.1, max = 0.9, step = 0.05))),
             conditionalPanel("input.riego_modo == 'curva'",
                              numericInput("riego_zr_ini", tr("Ra\u00edces al sembrar (m, vac\u00edo = no crecen)", "Roots at sowing (m, empty = constant)"),
                                           0.15, min = 0.05, step = 0.05)),
             tags$small(class = "text-muted",
                        tr("Profundidad de ra\u00edces y p: FAO-56, Cuadro 22, o medidas en tu campo.",
                           "Root depth and p: FAO-56, Table 22, or measured in your field."))),
             tags$details(class = "saywa-mas", tags$summary(tr("Eficiencia y costo", "Efficiency and cost")),
             div(class = "saywa-campos",
                 numericInput("riego_ef", tr("Eficiencia (0-1)", "Efficiency (0-1)"), 0.9, min = 0.3, max = 1, step = 0.05),
                 numericInput("riego_costo", tr("Costo del agua (S/ por m\u00b3)", "Water cost (S/ per m\u00b3)"), NA, min = 0, step = 0.01)),
             tags$small(class = "text-muted",
                        tr("Eficiencias de referencia: goteo 0.90, aspersi\u00f3n 0.75, gravedad 0.60. Usa la de tu sistema si la mediste.",
                           "Reference efficiencies: drip 0.90, sprinkler 0.75, surface 0.60. Use yours if measured."))))
      ),

      column(
        width = 9,
        div(class = "saywa-card saywa-hoy", uiOutput("riego_hoy")),
        card(tr(" Balance del agua", " Water balance"), "chart-column",
             uiOutput("riego_resumen"),
             div(class = "saywa-preview-bar",
                 downloadButton("dl_riego_png", "PNG 600 dpi", class = "btn-sm btn-outline-primary"),
                 downloadButton("dl_riego_xlsx", tr("Balance y calendario (Excel)", "Balance and schedule (Excel)"),
                                class = "btn-sm btn-outline-primary")),
             div(class = "saywa-sheet-img", imageOutput("riego_plot", height = "auto")),
             tags$small(class = "text-muted",
                    tr("ETo diaria de Open-Meteo en la ubicaci\u00f3n de Terreno: rean\u00e1lisis ERA5 para los d\u00edas pasados y pron\u00f3stico para los pr\u00f3ximos 16 d\u00edas (sombreado). No son mediciones de una estaci\u00f3n.",
                       "Daily ETo from Open-Meteo at the Field location: ERA5 reanalysis for past days and forecast for the next 16 days (shaded). They are not station measurements."))),
        card(tr(" Calendario de riego", " Irrigation schedule"), "calendar-days",
             DT::DTOutput("riego_cal"))
      )
    )
  )
  ),

  # -------------------------------------------------------------------------
  # Panel diseno experimental: fieldbook (Google Sheets / Excel) y columnas
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("Dise\u00f1o experimental", "Experimental design"),
    value = "Diseno",
    icon = icon("table-cells"),
    div(class = "saywa-hoja saywa-ancha",
      tabsetPanel(id = "dis_paso", type = "pills",
        tabPanel(title = tagList(span(class = "n", "1"), tr("Dise\u00f1ar", "Design")), value = "disenar",
          div(class = "saywa-card",
fluidRow(
              column(3, selectInput("dis_tipo", tr("Dise\u00f1o", "Design"),
                                    c("DCA (completamente al azar)" = "crd",
                                      "DBCA (bloques al azar)" = "rcbd",
                                      "Cuadrado latino" = "latino",
                                      "Parcelas divididas" = "divididas"), selected = "rcbd")),
              column(3, textInput("dis_factor", tr("Factor", "Factor"), value = "tratamiento")),
              column(2, numericInput("dis_rep", tr("Repeticiones", "Replications"), value = 3, min = 2, max = 20)),
              column(2, numericInput("dis_filas", tr("Filas (opcional)", "Rows (optional)"), value = NA, min = 1)),
              column(2, textInput("dis_proyecto", tr("C\u00f3digo", "Code"), value = "ensayo"))
            ),
            textAreaInput("dis_niveles", tr("Tratamientos (uno por l\u00ednea o separados por coma)",
                                            "Treatments (one per line or comma separated)"),
                          rows = 3, width = "100%", placeholder = "T1, T2, T3, T4"),
tags$details(class = "saywa-mas", tags$summary(tr("Segundo factor, plantas por parcela, variables y semilla", "Second factor, plants per plot, variables and seed")),
conditionalPanel(
              "input.dis_tipo != 'latino'",
              fluidRow(
                column(3, textInput("dis_factor2", tr("Segundo factor (opcional)", "Second factor (optional)"), value = "", placeholder = "dosis")),
                column(9, textInput("dis_niveles2", tr("Niveles del segundo factor (separados por coma)", "Levels of the second factor (comma separated)"),
                                    width = "100%", placeholder = "0, 60, 80"))),
              conditionalPanel("input.dis_tipo == 'divididas'",
                               tags$small(class = "text-muted",
                                          tr("El primer factor va en la parcela principal (el que es dif\u00edcil de aplicar en \u00e1reas chicas, como el riego) y el segundo en la subparcela.",
                                             "The first factor goes in the main plot and the second one in the subplot.")))),
            conditionalPanel("input.dis_tipo == 'latino'",
                             tags$small(class = "text-muted",
                                        tr("El cuadrado latino lleva tantas repeticiones como tratamientos (de 3 a 10).",
                                           "A Latin square has as many replications as treatments (3 to 10)."))),
            fluidRow(
              column(4, numericInput("dis_plantas", tr("Plantas evaluadas por parcela", "Plants recorded per plot"), 1, min = 1, max = 50, step = 1)),
              column(4, numericInput("dis_semilla", tr("Semilla del sorteo (opcional)", "Random seed (optional)"), NA, min = 1, step = 1))),
            textInput("dis_vars", tr("Variables a evaluar (separadas por coma)", "Variables to record (comma separated)"),
                      width = "100%", placeholder = "altura, macollos, rendimiento")),
            div(class = "saywa-baja mt-3", actionButton("dis_crear", tr(" Crear dise\u00f1o", " Create design"), icon = icon("shuffle"),
                         class = "btn-primary"),
            downloadButton("dis_xlsx", tr(" Descargar fieldbook", " Download fieldbook"),
                           class = "btn-outline-primary"),
            downloadButton("dis_hoja", tr(" Hoja de evaluaci\u00f3n", " Evaluation sheet"),
                           class = "btn-outline-primary"),
            actionButton("dis_cerrar", tr(" Cerrar dise\u00f1o", " Close design"), icon = icon("xmark"),
                         class = "btn-outline-danger"))),
          conditionalPanel("output.dis_hay",
            div(class = "saywa-card", div(class = "saywa-cab", h2(tr("Croquis", "Layout")),
                actionButton("go_field", tr(" Verlo en mi terreno", " See it in my field"), icon = icon("map-location-dot"), class = "btn btn-primary saywa-cta")),
                plotOutput("dis_croquis", height = "420px")))),
        tabPanel(title = tagList(span(class = "n", "2"), tr("Cargar datos", "Load data")), value = "datos",
          div(class = "saywa-card",
            tags$p(class = "text-muted", tr("Pega el enlace de tu Google Sheet o sube tu Excel, con una fila por parcela o por planta.", "Paste the link of your Google Sheet or upload your Excel, with a row per plot or per plant.")),
radioButtons("source", NULL, inline = TRUE, width = "100%",
                         choices = c("Google Sheets" = "gsheet", "Excel" = "excel")),
            conditionalPanel(
              "input.source == 'gsheet'",
              textInput("gsheet_url", NULL, width = "100%",
                        placeholder = "https://docs.google.com/spreadsheets/...")
            ),
            conditionalPanel(
              "input.source == 'excel'",
              fileInput("file", NULL, width = "100%",
                        accept = c(".xlsx", ".xls", ".csv"),
                        buttonLabel = "Excel", placeholder = "fieldbook.xlsx")
            ),
            textInput("gsheet_tab", tr("Hoja del fieldbook", "Fieldbook sheet"),
                      value = "fb", width = "50%", placeholder = "fb"),
tags$details(class = "saywa-mas", tags$summary(tr("Qu\u00e9 columna es cada cosa", "Which column is what")),
div(class = "saywa-campos",
              selectInput("col_rows", tr("Filas", "Rows"), NULL), selectInput("col_cols", tr("Columnas", "Columns"), NULL),
              selectInput("col_label", tr("Parcela", "Plot"), NULL), selectInput("col_fill", tr("Color por", "Colour by"), NULL)))),
          div(class = "saywa-card",
conditionalPanel(
                "input.source == 'gsheet' && input.gsheet_url.trim() !== ''",
                div(class = "saywa-preview-bar",
                    uiOutput("fb_open", inline = TRUE),
                    actionButton("fb_reload", tr("Actualizar", "Reload"),
                                 icon = icon("rotate"), class = "btn-sm btn-outline-primary"))
              ),
              uiOutput("fb_empty"),
              DT::DTOutput("fb_table"))),
        tabPanel(title = tagList(span(class = "n", "3"), tr("Analizar", "Analyse")), value = "analizar",
          div(class = "saywa-card",
tags$p(class = "text-muted",
                   tr("Usa los datos que cargaste en el paso 2. Elige la variable y el tratamiento, y pulsa Analizar.",
                      "It uses the data loaded in step 2. Choose the variable and the treatment, and press Analyse.")),
            fluidRow(
              column(3, selectInput("an_var", tr("Variable", "Variable"), choices = NULL)),
              column(3, selectInput("an_trat", tr("Tratamiento", "Treatment"), choices = NULL)),
              column(3, selectInput("an_trat2", tr("Segundo factor", "Second factor"), choices = c("Ninguno" = ""))),
              column(3, selectInput("an_prueba", tr("Comparaci\u00f3n de medias", "Mean comparison"),
                                    c("Tukey" = "tukey", "Duncan" = "duncan", "LSD (Fisher)" = "lsd",
                                      "No param\u00e9trica (Kruskal-Wallis o Friedman)" = "noparam")))
            ),
            fluidRow(
              column(3, selectInput("an_diseno", tr("Dise\u00f1o del ensayo", "Trial design"),
                                    c("DCA (completamente al azar)" = "dca", "DBCA (bloques al azar)" = "dbca",
                                      "Cuadrado latino" = "latino", "Parcelas divididas" = "divididas"), selected = "dbca")),
              conditionalPanel("input.an_diseno == 'dbca' || input.an_diseno == 'divididas'", class = "col-sm-3",
                               selectInput("an_bloque", tr("Bloque", "Block"), choices = NULL)),
              conditionalPanel("input.an_diseno == 'latino'", class = "col-sm-3",
                               selectInput("an_fila", tr("Fila", "Row"), choices = NULL),
                               selectInput("an_col", tr("Columna", "Column"), choices = NULL)),
              column(3, selectInput("an_parcela", tr("Parcela (para promediar plantas)", "Plot (to average plants)"), choices = NULL)),
              column(3, selectInput("an_transf", tr("Transformaci\u00f3n", "Transformation"),
                                    c("Ninguna" = "ninguna", "Logaritmo" = "log", "Ra\u00edz cuadrada (conteos)" = "raiz",
                                      "Arcoseno (porcentajes)" = "arcoseno")))),
            conditionalPanel("input.an_diseno == 'divididas'",
                             tags$small(class = "text-muted",
                                        tr("Tratamiento = factor de la parcela principal; segundo factor = el de la subparcela.",
                                           "Treatment = main plot factor; second factor = subplot factor."))),
            div(class = "d-flex flex-wrap gap-2 mt-2 mb-3",
                actionButton("an_go", tr(" Analizar", " Analyse"), icon = icon("calculator"), class = "btn-primary"),
                downloadButton("an_xlsx", tr(" Resultados (Excel)", " Results (Excel)"), class = "btn-outline-primary"),
                downloadButton("an_png", tr(" Gr\u00e1fico (PNG 600 dpi)", " Chart (PNG 600 dpi)"), class = "btn-outline-primary")),
            uiOutput("an_res"),
            tableOutput("an_tabla"),
            conditionalPanel("output.an_varios",
                             selectInput("an_efecto", tr("Medias y gr\u00e1fico de", "Means and chart of"), choices = NULL)),
            tableOutput("an_medias"),
            div(class = "mt-4"),
            radioButtons("an_tipo", NULL, inline = TRUE,
                         choiceNames = list(tr("Cajas y puntos", "Box and points"),
                                            tr("Barras con error", "Bars with error")),
                         choiceValues = c("cajas", "barras")),
            div(class = "saywa-chart", plotOutput("an_plot", height = "380px")),
tags$details(class = "saywa-mas", tags$summary(tr("Supuestos del ANOVA", "ANOVA assumptions")),
uiOutput("an_sup"),
            div(class = "saywa-chart", plotOutput("an_diag", height = "300px"))))))
    )
  ),

  # -------------------------------------------------------------------------
  # Panel dron: altura del dosel por parcela desde DSM + DTM (fotogrametria)
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("Dron", "Drone"),
    value = "Dron",
    icon = icon("helicopter"),
    fluidRow(
      column(
        width = 4,
        div(class = "saywa-card saywa-pasos",
          tags$details(class = "saywa-paso", open = NA, tags$summary(span(class = "n", "1"), tr("\u00bfQu\u00e9 archivo tienes?", "Which file do you have?")),
            div(class = "saywa-paso-c",
              div(class = "saywa-elige", radioButtons("dron_tipo", NULL, selected = "rgb",
                choiceValues = c("rgb", "ms", "alt"),
                choiceNames = list(
                  span(tags$strong(tr("Foto normal", "Common photo")), tags$small(tr("De cualquier dron: se ve como una foto. Suele llamarse orthophoto.tif u ortomosaico.tif.", "From any drone: it looks like a photo. Usually orthophoto.tif."))),
                  span(tags$strong(tr("Multiespectral", "Multispectral")), tags$small(tr("Mavic 3M, P4 Multispectral, MicaSense, Sequoia: trae rojo e infrarrojo (NIR). Da NDVI.", "Mavic 3M, P4 Multispectral, MicaSense, Sequoia: it has red and infrared (NIR). Gives NDVI."))),
                  span(tags$strong(tr("Altura: DSM y DTM", "Height: DSM and DTM")), tags$small(tr("Dos archivos de elevaci\u00f3n del mismo vuelo: dsm.tif y dtm.tif.", "Two elevation files of the same flight: dsm.tif and dtm.tif.")))))),
              conditionalPanel("input.dron_tipo == 'rgb'",
                fileInput("dron_rgb", tr("Foto del vuelo (.tif)", "Photo of the flight (.tif)"),
                          accept = c(".tif", ".tiff"), buttonLabel = tr("Elegir la foto", "Choose the photo"), placeholder = "Ning\u00fan archivo")),
              conditionalPanel("input.dron_tipo == 'ms'",
                fileInput("dron_ms", tr("Un archivo con todas las bandas, o uno por banda (.tif)", "One file with all the bands, or one per band (.tif)"),
                          multiple = TRUE, accept = c(".tif", ".tiff"), buttonLabel = tr("Elegir multiespectral", "Choose multispectral"), placeholder = "Ning\u00fan archivo")),
              conditionalPanel("input.dron_tipo == 'alt'",
                fileInput("dron_dsm", tr("DSM: superficie, con las plantas (.tif)", "DSM: surface, with the plants (.tif)"),
                          accept = c(".tif", ".tiff"), buttonLabel = tr("Elegir DSM", "Choose DSM"), placeholder = "Ning\u00fan archivo"),
                fileInput("dron_dtm", tr("DTM: terreno, solo el suelo (.tif)", "DTM: terrain, ground only (.tif)"),
                          accept = c(".tif", ".tiff"), buttonLabel = tr("Elegir DTM", "Choose DTM"), placeholder = "Ning\u00fan archivo"),
                numericInput("dron_res", tr("Tama\u00f1o de celda de la altura (m)", "Cell size of the height (m)"),
                             0.10, min = 0.02, max = 1, step = 0.01)),
              uiOutput("dron_camara"),
              tags$small(class = "text-muted", tr("Si tienes m\u00e1s de uno, c\u00e1rgalos todos: elige otra opci\u00f3n arriba y sube el siguiente. Deben ser GeoTIFF con coordenadas UTM.",
                                                  "If you have more than one, load them all: choose another option above and upload the next. They must be GeoTIFF in UTM.")))),
          tags$details(class = "saywa-paso", open = NA, tags$summary(span(class = "n", "2"), tr("Analiza", "Analyse")),
            div(class = "saywa-paso-c",
              actionButton("dron_go", tr("Analizar vuelo", "Analyse flight"), icon = icon("play"), class = "btn btn-primary saywa-cta"),
              actionButton("dron_ejemplo", tr("Probar con un vuelo de ejemplo", "Try an example flight"), class = "btn btn-outline-primary"),
              tags$small(class = "text-muted",
                         tr("Con parcelas (Dise\u00f1o experimental) sale un valor por parcela; sin ellas, el del terreno dibujado. En la web los archivos muy grandes pueden no subir; en tu computadora no hay ese l\u00edmite.",
                            "With plots (Experimental design) you get one value per plot; without them, the drawn field. On the web very large files may fail to upload.")))))
      ),
      column(
        width = 8,
        conditionalPanel("!output.dron_listo",
          div(class = "saywa-card", div(class = "saywa-vacio", icon("helicopter"), div(tags$strong(tr("\u00bfQu\u00e9 sale de tu vuelo?", "What do you get from your flight?")),
            tags$span(tr("Elige tu archivo a la izquierda y pulsa Analizar vuelo. Si no tienes uno, prueba con el ejemplo.", "Choose your file on the left and press Analyse flight. If you have none, try the example.")))),
            div(class = "saywa-tres",
              div(icon("image"), tags$strong(tr("Foto normal (RGB)", "Common photo (RGB)")), tags$span(tr("\u00cdndices de verdor y cobertura de plantas, y la foto sobre el mapa 3D.", "Greenness indices and plant cover, and the photo over the 3D map."))),
              div(icon("leaf"), tags$strong(tr("Multiespectral", "Multispectral")), tags$span(tr("NDVI, NDRE y GNDVI de cada parcela, con cent\u00edmetros de detalle.", "NDVI, NDRE and GNDVI of each plot, with centimetres of detail."))),
              div(icon("ruler-vertical"), tags$strong("DSM + DTM"), tags$span(tr("Altura de las plantas por parcela, lista para el ANOVA.", "Plant height per plot, ready for the ANOVA.")))),
            div(class = "saywa-despues", tags$strong(tr("Al analizar aparecen aqu\u00ed estas herramientas", "After the analysis these tools appear here")),
              tags$ul(tags$li(icon("leaf"), tr("Elegir el \u00edndice, y ver todo el mapa, solo las plantas o el promedio por parcela", "Choose the index, and see the whole map, only the plants or the mean per plot")),
                tags$li(icon("sliders"), tr("Mover el l\u00edmite entre planta y suelo", "Move the limit between plant and soil")),
                tags$li(icon("cube"), tr("Poner la foto o el \u00edndice sobre el mapa 3D de tu terreno", "Put the photo or the index over the 3D map of your field")),
                tags$li(icon("mountain"), tr("Ver el relieve del vuelo en 3D (con DSM)", "See the relief of the flight in 3D (with DSM)")),
                tags$li(icon("ruler-vertical"), tr("Medir la altura de las plantas (con DSM y DTM)", "Measure plant height (with DSM and DTM)")),
                tags$li(icon("download"), tr("Descargar el mapa a 600 dpi y la tabla en Excel", "Download the map at 600 dpi and the table in Excel")),
                tags$li(icon("chart-column"), tr("Pasar los valores de cada parcela al ANOVA", "Send the values of each plot to the ANOVA")))))),
        conditionalPanel("output.dron_listo",
        card(tr(" \u00cdndice con la foto del dron", " Index from the drone photo"), "leaf",
             fluidRow(
               column(5, selectInput("dron_indice", tr("\u00cdndice", "Index"), choices = c("Sube una foto y presiona Analizar vuelo" = ""), width = "100%")),
               column(4, selectInput("dron_vista", tr("Mostrar", "Show"),
                                     c("Todo el mapa" = "mapa", "Solo las plantas (sin suelo)" = "plantas", "Promedio por parcela" = "parcelas"), width = "100%")),
               column(3, numericInput("dron_umbral", tr("L\u00edmite planta/suelo", "Plant/soil limit"), NA, min = -1, max = 1, step = 0.02))),
             uiOutput("dron_idx_resumen"),
             div(class = "saywa-preview-bar",
                 downloadButton("dl_dron_idx_png", "PNG 600 dpi", class = "btn-sm btn-outline-primary")),
             div(class = "saywa-sheet-img", imageOutput("dron_idx_plot", height = "auto"))),
        card(tr(" Vuelo en 3D", " Flight in 3D"), "cube",
             fluidRow(
               column(6, radioButtons("dron_capa3d", tr("Sobre el mapa 3D de Terreno", "Over the 3D map of Field"),
                                      choiceNames = list(tr("Nada", "Nothing"), tr("La foto", "The photo"), tr("El \u00edndice", "The index")),
                                      choiceValues = c("nada", "foto", "indice"), inline = TRUE),
                      actionButton("dron_ver3d", tr("Ver en Terreno", "See in Field"), icon = icon("map-location-dot"),
                                   class = "btn btn-outline-primary btn-sm")),
               column(6, if(requireNamespace("rgl", quietly = TRUE)) tagList(
                 numericInput("dron_exag", tr("Relieve del DSM: exagerar la altura (veces)", "DSM relief: vertical exaggeration"), 1, min = 0.5, max = 10, step = 0.5),
                 actionButton("dron_sup_go", tr("Ver relieve del vuelo", "Show the relief"), icon = icon("cube"),
                              class = "btn btn-outline-primary btn-sm")))),
             if(requireNamespace("rgl", quietly = TRUE)) conditionalPanel("input.dron_sup_go > 0",
               rgl::rglwidgetOutput("dron_sup", width = "100%", height = "480px"))),
        card(tr(" Altura del dosel por parcela", " Canopy height by plot"), "ruler-vertical",
             tags$p(class = "text-muted",
                    tr("Altura del dosel (CHM = DSM \u2212 DTM): la altura de las plantas sobre el suelo, resumida en cada parcela.",
                       "Canopy height (CHM = DSM \u2212 DTM): plant height above the ground, summarized per plot.")),
             uiOutput("dron_resumen"),
             div(class = "saywa-preview-bar",
                 downloadButton("dl_dron_png", "PNG 600 dpi", class = "btn-sm btn-outline-primary")),
             div(class = "saywa-sheet-img", imageOutput("dron_plot", height = "auto"))),
        card(tr(" Tabla por parcela", " Table by plot"), "table",
             div(class = "saywa-preview-bar",
                 actionButton("dron_a_anova", tr("Analizar en Dise\u00f1o experimental", "Analyse in Experimental design"), icon = icon("chart-column"),
                              class = "btn-sm btn-primary"),
                 downloadButton("dl_dron_xlsx", tr("Tabla (Excel)", "Table (Excel)"), class = "btn-sm btn-outline-primary")),
             DT::DTOutput("dron_tabla")))
      )
    )
  ),

  # -------------------------------------------------------------------------
  # Cartografia: mapa de uso de suelo / cartografia basica desde shapefiles o gdb
  # -------------------------------------------------------------------------
  tabPanel(
    title = tr("Cartograf\u00eda", "Cartography"),
    value = "Carto",
    icon = icon("map"),
    fluidRow(
      column(
        width = 4,
        div(class = "saywa-card saywa-pasos",
tags$details(class = "saywa-paso", open = NA, tags$summary(span(class = "n", "1"), tr("Elige las capas", "Choose the layers")),
div(class = "saywa-paso-c",
actionButton("carto_mio", tr(" Usar los distritos de mi provincia", " Use the districts of my province"), icon = icon("map-location-dot"), class = "btn btn-primary w-100"),
             tags$small(class = "text-muted d-block mb-3", tr("L\u00edmites del INEI donde est\u00e1 tu terreno (solo Per\u00fa). No necesitas ning\u00fan archivo.", "INEI boundaries around your field (Peru only). You do not need any file.")),
             fileInput("carto_zip", tr("Capas (.zip)", "Layers (.zip)"),
                       accept = ".zip", buttonLabel = tr("Buscar", "Browse"),
                       placeholder = "Ning\u00fan archivo"),
tags$details(class = "saywa-mas", tags$summary(tr("Qu\u00e9 archivos sirven", "Which files work")),
tags$p(class = "text-muted",
                    tr("Sube tus capas en un .zip: un shapefile (el .shp con sus archivos) o una geodatabase (la .gdb comprimida). Se arma un mapa cartogr\u00e1fico de tu zona, para cualquier regi\u00f3n.",
                       "Upload your layers as a .zip: a shapefile (the .shp with its sidecar files) or a geodatabase (the zipped .gdb). A cartographic map of your area is built, for any region.")),
tags$small(class = "text-muted",
                        tr("En la web sube zonas peque\u00f1as (un predio, un distrito). Para un departamento entero usa SAYWA instalado en R, sin l\u00edmite de tama\u00f1o.",
                           "On the web upload small areas (a plot, a district). For a whole department use SAYWA installed in R, with no size limit."))),
             uiOutput("carto_roles"))),
tags$details(class = "saywa-paso", tags$summary(span(class = "n", "2"), tr("T\u00edtulo y datos", "Title and data")),
div(class = "saywa-paso-c",
textInput("carto_titulo", tr("T\u00edtulo", "Title"),
                       "Mapa de cartograf\u00eda b\u00e1sica"),
             textInput("carto_sub", tr("Subt\u00edtulo", "Subtitle"), ""),
             textInput("carto_inst", tr("Instituci\u00f3n", "Institution"), ""),
             letra_input("carto_font"),
             marco_input("carto_marco"),
             norte_input("carto_norte"),
             textInput("carto_autor", tr("Realizado por", "Author"), ""),
             fluidRow(
               column(7, textInput("carto_escala", tr("Escala", "Scale"), "",
                                   placeholder = "autom\u00e1tica")),
               column(5, textInput("carto_lamina", tr("L\u00e1mina", "Sheet"), "C-01"))),
             textInput("carto_fuente", tr("Fuente", "Source"),
                       "Geodatabase / shapefile"))),
        div(class = "p-3", div(style = "margin-top:10px",
                 actionButton("carto_go", tr("Generar mapa", "Generate map"),
                              icon = icon("map"), class = "btn btn-primary saywa-cta"))))
      ),
      column(
        width = 8,
        div(class = "saywa-card saywa-vista",
             div(class = "saywa-cab", h2(tr("Tu mapa", "Your map"))),
             conditionalPanel("input.carto_go < 1",
               div(class = "saywa-vacio", icon("map"), div(tags$strong(tr("Un mapa tem\u00e1tico A3, con leyenda y cajet\u00edn", "An A3 thematic map, with legend and title block")),
                 tags$span(tr("Sirve para mostrar l\u00edmites, uso de suelo, r\u00edos, v\u00edas y poblados de tu zona. Empieza con los distritos de tu provincia o sube tus shapefiles.", "It shows boundaries, land use, rivers, roads and towns of your area. Start with the districts of your province or upload your shapefiles."))))),
             div(class = "saywa-preview-bar",
                 downloadButton("dl_carto_png", "PNG 300 dpi", class = "btn-sm btn-outline-primary"),
                 downloadButton("dl_carto_pdf", "PDF", class = "btn-sm btn-outline-primary")),
             div(class = "saywa-sheet-img", imageOutput("carto_plot", height = "auto")))
      )
    )
  ),

  # -------------------------------------------------------------------------
  # Navbar: idioma y enlaces (como tarpuy y yupana)
  # -------------------------------------------------------------------------

  footer = tags$nav(id = "saywa-abajo", `aria-label` = "Principal",
    lapply(list(list("Intro", "house", "Inicio", "Home"), list("Terreno", "map-location-dot", "Mapa", "Map"),
                list("Lamina", "file-image", "L\u00e1mina", "Sheet"), list("Clima", "cloud-sun-rain", "Clima", "Weather"),
                list("", "bars", "M\u00e1s", "More")),
           function(b) tags$button(type = "button", `data-ir` = b[[1]], icon(b[[2]]), tr(b[[3]], b[[4]])))),

  bslib::nav_spacer(),
  # project: a .saywa file on the user's computer (nothing goes to a server)
  bslib::nav_item(
    div(class = "saywa-proy",
        downloadLink("proy_save", label = tagList(icon("floppy-disk"), tr(" Guardar proyecto", " Save project")),
                     class = "nav-link", title = "Guarda todo en un archivo .saywa en tu computadora"),
        tags$label(class = "nav-link saywa-proy-open", title = "Abre un archivo .saywa",
                   icon("folder-open"), tr(" Abrir proyecto", " Open project"),
                   tags$input(id = "proy_open", type = "file", accept = ".saywa,.json",
                              style = "display:none")))
  ),
  bslib::nav_item(
    div(class = "saywa-lang", role = "group", `aria-label` = "Idioma / Language",
        tags$button(type = "button", class = "saywa-lang-btn", `data-lang` = "es", "ES"),
        tags$button(type = "button", class = "saywa-lang-btn", `data-lang` = "en", "EN"))
  ),
  bslib::nav_item(
    tags$a(icon("book"), "inkaverse",
           href = "https://inkaverse.com/", target = "_blank")
  ),
  bslib::nav_item(
    tags$a(icon("github"), paste("Saywa", utils::packageVersion("saywa")),
           href = "https://github.com/bryanchavez03/saywa", target = "_blank")
  )
)

# The page is the same for everybody. Shiny writes it again on every visit (most
# of the wait when many people come in together): here it is written once and the
# copy is served. If this version of shiny does it another way, as always.
saywa_pagina <- NULL
function(req) {
  if(is.null(saywa_pagina)) {
    saywa_pagina <<- tryCatch(utils::getFromNamespace("renderPage", "shiny")(saywa_ui, 0, FALSE), error = function(e) FALSE)
  }
  if(!is.character(saywa_pagina)) return(saywa_ui)
  httpResponse(200, content = saywa_pagina)
}
