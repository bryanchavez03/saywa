# -------------------------------------------------------------------------
# SAYWA app: ui (portal layout of TARPUY, intro cards in the style of TOCAPU)
# Bilingual: every visible text is written with tr("espanol", "english");
# the ES / EN switch in the navbar shows one language and hides the other.
# -------------------------------------------------------------------------

library(shiny)
library(shinydashboard)

# text in two languages ---------------------------------------------------

tr <- function(es, en) {
  tagList(span(class = "lang-es", es), span(class = "lang-en", en))
}

tr_html <- function(es, en) {
  tagList(div(class = "lang-es", HTML(es)), div(class = "lang-en", HTML(en)))
}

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

navbarPage(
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

  header = tags$head(
    tags$meta(name = "viewport",
              content = "width=device-width, initial-scale=1, viewport-fit=cover"),
    tags$link(rel = "shortcut icon", href = "saywa_hex.png"),
    # ?v= changes when the file changes, so browsers never keep an old copy
    tags$link(rel = "stylesheet", type = "text/css",
              href = paste0("saywa.css?v=", as.integer(file.mtime(file.path("www", "saywa.css"))))),
    tags$script(HTML(lang_js)),
    # 3D view (Google Earth style): MapLibre GL with terrain
    tags$link(rel = "stylesheet",
              href = "https://unpkg.com/maplibre-gl@4.7.1/dist/maplibre-gl.css"),
    tags$script(src = "https://unpkg.com/maplibre-gl@4.7.1/dist/maplibre-gl.js"),
    tags$script(src = paste0("saywa3d.js?v=", as.integer(file.mtime(file.path("www", "saywa3d.js")))))
  ),

  # -------------------------------------------------------------------------
  # Panel intro
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("Inicio", "Intro"),
    value = "Intro",
    icon = icon("home"),

    fluidRow(

      column(
        width = 1,
        logo("saywa_hex.png",
             "https://github.com/bryanchavez03/saywa", "Saywa", height = "110px"),
        br(),
        logo("https://inkaverse.com/logo.png",
             "https://inkaverse.com/index.html", "inkaverse")
      ),

      column(
        width = 10,

        # 1. fieldbook: lo primero y lo que mas importa -------------------------

        fluidRow(
          box(
            title = div(h4(icon("google"), "Fieldbook (Google Sheets / Excel)"),
                        align = "center"),
            width = 12,
            solidHeader = TRUE,
            status = "primary",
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
                      value = "fb", width = "50%", placeholder = "fb")
          )
        ),

        fluidRow(
          box(title = h5(tr("Filas", "Rows")), width = 2, solidHeader = TRUE,
              selectInput("col_rows", NULL, NULL)),
          box(title = h5(tr("Columnas", "Columns")), width = 2, solidHeader = TRUE,
              selectInput("col_cols", NULL, NULL)),
          box(title = h5(tr("Parcela", "Plot")), width = 2, solidHeader = TRUE,
              selectInput("col_label", NULL, NULL)),
          box(title = h5(tr("Color por", "Colour by")), width = 3, solidHeader = TRUE,
              selectInput("col_fill", NULL, NULL)),
          box(title = div(h5(tr("Ubicar en", "Place in")), align = "center"), width = 3,
              solidHeader = TRUE,
              div(class = "saywa-go",
                  actionButton("go_field", tr("Campo", "Field"), icon = icon("map-location-dot"),
                               class = "btn btn-primary saywa-cta"),
                  actionButton("go_lab", tr("Laboratorio", "Lab"), icon = icon("flask"),
                               class = "btn btn-primary saywa-cta")))
        ),

        fluidRow(
          box(title = tr("Vista previa del fieldbook", "Fieldbook preview"),
              width = 12, solidHeader = TRUE, status = "primary",
              conditionalPanel(
                "input.source == 'gsheet' && input.gsheet_url.trim() !== ''",
                div(class = "saywa-preview-bar",
                    uiOutput("fb_open", inline = TRUE),
                    actionButton("fb_reload", tr("Actualizar", "Reload"),
                                 icon = icon("rotate"), class = "btn-sm btn-outline-primary"))
              ),
              uiOutput("fb_empty"),
              DT::DTOutput("fb_table"))
        ),

        # 2. como usar ----------------------------------------------------------

        fluidRow(
          box(
            title = tr("\u00bfC\u00f3mo usar Saywa?", "How to use Saywa?"),
            width = 6,
            solidHeader = TRUE,
            status = "primary",
            tr_html(
              '<ol>
               <li>Pega el link de tu Google Sheet de tarpuy (hoja "fb") o sube un Excel.
               <li>Indica qu\u00e9 columnas son filas, columnas, parcela y tratamiento.
               <li>En <strong>Terreno</strong>, haz clic en la esquina de la parcela 1
               (fila 1, columna 1) y ajusta medidas y \u00e1ngulo.
               <li>En <strong>L\u00e1mina</strong>, edita textos y colores y genera el mapa.
               <li>En <strong>Descarga</strong>, obt\u00e9n los archivos para campo y SIG.
               </ol>
               <p>Problemas o sugerencias:
               <a target="_blank" href="https://github.com/bryanchavez03/saywa/issues">GitHub issues</a></p>',
              '<ol>
               <li>Paste the link of your tarpuy Google Sheet ("fb" sheet) or upload an Excel file.
               <li>Tell which columns are rows, columns, plot and treatment.
               <li>In <strong>Field</strong>, click on the corner of plot 1
               (row 1, column 1) and adjust size and angle.
               <li>In <strong>Map sheet</strong>, edit texts and colours and build the map.
               <li>In <strong>Download</strong>, get the files for the field and GIS.
               </ol>
               <p>Issues or ideas:
               <a target="_blank" href="https://github.com/bryanchavez03/saywa/issues">GitHub issues</a></p>'
            )
          ),
          box(
            title = tr("Recomendaciones", "Recommendations"),
            width = 6,
            solidHeader = TRUE,
            status = "primary",
            tr_html(
              '<ul>
               <li>El GPS del celular tiene 3 a 5 m de error. \u00dasalo solo para la
               esquina de origen y la <em>tabla de replanteo</em> con wincha para el resto.
               <li>Toma la esquina de origen en campo con Google Maps
               (mant\u00e9n presionado el punto y copia las coordenadas).
               <li>La imagen satelital puede tener varios a\u00f1os; c\u00edtala con su fuente.
               <li>Para dise\u00f1ar el experimento usa Tarpuy y para analizarlo, Yupana.
               </ul>',
              '<ul>
               <li>A phone GPS has 3 to 5 m of error. Use it only for the
               origin corner and the <em>stake-out table</em> with a tape for the rest.
               <li>Take the origin corner in the field with Google Maps
               (long press on the point and copy the coordinates).
               <li>The satellite image can be several years old; cite its source.
               <li>Design the experiment with Tarpuy and analyse it with Yupana.
               </ul>'
            )
          )
        ),

        # 3. que es una saywa (al final) -----------------------------------------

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
        )
      ),

      column(
        width = 1,
        logo("https://inkaverse.com/img/tarpuy.png",
             "https://inkaverse.shinyapps.io/tarpuy/", "Tarpuy"),
        br(),
        logo("https://inkaverse.com/img/yupana.png",
             "https://inkaverse.shinyapps.io/yupana/", "Yupana"),
        br(),
        logo("https://huito.inkaverse.com/logo.png",
             "https://huito.inkaverse.com/", "Huito")
      )
    )
  ),

  # -------------------------------------------------------------------------
  # Panel terreno
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("Terreno", "Field"),
    value = "Terreno",
    icon = icon("map-location-dot"),
    fluidRow(
      column(
        width = 3,
        card(tr(" Ubicaci\u00f3n", " Location"), "location-dot",
             tags$small(tr("Busca el lugar, pega las coordenadas de Google Maps o haz clic en el mapa en la esquina de la parcela 1.",
                           "Search the place, paste the Google Maps coordinates or click on the map at the corner of plot 1.")),
             div(class = "saywa-inline",
                 textInput("place", NULL, placeholder = "Chachapoyas, Amazonas"),
                 actionButton("place_go", NULL, icon = icon("magnifying-glass"))),
             div(class = "saywa-inline",
                 textInput("coords_paste", NULL, placeholder = "-6.2318, -77.8712"),
                 actionButton("coords_go", NULL, icon = icon("check"))),
             fluidRow(
               column(6, numericInput("lat", tr("Latitud", "Latitude"), -6.2318, step = 0.0001)),
               column(6, numericInput("lon", tr("Longitud", "Longitude"), -77.8712, step = 0.0001))
             ),
             radioButtons("base_map", tr("Fondo", "Basemap"), inline = TRUE,
                          choiceNames = list(tr("Sat\u00e9lite", "Satellite"),
                                             tr("Topogr\u00e1fico", "Topographic"),
                                             tr("NDVI", "NDVI")),
                          choiceValues = c("Esri.WorldImagery", "Esri.WorldTopoMap", "Sentinel2.NDVI"))),
        card(tr(" Parcelas", " Plots"), "pen-ruler",
             fluidRow(
               column(4, numericInput("ancho", tr("Ancho (m)", "Width (m)"), 3, min = 0.1, step = 0.5)),
               column(4, numericInput("largo", tr("Largo (m)", "Length (m)"), 4, min = 0.1, step = 0.5)),
               column(4, numericInput("calle", tr("Calle (m)", "Alley (m)"), 1, min = 0, step = 0.5))
             ),
             sliderInput("angulo", tr("\u00c1ngulo respecto al norte (\u00b0)", "Angle from north (\u00b0)"),
                         min = -180, max = 180, value = 0, step = 1),
             checkboxInput("show_labels", tr("Mostrar n\u00famero de parcela", "Show plot number"), TRUE))
      ),
      column(
        width = 9,
        div(class = "saywa-card saywa-card--map",
            div(class = "saywa-view-bar",
                div(class = "btn-group saywa-view-btns", role = "group",
                    tags$button(type = "button", class = "btn btn-outline-primary btn-sm",
                                onclick = "saywa3dView('tilt')",
                                icon("cube"), tr(" Vista 3D", " 3D view")),
                    tags$button(type = "button", class = "btn btn-outline-primary btn-sm",
                                onclick = "saywa3dView('top')",
                                icon("arrow-down"), tr(" Desde arriba", " Top view")),
                    tags$button(type = "button", class = "btn btn-outline-primary btn-sm",
                                onclick = "saywa3dPhoto()",
                                icon("camera"), tr(" Foto", " Photo"))),
                div(class = "saywa-view-opts",
                    selectInput("h3d", tr("Altura de parcelas", "Plot height"),
                                choices = c("Planas" = "plano"), width = "190px"),
                    sliderInput("exag3d", tr("Relieve \u00d7", "Relief \u00d7"),
                                min = 1, max = 3, value = 1.5, step = 0.5,
                                width = "150px"))),
            div(id = "map3d", class = "saywa-map3d"),
            tags$small(class = "saywa-map3d-note",
                       tr("Clic en el mapa: esquina de la parcela 1. Clic derecho y arrastrar (o Ctrl + arrastrar): inclinar y girar. Relieve: Mapterhorn (Copernicus DEM, ~30 m); imagen: Esri.",
                          "Click the map: corner of plot 1. Right-drag (or Ctrl + drag): tilt and rotate. Relief: Mapterhorn (Copernicus DEM, ~30 m); imagery: Esri."))
        )
      )
    ),
    fluidRow(
      column(
        width = 12,
        card(tr(" Sitio del ensayo", " Trial site"), "mountain-sun",
             fluidRow(
               column(4,
                      tags$p(class = "text-muted",
                             tr("Altitud (Copernicus DEM) y clima de referencia (NASA POWER) en la esquina de origen.",
                                "Altitude (Copernicus DEM) and reference climate (NASA POWER) at the origin corner.")),
                      actionButton("site_go", tr("Consultar sitio", "Query site"),
                                   icon = icon("cloud-sun"), class = "btn btn-primary saywa-cta"),
                      div(class = "saywa-site-table", uiOutput("site_info"))),
               column(8, plotOutput("site_plot", height = "340px"))))
      )
    ),
    fluidRow(
      column(
        width = 12,
        card(tr(" Clima del ensayo", " Trial weather"), "cloud-sun-rain",
             fluidRow(
               column(4,
                      tags$p(class = "text-muted",
                             tr("Tiempo actual, pron\u00f3stico y clima diario de la campa\u00f1a con grados-d\u00eda (Open-Meteo, gratis, sin clave).",
                                "Current weather, forecast and daily weather of the season with growing degree days (Open-Meteo, free, no key).")),
                      fluidRow(
                        column(6, dateInput("clima_siembra", tr("Siembra", "Sowing"),
                                            value = Sys.Date() - 90, format = "dd/mm/yyyy",
                                            language = "es")),
                        column(6, dateInput("clima_cosecha", tr("Cosecha", "Harvest"),
                                            value = Sys.Date(), format = "dd/mm/yyyy",
                                            language = "es"))),
                      checkboxInput("clima_hasta_hoy", tr("Hasta hoy (campa\u00f1a en curso)", "Until today (ongoing season)"), TRUE),
                      numericInput("clima_tbase", tr("Temperatura base del cultivo (\u00b0C)", "Crop base temperature (\u00b0C)"),
                                   10, min = 0, max = 20, step = 1),
                      tags$small(class = "text-muted",
                                 tr("Arroz y ma\u00edz 10; papa, trigo y cebada 5; quinua 3.",
                                    "Rice and maize 10; potato, wheat and barley 5; quinoa 3.")),
                      div(style = "margin-top:10px",
                          actionButton("clima_go", tr("Consultar clima", "Get weather"),
                                       icon = icon("cloud-sun-rain"), class = "btn btn-primary saywa-cta")),
                      div(class = "saywa-wx", uiOutput("clima_now"))),
               column(8,
                      div(class = "saywa-preview-bar",
                          downloadButton("dl_clima_png", "PNG 600 dpi", class = "btn-sm btn-outline-primary"),
                          downloadButton("dl_clima_pdf", "PDF", class = "btn-sm btn-outline-primary"),
                          downloadButton("dl_clima_xlsx", tr("Datos (Excel)", "Data (Excel)"),
                                         class = "btn-sm btn-outline-primary")),
                      div(class = "saywa-sheet-img", imageOutput("clima_plot", height = "auto"))))))
    )
  ),

  # -------------------------------------------------------------------------
  # Panel laboratorio / invernadero / vivero
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("Laboratorio", "Lab"),
    value = "Laboratorio",
    icon = icon("flask"),
    fluidRow(
      column(
        width = 3,
        card(tr(" Unidad experimental", " Experimental unit"), "flask",
             radioButtons("lab_unit", NULL,
                          choiceNames = list(tr("Macetas (invernadero)", "Pots (greenhouse)"),
                                             tr("Placas Petri (incubadora)", "Petri dishes (incubator)"),
                                             tr("Bandejas de germinaci\u00f3n", "Germination trays")),
                          choiceValues = c("maceta", "placa", "bandeja")),
             fluidRow(
               column(4, numericInput("lab_w", tr("\u00d8 / ancho (cm)", "\u00d8 / width (cm)"), 20, min = 1, step = 1)),
               column(4, conditionalPanel("input.lab_unit == 'bandeja'",
                                          numericInput("lab_l", tr("Largo (cm)", "Length (cm)"), 54, min = 1, step = 1))),
               column(4, numericInput("lab_s", tr("Separaci\u00f3n (cm)", "Spacing (cm)"), 10, min = 0, step = 1))
             ),
             checkboxInput("lab_by_block", tr("Separar por bloque (mesa o repisa)", "Split by block (bench or shelf)"), TRUE),
             conditionalPanel("input.lab_by_block", selectInput("lab_block", tr("Columna de bloque", "Block column"), NULL))),
        card(tr(" Textos", " Texts"), "pen",
             textInput("lab_title", tr("T\u00edtulo", "Title"), ""),
             textInput("lab_place", tr("Lugar", "Place"), "",
                       placeholder = "Invernadero UNTRM, mesa 2"),
             tags$small(tr("Los n\u00fameros del croquis son los mismos de las etiquetas de huito: cada etiqueta va en su posici\u00f3n.",
                           "The numbers in the sketch are the same as the huito labels: each label goes in its position.")))
      ),
      column(
        width = 9,
        card(tr(" Croquis", " Sketch"), "table-cells",
             div(class = "saywa-preview-bar",
                 downloadButton("dl_lab_pdf", "PDF A4", class = "btn-sm btn-outline-primary"),
                 downloadButton("dl_lab_png", "PNG A4", class = "btn-sm btn-outline-primary"),
                 downloadButton("dl_lab_xlsx", tr("Tabla de ubicaci\u00f3n", "Position table"),
                                class = "btn-sm btn-outline-primary")),
             div(class = "saywa-sheet-img", imageOutput("lab_plot", height = "auto")))
      )
    )
  ),

  # -------------------------------------------------------------------------
  # Panel lamina
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("L\u00e1mina", "Map sheet"),
    value = "Lamina",
    icon = icon("map"),
    fluidRow(
      column(
        width = 3,
        card(tr(" Textos", " Texts"), "pen",
             textInput("title", tr("T\u00edtulo", "Title"), "Mapa de ubicaci\u00f3n del \u00e1rea de estudio"),
             textAreaInput("project", tr("Proyecto", "Project"), "", rows = 2),
             textInput("institution", tr("Instituci\u00f3n", "Institution"), ""),
             textInput("author", tr("Tesista / autor", "Author"), ""),
             textInput("advisor", tr("Asesor", "Advisor"), ""),
             # names shown on the sheet; empty = INEI name. The boundaries and
             # the highlighted units do not change
             tags$strong(tr("Nombres en la l\u00e1mina", "Names on the sheet")),
             tags$small(class = "d-block text-muted mb-1",
                        tr("Vac\u00edo = nombre del INEI. Solo cambia el texto, no los l\u00edmites.",
                           "Empty = INEI name. Only the text changes, not the boundaries.")),
             textInput("distrito", tr("Distrito", "District"), "",
                       placeholder = "vac\u00edo = nombre del INEI"),
             textInput("provincia", tr("Provincia", "Province"), "",
                       placeholder = "vac\u00edo = nombre del INEI"),
             textInput("departamento", tr("Departamento", "Department"), "",
                       placeholder = "vac\u00edo = nombre del INEI"),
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
             )),
        card(tr(" C\u00f3digo QR", " QR code"), "qrcode",
             radioButtons("qr_mode", NULL,
                          choiceNames = list(tr("Ubicaci\u00f3n (Google Maps)", "Location (Google Maps)"),
                                             tr("Enlace propio", "Custom link"),
                                             tr("Sin QR", "No QR")),
                          choiceValues = c("maps", "url", "none")),
             conditionalPanel("input.qr_mode == 'url'",
                              textInput("qr_url", NULL, placeholder = "https://")))
      ),
      column(
        width = 3,
        card(tr(" Mapa", " Map"), "layer-group",
             radioButtons("fondo", tr("Fondo", "Basemap"),
                          choiceNames = list(tr("Topogr\u00e1fico", "Topographic"),
                                             tr("Relieve", "Relief"),
                                             tr("Sat\u00e9lite", "Satellite"),
                                             tr("Altitud (colores + sombreado)", "Altitude (colours + shading)"),
                                             tr("NDVI: vigor (Sentinel-2)", "NDVI: vigour (Sentinel-2)"),
                                             tr("NDRE: clorofila (Sentinel-2)", "NDRE: chlorophyll (Sentinel-2)"),
                                             tr("NDMI: humedad de la vegetaci\u00f3n", "NDMI: vegetation moisture"),
                                             tr("NDWI: agua y encharcamiento", "NDWI: water"),
                                             tr("VHI: sequ\u00eda (NOAA, 4 km)", "VHI: drought (NOAA, 4 km)"),
                                             tr("Ninguno", "None")),
                          choiceValues = c("topografico", "relieve", "satelital", "altitud", "ndvi",
                                           "ndre", "ndmi", "ndwi", "vhi", "ninguno")),
             checkboxInput("detalle", tr("L\u00edmites completos del INEI", "Full INEI boundaries"), TRUE),
             checkboxInput("capas", tr("R\u00edos y v\u00edas (OpenStreetMap)", "Rivers and roads (OpenStreetMap)"), TRUE),
             textInput("font", tr("Fuente", "Font"), "Arial")),
        card(tr(" Colores", " Colours"), "palette",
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
             uiOutput("palette_ui"))
      ),
      column(
        width = 6,
        card(tr(" Vista previa", " Preview"), "eye",
             fluidRow(
               column(7, radioButtons("sheet_type", NULL, inline = TRUE,
                                      choiceNames = list(tr("Ubicaci\u00f3n", "Location"),
                                                         tr("\u00cdndice del campo", "Field index")),
                                      choiceValues = c("ubicacion", "ndvi"))),
               # with bslib >= 0.7 the button shows "Generando..." and stays
               # disabled while the sheet is built in the background
               column(5, div(if(utils::packageVersion("bslib") >= "0.7.0") {
                               bslib::input_task_button("make", tr("Generar l\u00e1mina", "Build map sheet"),
                                                        icon = icon("rotate"),
                                                        label_busy = tr("Generando...", "Building..."),
                                                        class = "btn btn-primary saywa-cta")
                             } else {
                               actionButton("make", tr("Generar l\u00e1mina", "Build map sheet"),
                                            icon = icon("rotate"), class = "btn btn-primary saywa-cta")
                             },
                             align = "right"))),
             conditionalPanel("input.sheet_type == 'ndvi'",
               selectInput("indice", tr("\u00cdndice", "Index"),
                           choices = c("NDVI \u2013 vigor de la vegetaci\u00f3n" = "ndvi",
                                       "NDRE \u2013 clorofila y nitr\u00f3geno" = "ndre",
                                       "NDMI \u2013 humedad de la vegetaci\u00f3n" = "ndmi",
                                       "NDWI \u2013 agua y encharcamiento" = "ndwi")),
               fluidRow(
                 column(6, numericInput("ndvi_radio", tr("Metros alrededor del ensayo", "Meters around the trial"),
                                        500, min = 200, max = 5000, step = 100)),
                 column(6, numericInput("ndvi_nubes", tr("Nubes m\u00e1ximas (%)", "Max. clouds (%)"),
                                        10, min = 1, max = 100, step = 5))),
               tags$small(tr("Sentinel-2 (ESA), 10-20 m, la escena m\u00e1s reciente con pocas nubes.",
                             "Sentinel-2 (ESA), 10-20 m, the latest scene with few clouds."))),
             tags$small(tr("La primera vez descarga l\u00edmites, fondo y capas (1-2 min); mientras tanto puedes seguir usando la app. Si tarda m\u00e1s de 3 min se cancela: prueba con fondo 'Ninguno'.",
                           "The first time it downloads boundaries, basemap and layers (1-2 min); you can keep using the app meanwhile. After 3 min it is cancelled: try basemap 'None'.")),
             div(class = "saywa-sheet-img", imageOutput("sheet_plot", height = "auto")))
      )
    )
  ),

  # -------------------------------------------------------------------------
  # Panel descarga
  # -------------------------------------------------------------------------

  tabPanel(
    title = tr("Descarga", "Download"),
    value = "Descarga",
    icon = icon("download"),
    fluidRow(
      column(4, card(tr(" Para el campo", " For the field"), "mobile-screen-button",
                     downloadButton("dl_kml", "KML (Google Earth)", class = "saywa-btn btn-outline-primary"),
                     downloadButton("dl_gpx", "GPX (GPS)", class = "saywa-btn btn-outline-primary"),
                     downloadButton("dl_stake", tr("Tabla de replanteo (Excel)", "Stake-out table (Excel)"),
                                    class = "saywa-btn btn-outline-primary"))),
      column(4, card(tr(" Para SIG", " For GIS"), "globe",
                     downloadButton("dl_shp", "Shapefile (QGIS / ArcGIS)", class = "saywa-btn btn-outline-primary"),
                     downloadButton("dl_geojson", "GeoJSON (web)", class = "saywa-btn btn-outline-primary"))),
      column(4, card(tr(" L\u00e1mina", " Map sheet"), "file-image",
                     radioButtons("paper", tr("Tama\u00f1o", "Paper size"), inline = TRUE,
                                  choiceNames = list(tr("A3 (original)", "A3 (original)"),
                                                     tr("A4 (reducida)", "A4 (reduced)")),
                                  choiceValues = c("A3", "A4")),
                     downloadButton("dl_png", "PNG (300 dpi)", class = "saywa-btn btn-outline-primary"),
                     downloadButton("dl_pdf", "PDF", class = "saywa-btn btn-outline-primary"),
                     tags$hr(),
                     tags$strong(tr("Para editar la l\u00e1mina", "To edit the map sheet")),
                     downloadButton("dl_svg", tr("SVG editable A3 (Inkscape, Illustrator, PowerPoint)",
                                                 "Editable SVG A3 (Inkscape, Illustrator, PowerPoint)"),
                                    class = "saywa-btn btn-outline-primary"),
                     downloadButton("dl_gpkg", tr("Capas de la l\u00e1mina (QGIS / ArcGIS, .gpkg)",
                                                  "Sheet layers (QGIS / ArcGIS, .gpkg)"),
                                    class = "saywa-btn btn-outline-primary"),
                     tags$small(tr("En el SVG los textos siguen siendo texto: mueve recuadros, cambia t\u00edtulos o agrega logos. El PDF A3 tambi\u00e9n es vectorial.",
                                   "In the SVG the texts stay as text: move boxes, change titles or add logos. The A3 PDF is vector too."))))
    ),
    fluidRow(
      column(12, card(tr(" Tabla de replanteo", " Stake-out table"), "table-list",
                      DT::DTOutput("stake_table")))
    )
  ),

  # -------------------------------------------------------------------------
  # Navbar: idioma y enlaces (como tarpuy y yupana)
  # -------------------------------------------------------------------------

  bslib::nav_spacer(),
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
