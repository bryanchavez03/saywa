library(sf)
library(ggplot2)

sf_use_s2(FALSE)

fuente <- "Arial"
utm    <- 32718                     # UTM 18 Sur

# 1. distrito con limites completos

amazonas <- geoperu::get_geo_peru("AMAZONAS", level = "dep", simplified = FALSE)

distrito <- amazonas[amazonas$provincia == "CHACHAPOYAS" &
                       amazonas$distrito  == "CHACHAPOYAS", ]

cat("vertices del limite:", nrow(st_coordinates(distrito)), "\n")

bb <- st_bbox(distrito)

# 2. OpenStreetMap (con cache y servidor alterno)

servidores <- c("https://overpass.kumi.systems/api/interpreter",
                "https://overpass-api.de/api/interpreter")

osm <- function(key, value, tipo) {
  for (url in servidores) {
    osmdata::set_overpass_url(url)
    res <- tryCatch({
      q <- osmdata::opq(bbox = bb, timeout = 90)
      q <- osmdata::add_osm_feature(q, key = key, value = value)
      osmdata::osmdata_sf(q)[[tipo]]
    }, error = function(e) NULL)
    if (!is.null(res)) return(res)
    message("servidor sin respuesta: ", url)
  }
  NULL
}

if (file.exists("osm_cache.rds")) {
  cache <- readRDS("osm_cache.rds")
} else {
  cache <- list(
    rios     = osm("waterway", c("river", "stream"), "osm_lines"),
    vias     = osm("highway",  c("trunk", "primary", "secondary",
                                 "tertiary", "unclassified"), "osm_lines"),
    poblados = osm("place",    c("city", "town", "village"), "osm_points")
  )
  saveRDS(cache, "osm_cache.rds")
}

recortar <- function(x, cols) {
  if (is.null(x) || nrow(x) == 0) return(NULL)
  x <- x[, intersect(cols, names(x))]
   suppressWarnings(st_intersection(st_make_valid(x), st_geometry(distrito)))
}

rios     <- recortar(cache$rios, c("name", "waterway"))
vias     <- recortar(cache$vias, c("name", "highway"))
poblados <- recortar(cache$poblados, c("name"))
if (!is.null(poblados)) poblados <- poblados[!is.na(poblados$name), ]

cat("rios:", NROW(rios), " vias:", NROW(vias), " poblados:", NROW(poblados), "\n")

# jerarquia de vias
if (!is.null(vias)) {
  vias$clase <- ifelse(vias$highway %in% c("trunk", "primary"), "nacional",
                       ifelse(vias$highway == "secondary", "departamental", "vecinal"))
}

# 3. mascara fuera del distrito

marco   <- st_as_sfc(st_bbox(st_buffer(st_transform(distrito, utm), 1500)))
mascara <- st_difference(marco, st_transform(st_geometry(distrito), utm))

d_utm <- st_bbox(st_buffer(st_transform(distrito, utm), 800))

# 4. fondos de Esri

fondos <- list(
  topografico = "https://server.arcgisonline.com/ArcGIS/rest/services/World_Topo_Map/MapServer/tile/${z}/${y}/${x}.jpeg",
  relieve     = "https://server.arcgisonline.com/ArcGIS/rest/services/World_Shaded_Relief/MapServer/tile/${z}/${y}/${x}.jpeg"
)

capa <- function(data, ...) if (!is.null(data) && nrow(data) > 0) geom_sf(data = data, ...)

clase <- function(x) if (is.null(vias)) NULL else vias[vias$clase == x, ]

for (nombre in names(fondos)) {

  p <- ggplot() +
    ggspatial::annotation_map_tile(type = fondos[[nombre]], zoomin = 0,
                                   progress = "none") +
    geom_sf(data = mascara, fill = "white", alpha = 0.55, color = NA) +

    # rios
    capa(rios, color = "#3B8BD0", linewidth = 0.45) +

    # vias: borde oscuro + relleno de color, por jerarquia
    capa(clase("vecinal"), color = "grey35",
         linewidth = 0.35, linetype = "22") +
    capa(clase("departamental"), color = "grey25", linewidth = 1.3) +
    capa(clase("departamental"), color = "#F2C14E", linewidth = 0.8) +
    capa(clase("nacional"), color = "grey20", linewidth = 1.7) +
    capa(clase("nacional"), color = "#E4572E", linewidth = 1.1) +

    # limite distrital
    geom_sf(data = distrito, fill = NA, color = "white", linewidth = 2.2) +
    geom_sf(data = distrito, fill = NA, color = "grey10", linewidth = 0.8,
            linetype = "4212") +

    # poblados con halo blanco
    capa(poblados, shape = 21, fill = "white", color = "grey10", size = 2,
         stroke = 0.8) +
    {
      if (!is.null(poblados) && nrow(poblados) > 0)
        ggrepel::geom_text_repel(
          data = poblados, aes(label = name, geometry = geometry),
          stat = "sf_coordinates", family = fuente, fontface = "bold",
          size = 3, bg.color = "white", bg.r = 0.15, seed = 1,
          min.segment.length = Inf
        )
    } +

    ggspatial::annotation_scale(
      location = "bl", style = "bar", text_family = fuente,
      bar_cols = c("grey10", "white"), line_width = 0.6, height = unit(0.18, "cm")
    ) +
    ggspatial::annotation_north_arrow(
      location = "tr", height = unit(1.4, "cm"), width = unit(1, "cm"),
      style = ggspatial::north_arrow_orienteering(text_family = fuente)
    ) +

    coord_sf(crs = utm, datum = st_crs(utm),
             xlim = d_utm[c("xmin", "xmax")],
             ylim = d_utm[c("ymin", "ymax")], expand = FALSE) +
    scale_x_continuous(labels = function(x) format(x, big.mark = " ", scientific = FALSE)) +
    scale_y_continuous(labels = function(x) format(x, big.mark = " ", scientific = FALSE)) +

    labs(title = "DISTRITO DE CHACHAPOYAS",
         subtitle = paste("Fondo", nombre, "- Proyeccion UTM Zona 18 Sur, WGS 84"),
         caption = "Fuente: Esri, INEI, OpenStreetMap",
         x = NULL, y = NULL) +

    theme_bw(base_family = fuente, base_size = 9) +
    theme(
      plot.title    = element_text(face = "bold", size = 12),
      plot.subtitle = element_text(size = 8, color = "grey30"),
      plot.caption  = element_text(size = 7, color = "grey30"),
      panel.grid    = element_line(color = "grey50", linewidth = 0.15),
      panel.border  = element_rect(color = "black", linewidth = 0.8),
      panel.ontop   = TRUE,
      panel.background = element_blank(),
      axis.text     = element_text(size = 6.5, color = "black"),
      axis.text.y   = element_text(angle = 90, hjust = 0.5),
      axis.ticks.length = unit(-0.12, "cm")
    )

  archivo <- paste0("prueba_v2_", nombre, ".png")
  ggsave(archivo, p, width = 22, height = 16, units = "cm", dpi = 250)
  cat("listo:", archivo, "\n")
}
