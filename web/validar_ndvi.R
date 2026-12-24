# Compara el NDVI de SAYWA con un calculo aparte, en 10 terrenos, y prepara los archivos
# para revisarlos tambien en QGIS. No cambia nada de SAYWA.
#
# SAYWA lee Sentinel-2 L2A del catalogo Earth Search. Aqui el NDVI se calcula sin usar
# ninguna funcion de calculo de SAYWA, con la copia de Microsoft Planetary Computer.
#
# 1. Cambia los puntos por terrenos tuyos si quieres (lat, lon del centro). Los de abajo son
#    zonas agricolas aproximadas: cada una es un cuadrado de 200 x 200 m (4 ha).
# 2. Ejecuta todo (Source). Con internet normal, varios minutos.
# 3. Mandame la carpeta "validacion_ndvi" del Escritorio, o la tabla y el grafico.
puntos <- read.table(header = TRUE, stringsAsFactors = FALSE, text = "
id lugar          lat      lon
1  Santa_Carmen  -9.3521  -75.9735
2  Lambayeque    -6.5500  -79.8500
3  Viru          -8.4200  -78.7800
4  Canete       -13.0500  -76.4000
5  Ica          -14.0700  -75.7600
6  Majes        -16.3600  -72.1900
7  Camana       -16.6000  -72.7200
8  Mantaro      -11.9300  -75.3300
9  Satipo       -11.2600  -74.6300
10 Chachapoyas   -6.2318  -77.8712")
tolerancia <- 0.02

carpeta <- path.expand("~/Desktop/validacion_ndvi")

pc_token <- function() jsonlite::fromJSON("https://planetarycomputer.microsoft.com/api/sas/v1/token/sentinel-2-l2a")$token
pc_buscar <- function(bbox, fecha) {
  h <- curl::new_handle(timeout = 40)
  curl::handle_setheaders(h, "Content-Type" = "application/json")
  curl::handle_setopt(h, copypostfields = as.character(jsonlite::toJSON(list(collections = I("sentinel-2-l2a"), bbox = bbox, limit = 20,
    datetime = paste0(fecha, "T00:00:00Z/", fecha, "T23:59:59Z")), auto_unbox = TRUE)))
  r <- curl::curl_fetch_memory("https://planetarycomputer.microsoft.com/api/stac/v1/search", handle = h)
  if(r$status_code != 200) stop("Planetary Computer respondio ", r$status_code)
  jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE)$features
}
pc_ruta <- function(href, token) paste0("/vsicurl/", href, "?", token)

# NDVI medio del terreno con los pixeles de 10 m, cada uno pesado por la parte que cae adentro
aparte <- function(pol, fecha, token, prefijo) {
  for(i in pc_buscar(as.numeric(sf::st_bbox(sf::st_transform(pol, 4326))), fecha)) {
    x <- tryCatch({
      r <- terra::rast(c(pc_ruta(i$assets$B04$href, token), pc_ruta(i$assets$B08$href, token)))
      p <- terra::vect(sf::st_transform(pol, terra::crs(r)))
      r <- terra::crop(r, terra::ext(p) + 40)
      # desde la version 04.00 la ESA suma 1000 a cada valor
      b <- suppressWarnings(as.numeric(i$properties[["s2:processing_baseline"]])); resta <- if(length(b) && is.finite(b) && b >= 4) 1000 else 0
      v <- terra::extract(r, p, exact = TRUE, ID = FALSE); names(v) <- c("rojo", "nir", "peso")
      v <- v[v$rojo > 0 & v$nir > 0 & is.finite(v$rojo + v$nir), ]
      if(sum(v$peso) < 0.95 * terra::expanse(p) / 100) stop("no cubre el terreno")
      rojo <- pmax(v$rojo - resta, 1); nir <- pmax(v$nir - resta, 1)
      terra::writeRaster(r[[1]], paste0(prefijo, "_B04.tif"), overwrite = TRUE); terra::writeRaster(r[[2]], paste0(prefijo, "_B08.tif"), overwrite = TRUE)
      list(ndvi = sum((nir - rojo) / (nir + rojo) * v$peso) / sum(v$peso), resta = resta, escena = i$id)
    }, error = function(e) NULL)
    if(!is.null(x)) return(x)
  }
  stop("esa fecha no esta en la otra fuente")
}

validar <- function() {
  for(p in c("saywa", "terra", "sf", "curl", "jsonlite")) if(!requireNamespace(p, quietly = TRUE)) stop("Falta el paquete ", p)
  dir.create(carpeta, showWarnings = FALSE)
  v0 <- Sys.getenv("GDAL_DISABLE_READDIR_ON_OPEN"); Sys.setenv(GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR"); on.exit(Sys.setenv(GDAL_DISABLE_READDIR_ON_OPEN = v0))
  token <- pc_token(); filas <- list(); pols <- list()
  for(k in seq_len(nrow(puntos))) {
    q <- puntos[k, ]; message(sprintf("%d de %d: %s", k, nrow(puntos), q$lugar))
    epsg <- (if(q$lat < 0) 32700 else 32600) + floor((q$lon + 180) / 6) + 1
    c0 <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(q$lon, q$lat)), crs = 4326), epsg))
    pol <- sf::st_as_sfc(sf::st_bbox(c(xmin = c0[1] - 100, xmax = c0[1] + 100, ymin = c0[2] - 100, ymax = c0[2] + 100), crs = sf::st_crs(epsg)))
    pols[[k]] <- sf::st_transform(sf::st_sf(id = q$id, lugar = q$lugar, geometry = pol), 4326)
    filas[[k]] <- tryCatch({
      s <- saywa:::saywa_ndvi_fechas(pol, n = 1)[[1]]
      o <- aparte(pol, s$fecha, token, file.path(carpeta, sprintf("T%02d", q$id)))
      data.frame(id = q$id, lugar = q$lugar, fecha = s$fecha, saywa = s$media, aparte = round(o$ndvi, 3), diferencia = round(s$media - o$ndvi, 3),
                 cumple = abs(s$media - o$ndvi) <= tolerancia, restar_en_qgis = o$resta, nota = "")
    }, error = function(e) data.frame(id = q$id, lugar = q$lugar, fecha = NA, saywa = NA, aparte = NA, diferencia = NA, cumple = NA, restar_en_qgis = NA, nota = conditionMessage(e)))
  }
  t <- do.call(rbind, filas)
  utils::write.csv(t, file.path(carpeta, "resultado.csv"), row.names = FALSE)
  sf::st_write(do.call(rbind, pols), file.path(carpeta, "terrenos.gpkg"), delete_dsn = TRUE, quiet = TRUE)
  ok <- t[!is.na(t$diferencia), ]
  if(nrow(ok) > 1) {
    grDevices::png(file.path(carpeta, "grafico.png"), 1200, 1200, res = 180)
    plot(ok$aparte, ok$saywa, xlim = c(0, 1), ylim = c(0, 1), pch = 19, col = "#325d88", cex = 1.4, xlab = "NDVI calculado aparte (Planetary Computer)", ylab = "NDVI de SAYWA", asp = 1)
    abline(0, 1, col = "#c0392b"); text(ok$aparte, ok$saywa, ok$id, pos = 4, cex = 0.8); grDevices::dev.off()
  }
  writeLines(c("Comprobar un terreno en QGIS (basta con 2 o 3):",
    "1. Arrastra a QGIS terrenos.gpkg y los archivos T01_B04.tif y T01_B08.tif.",
    "2. Mira en resultado.csv la columna restar_en_qgis (0 o 1000) y llamala R.",
    "3. Raster > Calculadora raster: (\"T01_B08@1\" - \"T01_B04@1\") / (\"T01_B08@1\" + \"T01_B04@1\" - 2 * R)",
    "4. Caja de herramientas > Estadisticas de zona, con terrenos.gpkg y la media.",
    "5. Compara con la columna saywa. Una diferencia de hasta 0.02 es normal: SAYWA corta el borde a 1 m y QGIS usa pixeles enteros."), file.path(carpeta, "LEEME_QGIS.txt"))
  print(t[, c("id", "lugar", "fecha", "saywa", "aparte", "diferencia", "cumple")], row.names = FALSE)
  if(any(nzchar(t$nota))) print(t[nzchar(t$nota), c("lugar", "nota")], row.names = FALSE)
  cat(sprintf("\nTerrenos comparados: %d de %d. Error medio (RMSE): %.3f. Diferencia mayor: %.3f. Dentro de %.2f: %d.\nCarpeta: %s\n",
              nrow(ok), nrow(t), sqrt(mean(ok$diferencia^2)), max(abs(ok$diferencia), 0), tolerancia, sum(ok$cumple), carpeta))
  invisible(t)
}
if(!isTRUE(getOption("validar.solo_cargar"))) validar()
