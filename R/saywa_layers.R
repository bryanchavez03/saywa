#' Capas de la lámina para editarla en QGIS o ArcGIS
#'
#' Guarda en un GeoPackage (`.gpkg`) todas las capas que usó [saywa_map()]:
#' Perú, departamento, provincia, distrito, ríos, vías, parcelas y el punto del
#' área de estudio. Un solo archivo que QGIS y ArcGIS Pro abren con todas sus
#' capas, para armar o retocar la lámina con sus propias herramientas.
#'
#' Sin `file`, devuelve la lista de capas (`sf`) para usarlas en R. Los paneles
#' de la lámina también se guardan por separado como `ggplot` en
#' `attr(mapa, "saywa_panels")` (principal, leyenda, peru, departamento,
#' provincia, croquis, cajetin), para cambiar uno y volver a armar la lámina.
#'
#' @param mapa Lámina devuelta por [saywa_map()].
#' @param file Ruta del `.gpkg`. `NULL` devuelve las capas.
#'
#' @return La ruta del archivo (invisible) o una lista de objetos `sf`.
#' @export
#'
#' @examples
#' \dontrun{
#' mapa <- saywa_map(georef)
#' saywa_layers(mapa, "lamina_capas.gpkg")   # abrir en QGIS
#'
#' # cambiar solo el panel principal
#' paneles <- attr(mapa, "saywa_panels")
#' paneles$principal + ggplot2::labs(title = "Distrito de Lonya Chico")
#' }
saywa_layers <- function(mapa, file = NULL) {

  layers <- attr(mapa, "saywa_layers")
  if(is.null(layers)) {
    stop("'mapa' debe ser una l\u00e1mina creada con saywa_map().", call. = FALSE)
  }
  if(is.null(file)) return(layers)

  if(file.exists(file)) unlink(file)
  for(name in names(layers)) {
    x <- layers[[name]]
    if(is.null(x) || nrow(x) == 0) next
    # one CRS for the whole file (WGS 84), so the layers overlap in any GIS
    x <- sf::st_transform(sf::st_sf(x), 4326)
    sf::st_write(x, file, layer = name, append = TRUE, quiet = TRUE)
  }
  invisible(file)
}
