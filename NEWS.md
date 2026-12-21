# saywa 0.3.0 (en desarrollo)

* Clima, Suelo y Riego quedan juntos en el menú "Sitio".
* Dron: se quitó la tarjeta que anunciaba la nube de puntos.
* Web: tiempo máximo de la lámina de 6 minutos (antes quedaba en 3) e
  instalación de `ggrepel` y `lwgeom`.
* NDVI del mapa 3D: la imagen de Sentinel-2 la busca R (como en la lámina
  NDVI), no el navegador; así la leyenda muestra su fecha y sus nubes.
* Corregido: faltaba documentar `pob_cat`, `pob_valores` y `pob_etiquetar` de
  `saywa_carto()` (R CMD check daba WARNING y fallaba en GitHub).
* Corregido: el área del terreno dibujado salía ~0,5 % mayor (se medía sobre
  una esfera); ahora se mide sobre el elipsoide WGS 84, como ArcGIS (con `lwgeom`).
* Corregido: el NDVI del mapa 3D cambiaba de color con el zoom y salía en
  cuadros de distintas fechas. Ahora usa una sola imagen de Sentinel-2 para
  toda la vista, con su fecha y su % de nubes en la leyenda; se quitó el NDVI
  de MODIS.
* Lámina: la imagen satelital de una parcela o un terreno (< 3 km) se pide con
  el doble de detalle y a zoom 18-19 donde Esri lo tiene (antes, tope 17).
* La barra de pestañas ya no se parte en dos filas en laptops y Mac
  (1024-1500 px).
* Cartografía: se elige el campo con el nombre de las divisiones y de los
  poblados, el tipo de vía y qué poblados mostrar (por ejemplo, solo
  capitales); en la web, tope de 100 MB por .zip.
* Nueva pestaña Cartografía: sube tus capas en un .zip (shapefile o
  geodatabase .gdb de ArcGIS), asigna cuál es el límite, las divisiones, el
  agua, los ríos, las vías y los poblados, escribe el cajetín y descarga el
  mapa en PNG o PDF. Funciones `saywa_carto()` y `saywa_carto_capas()`. Lee
  las curvas de ArcGIS con `terra` y recorta cada capa al límite (evita los
  vértices corruptos que inundaban el mapa).
* Nueva pestaña Dron: altura del dosel por parcela a partir del DSM y el DTM
  (GeoTIFF de WebODM, Pix4D o Agisoft); usa las funciones `saywa_dron()`,
  `saywa_dron_metrics()` y `saywa_dron_plot()`, muestra el gráfico y la tabla,
  y une la altura al libro de campo para el ANOVA.
* Nuevos fondos de la lámina: índices EVI, SAVI y GNDVI (Sentinel-2) y las
  imágenes en color falso "Agricultura" (B11, B8, B2) e "Infrarrojo color"
  (B8, B4, B3); los dos colores falsos también en el mapa 3D de Terreno.
* Corregido: el fondo "relieve" pedía un zoom que Esri no tiene y salía "Map
  data not yet available".
* Anthony Muñoz Vilca, coautor (desarrollo técnico).

* Guardar y abrir proyectos (archivo `.saywa` en la computadora de cada usuario):
  `saywa_proyecto_guardar()` y `saywa_proyecto_leer()`, y botones en la barra de la app.
* Corregido: la app se cerraba al subir un fieldbook (columnas de color y etiqueta).

## Lámina de ubicación

* Armador de láminas: plantillas `"clasica"`, `"columna"`, `"circulos"` (lupas
  circulares unidas al mapa con líneas punteadas y la foto en un círculo) y
  `"solo_mapa"`; paneles que se prenden y apagan (`paneles`), lupas propias
  (`lupas`) y paneles movibles (`marcos`).
* Mapas de ubicación estilo atlas (`insets_estilo`) y flechas curvas.

* Funciona en cualquier país: en el Perú usa los límites del INEI y fuera del
  Perú descarga los límites administrativos reales del país (geoBoundaries,
  CC BY 4.0) con `saywa_limites()`. Los títulos usan el nombre de cada nivel
  (Comunidad, Provincia, Municipio, Estado...).
* Mapa de ubicación del país con países vecinos de todo el mundo (Natural
  Earth); las islas lejanas no achican el mapa.
* Fondo `"pendiente"`: pendiente en % en 8 clases (`saywa_pendiente_clases()`).
* Índices con clases de bordes suaves, como en ArcGIS (`suave = TRUE`).
* El croquis del ensayo solo aparece cuando hay diseño experimental.
* Barra de avance mientras se arma la lámina.

## Clima y riego

* `saywa_thornthwaite()` y `saywa_thornthwaite_plot()`: clasificación climática
  de Thornthwaite (1948) con balance hídrico de Thornthwaite y Mather (1955),
  con las normales de NASA POWER del sitio.
* Humedad relativa, radiación solar, viento y presión diarios de la campaña
  (`saywa_clima_extra_plot()`).
* Riego hasta la cosecha: después del pronóstico usa el promedio de los
  últimos 10 años de ERA5 (`saywa_clima_normal()`), marcado aparte.

## Suelo

* Nueva pestaña Suelo: `saywa_suelo()` lee SoilGrids 2.0 (ISRIC, 250 m) en el
  punto del ensayo por el servicio WCS de ISRIC (su API REST está pausada);
  `saywa_analisis()` interpreta el análisis de laboratorio solo con tablas
  publicadas (USDA: textura, pH y salinidad); `saywa_agua_suelo()` calcula
  capacidad de campo y punto de marchitez con Saxton y Rawls (2006). El botón
  "Usar en Riego" pasa esos valores a la pestaña Riego.
* El análisis de laboratorio tiene los campos de los informes peruanos (C
  orgánico, N, P, K2O, cationes cambiables, CIC y CICe) y calcula CICe, % de
  bases, % de acidez, % de saturación de aluminio y relaciones catiónicas. Con
  `tabla = "labisag"` interpreta con la tabla del laboratorio LABISAG - UNTRM
  (`saywa_tabla_labisag()`); reproduce las clases de su informe LAB25-AS-1736.
* `saywa_analisis_lote()` y `saywa_plantilla_suelo()`: varias muestras desde
  Excel, con valor y clase por zona.
* `saywa_terreno()`: el terreno desde esquinas pegadas ("lat, lon") o desde un
  archivo KML, GPX, GeoJSON, GeoPackage o Shapefile.

## App

* Terreno: herramienta Medir y selector de imágenes de otras fechas (Esri
  Wayback) para comparar con la actual.
* Lámina: `voltear` para poner los mapas de ubicación a la izquierda o abajo;
  en países con dos niveles no se repite el mapa del segundo nivel.

* Terreno: botón "Dibujar terreno" para dibujar el campo sobre la imagen
  satelital (área, perímetro y vértices); sin fieldbook, el dibujo es el área
  de estudio de todas las pestañas y de la lámina.

* Pestañas: Inicio, Terreno, Mapa terreno, Clima, Riego y Diseño experimental.
* Buscador de lugares del Perú y del mundo; un solo campo de coordenadas; el
  mapa 3D salta al lugar elegido; modo liviano para computadoras lentas.
* Nueva pestaña Riego (FAO-56): Kc del cultivo, balance hídrico diario y
  calendario de riego.

## Quitado

* Se retiró la pestaña Laboratorio y las funciones `saywa_lab()` y
  `saywa_lab_plot()` (croquis de macetas, placas y bandejas sin GPS), que ya
  no se usaban.

# saywa 0.2.2

## Lámina de ubicación (estilo ArcGIS)

* Mapa del Perú con departamentos, países vecinos y océano; departamento y
  provincia con sus límites y nombres.
* Fondo `"altitud"`: elevación con colores y sombreado dentro del distrito.
* Foto del ensayo pegada en el mapa principal (`foto`, `foto_pos`).
* Nombres de distrito, provincia y departamento editables.
* Descarga editable: SVG (Inkscape, Illustrator) y capas en GeoPackage
  (`saywa_layers()`); cada panel queda como `ggplot` en `attr(mapa, "saywa_panels")`.

## Índices satelitales

* `saywa_indices()`: NDVI, NDRE, NDMI y NDWI de Sentinel-2 y VHI de NOAA.
* `saywa_ndvi()` acepta `indice`; la lámina muestra los píxeles clasificados.

## Clima

* Climograma de Walter-Lieth y clasificación de Köppen (`saywa_koppen()`).
* Figura de clima de la campaña en cuatro paneles para tesis, con balance
  hídrico (lluvia frente a ET0) y días después de la siembra.

## App

* La lámina se genera en segundo plano (`mirai`): la app no se congela.
* La vista 3D ya no se traba al cambiar de lugar; botón "Foto" de la vista 3D.
