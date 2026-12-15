# saywa <img src="man/figures/logo.png" align="right" height="139" alt="saywa logo" />

**Del diseño experimental al terreno.** Saywa georreferencia el libro de campo de
[tarpuy](https://inkaverse.shinyapps.io/tarpuy/): cada parcela del diseño se convierte
en un polígono real que se puede replantear con wincha, cargar al GPS, abrir en
Google Earth, citar en la tesis y analizar luego con
[yupana](https://inkaverse.shinyapps.io/yupana/). Complementa el ecosistema
[inkaverse](https://inkaverse.com/).

Las *saywas* eran mojones de piedra que marcaban rutas y límites en el Qhapaq Ñan;
Guaman Poma las dibujó hacia 1615. Saywa marca en el terreno lo que se diseñó en el papel.

## Instalación

```r
# install.packages("remotes")
remotes::install_github("bryanchavez03/saywa")
```
## Video tutorial

[![Cómo usar SAYWA](https://img.youtube.com/vi/R97DpbMaAgc/hqdefault.jpg)](https://youtu.be/R97DpbMaAgc)

Paso a paso: instalar, ubicar el campo, lámina, clima, suelo, riego, diseño experimental y ANOVA.

## App

```r
saywa::saywa()
```

1. **Inicio**: pega el link del Google Sheet de tarpuy (hoja `fb`) o sube un Excel.
2. **Terreno**: busca el lugar o pega las coordenadas de la esquina de la parcela 1;
   ajusta ancho, largo, calle y ángulo. Mapa 2D satelital y **vista 3D** con relieve
   (parcelas pintadas en el suelo o levantadas según una variable del libro de campo).
3. **Laboratorio**: croquis de macetas, placas Petri o bandejas, con los mismos
   números de las etiquetas de huito.
4. **Lámina**: mapa de ubicación A3 (Perú, departamento, provincia, distrito con ríos
   y vías, croquis, cajetín y QR).
4b. **Lámina como en ArcGIS**: mapa del Perú con departamentos, países vecinos y océano;
   departamento y provincia con sus límites y nombres; fondo de **altitud** (colores +
   sombreado); **foto del ensayo** pegada en el mapa; nombres editables.
4c. **Índices reales**: NDVI (vigor), NDRE (clorofila), NDMI (humedad de la vegetación),
   NDWI (agua) de Sentinel-2 y VHI (sequía, NOAA). Ver `saywa_indices()`.
5. **Descarga**: KML, GPX, Shapefile, GeoJSON, tabla de replanteo (Excel) y lámina
   PNG/PDF en A3 o A4. Para editar la lámina: **SVG editable** (Inkscape, Illustrator,
   PowerPoint) y **capas en GeoPackage** para terminarla en QGIS o ArcGIS.

## Desde R

```r
library(saywa)

plots  <- saywa_plots(fieldbook_demo, ancho = 3, largo = 4, calle = 1)
georef <- saywa_georef(plots, lon = -77.8712, lat = -6.2318, angulo = 20)

saywa_export(georef, "ensayo", format = "kml")   # Google Earth
saywa_stakeout(georef)                          # tabla de replanteo
mapa <- saywa_map(georef, author = "Nombre", institution = "UNTRM")
saywa_save(mapa, "lamina.pdf", paper = "A3")
saywa_save(mapa, "lamina.svg")                  # editable: Inkscape, Illustrator
saywa_layers(mapa, "lamina_capas.gpkg")         # todas las capas para QGIS
attr(mapa, "saywa_panels")$principal            # cada panel es un ggplot editable

saywa_site(georef)                              # altitud y clima (NASA POWER)
```

### Dron y LiDAR (en prueba)

Con una nube de puntos `.laz` o los modelos `dsm.tif` y `dtm.tif` de WebODM:

```r
dron <- saywa_dron(georef, nube = "odm_georeferenced_model.laz")
saywa_dron_metrics(dron)   # altura y cobertura por parcela, unible al fieldbook
saywa_dron_plot(dron)      # figura de altura del dosel
saywa_dron_3d(dron)        # nube de puntos 3D interactiva (lidR)
```

Requiere `install.packages(c("lidR", "RCSF"))`.

## Fuentes

Límites: INEI (geoperu). Ríos y vías: © OpenStreetMap. Imagen satelital y fondos:
Esri. Relieve: AWS Terrain Tiles. Clima: NASA POWER. La imagen satelital puede tener
varios años: cítala con su fuente. El GPS del celular tiene 3 a 5 m de error; úsalo
solo para la esquina de origen y replantea el resto con la tabla y wincha.

## Autor

Bryan Chávez Velaisosa — Ingeniería Agronómica, UNTRM (Chachapoyas, Perú).
Problemas o ideas: [GitHub issues](https://github.com/bryanchavez03/saywa/issues).

Licencia GPL (>= 3).
