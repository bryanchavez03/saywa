# saywa 0.8.3 (en desarrollo)

* Lámina de ubicación con NDVI, NDRE, NDMI y demás índices: las nubes se pintaban como si fueran suelo sin plantas. Ahora cada punto del distrito usa su fecha más reciente sin nubes, sombras ni neblina, con la imagen corregida de la ESA (nivel 2A). La leyenda dice entre qué fechas. Si el catálogo no responde, usa la escena de antes y lo avisa.
* Los valores del índice en el distrito salen más altos que antes: el nivel 1C los bajaba por la atmósfera.

# saywa 0.8.2 (en desarrollo)

* La app web se cerraba al armar la lámina de ubicación porque se acababa la memoria del servidor (1 GB). Las imágenes se guardan ahora como píxeles compactos y cada lámina suelta lo que ya no usa: con NDVI y mapas reales, la app baja de unos 1160 a 560 MB.
* En el servidor web los fondos llevan menos píxeles que en la computadora (`options(saywa.ligero = )`).

# saywa 0.8.1 (en desarrollo)

* La lámina de ubicación con los mapas en «Real» podía cerrar la sesión en la app web: bajaba unas 150 imágenes más, una por una. Ahora baja una imagen y un relieve por mapa (6 en total), con un límite de espera de unos 15 segundos; si Esri no responde, usa los colores del atlas.

# saywa 0.8.0 (en desarrollo)

Diseños que elige cada persona:

* Marco del mapa: simple, doble, cebra (bloques sobre la cuadrícula), antiguo o esquinas. En la lámina de ubicación, el plano, el NDVI y Cartografía: `saywa_style(marco = )`.
* Norte: flecha, rosa de los vientos o cruz con N, S, E y O, o círculo: `saywa_style(norte = )`.
* En la app, los mapas de la lámina de ubicación empiezan en satélite.
* Mapas del país, departamento y provincia: opción «Real», con satélite, relieve, límites, ríos y lagos: `insets_estilo = "satelite"`. El atlas también lleva ríos.

Errores encontrados al probar con datos malos a propósito, ya corregidos:

* Un error inesperado cerraba la app con todo el trabajo; ahora se avisa y sigue. Pasaba, por ejemplo, con un ancho de parcela absurdo.
* Si se cortaba internet al bajar los límites de un país, ese país no volvía a funcionar hasta cerrar el programa.
* Suelo: 0 % de arena, limo y arcilla daba error, y un dígito de más daba un suelo imposible que Riego aceptaba.
* Archivos dañados: el mensaje dice qué archivo es y qué hacer; foto y ortomosaico se revisan al elegirlos.
* Punto junto al mar que cae menos de 2 km fuera del límite: usa el distrito más cercano y lo avisa.
* Lámina de ubicación más rápida: de 5.8 a unos 3 segundos en el Perú (sin contar la descarga del fondo) y de 29 a 14 en Chile la primera vez.

# saywa 0.7.3 (en desarrollo)

Acabado de las láminas:

* Ningún número del marco se sale de la esquina ni choca con el título; mismo intervalo al Este y al Norte (cuadros, no rectángulos).
* La cuadrícula pasa por debajo de las medidas, los nombres y el norte: antes los tachaba.
* Lámina de ubicación: el mapa y los recuadros (país, departamento, provincia) llenan su espacio, alineados y con escalas redondas y exactas. La escala de los recuadros era aproximada.
* Los nombres de provincias y distritos ya no se enciman ni tapan el punto.

# saywa 0.7.2 (en desarrollo)

Revisión de exactitud contra cálculos hechos aparte:

* NDVI y los demás índices: en terrenos cerca del borde de una zona UTM (como Chachapoyas) la imagen podía quedar corrida hasta 7 m. Ahora usa primero la escena de la misma zona y, si no la hay, la reproyecta sin ese corrimiento.
* Si a la imagen del satélite le falta una parte del terreno, lo dice y las hectáreas son solo de la parte vista. Antes repartía entre las zonas el área que faltaba.
* Hectáreas del NDVI por fechas y de las zonas KML: sobre el elipsoide, iguales a las del plano (la diferencia llegaba a 0.2 %).
* Dron por parcela: avisa qué parcelas salen solo en parte en el vuelo.

# saywa 0.7.1 (en desarrollo)

* Plano con dron: si el vuelo no cubre todo el terreno, lo dice y las hectáreas son solo de la parte volada. Antes repartía entre las zonas el área que faltaba.
* Plano con dron: un archivo sin banda azul ya no se usa como foto de fondo (salía morado y negro), y fuera del vuelo se ve el satélite.

# saywa 0.7.0 (en desarrollo)

* NDVI y NDRE más nítidos, igual en el mapa, en 3D y en el plano: colores limpios, borde exacto del terreno y la textura de la foto debajo. La textura es solo del dibujo: no cambia ningún valor. También se puede ver suave o en las celdas del satélite, tal como se midieron.
* Plano con el índice del dron: más detalle y zonas pensadas para dron. El mapa de la pestaña Dron ya no pierde resolución en vuelos grandes.
* Cartografía: el límite ya no se puede pintar como agua o río (salía todo azul). "Usar los distritos de mi provincia" sale con un color y las hectáreas de cada distrito.
* Programa de Windows: trae menos archivos, para instalar más rápido.

# saywa 0.6.9 (en desarrollo)

* Internet lento: si alguna fecha de NDVI o NDRE no se pudo descargar, lo dice y la baja con "Reintentar", sin repetir las que ya están. Antes decía "Solo 1 fecha sin nubes", y no era cierto.
* Lámina de ubicación con índice: si la imagen no llega a tiempo, baja una más liviana. NDRE y los otros índices de 20 m pesan cuatro veces menos.
* Los avisos de la lámina quedan escritos junto a ella; antes desaparecían a los 8 segundos.

# saywa 0.6.8 (en desarrollo)

* NDVI y NDRE por fechas: en Brave salían puntos sueltos de otro color, porque ese navegador altera un poco lo que una página lee de una imagen. Ya no afecta a los valores.
* Plano con NDVI o NDRE: usa el que ya calculaste en Mapa terreno, sin descargarlo otra vez. Antes, si la conexión se cortaba, el plano salía sin índice.
* Con internet lento las imágenes de Sentinel-2 esperan más y se reintentan, sin mensajes técnicos.
* Plano con fondo topográfico: avisa que en un terreno chico puede salir en blanco.

# saywa 0.6.6 (en desarrollo)

* Plano del terreno: el índice se dibuja como en los mapas agronómicos, de rojo a verde entre lo más bajo y lo más alto de tu terreno, con histograma, mediana y zonas baja, media y alta con sus hectáreas. Si el terreno es parejo, lo dice. Las clases fijas siguen disponibles. En R: `saywa_plano(clases = "continuo")`, ahora el valor por defecto.
* El plano usa la fecha de NDVI que elegiste en Mapa terreno, no siempre la última. En R: `saywa_plano(fecha_indice = )` y `saywa_ndvi(fecha = )`.
* NDVI, "Mi lote": los mismos colores que el plano. Si hasta lo más bajo tiene buena vegetación, lo avisa.
* Cajetín: sin institución ya no queda una raya suelta.

# saywa 0.6.5 (en desarrollo)

* NDVI, "Mi lote": colores de claro a oscuro. Antes la parte más baja salía marrón, como suelo sin plantas, aunque tuviera un NDVI alto.
* NDRE y NDMI: sus bandas son de 20 m y se dibujaban en escalones; ahora salen suaves.

# saywa 0.6.4 (en desarrollo)

* NDVI por fechas, para decidir: "Mi lote" reparte los colores entre lo más bajo y lo más alto de tu terreno; "Zonas" lo parte en baja, media y alta con sus hectáreas, dice qué parte sale baja en varias fechas y la descarga en KML con puntos de muestreo. Si el lote es parejo, lo dice.
* NDRE en las mismas fechas, para vegetación densa, donde el NDVI ya no distingue.
* Lámina: la leyenda del índice pasó al panel de leyenda y ya no tapa el mapa; las fuentes salen completas; la letra es más grande para que se lea en A4; el QR y los títulos no se salen en la plantilla Columna.
* Suelo: avisa cuando todo tu terreno cabe en una sola celda de SoilGrids.
* Los gráficos de una sección cerrada ya no llenan la consola con errores de libpng.

# saywa 0.6.3 (en desarrollo)

* Dron pregunta qué archivo tienes (foto normal, multiespectral o altura) y muestra solo ese botón, con pistas para reconocerlo. Antes de analizar ya dice qué herramientas aparecerán.
* Dron: "Probar con un vuelo de ejemplo", un vuelo real con Mavic 3M (Huamaní Unoc, 2026, CC BY 4.0).
* Lámina: las flechas entre mapas buscan su camino y ya no pasan sobre otro mapa, un título u otra flecha. Se elige el tipo (curva, recta, en ángulo, fina o sin flechas) y el color. En R: `saywa_style(arrow_type = )`.
* Lámina de ejemplo nueva, sin croquis.
* ANOVA: los gráficos salían angostos y con el texto cortado, y a veces decían "figure margins too large". Corregido, también en Clima.

# saywa 0.6.2 (en desarrollo)

* NDVI por fechas, mucho más rápido en la computadora: lee varias imágenes de Sentinel-2 a la vez, descarga menos de cada una y ya no hace cola detrás de la lámina o del suelo.
* NDVI por fechas: el cambio es la resta de los valores que se ven (0.90 a 0.89 decía -0.02).
* Cartografía con los distritos de tu provincia: escribe el nombre de cada distrito.
* Suelo: vuelve a pedir los datos que SoilGrids deja sin responder, y si alguno falta lo dice.
* Dron: al pulsar Analizar sin haber cargado un archivo, lo dice con claridad.

# saywa 0.6.1 (en desarrollo)

* El mapa aparece de una vez, algo borroso, y se afina encima: antes se dibujaba cuadro por cuadro. El topográfico pide cuatro veces menos imágenes, se lee mejor y ya no se vuelve a pedir al ir y venir del satélite.
* NDVI de fondo: buscar la fecha sin nubes ya no detiene la app, y las imágenes se piden una sola vez. El mapa dice qué está esperando.
* Mapa terreno, Suelo y Cartografía van por pasos numerados, con el resultado siempre a la vista. Dron dice qué sale de cada archivo antes de subirlo.
* Diseño experimental en tres partes: diseñar (con el croquis del ensayo), cargar datos y analizar.
* Cartografía sin archivos: arma el mapa con los distritos de tu provincia (INEI).
* NDVI por fechas: busca hasta 400 días atrás (antes, las 30 fechas más recientes) y separa las fechas al menos 20 días, para que se vea el cambio del cultivo. No abre las imágenes casi cubiertas de nubes, y si hay pocas fechas dice hasta cuándo miró.
* NDVI sin terreno marcado: ofrece dibujarlo, pegar sus esquinas o probar con un ejemplo.

# saywa 0.6.0 (en desarrollo)

* Franja del terreno en uso (lugar, hectáreas, último NDVI y próximo riego) arriba de todas las pestañas.
* Clima responde al entrar, sin pulsar nada: cómo está ahora, los próximos 7 días y avisos de helada (mínima de 3 °C o menos), lluvia fuerte (20 mm o más), calor (35 °C o más) y días para fumigar (sin lluvia y con viento de hasta 15 km/h).
* Riego empieza por la respuesta: qué día regar, cuántos milímetros, metros cúbicos, horas y costo del agua. Pide solo cultivo, siembra, textura, sistema y área (la del terreno dibujado); lo demás queda plegado.

# saywa 0.5.3 (en desarrollo)

* Terreno se congelaba en algunas computadoras: la vista inicial, muy inclinada y cerca del suelo, pedía cientos de imágenes de detalle hasta el horizonte. Ahora se inclina menos cuanto más cerca está, y en pantallas grandes dibuja a una resolución razonable.
* Si aun así la computadora no puede con la vista completa, el modo liviano se activa solo y lo dice.
* NDVI sin terreno marcado: pide marcarlo, en vez de usar la parcela de ejemplo.

# saywa 0.5.2 (en desarrollo)

* NDVI por fechas y foto del dron: al cambiar rápido de imagen, a veces la nueva no aparecía en el mapa. Corregido.
* Dron, en la app: no reconocía bandas llamadas por su longitud de onda terminada en cero (`G_560`, `R_650`, `RE_730`, `NIR_860`) y las pedía a mano. Corregido.
* Al entrar a Clima desde Inicio el menú Sitio quedaba abierto encima de la página: corregido.

# saywa 0.5.1 (en desarrollo)

* La barra de arriba es blanca con letras oscuras con cualquier versión de bslib: con las nuevas, la mitad del nombre SAYWA no se veía.

# saywa 0.5.0 (en desarrollo)

* Terreno es ahora una mesa de trabajo: el mapa ocupa toda la pantalla, el terreno va a la izquierda, las capas a la derecha y los dos paneles se pliegan.
* Panel de capas: cada una se prende, se apaga y cambia de transparencia; la imagen de fondo también de brillo, contraste y saturación.
* Barra de estado con latitud y longitud, UTM (con su zona) y escala del punto donde está el cursor.
* Información: clic en cualquier punto para ver parcela, coordenadas, UTM y altura aproximada.
* Celular: el mapa es la pantalla y los paneles suben desde abajo. "Usar mi ubicación" y "Marcar esquina con GPS" promedian varias lecturas y dicen el error; un celular suele fallar por varios metros: sirve para un croquis, no para un lindero.
* NDVI por fechas: las últimas fechas con *tu terreno* despejado, recortadas a su borde, con el promedio de cada una y el mapa de cambio respecto a la anterior. Usa la misma imagen corregida (Sentinel-2 L2A) que la lámina.
* Dibujar y editar el terreno: las esquinas se arrastran con el mouse, el dedo o las flechas del teclado; se agregan, se borran, se mueve todo el terreno y se deshace. El área cambia al momento y no se guarda si los lados se cruzan. Sirve también para el terreno pegado o cargado de un archivo.
* Computadora, programa de Windows y celular comparten el diseño: herramientas flotantes sobre el mapa. En el celular, además, barra de navegación abajo. El programa de Windows abre a pantalla completa y su ventana se puede angostar hasta la forma de celular.
* Celular, demás pestañas: tarjetas plegadas, botones y casillas del tamaño del dedo, y el botón principal ("Generar lámina", "Calcular riego"...) siempre a la vista.
* Con una sola parcela el mapa 3D se detenía a medio dibujar y no seguía al terreno: corregido.
* Modo liviano: el mapa podía quedar en blanco al inclinarse, con la cámara debajo del relieve: corregido.
* Latitud y longitud al revés: avisa, en vez de dibujar el terreno en la Antártida.

# saywa 0.4.4 (en desarrollo)

* Programa de Windows (en prueba): `SAYWA-instalar.exe` trae R y todos los paquetes adentro, se abre en su propia ventana y no toca el R que la persona ya tenga. Se arma y se prueba solo en GitHub con cada versión y queda en la página de descargas (Releases).

# saywa 0.4.3 (en desarrollo)

* `saywa_acceso()` crea un icono en el escritorio (Mac, Windows y Linux) que abre SAYWA con doble clic, busca si hay una versión nueva y pregunta antes de instalarla. SAYWA se cierra solo al cerrar la pestaña del navegador.
* Instalación con una sola línea: `source("https://raw.githubusercontent.com/bryanchavez03/saywa/v030/instalar/instalar.R", encoding = "UTF-8")`.

# saywa 0.4.2 (en desarrollo)

* El fondo NDVI del mapa busca, como la lámina, una fecha con el punto despejado, y dice si no la encontró.
* Cartografía: los números de las parcelas van al centro de cada una cuando caben.
* El mapa chico de ubicación muestra la parte del país donde está el terreno, sin los territorios lejanos (Alaska, islas).
* Dron: reconoce los nombres de banda de DJI Terra, cámaras DJI, Pix4D, Metashape, MicaSense, Sequoia y ENVI, por color, letra o longitud de onda; si no los entiende, los pregunta, no los adivina. No calcula el SAVI si la reflectancia no está en la escala de 0 a 1 (salía cerca de cero sin avisar).
* NDVI, NDRE y GNDVI de dron comprobados con un vuelo Mavic 3M de La Molina, Perú: en 13 copas, la mayor diferencia con los valores publicados es 0.002 (Huamaní Unoc, 2026, doi:10.5281/zenodo.25198270, CC BY 4.0).
* Esquinas en una sola línea: lo dice, en vez de dibujar un terreno de área cero.

# saywa 0.4.1 (en desarrollo)

* Los índices de satélite del terreno (NDVI, NDRE, NDMI, NDWI, EVI, SAVI, GNDVI) se calculan ahora con Sentinel-2 nivel 2A, corregido por la atmósfera. Antes usaban el nivel 1C y salían bajos: en un terreno de Tingo María, 0.44 en vez de 0.73. **Repite las láminas con índice que hayas hecho antes.** Si el catálogo no responde se usa la imagen sin corregir, y la lámina lo dice.
* `saywa_terreno()` acepta esquinas en UTM (con la zona, `"18S"`), copiadas de Google Earth y en grados, minutos y segundos.
* El área de un terreno con huecos (laguna, casa) ya los descuenta.
* Si el archivo trae varios polígonos se avisa, y se pueden juntar en un solo contorno (`poligonos = "todos"`).
* Puntos en desorden: `saywa_parcela()` los ordena en vez de dar error.
* Shapefile: los nombres de columna se acortan de forma legible y `_campos.csv` dice cuál es cada una.
* Dron: reconoce fotos RGB guardadas con decimales; avisa si el DSM y el DTM no corresponden entre sí, y si están en grados.
* La app abre más rápido con muchos usuarios a la vez y ya no gasta procesador cuando nadie hace nada.
* La app aclara que el ángulo del ensayo es respecto al norte del mapa (cuadrícula UTM), no de la brújula.
* En Terreno, el nombre del lugar y las coordenadas se llenan uno al otro: al poner coordenadas, hacer clic en el mapa o cargar un terreno aparece el distrito, la provincia y el departamento, y el centro poblado más cercano. El plano del terreno usa ese distrito si no se escribió la ubicación.
* La búsqueda de la imagen con el terreno despejado descarta también la neblina: los píxeles que la ESA deja sin clasificar y las fechas en que la vegetación sale demasiado clara en el azul. Antes podía elegir una imagen con neblina y dar un NDVI bajo.
* En el mapa con fondo NDVI, el terreno se ve solo con su borde: el relleno cambiaba los colores del índice.
* La N y los números de la escala se leen también sobre fotos oscuras.
* `rgl` ya no necesita XQuartz en Mac para el relieve 3D.

# saywa 0.4.0 (en desarrollo)

Esta versión reúne lo que iba a ser la 0.3.0 (no se envió a CRAN) y lo nuevo.

## Lámina de mi terreno (nueva)

* Nuevo tipo de lámina "Plano de mi terreno": el mapa grande es el terreno
  (no la región), con su borde, los vértices, la medida de cada lado,
  coordenadas UTM en los bordes, norte, escala gráfica y cajetín; a la derecha
  la información del terreno, la leyenda, el cuadro de coordenadas y la
  ubicación en el país, al estilo de las láminas de unidad productiva hechas
  en ArcGIS. La hoja se propone como P-01.
* Índices de Sentinel-2 (NDVI, NDRE, NDMI, NDWI, EVI, SAVI, GNDVI) recortados
  al terreno, suavizados como en ArcGIS, con la hectárea y el % de cada clase.
  Clases fijas (para comparar fechas) o del terreno (cinco grupos con la misma
  área, para ver zonas aunque todo caiga en una sola clase fija).
* La escena del índice muestra su fecha, cuántos días tiene y sus nubes; el %
  de nubes se puede elegir (más % = imagen más reciente).
* Fondo: imagen de Esri (más nítida; el proveedor no indica su fecha), la
  foto de Sentinel-2 del mismo día que el índice, o el ortomosaico del dron
  (GeoTIFF).
* `saywa_parcela()`: de las esquinas del GPS (tabla, CSV, KML, GPX, GeoJSON o
  SHP) al polígono, con área, perímetro y cuadro de coordenadas.

## Diseño experimental

* `saywa_anova()`: DCA, DBCA, cuadrado latino y parcelas divididas, con uno o
  dos factores. La unidad es la parcela: si hay varias plantas por parcela se
  promedian. **Antes cada planta contaba como repetición y casi todo salía
  significativo: vuelve a analizar los ensayos con varias plantas por parcela.**
* La prueba no paramétrica usa Friedman cuando hay bloques, y las letras salen
  de las mismas comparaciones que se informan (antes venían de otra prueba).
* Un DCA creado en la app ya no se analiza como DBCA (tomaba `rep` por bloque).
* Los supuestos se explican con palabras, con los datos alejados; se puede
  transformar la variable y descargar el gráfico a 600 dpi.
* `saywa_diseno()`: cuadrado latino, parcelas divididas y factoriales; guarda
  la semilla del sorteo y avisa si el error queda con pocos grados de libertad.
  La hoja de evaluación lleva todos los factores y varias plantas por parcela.
* Se leen los CSV de Excel en español (punto y coma, coma decimal, tildes) y las
  dosis escritas como números sirven de tratamiento.

## Letra de las láminas

* Lista para elegir la letra, con una muestra: siete de Google Fonts vienen con el
  paquete (Arimo, Open Sans, Roboto, Roboto Condensed, Montserrat, Poppins y
  Source Serif 4) y funcionan sin internet; otras se descargan al elegirlas y se
  puede escribir el nombre de cualquiera de fonts.google.com. También en
  Cartografía. `saywa_letras_disponibles()` las lista.
* Donde no hay Arial (la app web) se usa Arimo, que tiene las mismas medidas. El
  PDF lleva la letra elegida en cualquier computadora (paquete `showtext`).

## Dron

* Índices con la foto del dron, por parcela o en el terreno. Con una cámara
  normal (RGB): VARI, GLI, ExG y NGRDI; con una multiespectral: NDVI, NDRE, GNDVI,
  SAVI y NDWI. Se pueden subir las dos a la vez. SAYWA reconoce las bandas y, si
  el archivo no las nombra, las pregunta en vez de adivinarlas.
* Separa las plantas del suelo: da el índice de las plantas solas y el % de suelo
  cubierto. La tabla del vuelo (índice y altura) pasa con un botón al ANOVA.
* La foto o el índice se ven sobre el mapa 3D de Terreno, y el DSM del vuelo en
  relieve con la foto encima.
* La lámina del terreno puede llevar el índice del dron en vez del satélite.
* Funciones `saywa_dron_indices()`, `saywa_dron_bandas()`, `saywa_dron_indice()`,
  `saywa_dron_indice_parcelas()`, `saywa_dron_indice_plot()` y
  `saywa_dron_superficie()`.

## Imagen de satélite con el terreno sin nubes

* Las láminas buscan la imagen más reciente de Sentinel-2 en la que *tu terreno*
  está despejado, aunque el resto de la escena esté nublado, con el mapa de nubes
  por píxel de la ESA. `saywa_s2_fechas()` da la lista de fechas.

## Suelo y riego

* `saywa_encalado()`: dosis de cal según la saturación de aluminio que tolera el
  cultivo (Cochrane, Salinas y Sánchez, 1980), también para varias muestras.
* La saturación de aluminio y la acidez cambiable se calculan siempre sobre la
  CIC efectiva. **Antes, si el informe traía la CIC, salían varias veces más
  bajas: revisa los suelos ácidos ya interpretados.**
* El Excel de varias muestras entiende encabezados con unidades, acepta "<0.1" y
  avisa de lo que no reconoce (antes esas columnas desaparecían).
* Riego: la curva de Kc por etapas es lo normal (con valores de FAO-56), la raíz
  crece con el cultivo, puedes anotar los riegos que hiciste y se avisa si hubo
  falta de agua (Ks). El resto del ciclo usa los días reales de un año típico,
  no el promedio diario, que pedía menos riego del necesario;
  `saywa_riego_anios()` da el rango de los últimos 10 años.
* La fecha del clima y del riego es la del lugar, no la del servidor.

* Para trabajo profesional: propietario, distrito/provincia/departamento, cómo se
  midieron las esquinas y "Elaborado por / Revisado por" en el cajetín (o "Tesista
  / Asesor" si es para tesis). Si el índice de satélite tiene menos de 100 píxeles
  en el terreno, la lámina lo dice.

## Cartografía (nueva)

* Hoja A3 completa: mapa, información, leyenda con todo lo que está en el mapa
  (antes solo vías), ubicación en el país y cajetín. La escala es automática o
  la que escribas.
* Uso de suelo o parcelas de un predio: elige la capa y el campo con la clase;
  cada clase lleva su color, hectáreas y % (recortadas al límite), y su nombre
  en el mapa, como en las láminas de unidad productiva.
* Cada campo se muestra con un ejemplo de su contenido. Los códigos UBIGEO se
  escriben como nombres oficiales (1006 = Leoncio Prado).
* Nueva pestaña Cartografía: sube tus capas en un .zip (shapefile o
  geodatabase .gdb de ArcGIS), asigna cuál es el límite, las divisiones, el
  agua, los ríos, las vías y los poblados, escribe el cajetín y descarga el
  mapa en PNG o PDF. Funciones `saywa_carto()`, `saywa_carto_capas()`,
  `saywa_carto_campos()` y `saywa_carto_valores()`. Lee las curvas de ArcGIS
  con `terra` y recorta cada capa al límite (evita los vértices corruptos que
  inundaban el mapa).
* Coordenadas UTM en los cuatro bordes (en metros, no en grados), norte y
  escala gráfica; las capas en grados se pasan solas a su zona UTM.
* Se elige el campo con el nombre de las divisiones y de los poblados, el tipo
  de vía y qué poblados mostrar (por ejemplo, solo capitales); con más de 500
  poblados se dibujan finos y se avisa; se propone sola la capa del límite.
* En la web, tope de 100 MB por .zip.

## Dron (nueva)

* Nueva pestaña Dron: altura del dosel por parcela a partir del DSM y el DTM
  (GeoTIFF de WebODM, Pix4D o Agisoft); usa `saywa_dron()`,
  `saywa_dron_metrics()` y `saywa_dron_plot()`, muestra el gráfico y la tabla,
  y une la altura al libro de campo para el ANOVA.

## Terreno y mapa 3D

* El área del terreno dibujado salía ~0,5 % mayor (se medía sobre una esfera);
  ahora el área, los lados y el perímetro se miden sobre el elipsoide WGS 84,
  como ArcGIS (con `lwgeom`).
* NDVI del mapa 3D: una sola imagen de Sentinel-2 para toda la vista, buscada
  por R, con su fecha y su % de nubes en la leyenda; antes cambiaba de color
  con el zoom y salía en cuadros de distintas fechas (se quitó el NDVI de
  MODIS). Se ve desde más lejos (zoom 7).
* Un terreno dibujado con lados que se cruzan (como un 8) ya no cierra la app
  con un error: se avisa y no se usa.

## Corregido

* La escala numérica de las láminas (ubicación y terreno) era un redondeo y no
  coincidía con la barra gráfica: por ejemplo, decía 1:150 000 en un mapa
  dibujado a cerca de 1:90 000. Ahora es la escala real en la hoja A3.
* Lámina de mi terreno: sin terreno dibujado unía las parcelas en un polígono
  cruzado; ahora usa el contorno que las encierra. Un archivo con varios
  polígonos usa el más grande y avisa. Las etiquetas de los vértices ya no
  caen sobre los lados, y más de 24 vértices ya no desbordan el cuadro.
* Web: desde las 7 p. m. (hora de Perú) la lámina ponía la fecha del día
  siguiente; ahora es la fecha de la computadora del usuario.
* Los botones se leen (texto blanco), las listas vacías dicen "(ninguna)" y
  los campos de archivo ya no muestran código.
* Cartografía: con un .zip de shapefiles las listas de capas salían vacías (solo
  servía con .gdb), y un límite con vértices repetidos daba error.
* La última clase de los índices y de la pendiente nunca se asignaba: la
  "vegetación densa" (más de 0,6) salía en 0 % y se pintaba como "moderada",
  y la pendiente más fuerte no aparecía (lámina NDVI, fondos de índice,
  pendiente y lámina del terreno).
* Faltaba documentar argumentos de `saywa_carto()` (R CMD check daba WARNING).
* Índice de pkgdown con riego, suelos y cartografía.

* Anthony Muñoz Vilca, coautor (desarrollo técnico).

## Lámina de ubicación

* La imagen satelital de una parcela o un terreno (< 3 km) se pide con el
  doble de detalle y a zoom 18-19 donde Esri lo tiene (antes, tope 17).
* Nuevos fondos: índices EVI, SAVI y GNDVI (Sentinel-2) y las imágenes en
  color falso "Agricultura" (B11, B8, B2) e "Infrarrojo color" (B8, B4, B3).
* Corregido: el fondo "relieve" pedía un zoom que Esri no tiene y salía "Map
  data not yet available".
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

* Web (shinyapps.io): la lámina se arma en el mismo proceso, porque el
  proceso aparte se quedaba sin memoria y la lámina fallaba con "19 |
  Connection reset"; la barra muestra el avance real y un aviso pide no
  recargar la página. El tiempo máximo es de 6 minutos.
* Clima, Suelo y Riego quedan juntos en el menú "Sitio".
* La barra de pestañas ya no se parte en dos filas en laptops y Mac
  (1024-1500 px).
* Dron: se quitó la tarjeta que anunciaba la nube de puntos.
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
