// SAYWA: mapa del terreno en 3D, estilo Google Earth
// MapLibre GL + imagen Esri + relieve AWS Terrain Tiles.
//
// Order matters: terrain first, then the plot layers, then the sky; and the
// terrain is set again only when the exaggeration changes. Setting it again
// on every update left the draped plot layers out of the terrain texture.
(function () {
  var map = null, ready = false, pending = null, markers = [];
  var shownKey = null, curExag = null, curBase = null, origin0 = null;
  var lastGeo = null, lastLabels = null, moving = false;
  var lastData = null, watchdog = null;

  // Light mode for slower computers: half the image tiles, no extra-sharp
  // layer, no sky or fog, normal pixel density and a lower tilt. On by itself
  // when the computer looks slow; the "Liviano" button keeps the choice.
  function webglInfo() {
    try {
      var c = document.createElement('canvas');
      var gl = c.getContext('webgl2') || c.getContext('webgl');
      if (!gl) return { ok: false, soft: true };
      var ext = gl.getExtension('WEBGL_debug_renderer_info');
      var name = ext ? String(gl.getParameter(ext.UNMASKED_RENDERER_WEBGL)) : '';
      return { ok: true, soft: /swiftshader|llvmpipe|software|basic render/i.test(name) };
    } catch (e) { return { ok: false, soft: true }; }
  }
  var GL = webglInfo();
  function lightMode() {
    try {
      var v = localStorage.getItem('saywa-liviano');
      if (v === '1') return true;
      if (v === '0') return false;
    } catch (e) {}
    var cores = navigator.hardwareConcurrency || 8, mem = navigator.deviceMemory || 8;
    var save = navigator.connection && navigator.connection.saveData;
    return GL.soft || save || (cores <= 4 && mem <= 4);
  }
  function lightButton() {
    var b = document.getElementById('saywa3d-light');
    if (b) b.classList.toggle('active', lightMode());
  }
  window.saywa3dLight = function () {
    try { localStorage.setItem('saywa-liviano', lightMode() ? '0' : '1'); } catch (e) {}
    lightButton();
    if (map && lastData) { create(lastData); }
  };

  // if this computer cannot with the full view, the light one is put on by itself
  // before the browser says that the page does not answer
  var ocupado = [], ojo = null;
  function vigila(light) {
    if (ojo) { ojo.disconnect(); ojo = null; }
    ocupado = [];
    if (light || !window.PerformanceObserver) return;
    try {
      ojo = new PerformanceObserver(function (l) {
        var ahora = performance.now();
        // only while the map is seen: a sheet or a table are slow for other reasons
        if (!visible() || document.hidden) { ocupado = []; return; }
        l.getEntries().forEach(function (e) { if (e.duration > 250) ocupado.push([ahora, e.duration]); });
        ocupado = ocupado.filter(function (x) { return ahora - x[0] < 9000; });
        if (ocupado.reduce(function (s, x) { return s + x[1]; }, 0) < 4500) return;
        ojo.disconnect(); ojo = null;
        setTimeout(function () {
          if (lightMode() || !map || !lastData) return;
          window.saywa3dLight();
          mapNote(document.documentElement.getAttribute('data-lang') === 'en' ? 'Light mode is on so that the map runs well. You can turn it off in 3D view.' : 'Se activ\u00f3 el modo liviano para que el mapa vaya bien. Puedes quitarlo en Vista 3D.');
          setTimeout(function () { mapNote(''); }, 9000);
        }, 60);
      });
      ojo.observe({ entryTypes: ['longtask'] });
    } catch (e) { ojo = null; }
  }

  // a message over the map (no WebGL, or tiles that never arrive)
  function mapNote(text) {
    var el = document.getElementById('map3d');
    if (!el) return;
    var box = document.getElementById('saywa3d-note');
    if (!box) {
      box = document.createElement('div');
      box.id = 'saywa3d-note';
      box.className = 'saywa3d-note';
      el.appendChild(box);
    }
    box.textContent = text || '';
    box.style.display = text ? '' : 'none';
  }

  // layers panel (saywa_taller.js): what is on and how each layer looks. Kept
  // here because the map is made again when it changes to the light mode
  var sobreIndice = false;
  var CAPAS = { plots: { on: true, op: 1 }, labels: { on: true }, draw: { on: true, op: 1 }, dron: { on: true, op: 1 },
                fecha: { on: true, op: 1 }, ndvi: { on: true, op: 0.72 }, sat: { on: true, op: 1, brillo: 0, contraste: 0, saturacion: 0 } };
  function capasAplica() {
    if (!map || !map.getLayer) return;
    var pinta = function (l, p, v) { if (map.getLayer(l)) map.setPaintProperty(l, p, v); };
    // while the field is being changed only its new outline is seen
    var op = function (k) { if (drawing && k === 'plots') return 0; if (drawing && k === 'draw') return 1; return CAPAS[k].on ? CAPAS[k].op : 0; };
    pinta('plots-flat', 'fill-opacity', (sobreIndice || lastFecha) ? 0 : 0.6 * op('plots'));
    pinta('plots-line', 'line-opacity', 0.9 * op('plots'));
    pinta('plots-3d', 'fill-extrusion-opacity', 0.9 * op('plots'));
    pinta('draw-fill', 'fill-opacity', (sobreIndice || lastFecha) ? 0 : 0.25 * op('draw'));
    pinta('draw-line', 'line-opacity', op('draw')); pinta('draw-pts', 'circle-opacity', op('draw'));
    pinta('dron', 'raster-opacity', op('dron')); pinta('ndvi', 'raster-opacity', op('ndvi')); pinta('fecha', 'raster-opacity', op('fecha'));
    var s = CAPAS.sat;
    // the blurred one is only to wait for the sharp: through a transparent one it would show
    ['sat', 'sathi', 'topo', 'fondo', 'fondotopo'].forEach(function (l) {
      pinta(l, 'raster-opacity', /^fondo/.test(l) && op('sat') < 1 ? 0 : op('sat'));
      pinta(l, 'raster-brightness-min', Math.max(0, s.brillo) * 0.5); pinta(l, 'raster-brightness-max', 1 + Math.min(0, s.brillo) * 0.7);
      pinta(l, 'raster-contrast', s.contraste); pinta(l, 'raster-saturation', s.saturacion);
    });
    showLabels(CAPAS.plots.on && CAPAS.labels.on && !moving); sizeLabels();
  }
  window.saywa3dCapa = function (k, v) {
    if (v) { Object.keys(v).forEach(function (x) { CAPAS[k][x] = v[x]; }); capasAplica(); }
    return CAPAS[k];
  };
  window.saywa3dHay = function () { return { dron: !!lastDron, fecha: !!lastFecha, ndvi: curBase === 'ndvi', plots: !!lastGeo }; };

  var TILES = {
    sat: 'https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}',
    topo: 'https://server.arcgisonline.com/ArcGIS/rest/services/World_Topo_Map/MapServer/tile/{z}/{y}/{x}',
    // NDVI of Sentinel-2 (10 m, latest images), colored by Esri as in ArcGIS
    ndvi: 'https://sentinel.arcgis.com/arcgis/rest/services/Sentinel2/ImageServer/exportImage' +
          '?bbox={bbox-epsg-3857}&bboxSR=3857&imageSR=3857&size=512,512&format=png&f=image' +
          '&interpolation=RSP_BilinearInterpolation' +
          // least cloudy images (the service keeps the last 14 months), one over
          // the other until the view is covered: the latest image alone is a
          // strip and left half the map without NDVI
          '&mosaicRule=' + encodeURIComponent('{"mosaicMethod":"esriMosaicAttribute","sortField":"cloudcover","ascending":true,"where":"cloudcover < 0.3"}') +
          '&renderingRule=' + encodeURIComponent('{"rasterFunction":"NDVI Colormap"}')
  };
  // Esri gives the same images at two addresses: the browser asks each for a few at
  // a time, so with both they come in half the time
  function dos(u) { return [u, u.replace('//server.', '//services.')]; }
  // one Sentinel-2 scene for the whole view: without it every tile picked its own
  // least cloudy image (patches of different dates and colours, empty squares)
  var S2 = 'https://sentinel.arcgis.com/arcgis/rest/services/Sentinel2/ImageServer';
  var MOSAIC_ANY = encodeURIComponent('{"mosaicMethod":"esriMosaicAttribute","sortField":"cloudcover","ascending":true,"where":"cloudcover < 0.3"}');
  var ndviScene = null;   // {id, fecha, nubes} of the locked scene
  var lastScene = null;   // scene sent by R for the current place (saywa3dscene)
  function lockTiles(url, id) {
    return url.replace('&mosaicRule=' + MOSAIC_ANY, '&mosaicRule=' +
      encodeURIComponent('{"mosaicMethod":"esriMosaicLockRaster","lockRasterIds":[' + id + ']}'));
  }
  // photo (or index) of the drone, laid on the relief under the plots. As map tiles
  // cut here from the picture (it comes in Web Mercator): as one single image,
  // MapLibre cuts it at the border of a tile when there is relief
  var lastDron = null, dronImg = null, dronProto = false;
  function merc(c) {
    return [(c[0] + 180) / 360,
            (1 - Math.log(Math.tan(Math.PI / 4 + c[1] * Math.PI / 360)) / Math.PI) / 2];
  }
  function dronTile(params) { return cutTile(params, dronImg, lastDron); }
  function cutTile(params, imagen, de) {
    var p = params.url.replace(/^\w+:\/\/[^/]*\//, '').split('/').map(Number), n = Math.pow(2, p[0]), T = 256;
    return imagen.then(function (im) {
      var a = merc(de.esquinas[0]), b = merc(de.esquinas[2]);
      var k = T * n, cv = document.createElement('canvas');
      cv.width = cv.height = T;
      cv.getContext('2d').drawImage(im, a[0] * k - p[1] * T, a[1] * k - p[2] * T, (b[0] - a[0]) * k, (b[1] - a[1]) * k);
      // as a bitmap, not as a PNG: the browser leaves toBlob for when it has nothing
      // else to do, and with the map moving the picture came late or in pieces
      return createImageBitmap(cv).then(function (b) { return { data: b }; });
    });
  }
  // every picture gets a source of its own name: with relief, MapLibre keeps the
  // drawn ground until a source it has not seen appears, and a new picture under
  // the same name was sometimes never drawn
  var FUENTE = {}, nFuente = 0;
  function nuevaFuente(k) { FUENTE[k] = k + '-' + (++nFuente); return FUENTE[k]; }
  function quitaFuente(m, k) { if (FUENTE[k] && m.getSource(FUENTE[k])) m.removeSource(FUENTE[k]); }
  function applyDron(m) {
    if (!m || m !== map) return;
    if (m.getLayer('dron')) m.removeLayer('dron');
    quitaFuente(m, 'dron');
    if (!lastDron) return;
    if (!dronProto) { maplibregl.addProtocol('sdron', dronTile); dronProto = true; }
    var e = lastDron.esquinas;
    m.addSource(nuevaFuente('dron'), { type: 'raster', tileSize: 256, minzoom: 12, maxzoom: 22,
      tiles: ['sdron://' + Date.now() + '/{z}/{x}/{y}'], bounds: [e[0][0], e[2][1], e[2][0], e[0][1]],
      attribution: 'Foto del dron' });
    m.addLayer({ id: 'dron', type: 'raster', source: FUENTE.dron,
      paint: { 'raster-fade-duration': 0, 'raster-resampling': 'linear' } },
      m.getLayer('plots-flat') ? 'plots-flat' : undefined);
    capasAplica();
  }
  // "Ver en Terreno" goes to the flight, wherever the field of the map is
  $(document).on('click', '#dron_ver3d', function () {
    var n = 0, r = setInterval(function () {
      if (++n > 60) clearInterval(r);
      if (!lastDron || !map || !ready || !visible() || !map.getLayer('dron')) return;
      clearInterval(r); var e = lastDron.esquinas;
      setTimeout(function () { map.resize(); map.fitBounds([[e[0][0], e[2][1]], [e[2][0], e[0][1]]], { padding: 60, maxZoom: 19, duration: 900 }); }, 900);
    }, 400);
  });
  // NDVI (or its change) of the field on one date
  var lastFecha = null, fechaImg = null, fechaProto = false;
  function applyFecha(m) {
    if (!m || m !== map) return;
    if (m.getLayer('fecha')) m.removeLayer('fecha');
    quitaFuente(m, 'fecha');
    if (!lastFecha) return;
    if (!fechaProto) { maplibregl.addProtocol('sfecha', function (p) { return cutTile(p, fechaImg, lastFecha); }); fechaProto = true; }
    var e = lastFecha.esquinas;
    m.addSource(nuevaFuente('fecha'), { type: 'raster', tileSize: 256, minzoom: 10, maxzoom: 20,
      tiles: ['sfecha://' + Date.now() + '/{z}/{x}/{y}'], bounds: [e[0][0], e[2][1], e[2][0], e[0][1]], attribution: 'NDVI: Copernicus Sentinel-2 L2A' });
    m.addLayer({ id: 'fecha', type: 'raster', source: FUENTE.fecha, paint: { 'raster-fade-duration': 0 } }, m.getLayer('plots-flat') ? 'plots-flat' : undefined);
    capasAplica();
  }
  window.saywa3dFecha = function (d) {
    lastFecha = d || null;
    fechaImg = lastFecha ? new Promise(function (ok, mal) { var im = new Image(); im.onload = function () { ok(im); }; im.onerror = mal; im.src = lastFecha.url; }) : null;
    if (map && ready) { applyFecha(map); capasAplica(); }
  };
  function dronWhenLoaded(m) {
    if (ready && m === map) applyDron(m); else m.once('load', function () { applyDron(m); });
  }
  // the index waits for its date: asking for it before meant asking for all of it twice
  var esperaEscena = true, relojEscena = null;
  function muestraIndice() {
    if (!map || !map.getLayer('ndvi')) return;
    var es = curBase === 'ndvi' || curBase === 'agri' || curBase === 'cir', en = document.documentElement.getAttribute('data-lang') === 'en';
    ['ndvi', 'agri', 'cir'].forEach(function (k) { map.setLayoutProperty(k, 'visibility', curBase === k && !esperaEscena ? 'visible' : 'none'); });
    clearTimeout(relojEscena);
    if (!es) return;
    if (esperaEscena) {
      mapNote(en ? 'Looking for a clear Sentinel-2 date... You can go on working.' : 'Buscando una fecha sin nubes de Sentinel-2... Puedes seguir trabajando.');
      relojEscena = setTimeout(function () { esperaEscena = false; muestraIndice(); }, 45000);
    } else {
      mapNote(en ? 'The satellite service is computing the index...' : 'El servicio del sat\u00e9lite est\u00e1 calculando el \u00edndice...');
      map.once('idle', function () { mapNote(''); });
    }
  }
  function whenLoaded(m, sc) {
    if (ready && m === map) applyScene(m, sc); else m.once('load', function () { applyScene(m, sc); });
  }
  function applyScene(m, sc) {
    if (!m || m !== map) return;
    ndviScene = sc;
    if (sc) {
      ['ndvi', 'agri', 'cir'].forEach(function (k) {
        var src = m.getSource(k);
        if (src && src.setTiles) src.setTiles([lockTiles(TILES[k], sc.id)]);
      });
    }
    esperaEscena = false; muestraIndice();
    var box = document.getElementById('saywa-ndvi-key');
    if (box) box.querySelector('small').innerHTML = sceneText();
  }
  function sceneText() {
    if (!ndviScene) return 'Sentinel-2 \u00b7 10 m \u00b7 varias fechas (puede tener nubes)';
    return 'Sentinel-2 \u00b7 10 m \u00b7 imagen del ' + ndviScene.fecha + ' \u00b7 ' +
      (ndviScene.limpia ? 'sin nubes en tu punto' :
        'nubes ' + Math.round((ndviScene.nubes || 0) * 100) + ' % en la escena: puede haber una sobre tu terreno');
  }
  // false-colour composites of Sentinel-2, made by Esri ("with DRA": the contrast
  // adapts to the view): Agriculture (B11, B8, B2) shows healthy crops bright
  // green; Colour infrared (B8, B4, B3) shows vegetation red
  function s2tiles(fn) {
    return TILES.ndvi.split('&renderingRule=')[0] + '&renderingRule=' +
      encodeURIComponent('{"rasterFunction":"' + fn + '"}');
  }
  TILES.agri = s2tiles('Agriculture with DRA');
  TILES.cir = s2tiles('Color Infrared with DRA');
  var EMPTY = { type: 'FeatureCollection', features: [] };

  function baseKey(b) {
    return b === 'Esri.WorldTopoMap' ? 'topo' : b === 'Sentinel2.NDVI' ? 'ndvi' :
      b === 'Sentinel2.Agri' ? 'agri' : b === 'Sentinel2.CIR' ? 'cir' : 'sat';
  }

  // colour key shown over the map while the NDVI background is on
  function ndviLegend(on) {
    var box = document.getElementById('saywa-ndvi-key');
    if (!box) {
      box = document.createElement('div');
      box.id = 'saywa-ndvi-key';
      box.className = 'saywa-ndvi-key';
      box.innerHTML = '<b>NDVI</b><div class="bar"></div>' +
        '<div class="ends"><span>suelo</span><span>vigoroso</span></div>' +
        '<small>' + sceneText() + '</small>' +
        '<div style="font-size:10px">Vista r\u00e1pida sin corregir: el valor est\u00e1 en la l\u00e1mina</div>';
      document.getElementById('map3d').appendChild(box);
    }
    box.style.display = on ? '' : 'none';
  }

  function visible() {
    var el = document.getElementById('map3d');
    return !!(el && window.maplibregl && el.offsetWidth > 0 && el.offsetHeight > 0);
  }

  function km(a, b) {
    var r = Math.PI / 180, dx = (a[0] - b[0]) * Math.cos(a[1] * r) * 111, dy = (a[1] - b[1]) * 111;
    return Math.sqrt(dx * dx + dy * dy);
  }

  function create(d) {
    lastData = d;
    if (!GL.ok) {
      // without WebGL there is no 3D: the 2D map does the same work
      window.saywa3dFallback();
      return;
    }
    if (map) { map.remove(); map = null; }
    ready = false; markers = []; shownKey = null; lastGeo = null; lastLabels = null;
    var light = lightMode();
    lightButton();
    curExag = d.exag || 1.5; curBase = baseKey(d.base); origin0 = d.origin;

    // the maximum of the screen, up to what a common graphics card draws at ease: the
    // map fills the window now, and on a retina screen it was 5 million points
    function nitidez() {
      var e = document.getElementById('map3d'), a = Math.max(1, e.clientWidth * e.clientHeight);
      return Math.max(1, Math.min(window.devicePixelRatio || 1, 2, Math.sqrt(2.8e6 / a)));
    }
    var opts = {
      container: 'map3d',
      style: {
        version: 8,
        sources: {
          // zoom 17 exists everywhere; above it MapLibre enlarges it
          // tileSize 128: each 256 px Esri tile is drawn at half size, so MapLibre asks
          // for one zoom level more detail (sharper image when the view is tilted)
          sat: { type: 'raster', tileSize: light ? 256 : 128, maxzoom: 17, tiles: dos(TILES.sat),
                 attribution: 'Esri, Maxar, Earthstar Geographics, ESA Sentinel-2' },
          // the same with a sixteenth of the images: it is there at once, a little blurred,
          // and the sharp ones come over it (before, the ground was drawn square by square)
          fondo: { type: 'raster', tileSize: light ? 512 : 1024, maxzoom: 16, tiles: dos(TILES.sat) },
          fondotopo: { type: 'raster', tileSize: 1024, maxzoom: 16, tiles: dos(TILES.topo) },
          // a source of its own: going back and forth does not ask for it again. At its
          // real size, so that the names on the map can be read
          topo: { type: 'raster', tileSize: 256, maxzoom: 18, tiles: dos(TILES.topo), attribution: 'Esri' },
          // sharper tiles only where Esri has them; missing ones fail quietly
          sathi: { type: 'raster', tileSize: 256, minzoom: 18, maxzoom: 19,
                   tiles: [TILES.sat + '?blankTile=false'] },
          // NDVI: Sentinel-2 pixels are 10 m; tiles stop at z14 (~10 m per pixel) and
          // MapLibre blends them smoothly above that, over the satellite image
          // of 512: the Esri service computes each picture when it is asked, and a few large
          // ones take much less than many small ones
          ndvi: { type: 'raster', tileSize: 512, maxzoom: 13, tiles: [TILES.ndvi],
                  attribution: 'NDVI: ESA Sentinel-2 (Esri)' },
          agri: { type: 'raster', tileSize: 512, maxzoom: 13, tiles: [TILES.agri],
                  attribution: 'ESA Sentinel-2 (Esri)' },
          cir: { type: 'raster', tileSize: 512, maxzoom: 13, tiles: [TILES.cir],
                 attribution: 'ESA Sentinel-2 (Esri)' },
          // relief: Mapterhorn (Copernicus DEM, ~30 m; open, no key, the source in the
          // MapLibre docs). The AWS bucket is blocked on some campus networks
          // maxzoom 12: Mapterhorn is ~30 m (zoom 12) in Peru; without it the map
          // asks for zoom 18-20 relief tiles that do not exist and goes blank
          dem: { type: 'raster-dem', tileSize: 512, maxzoom: 12, encoding: 'terrarium',
                 tiles: ['https://tiles.mapterhorn.com/{z}/{x}/{y}.webp'],
                 attribution: '&copy; Mapterhorn' }
        },
        layers: [{ id: 'fondo', type: 'raster', source: 'fondo', layout: { visibility: curBase === 'topo' ? 'none' : 'visible' }, paint: { 'raster-fade-duration': 0 } },
                 { id: 'sat', type: 'raster', source: 'sat', layout: { visibility: curBase === 'topo' ? 'none' : 'visible' } },
                 { id: 'fondotopo', type: 'raster', source: 'fondotopo', layout: { visibility: curBase === 'topo' ? 'visible' : 'none' }, paint: { 'raster-fade-duration': 0 } },
                 { id: 'topo', type: 'raster', source: 'topo', layout: { visibility: curBase === 'topo' ? 'visible' : 'none' } },
                 { id: 'sathi', type: 'raster', source: 'sathi', minzoom: 17.5,
                   layout: { visibility: (curBase !== 'sat' || light) ? 'none' : 'visible' } },
                 // from far away (below zoom 9) the satellite image shows: Esri does
                 // not compose Sentinel-2 over very large areas
                 { id: 'agri', type: 'raster', source: 'agri', minzoom: 9,
                   layout: { visibility: curBase === 'agri' ? 'visible' : 'none' },
                   paint: { 'raster-resampling': 'linear', 'raster-fade-duration': 0 } },
                 { id: 'cir', type: 'raster', source: 'cir', minzoom: 9,
                   layout: { visibility: curBase === 'cir' ? 'visible' : 'none' },
                   paint: { 'raster-resampling': 'linear', 'raster-fade-duration': 0 } },
                 { id: 'ndvi', type: 'raster', source: 'ndvi', minzoom: 7,
                   layout: { visibility: curBase === 'ndvi' ? 'visible' : 'none' },
                   paint: { 'raster-opacity': 0.72, 'raster-resampling': 'linear',
                            'raster-fade-duration': 0 } }]
      },
      // 75 deg instead of 85: near the horizon MapLibre asked for hundreds of
      // far tiles (image + relief) at every move, and that was the lag
      // zoom 19.5 at most: Esri has no sharper imagery, and closer than that the
      // tilted camera on steep relief (Andes) ends up inside the hill and the
      // view goes white
      maxPitch: light ? 60 : 75, maxZoom: 19.5, pitch: 0,
      pixelRatio: light ? 1 : nitidez(),
      maxTileCacheSize: light ? 150 : 400, fadeDuration: 0, refreshExpiredTiles: false,
      antialias: !light
    };
    if (d.bounds) {
      opts.bounds = [[d.bounds[0], d.bounds[1]], [d.bounds[2], d.bounds[3]]];
      opts.fitBoundsOptions = { padding: 90, maxZoom: tope(d.bounds) };
    } else {
      opts.center = d.origin; opts.zoom = 17;
    }
    try {
      if (maplibregl.setMaxParallelImageRequests) maplibregl.setMaxParallelImageRequests(light ? 16 : 32);
      map = new maplibregl.Map(opts);
      window.saywa3dMap = map;   // for tests and the browser console
      ndviScene = null;
      if (lastScene) whenLoaded(map, lastScene);
    } catch (e) {
      console.warn('saywa: 3D no disponible', e);
      map = null;
      window.saywa3dFallback();
      return;
    }
    // tiles that never arrive (slow network, a blocking VPN): say so instead
    // of leaving a blank map
    mapNote('');
    clearTimeout(watchdog);
    watchdog = setTimeout(function () {
      if (map && !map.loaded()) {
        mapNote('El mapa tarda en cargar. Revisa la conexi\u00f3n (o la VPN) y prueba el modo liviano.');
      }
    }, 15000);
    map.once('idle', function () { clearTimeout(watchdog); mapNote(''); });

    map.on('error', function () {});   // missing high-zoom tiles are expected
    map.on('zoom', sizeLabels);
    // very close to the ground the tilt is limited for the same reason
    var basePitch = light ? 60 : 75;
    map.on('zoom', function () {
      var mp = map.getZoom() > 17.5 ? 50 : basePitch;
      if (map.getMaxPitch() !== mp) map.setMaxPitch(mp);
    });
    vigila(light);
    // DOM labels are moved one by one on every frame over the relief: hide
    // them while the camera moves and show them again when it stops
    map.on('movestart', function () { moving = true; showLabels(false); });
    map.on('moveend', function () {
      moving = false; sizeLabels();
      // MapLibre 4.7 keeps the height of the ground fixed after an animation:
      // relief that arrives later would cover the camera
      if (map._elevationFreeze && !map.isMoving()) { map._elevationFreeze = false; map.triggerRepaint(); }
    });
    map.addControl(new maplibregl.NavigationControl({ visualizePitch: true }));
    map.addControl(new maplibregl.ScaleControl({ unit: 'metric' }), 'bottom-left');

    map.on('load', function () {
      map.setTerrain({ source: 'dem', exaggeration: curExag });

      map.addSource('plots', { type: 'geojson', data: EMPTY });
      map.addLayer({ id: 'plots-flat', type: 'fill', source: 'plots',
        paint: { 'fill-color': ['get', 'color'], 'fill-opacity': 0.6 } });
      map.addLayer({ id: 'plots-3d', type: 'fill-extrusion', source: 'plots',
        layout: { visibility: 'none' },
        paint: { 'fill-extrusion-color': ['get', 'color'],
                 'fill-extrusion-height': ['get', 'h'], 'fill-extrusion-base': 0,
                 'fill-extrusion-opacity': 0.9, 'fill-extrusion-vertical-gradient': true } });
      map.addLayer({ id: 'plots-line', type: 'line', source: 'plots',
        paint: { 'line-color': '#ffffff', 'line-width': 1.4, 'line-opacity': 0.9 } });
      // the field drawn by the user (draw mode)
      map.addSource('draw', { type: 'geojson', data: EMPTY });
      map.addLayer({ id: 'draw-fill', type: 'fill', source: 'draw',
        filter: ['==', '$type', 'Polygon'],
        paint: { 'fill-color': '#F3BB00', 'fill-opacity': 0.25 } });
      map.addLayer({ id: 'draw-line', type: 'line', source: 'draw',
        paint: { 'line-color': '#F3BB00', 'line-width': 2.5 } });
      map.addLayer({ id: 'draw-pts', type: 'circle', source: 'draw',
        filter: ['==', '$type', 'Point'],
        paint: { 'circle-radius': 5, 'circle-color': '#ffffff',
                 'circle-stroke-color': '#C0392B', 'circle-stroke-width': 2 } });
      map.addSource('measure', { type: 'geojson', data: EMPTY });
      map.addLayer({ id: 'measure-line', type: 'line', source: 'measure',
        paint: { 'line-color': '#ffffff', 'line-width': 3, 'line-dasharray': [2, 1] } });
      map.addLayer({ id: 'measure-pts', type: 'circle', source: 'measure',
        filter: ['==', '$type', 'Point'],
        paint: { 'circle-radius': 4, 'circle-color': '#325d88',
                 'circle-stroke-color': '#ffffff', 'circle-stroke-width': 2 } });
      map.addSource('origin', { type: 'geojson', data: EMPTY });
      map.addLayer({ id: 'origin', type: 'circle', source: 'origin',
        paint: { 'circle-radius': 6, 'circle-color': '#C0392B',
                 'circle-stroke-color': '#ffffff', 'circle-stroke-width': 2 } });

      if (map.setSky && !light) {
        try {
          map.setSky({ 'sky-color': '#8db8e8', 'horizon-color': '#dfe9f3',
                       'sky-horizon-blend': 0.6, 'horizon-fog-blend': 0.4,
                       'fog-color': '#dfe9f3', 'fog-ground-blend': 0.6 });
        } catch (e) {}
      }

      map.on('dblclick', function () { if (drawing && !closed) drawClose(); });
      map.on('click', function (e) {
        if (drawing) { drawClick(e); return; }
        if (measuring) { measureClick(e); return; }
        if (informa) { infoClick(e); return; }
        var f = map.queryRenderedFeatures(e.point, { layers: ['plots-flat', 'plots-3d'] });
        if (f.length) {
          var p = f[0].properties;
          new maplibregl.Popup({ closeButton: false })
            .setLngLat(e.lngLat).setText(p.label + (p.value ? ' \u2022 ' + p.value : '')).addTo(map);
        } else if (window.Shiny) {
          // a click outside the plots sets the corner of plot 1
          Shiny.setInputValue('map3d_click', { lat: e.lngLat.lat, lng: e.lngLat.lng },
                              { priority: 'event' });
        }
      });

      ready = true;
      apply(pending || d);
      muestraIndice();
      if (lastDron) applyDron(map);
      if (lastFecha) applyFecha(map);
      // Tilt to the 3D view only once the tiles are in. Tilting over a relief
      // whose DEM/imagery has not arrived (slow network, blocking VPN) shows a
      // "smeared" horizon; staying flat until 'idle' avoids it. If the tiles
      // never load, the map just stays flat and the user can tilt by hand.
      var tilt = function () {
        tiltTo(light, 2200);
      };
      if (map.areTilesLoaded()) tilt(); else map.once('idle', tilt);
    });
  }

  // labels follow the size of a plot on screen: smaller text as you zoom out,
  // hidden when a plot is too small to hold its number (as in Google Earth)
  var plotw = null, labLat = 0;
  function sizeLabels() {
    if (!map || !markers.length || !plotw) return;
    var mpp = 78271.517 * Math.cos(labLat * Math.PI / 180) / Math.pow(2, map.getZoom());
    var px = plotw / mpp;
    var show = px >= 24 && !moving && CAPAS.plots.on && CAPAS.labels.on;
    var fs = Math.max(9, Math.min(15, px * 0.34));
    markers.forEach(function (m) {
      var el = m.getElement();
      el.style.display = show ? '' : 'none';
      el.style.fontSize = fs + 'px';
    });
  }

  function showLabels(on) {
    markers.forEach(function (m) { m.getElement().style.display = on ? '' : 'none'; });
  }

  // in the light mode without animation. jumpTo and not easeTo of 0 ms: that one
  // leaves the height of the ground at zero, the camera goes under the relief
  // and the map is blank
  // near the ground and very tilted the view reaches the horizon with images of the
  // greatest detail: 565 of them, and the browser stopped answering
  function inclina() { var z = map.getZoom(); return z > 17.6 ? 45 : z > 16.8 ? 54 : 62; }
  // a very small trial (or the plot of the example) is not looked at from the ground
  function tope(b) {
    var m = Math.max((b[2] - b[0]) * 111320 * Math.cos(b[1] * Math.PI / 180), (b[3] - b[1]) * 111320);
    return m < 15 ? 17.4 : 18.5;
  }
  function tiltTo(light, ms) {
    if (light) map.jumpTo({ pitch: 45, bearing: -25 });
    else map.easeTo({ pitch: inclina(), bearing: -25, duration: ms });
  }

  function apply(d) {
    // relief and base map: only when they change
    if ((d.exag || 1.5) !== curExag) {
      curExag = d.exag || 1.5;
      map.setTerrain({ source: 'dem', exaggeration: curExag });
    }
    // what is chosen now, not what was when R wrote the message
    ponBase(baseKey($('input[name=base_map]:checked').val() || d.base));

    var geo = d.geojson || '';
    if (geo !== lastGeo) {
      lastGeo = geo;
      map.getSource('plots').setData(geo ? JSON.parse(geo) : EMPTY);
    }
    map.setLayoutProperty('plots-flat', 'visibility', d.var ? 'none' : 'visible');
    map.setLayoutProperty('plots-3d', 'visibility', d.var ? 'visible' : 'none');
    map.getSource('origin').setData({ type: 'Feature', properties: {},
      geometry: { type: 'Point', coordinates: d.origin } });

    // R sends a single plot as a value, not as a list of one
    ['labels', 'lng', 'lat'].forEach(function (k) { if (d[k] !== undefined && d[k] !== null && !Array.isArray(d[k])) d[k] = [d[k]]; });
    var labKey = JSON.stringify([d.labels || [], d.lng || [], d.lat || []]);
    if (labKey !== lastLabels) {
      lastLabels = labKey;
      markers.forEach(function (m) { m.remove(); });
      markers = [];
      (d.labels || []).forEach(function (txt, i) {
        var el = document.createElement('div');
        el.className = 'saywa-3d-label';
        el.textContent = txt;
        markers.push(new maplibregl.Marker({ element: el })
          .setLngLat([d.lng[i], d.lat[i]]).addTo(map));
      });
    }
    plotw = d.plotw || null;
    labLat = d.origin[1];
    sizeLabels();

    // follow the experiment when it moves or its size changes
    if (d.key !== shownKey) {
      shownKey = d.key;
      var far = km(d.origin, map.getCenter().toArray()) > 2;
      var pitch = map.getPitch(), bearing = map.getBearing();
      if (far) {
        // jump flat (the camera height is right when looking down), let the
        // new tiles load, then tilt again
        map.jumpTo({ pitch: 0, bearing: 0 });
        if (d.bounds) {
          map.fitBounds([[d.bounds[0], d.bounds[1]], [d.bounds[2], d.bounds[3]]],
                        { padding: 90, maxZoom: tope(d.bounds), animate: false });
        } else {
          map.jumpTo({ center: d.origin, zoom: 17 });
        }
        origin0 = d.origin;
        map.once('idle', function () {
          map.easeTo({ pitch: Math.min(pitch || 62, inclina()), bearing: pitch ? bearing : -25, duration: 1500 });
        });
      } else if (d.bounds) {
        map.fitBounds([[d.bounds[0], d.bounds[1]], [d.bounds[2], d.bounds[3]]],
                      { padding: 90, maxZoom: tope(d.bounds), pitch: pitch,
                        bearing: bearing, duration: 800 });
      } else {
        map.easeTo({ center: d.origin, duration: 800 });
      }
    }
  }

  // change of the basemap. Also called by the page as soon as it is chosen, without
  // waiting for R, that may be busy with something else
  function ponBase(b) {
    if (b !== curBase) {
      curBase = b;
      ['fondo', 'sat'].forEach(function (l) { map.setLayoutProperty(l, 'visibility', b === 'topo' ? 'none' : 'visible'); });
      ['fondotopo', 'topo'].forEach(function (l) { map.setLayoutProperty(l, 'visibility', b === 'topo' ? 'visible' : 'none'); });
      // sharp zoom 18-19 tiles only for the plain satellite view and never in
      // light mode (under the NDVI they are hardly seen and cost many requests)
      map.setLayoutProperty('sathi', 'visibility', (b === 'sat' && !lightMode()) ? 'visible' : 'none');
      muestraIndice();
    }
    ndviLegend(curBase === 'ndvi');
    // over an index only the outline: a filling changes its colours
    var indice = curBase === 'ndvi' || curBase === 'agri' || curBase === 'cir';
    sobreIndice = indice;
    capasAplica();
  }

  function update() {
    if (in2d || !pending || !visible()) return;
    // the map is built once; moving to another region is a jump (see apply)
    if (!map) {
      create(pending);
    } else {
      map.resize();
      if (ready) apply(pending);
    }
  }

  // buttons of the map bar
  // 2D map when the 3D view is not possible: the MapLibre library did not
  // load (blocked CDN) or the browser has no WebGL
  var in2d = false;
  window.saywa3dFallback = function () {
    if (in2d) return;
    in2d = true;
    var m3 = document.getElementById('map3d'), m2 = document.getElementById('map2d');
    if (!m2) return;
    if (m3) m3.style.display = 'none';
    m2.style.display = '';
    // the 3D controls (tilt, photo, light, relief) do nothing in 2D
    var bar = document.querySelector('.saywa-view-bar');
    if (bar) bar.style.display = 'none';
    $(m2).trigger('shown');
    window.dispatchEvent(new Event('resize'));
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('map_mode', '2d');
  };
  window.saywa3dRetry = function () { update(); };
  // the library has 20 s to arrive; without it, the 2D map
  setTimeout(function () {
    if (!window.maplibregl) window.saywa3dFallback();
  }, 20000);
  $(function () {
    if (window.saywaMl && window.saywaMl.failed) window.saywa3dFallback();
  });

  // draw the field on the image, and change it --------------------------------
  // Click on each corner; double click, or a click on the first point, closes it.
  // Every corner can be dragged (mouse or finger), also while drawing. Closed, the
  // small points in the middle of the sides make a new corner, and the cross moves
  // the whole field. Nothing goes to R (input$terreno_dibujo) until "Guardar".
  var drawing = false, closed = false, drawPts = [], drawHist = [], drawSel = -1, drawMarks = [], savedPts = null;
  function dtx(es, en) { return document.documentElement.getAttribute('data-lang') === 'en' ? en : es; }
  function drawRender() {
    if (!map || !map.getSource('draw')) return;
    var feats = [];
    if (drawPts.length >= 2) feats.push({ type: 'Feature', properties: {},
      geometry: { type: 'LineString', coordinates: closed ? drawPts.concat([drawPts[0]]) : drawPts } });
    if (drawPts.length >= 3) feats.push({ type: 'Feature', properties: {},
      geometry: { type: 'Polygon', coordinates: [drawPts.concat([drawPts[0]])] } });
    map.getSource('draw').setData({ type: 'FeatureCollection', features: feats });
    drawBar();
  }
  // metres on the plane that touches the ellipsoid (WGS 84) in the middle of the field
  function drawM() {
    var n = drawPts.length, la = 0, lo = 0, r = Math.PI / 180;
    drawPts.forEach(function (p) { lo += p[0] / n; la += p[1] / n; });
    var e2 = 0.00669437999, w = 1 - e2 * Math.pow(Math.sin(la * r), 2), N = 6378137 / Math.sqrt(w), M = N * (1 - e2) / w;
    return drawPts.map(function (p) { return [(p[0] - lo) * r * N * Math.cos(la * r), (p[1] - la) * r * M]; });
  }
  function drawMeasures() {
    var m = drawM(), a = 0, per = 0;
    m.forEach(function (p, i) { var q = m[(i + 1) % m.length]; a += p[0] * q[1] - q[0] * p[1]; if (closed || i < m.length - 1) per += Math.hypot(q[0] - p[0], q[1] - p[1]); });
    return { ha: Math.abs(a) / 20000, per: per };
  }
  // sides that cross (a figure of 8) have no area: they are not saved
  function drawCross() {
    var m = drawPts, n = m.length;
    function s(a, b, c) { return (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0]); }
    for (var i = 0; i < n; i++) for (var k = i + 2; k < n; k++) {
      if (i === 0 && k === n - 1) continue;
      var a = m[i], b = m[i + 1], c = m[k], d = m[(k + 1) % n];
      if (s(a, b, c) * s(a, b, d) < 0 && s(c, d, a) * s(c, d, b) < 0) return true;
    }
    return false;
  }
  function drawBar() {
    var b = document.getElementById('saywa3d-edit');
    if (!drawing) { if (b) b.style.display = 'none'; return; }
    if (!b) {
      b = document.createElement('div'); b.id = 'saywa3d-edit'; b.className = 'saywa-editor';
      b.innerHTML = '<div class="txt" aria-live="polite"></div><div class="bot"></div>';
      ['click', 'dblclick', 'mousedown', 'touchstart', 'pointerdown'].forEach(function (x) { b.addEventListener(x, function (e) { e.stopPropagation(); }); });
      document.getElementById('map3d').appendChild(b);
      [['quita', drawDelete], ['atras', drawUndo], ['cancela', function () { drawStop(); }], ['guarda', drawSave]].forEach(function (x) {
        var k = document.createElement('button'); k.type = 'button'; k.className = 'btn btn-sm ' + (x[0] === 'guarda' ? 'btn-primary' : 'btn-outline-primary') + ' ' + x[0];
        k.addEventListener('click', x[1]); b.querySelector('.bot').appendChild(k);
      });
    }
    b.style.display = '';
    var n = drawPts.length, cruza = n > 3 && drawCross(), x = n > 1 ? drawMeasures() : null, q = function (c) { return b.querySelector('.' + c); };
    var dato = !x ? '' : (n > 2 ? x.ha.toFixed(x.ha < 10 ? 3 : 1) + ' ha \u00b7 ' : '') + Math.round(x.per) + ' m \u00b7 ' + n + dtx(' puntos', ' points');
    var que = cruza ? dtx('Los lados se cruzan: mueve un punto.', 'The sides cross: move a point.') :
      closed ? dtx('Arrastra los puntos. Los chicos agregan una esquina.', 'Drag the points. The small ones add a corner.') :
      n < 3 ? dtx('Toca cada esquina de tu terreno.', 'Click each corner of your field.') : dtx('Toca el primer punto para cerrar, o Guarda.', 'Click the first point to close, or Save.');
    q('txt').innerHTML = ''; var s1 = document.createElement('strong'), s2 = document.createElement('span');
    s1.textContent = dato; s2.textContent = que; if (dato) q('txt').appendChild(s1); q('txt').appendChild(s2);
    b.classList.toggle('mal', cruza);
    q('quita').textContent = dtx('Borrar punto', 'Delete point'); q('quita').style.display = drawSel >= 0 ? '' : 'none'; q('quita').disabled = closed && n <= 3;
    q('atras').textContent = dtx('Deshacer', 'Undo'); q('atras').disabled = !drawHist.length;
    q('cancela').textContent = dtx('Cancelar', 'Cancel'); q('guarda').textContent = dtx('Guardar', 'Save'); q('guarda').disabled = n < 3 || cruza;
  }
  function drawKeep() { drawHist.push({ p: drawPts.map(function (x) { return x.slice(); }), c: closed }); if (drawHist.length > 60) drawHist.shift(); }
  function drawUndo() { var h = drawHist.pop(); if (!h) return; drawPts = h.p; closed = h.c; drawSel = -1; drawHandles(); }
  function drawDelete() {
    if (drawSel < 0 || (closed && drawPts.length <= 3)) return;
    drawKeep(); drawPts.splice(drawSel, 1); drawSel = -1; drawHandles();
  }
  function handle(cls, at, name) {
    var el = document.createElement('div'); el.className = 'saywa-punto ' + cls; el.title = name;
    el.addEventListener('click', function (e) { e.stopPropagation(); });
    el.addEventListener('dblclick', function (e) { e.stopPropagation(); });
    var m = new maplibregl.Marker({ element: el, draggable: true }).setLngLat(at).addTo(map);
    drawMarks.push(m); return m;
  }
  function middle(i) { var a = drawPts[i], b = drawPts[(i + 1) % drawPts.length]; return [(a[0] + b[0]) / 2, (a[1] + b[1]) / 2]; }
  function centre() { var n = drawPts.length, x = 0, y = 0; drawPts.forEach(function (p) { x += p[0] / n; y += p[1] / n; }); return [x, y]; }
  function drawHandles() {
    drawMarks.forEach(function (m) { m.remove(); }); drawMarks = [];
    if (!drawing || !map) { drawRender(); return; }
    var mids = [], cen = null, verts = [];
    // while one moves, the others that depend on it follow
    function follow(skip) {
      mids.forEach(function (m, i) { if (m !== skip) m.setLngLat(middle(i)); });
      if (cen && cen !== skip) cen.setLngLat(centre());
      drawRender();
    }
    drawPts.forEach(function (p, i) {
      var m = handle('esquina' + (i === drawSel ? ' elegido' : '') + (!closed && i === 0 && drawPts.length > 2 ? ' cierra' : ''), p, dtx('Esquina ', 'Corner ') + (i + 1));
      verts.push(m);
      m.on('dragstart', drawKeep);
      m.on('drag', function () { var l = m.getLngLat(); drawPts[i] = [l.lng, l.lat]; follow(m); });
      m.on('dragend', function () { drawSel = i; drawHandles(); });
      // without dragging: with the keyboard, 1 m with each arrow (10 m with Shift)
      m.getElement().tabIndex = 0; m.getElement().setAttribute('role', 'button'); m.getElement().setAttribute('aria-label', dtx('Esquina ', 'Corner ') + (i + 1) + dtx(', flechas para mover', ', arrows to move'));
      m.getElement().addEventListener('keydown', function (e) {
        var d = { ArrowUp: [0, 1], ArrowDown: [0, -1], ArrowLeft: [-1, 0], ArrowRight: [1, 0] }[e.key];
        if (e.key === 'Enter') { e.preventDefault(); m.getElement().click(); return; }
        if (!d) return;
        e.preventDefault(); e.stopPropagation(); if (!e.repeat) drawKeep();
        var k = (e.shiftKey ? 10 : 1) / 111320, q = drawPts[i];
        drawPts[i] = [q[0] + d[0] * k / Math.cos(q[1] * Math.PI / 180), q[1] + d[1] * k];
        m.setLngLat(drawPts[i]); follow(m);
      });
      m.getElement().addEventListener('click', function () {
        if (!closed && i === 0 && drawPts.length > 2) { drawClose(); return; }
        drawSel = drawSel === i ? -1 : i; drawHandles();
      });
    });
    if (closed) {
      // with very many corners the middle ones would cover the field
      if (drawPts.length <= 60) drawPts.forEach(function (p, i) {
        var m = handle('medio', middle(i), dtx('Arrastra para agregar una esquina', 'Drag to add a corner')), l0 = null;
        mids.push(m);
        m.on('dragstart', function () { drawKeep(); });
        m.on('drag', function () {
          var l = m.getLngLat(), q = [l.lng, l.lat];
          if (!l0) { drawPts.splice(i + 1, 0, q); l0 = true; mids.forEach(function (x) { if (x !== m) x.getElement().style.display = 'none'; }); } else drawPts[i + 1] = q;
          drawRender();
        });
        m.on('dragend', function () { drawSel = l0 ? i + 1 : -1; drawHandles(); });
      });
      var from = null; cen = handle('centro', centre(), dtx('Arrastra para mover todo el terreno', 'Drag to move the whole field'));
      cen.on('dragstart', function () { drawKeep(); from = { c: centre(), p: drawPts.map(function (x) { return x.slice(); }) }; });
      cen.on('drag', function () {
        var l = cen.getLngLat(), dx = l.lng - from.c[0], dy = l.lat - from.c[1];
        drawPts = from.p.map(function (x) { return [x[0] + dx, x[1] + dy]; });
        verts.forEach(function (m, i) { m.setLngLat(drawPts[i]); }); follow(cen);
      });
      cen.on('dragend', function () { drawSel = -1; drawHandles(); });
    }
    drawRender();
  }
  function drawClose() { if (drawPts.length < 3) return; drawKeep(); closed = true; drawSel = -1; if (map) map.getCanvas().style.cursor = ''; drawHandles(); }
  function drawSave() {
    if (drawPts.length < 3 || drawCross()) return;
    var pts = drawPts.map(function (p) { return p.slice(); });
    savedPts = pts; drawStop();
    if (window.Shiny) Shiny.setInputValue('terreno_dibujo', { coords: pts }, { priority: 'event' });
  }
  function drawStop() {
    drawing = false; closed = false; drawPts = []; drawHist = []; drawSel = -1; drawHandles();
    if (map) { map.getCanvas().style.cursor = ''; map.doubleClickZoom.enable(); }
    mapNote(''); capasAplica();
    $('#saywa3d-draw, #saywa3d-change').removeClass('active');
  }
  function drawClick(e) {
    if (closed) { if (drawSel >= 0) { drawSel = -1; drawHandles(); } return; }
    // a double click also sends two clicks on the same spot: not new corners
    if (drawPts.length) {
      var last = map.project(drawPts[drawPts.length - 1]);
      if (Math.hypot(last.x - e.point.x, last.y - e.point.y) < 5) return;
    }
    drawKeep(); drawPts.push([e.lngLat.lng, e.lngLat.lat]); drawSel = -1;
    drawHandles();
  }
  function drawStart(button) {
    if (measuring) measureStop(false);
    if (informa) infoStop();
    drawing = true; mapNote(''); drawHist = []; drawSel = -1;
    map.doubleClickZoom.disable();
    $(button).addClass('active'); capasAplica();
  }
  window.saywa3dDraw = function () {
    if (!map || !ready) return;
    if (drawing) { drawStop(); return; }
    drawStart('#saywa3d-draw'); closed = false; drawPts = [];
    // from above, so every click lands where it is seen
    map.easeTo({ pitch: 0, bearing: 0, duration: 600 });
    map.getCanvas().style.cursor = 'crosshair';
    drawHandles();
  };
  // change the field that is already there: drawn, pasted or from a file
  window.saywa3dEdit = function () {
    if (!map || !ready) return;
    if (drawing) { drawStop(); return; }
    if (!savedPts || !savedPts.length) {
      mapNote(savedPts === false ? dtx('Este terreno tiene huecos o demasiados puntos: ed\u00edtalo en el archivo.', 'This field has holes or too many points: edit it in its file.') :
        dtx('Todav\u00eda no hay terreno: usa Dibujar.', 'There is no field yet: use Draw.'));
      setTimeout(function () { if (!drawing && !measuring && !informa) mapNote(''); }, 4500); return;
    }
    drawStart('#saywa3d-change'); closed = true; drawPts = savedPts.map(function (p) { return p.slice(); });
    var b = new maplibregl.LngLatBounds(); drawPts.forEach(function (p) { b.extend(p); });
    map.fitBounds(b, { padding: { top: 60, left: 50, right: 70, bottom: 130 }, maxZoom: 19, pitch: 0, bearing: 0, duration: 600 });
    drawHandles();
  };
  window.saywa3dDrawClear = function () {
    drawStop(); savedPts = null;
    if (window.Shiny) Shiny.setInputValue('terreno_dibujo', { coords: [] }, { priority: 'event' });
  };
  $(document).on('keydown', function (e) {
    if (!drawing || /INPUT|TEXTAREA|SELECT/.test(e.target.tagName)) return;
    if (e.key === 'Escape') drawStop();
    else if ((e.key === 'Delete' || e.key === 'Backspace') && drawSel >= 0) { e.preventDefault(); drawDelete(); }
    else if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === 'z') { e.preventDefault(); drawUndo(); }
  });

  // identify: what is under the click (plot, coordinates, height) --------------
  var informa = false;
  function infoClick(e) {
    var f = map.queryRenderedFeatures(e.point, { layers: ['plots-flat', 'plots-3d'] }), l = [];
    var en = document.documentElement.getAttribute('data-lang') === 'en';
    if (f.length) l.push((en ? 'Plot ' : 'Parcela ') + f[0].properties.label + (f[0].properties.value ? ' \u2022 ' + f[0].properties.value : ''));
    l.push(e.lngLat.lat.toFixed(6) + ', ' + e.lngLat.lng.toFixed(6));
    if (window.saywaUtm) { var u = window.saywaUtm(e.lngLat.lng, e.lngLat.lat); l.push('UTM ' + u.zona + '  ' + u.e.toFixed(1) + ' E  ' + u.n.toFixed(1) + ' N'); }
    // the relief is drawn exaggerated: the real height is without it. The map
    // answers relative to its own centre, so that one is added back
    var h = map.queryTerrainElevation ? map.queryTerrainElevation(e.lngLat) : null;
    if (h !== null) h += (map.transform && map.transform.elevation) || 0;
    if (h) l.push((en ? 'Height ~' : 'Altura ~') + Math.round(h / (curExag || 1)) + (en ? ' m a.s.l. (relief)' : ' m s. n. m. (relieve)'));
    var d = document.createElement('div'); d.className = 'saywa-dato';
    l.forEach(function (x) { var p = document.createElement('div'); p.textContent = x; d.appendChild(p); });
    new maplibregl.Popup({ maxWidth: '300px' }).setLngLat(e.lngLat).setDOMContent(d).addTo(map);
  }
  function infoStop() { informa = false; $('#saywa3d-info').removeClass('active'); mapNote(''); }
  window.saywa3dInfo = function () {
    if (!map || !ready) return;
    if (informa) { infoStop(); return; }
    if (drawing) drawStop();
    if (measuring) measureStop(false);
    informa = true; $('#saywa3d-info').addClass('active');
    mapNote(document.documentElement.getAttribute('data-lang') === 'en' ? 'Click any point to see its data. Esc to leave.' : 'Clic en cualquier punto para ver sus datos. Esc para salir.');
  };
  $(document).on('keydown', function (e) { if (e.key === 'Escape' && informa) infoStop(); });

  // measure distances ---------------------------------------------------------
  var measuring = false, measPts = [];
  function hav(a, b) {
    var R = 6371008.8, r = Math.PI / 180;
    var dl = (b[1] - a[1]) * r, dn = (b[0] - a[0]) * r;
    var h = Math.sin(dl / 2) * Math.sin(dl / 2) +
      Math.cos(a[1] * r) * Math.cos(b[1] * r) * Math.sin(dn / 2) * Math.sin(dn / 2);
    return 2 * R * Math.asin(Math.sqrt(h));
  }
  function fmtLen(m) { return m >= 1000 ? (m / 1000).toFixed(2) + ' km' : m.toFixed(1) + ' m'; }
  function measureRender() {
    if (!map || !map.getSource('measure')) return;
    var f = measPts.map(function (p) {
      return { type: 'Feature', properties: {}, geometry: { type: 'Point', coordinates: p } };
    });
    if (measPts.length >= 2) f.push({ type: 'Feature', properties: {},
      geometry: { type: 'LineString', coordinates: measPts } });
    map.getSource('measure').setData({ type: 'FeatureCollection', features: f });
    var tot = 0, last = 0;
    for (var i = 1; i < measPts.length; i++) { last = hav(measPts[i - 1], measPts[i]); tot += last; }
    mapNote(measPts.length < 2 ? 'Medir: clic en el primer punto y en los siguientes. Doble clic termina; Esc borra.' :
      'Distancia total: ' + fmtLen(tot) + ' \u00b7 \u00faltimo tramo: ' + fmtLen(last) +
      ' \u00b7 ' + (measPts.length - 1) + ' tramo(s). Doble clic termina; Esc borra.');
  }
  function measureClick(e) {
    if (measPts.length) {
      var lp = map.project(measPts[measPts.length - 1]);
      if (Math.hypot(lp.x - e.point.x, lp.y - e.point.y) < 5) return;
    }
    measPts.push([e.lngLat.lng, e.lngLat.lat]);
    measureRender();
  }
  function measureStop(keep) {
    measuring = false;
    if (!keep) { measPts = []; if (map && map.getSource('measure')) map.getSource('measure').setData(EMPTY); mapNote(''); }
    if (map) { map.getCanvas().style.cursor = ''; map.doubleClickZoom.enable(); }
    $('#saywa3d-measure').removeClass('active');
  }
  window.saywa3dMeasure = function () {
    if (!map || !ready) return;
    if (measuring) { measureStop(false); return; }
    if (drawing) drawStop();
    if (informa) infoStop();
    measuring = true; measPts = [];
    map.doubleClickZoom.disable();
    map.getCanvas().style.cursor = 'crosshair';
    $('#saywa3d-measure').addClass('active');
    measureRender();
    map.once('dblclick', function () { if (measuring) measureStop(true); });
  };
  $(document).on('keydown', function (e) { if (e.key === 'Escape' && measuring) measureStop(false); });

  // older images (Esri World Imagery Wayback) to compare dates ------------------
  var wayback = null, wbCurrent = '', wbOther = '';
  function setSat(url) {
    if (!map || !map.getSource('sat')) return;
    ['sat', 'fondo'].forEach(function (k) { map.getSource(k).setTiles(url ? [url] : dos(TILES.sat)); });
    map.setLayoutProperty('sathi', 'visibility', (!url && curBase === 'sat' && !lightMode()) ? 'visible' : 'none');
  }
  window.saywa3dWaybackLoad = function () {
    var sel = document.getElementById('saywa3d-wayback');
    if (!sel || wayback) return;
    sel.innerHTML = '<option value="">Cargando fechas...</option>';
    fetch('https://s3-us-west-2.amazonaws.com/config.maptiles.arcgis.com/waybackconfig.json')
      .then(function (r) { return r.json(); })
      .then(function (cfg) {
        wayback = Object.keys(cfg).map(function (k) {
          var t = cfg[k].itemTitle || '', m = t.match(/(\d{4}-\d{2}-\d{2})/);
          return { url: (cfg[k].itemURL || '').replace('{level}', '{z}').replace('{row}', '{y}').replace('{col}', '{x}'),
                   date: m ? m[1] : t };
        }).filter(function (w) { return w.url; })
          .sort(function (a, b) { return a.date < b.date ? 1 : -1; });
        sel.innerHTML = '<option value="">Imagen actual</option>' + wayback.map(function (w) {
          return '<option value="' + w.url + '">' + w.date + '</option>';
        }).join('');
      })
      .catch(function () {
        sel.innerHTML = '<option value="">Sin archivo de fechas (red)</option>';
        wayback = null;
      });
  };
  window.saywa3dWaybackSet = function (url) {
    wbCurrent = url || '';
    if (wbCurrent) wbOther = wbCurrent;
    setSat(wbCurrent);
    mapNote(wbCurrent ? 'Imagen de ' + $('#saywa3d-wayback option:selected').text() +
            ' (Esri Wayback). \u21c4 alterna con la actual.' : '');
  };
  window.saywa3dWaybackSwap = function () {
    if (!wbOther) { mapNote('Elige primero una fecha en "Imagen".'); return; }
    var sel = document.getElementById('saywa3d-wayback');
    var next = wbCurrent ? '' : wbOther;
    if (sel) sel.value = next;
    window.saywa3dWaybackSet(next);
    if (!next) wbOther = wbOther;
  };

  window.saywa3dView = function (mode) {
    if (!map) return;
    if (mode === 'top') map.easeTo({ pitch: 0, bearing: 0, duration: 900 });
    else map.easeTo({ pitch: inclina(), bearing: -25, duration: 900 });
  };

  // PNG of the current 3D view (thesis figures): the canvas is read right
  // after a frame is drawn, so it is not blank
  window.saywa3dPhoto = function () {
    if (!map || !ready) return;
    map.once('render', function () {
      var url;
      try { url = map.getCanvas().toDataURL('image/png'); }
      catch (e) { console.warn('saywa: no se pudo capturar la vista 3D', e); return; }
      var a = document.createElement('a');
      a.href = url;
      a.download = 'saywa_vista3d.png';
      document.body.appendChild(a); a.click(); a.remove();
    });
    map.triggerRepaint();
  };

  $(document).on('change', 'input[name=base_map]', function () { if (map && ready) ponBase(baseKey(this.value)); });

  // Enter in the search box or the coordinates box runs the search
  $(document).on('keydown', '#place, #coords_paste', function (e) {
    if (e.key === 'Enter') {
      e.preventDefault();
      // send the typed text first, so the server does not search the old one
      if (window.Shiny) Shiny.setInputValue(this.id, this.value);
      $(this.id === 'place' ? '#place_go' : '#coords_go').click();
    }
  });

  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('saywa3d', function (d) {
      pending = d;
      update();
    });
    // a place was searched, pasted or typed: go there at once, from top view
    // (the tilt comes back when the plots arrive and the camera fits them)
    // the Sentinel-2 scene of this place, found by R (as for the NDVI sheet)
    // corners of the field that R holds, to change them with "Editar"; false if it
    // has holes or too many of them
    Shiny.addCustomMessageHandler('saywa3dcampo', function (d) { savedPts = d.no ? false : (d.coords || null); if (savedPts && window.saywaCampoListo) window.saywaCampoListo(); });
    // another place: the date found before is not of here
    Shiny.addCustomMessageHandler('saywa3dbusca', function (d) { esperaEscena = true; muestraIndice(); });
    Shiny.addCustomMessageHandler('saywa3dscene', function (sc) {
      lastScene = (sc && sc.id !== undefined && sc.id !== null) ? sc : null;
      if (map) whenLoaded(map, lastScene);
    });
    Shiny.addCustomMessageHandler('saywa3ddron', function (d) {
      lastDron = (d && d.url) ? d : null;
      dronImg = lastDron ? new Promise(function (ok, mal) {
        var im = new Image(); im.onload = function () { ok(im); }; im.onerror = mal; im.src = lastDron.url;
      }) : null;
      if (map) dronWhenLoaded(map);
    });
    Shiny.addCustomMessageHandler('saywa3dfly', function (d) {
      var c = [Number(d.lon), Number(d.lat)];
      if (!isFinite(c[0]) || !isFinite(c[1])) return;
      if (pending) pending.origin = c;
      if (map && ready) {
        map.stop();
        map.jumpTo({ center: c, zoom: d.zoom || 17, pitch: 0, bearing: 0 });
        map.once('idle', function () {
          var lt = lightMode();
          tiltTo(lt, 1200);
        });
      }
    });
  });
  // the Terreno tab was hidden when the data arrived: build the map once it shows
  $(document).on('shown.bs.tab', function () { setTimeout(update, 80); });
  // hidden behind another tab it is not measured: that stopped the page (update() does it on coming back)
  $(window).on('resize', function () { if (map && visible()) map.resize(); });
})();
