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

  var TILES = {
    sat: 'https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}',
    topo: 'https://server.arcgisonline.com/ArcGIS/rest/services/World_Topo_Map/MapServer/tile/{z}/{y}/{x}',
    // NDVI of Sentinel-2 (10 m, latest images), colored by Esri as in ArcGIS
    ndvi: 'https://sentinel.arcgis.com/arcgis/rest/services/Sentinel2/ImageServer/exportImage' +
          '?bbox={bbox-epsg-3857}&bboxSR=3857&imageSR=3857&size=256,256&format=png&f=image' +
          '&interpolation=RSP_BilinearInterpolation' +
          // least cloudy images (the service keeps the last 14 months), one over
          // the other until the view is covered: the latest image alone is a
          // strip and left half the map without NDVI
          '&mosaicRule=' + encodeURIComponent('{"mosaicMethod":"esriMosaicAttribute","sortField":"cloudcover","ascending":true,"where":"cloudcover < 0.3"}') +
          '&renderingRule=' + encodeURIComponent('{"rasterFunction":"NDVI Colormap"}')
  };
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
  function dronTile(params) {
    var p = params.url.replace(/^sdron:\/\/[^/]*\//, '').split('/').map(Number), n = Math.pow(2, p[0]), T = 256;
    return dronImg.then(function (im) {
      var a = merc(lastDron.esquinas[0]), b = merc(lastDron.esquinas[2]);
      var k = T * n, cv = document.createElement('canvas');
      cv.width = cv.height = T;
      cv.getContext('2d').drawImage(im, a[0] * k - p[1] * T, a[1] * k - p[2] * T, (b[0] - a[0]) * k, (b[1] - a[1]) * k);
      return new Promise(function (ok, mal) {
        cv.toBlob(function (bl) { if (bl) bl.arrayBuffer().then(function (d) { ok({ data: d }); }); else mal(new Error('dron')); });
      });
    });
  }
  function applyDron(m) {
    if (!m || m !== map) return;
    if (m.getLayer('dron')) m.removeLayer('dron');
    if (m.getSource('dron')) m.removeSource('dron');
    if (!lastDron) return;
    if (!dronProto) { maplibregl.addProtocol('sdron', dronTile); dronProto = true; }
    var e = lastDron.esquinas;
    m.addSource('dron', { type: 'raster', tileSize: 256, minzoom: 12, maxzoom: 22,
      tiles: ['sdron://' + Date.now() + '/{z}/{x}/{y}'], bounds: [e[0][0], e[2][1], e[2][0], e[0][1]],
      attribution: 'Foto del dron' });
    m.addLayer({ id: 'dron', type: 'raster', source: 'dron',
      paint: { 'raster-fade-duration': 0, 'raster-resampling': 'linear' } },
      m.getLayer('plots-flat') ? 'plots-flat' : undefined);
  }
  function dronWhenLoaded(m) {
    if (ready && m === map) applyDron(m); else m.once('load', function () { applyDron(m); });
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

    var opts = {
      container: 'map3d',
      style: {
        version: 8,
        sources: {
          // zoom 17 exists everywhere; above it MapLibre enlarges it
          // tileSize 128: each 256 px Esri tile is drawn at half size, so MapLibre asks
          // for one zoom level more detail (sharper image when the view is tilted)
          sat: { type: 'raster', tileSize: light ? 256 : 128, maxzoom: 17, tiles: [TILES[curBase === 'topo' ? 'topo' : 'sat']],
                 attribution: 'Esri, Maxar, Earthstar Geographics, ESA Sentinel-2' },
          // sharper tiles only where Esri has them; missing ones fail quietly
          sathi: { type: 'raster', tileSize: 256, minzoom: 18, maxzoom: 19,
                   tiles: [TILES.sat + '?blankTile=false'] },
          // NDVI: Sentinel-2 pixels are 10 m; tiles stop at z14 (~10 m per pixel) and
          // MapLibre blends them smoothly above that, over the satellite image
          ndvi: { type: 'raster', tileSize: 256, maxzoom: 14, tiles: [TILES.ndvi],
                  attribution: 'NDVI: ESA Sentinel-2 (Esri)' },
          agri: { type: 'raster', tileSize: 256, maxzoom: 14, tiles: [TILES.agri],
                  attribution: 'ESA Sentinel-2 (Esri)' },
          cir: { type: 'raster', tileSize: 256, maxzoom: 14, tiles: [TILES.cir],
                 attribution: 'ESA Sentinel-2 (Esri)' },
          // relief: Mapterhorn (Copernicus DEM, ~30 m; open, no key, the source in the
          // MapLibre docs). The AWS bucket is blocked on some campus networks
          // maxzoom 12: Mapterhorn is ~30 m (zoom 12) in Peru; without it the map
          // asks for zoom 18-20 relief tiles that do not exist and goes blank
          dem: { type: 'raster-dem', tileSize: 512, maxzoom: 12, encoding: 'terrarium',
                 tiles: ['https://tiles.mapterhorn.com/{z}/{x}/{y}.webp'],
                 attribution: '&copy; Mapterhorn' }
        },
        layers: [{ id: 'sat', type: 'raster', source: 'sat' },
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
      pixelRatio: light ? 1 : Math.min(window.devicePixelRatio || 1, 2),
      maxTileCacheSize: light ? 150 : 400, fadeDuration: 0, refreshExpiredTiles: false,
      antialias: !light
    };
    if (d.bounds) {
      opts.bounds = [[d.bounds[0], d.bounds[1]], [d.bounds[2], d.bounds[3]]];
      opts.fitBoundsOptions = { padding: 90, maxZoom: 18.5 };
    } else {
      opts.center = d.origin; opts.zoom = 17;
    }
    try {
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
      var mp = map.getZoom() > 18 ? 50 : basePitch;
      if (map.getMaxPitch() !== mp) map.setMaxPitch(mp);
    });
    // DOM labels are moved one by one on every frame over the relief: hide
    // them while the camera moves and show them again when it stops
    map.on('movestart', function () { moving = true; showLabels(false); });
    map.on('moveend', function () { moving = false; sizeLabels(); });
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

      map.on('click', function (e) {
        if (drawing) { drawClick(e); return; }
        if (measuring) { measureClick(e); return; }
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
      if (lastDron) applyDron(map);
      // Tilt to the 3D view only once the tiles are in. Tilting over a relief
      // whose DEM/imagery has not arrived (slow network, blocking VPN) shows a
      // "smeared" horizon; staying flat until 'idle' avoids it. If the tiles
      // never load, the map just stays flat and the user can tilt by hand.
      var tilt = function () {
        map.easeTo({ pitch: light ? 45 : 62, bearing: -25, duration: light ? 0 : 2200 });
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
    var show = px >= 24 && !moving;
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

  function apply(d) {
    // relief and base map: only when they change
    if ((d.exag || 1.5) !== curExag) {
      curExag = d.exag || 1.5;
      map.setTerrain({ source: 'dem', exaggeration: curExag });
    }
    var b = baseKey(d.base);
    if (b !== curBase) {
      // the image under the NDVI is the same satellite image: only a change
      // between satellite and topographic reloads it (a reload of every tile
      // at once, plus the NDVI ones, froze slower computers)
      var wasTopo = curBase === 'topo', isTopo = b === 'topo';
      curBase = b;
      if (wasTopo !== isTopo) map.getSource('sat').setTiles([TILES[isTopo ? 'topo' : 'sat']]);
      // sharp zoom 18-19 tiles only for the plain satellite view and never in
      // light mode (under the NDVI they are hardly seen and cost many requests)
      map.setLayoutProperty('sathi', 'visibility', (b === 'sat' && !lightMode()) ? 'visible' : 'none');
      map.setLayoutProperty('ndvi', 'visibility', b === 'ndvi' ? 'visible' : 'none');
      map.setLayoutProperty('agri', 'visibility', b === 'agri' ? 'visible' : 'none');
      map.setLayoutProperty('cir', 'visibility', b === 'cir' ? 'visible' : 'none');
    }
    ndviLegend(curBase === 'ndvi');
    // over an index only the outline: a filling changes its colours
    var indice = curBase === 'ndvi' || curBase === 'agri' || curBase === 'cir';
    map.setPaintProperty('plots-flat', 'fill-opacity', indice ? 0 : 0.6);
    map.setPaintProperty('draw-fill', 'fill-opacity', indice ? 0 : 0.25);

    var geo = d.geojson || '';
    if (geo !== lastGeo) {
      lastGeo = geo;
      map.getSource('plots').setData(geo ? JSON.parse(geo) : EMPTY);
    }
    map.setLayoutProperty('plots-flat', 'visibility', d.var ? 'none' : 'visible');
    map.setLayoutProperty('plots-3d', 'visibility', d.var ? 'visible' : 'none');
    map.getSource('origin').setData({ type: 'Feature', properties: {},
      geometry: { type: 'Point', coordinates: d.origin } });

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
                        { padding: 90, maxZoom: 18.5, animate: false });
        } else {
          map.jumpTo({ center: d.origin, zoom: 17 });
        }
        origin0 = d.origin;
        map.once('idle', function () {
          map.easeTo({ pitch: pitch || 62, bearing: pitch ? bearing : -25, duration: 1500 });
        });
      } else if (d.bounds) {
        map.fitBounds([[d.bounds[0], d.bounds[1]], [d.bounds[2], d.bounds[3]]],
                      { padding: 90, maxZoom: 18.5, pitch: pitch,
                        bearing: bearing, duration: 800 });
      } else {
        map.easeTo({ center: d.origin, duration: 800 });
      }
    }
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

  // draw the field on the image ------------------------------------------------
  // click on each corner; double click, or a click on the first point,
  // closes it; Esc cancels. The polygon goes to R (input$terreno_dibujo).
  var drawing = false, drawPts = [];
  function drawRender() {
    if (!map || !map.getSource('draw')) return;
    var feats = drawPts.map(function (p) {
      return { type: 'Feature', properties: {}, geometry: { type: 'Point', coordinates: p } };
    });
    if (drawPts.length >= 2) feats.push({ type: 'Feature', properties: {},
      geometry: { type: 'LineString', coordinates: drawPts } });
    if (drawPts.length >= 3) feats.push({ type: 'Feature', properties: {},
      geometry: { type: 'Polygon', coordinates: [drawPts.concat([drawPts[0]])] } });
    map.getSource('draw').setData({ type: 'FeatureCollection', features: feats });
  }
  function drawFinish() {
    if (drawPts.length < 3) return;
    var pts = drawPts.slice();
    drawStop();
    if (window.Shiny) Shiny.setInputValue('terreno_dibujo', { coords: pts }, { priority: 'event' });
  }
  function drawStop() {
    drawing = false; drawPts = []; drawRender();
    if (map) { map.getCanvas().style.cursor = ''; map.doubleClickZoom.enable(); }
    mapNote('');
    $('#saywa3d-draw').removeClass('active');
  }
  function drawClick(e) {
    if (drawPts.length >= 3) {
      var first = map.project(drawPts[0]);
      if (Math.hypot(first.x - e.point.x, first.y - e.point.y) < 12) { drawFinish(); return; }
    }
    // a double click also sends two clicks on the same spot: not new corners
    if (drawPts.length) {
      var last = map.project(drawPts[drawPts.length - 1]);
      if (Math.hypot(last.x - e.point.x, last.y - e.point.y) < 5) return;
    }
    drawPts.push([e.lngLat.lng, e.lngLat.lat]);
    drawRender();
  }
  window.saywa3dDraw = function () {
    if (!map || !ready) return;
    if (drawing) { drawStop(); return; }
    drawing = true; drawPts = [];
    // from above, so every click lands where it is seen
    map.easeTo({ pitch: 0, bearing: 0, duration: 600 });
    map.doubleClickZoom.disable();
    map.getCanvas().style.cursor = 'crosshair';
    $('#saywa3d-draw').addClass('active');
    mapNote('Dibuja tu terreno: clic en cada esquina; doble clic o clic en el primer punto para cerrar. Esc cancela.');
    map.once('dblclick', function () { if (drawing) drawFinish(); });
  };
  window.saywa3dDrawClear = function () {
    drawStop();
    if (window.Shiny) Shiny.setInputValue('terreno_dibujo', { coords: [] }, { priority: 'event' });
  };
  $(document).on('keydown', function (e) { if (e.key === 'Escape' && drawing) drawStop(); });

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
    map.getSource('sat').setTiles([url || TILES.sat]);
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
    else map.easeTo({ pitch: 62, bearing: -25, duration: 900 });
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
          map.easeTo({ pitch: lt ? 45 : 62, bearing: -25, duration: lt ? 0 : 1200 });
        });
      }
    });
  });
  // the Terreno tab was hidden when the data arrived: build the map once it shows
  $(document).on('shown.bs.tab', function () { setTimeout(update, 80); });
  $(window).on('resize', function () { if (map) map.resize(); });
})();
