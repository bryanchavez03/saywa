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

  var TILES = {
    sat: 'https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}',
    topo: 'https://server.arcgisonline.com/ArcGIS/rest/services/World_Topo_Map/MapServer/tile/{z}/{y}/{x}',
    // NDVI of Sentinel-2 (10 m, latest images), colored by Esri as in ArcGIS
    ndvi: 'https://sentinel.arcgis.com/arcgis/rest/services/Sentinel2/ImageServer/exportImage' +
          '?bbox={bbox-epsg-3857}&bboxSR=3857&imageSR=3857&size=256,256&format=png&f=image' +
          '&interpolation=RSP_BilinearInterpolation' +
          '&mosaicRule=' + encodeURIComponent('{"mosaicMethod":"esriMosaicAttribute","sortField":"acquisitiondate","ascending":false,"where":"cloudcover < 0.1"}') +
          '&renderingRule=' + encodeURIComponent('{"rasterFunction":"NDVI Colormap"}')
  };
  var EMPTY = { type: 'FeatureCollection', features: [] };

  function baseKey(b) {
    return b === 'Esri.WorldTopoMap' ? 'topo' : b === 'Sentinel2.NDVI' ? 'ndvi' : 'sat';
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
        '<small>Sentinel-2 \u00b7 10 m \u00b7 \u00faltimas im\u00e1genes</small>';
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
    if (map) { map.remove(); map = null; }
    ready = false; markers = []; shownKey = null;
    curExag = d.exag || 1.5; curBase = baseKey(d.base); origin0 = d.origin;

    var opts = {
      container: 'map3d',
      style: {
        version: 8,
        sources: {
          // zoom 17 exists everywhere; above it MapLibre enlarges it
          // tileSize 128: each 256 px Esri tile is drawn at half size, so MapLibre asks
          // for one zoom level more detail (sharper image when the view is tilted)
          sat: { type: 'raster', tileSize: 128, maxzoom: 17, tiles: [TILES[curBase === 'topo' ? 'topo' : 'sat']],
                 attribution: 'Esri, Maxar, Earthstar Geographics, ESA Sentinel-2' },
          // sharper tiles only where Esri has them; missing ones fail quietly
          sathi: { type: 'raster', tileSize: 256, minzoom: 18, maxzoom: 19,
                   tiles: [TILES.sat + '?blankTile=false'] },
          // NDVI: Sentinel-2 pixels are 10 m; tiles stop at z14 (~10 m per pixel) and
          // MapLibre blends them smoothly above that, over the satellite image
          ndvi: { type: 'raster', tileSize: 256, maxzoom: 14, tiles: [TILES.ndvi],
                  attribution: 'NDVI: ESA Sentinel-2 (Esri)' },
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
                   layout: { visibility: curBase === 'topo' ? 'none' : 'visible' } },
                 { id: 'ndvi', type: 'raster', source: 'ndvi',
                   layout: { visibility: curBase === 'ndvi' ? 'visible' : 'none' },
                   paint: { 'raster-opacity': 0.72, 'raster-resampling': 'linear',
                            'raster-fade-duration': 0 } }]
      },
      // 75 deg instead of 85: near the horizon MapLibre asked for hundreds of
      // far tiles (image + relief) at every move, and that was the lag
      maxPitch: 75, maxZoom: 21, pitch: 0,
      pixelRatio: Math.min(window.devicePixelRatio || 1, 2),
      maxTileCacheSize: 400, fadeDuration: 0, refreshExpiredTiles: false
    };
    if (d.bounds) {
      opts.bounds = [[d.bounds[0], d.bounds[1]], [d.bounds[2], d.bounds[3]]];
      opts.fitBoundsOptions = { padding: 90, maxZoom: 20 };
    } else {
      opts.center = d.origin; opts.zoom = 17;
    }
    map = new maplibregl.Map(opts);

    map.on('error', function () {});   // missing high-zoom tiles are expected
    map.on('zoom', sizeLabels);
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
      map.addSource('origin', { type: 'geojson', data: EMPTY });
      map.addLayer({ id: 'origin', type: 'circle', source: 'origin',
        paint: { 'circle-radius': 6, 'circle-color': '#C0392B',
                 'circle-stroke-color': '#ffffff', 'circle-stroke-width': 2 } });

      if (map.setSky) {
        try {
          map.setSky({ 'sky-color': '#8db8e8', 'horizon-color': '#dfe9f3',
                       'sky-horizon-blend': 0.6, 'horizon-fog-blend': 0.4,
                       'fog-color': '#dfe9f3', 'fog-ground-blend': 0.6 });
        } catch (e) {}
      }

      map.on('click', function (e) {
        var f = map.queryRenderedFeatures(e.point, { layers: ['plots-flat', 'plots-3d'] });
        if (f.length) {
          var p = f[0].properties;
          new maplibregl.Popup({ closeButton: false })
            .setLngLat(e.lngLat).setText(p.label + (p.value ? ' • ' + p.value : '')).addTo(map);
        } else if (window.Shiny) {
          // a click outside the plots sets the corner of plot 1
          Shiny.setInputValue('map3d_click', { lat: e.lngLat.lat, lng: e.lngLat.lng },
                              { priority: 'event' });
        }
      });

      ready = true;
      apply(pending || d);
      map.easeTo({ pitch: 62, bearing: -25, duration: 2200 });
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
      curBase = b;
      map.getSource('sat').setTiles([TILES[b === 'topo' ? 'topo' : 'sat']]);
      map.setLayoutProperty('sathi', 'visibility', b === 'topo' ? 'none' : 'visible');
      map.setLayoutProperty('ndvi', 'visibility', b === 'ndvi' ? 'visible' : 'none');
    }
    ndviLegend(curBase === 'ndvi');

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
                        { padding: 90, maxZoom: 20, animate: false });
        } else {
          map.jumpTo({ center: d.origin, zoom: 17 });
        }
        origin0 = d.origin;
        map.once('idle', function () {
          map.easeTo({ pitch: pitch || 62, bearing: pitch ? bearing : -25, duration: 1500 });
        });
      } else if (d.bounds) {
        map.fitBounds([[d.bounds[0], d.bounds[1]], [d.bounds[2], d.bounds[3]]],
                      { padding: 90, maxZoom: 20, pitch: pitch,
                        bearing: bearing, duration: 800 });
      } else {
        map.easeTo({ center: d.origin, duration: 800 });
      }
    }
  }

  function update() {
    if (!pending || !visible()) return;
    // the map is built once; moving to another region is a jump (see apply)
    if (!map) {
      create(pending);
    } else {
      map.resize();
      if (ready) apply(pending);
    }
  }

  // buttons of the map bar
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
  });
  // the Terreno tab was hidden when the data arrived: build the map once it shows
  $(document).on('shown.bs.tab', function () { setTimeout(update, 80); });
  $(window).on('resize', function () { if (map) map.resize(); });
})();
