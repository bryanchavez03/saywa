// SAYWA: vista 3D estilo Google Earth (MapLibre GL + relieve AWS Terrain Tiles)
//
// The map is created already centered on the experiment and created again
// when the experiment moves: jumping far over terrain (e.g. from the Andes to
// the coast) leaves the camera at a wrong height and the plots too small.
(function () {
  var map = null, ready = false, pending = null, markers = [], mapKey = null;

  function visible() {
    var el = document.getElementById('map3d');
    return !!(el && window.maplibregl && el.offsetWidth > 0 && el.offsetHeight > 0);
  }

  function create(d) {
    if (map) { map.remove(); map = null; }
    ready = false;
    markers = [];
    mapKey = d.key;
    var b = d.bounds;

    map = new maplibregl.Map({
      container: 'map3d',
      style: {
        version: 8,
        sources: {
          // base imagery: zoom 17 exists everywhere; above it MapLibre enlarges it
          sat: {
            type: 'raster', tileSize: 256, maxzoom: 17,
            tiles: ['https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}'],
            attribution: 'Esri, Maxar, Earthstar Geographics'
          },
          // sharper tiles only where Esri has them (missing ones fail quietly
          // instead of showing "Map data not yet available")
          sathi: {
            type: 'raster', tileSize: 256, minzoom: 18, maxzoom: 19,
            tiles: ['https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}?blankTile=false']
          },
          dem: {
            type: 'raster-dem', tileSize: 256, maxzoom: 15, encoding: 'terrarium',
            tiles: ['https://s3.amazonaws.com/elevation-tiles-prod/terrarium/{z}/{x}/{y}.png'],
            attribution: 'Terrain Tiles (AWS)'
          }
        },
        layers: [{ id: 'sat', type: 'raster', source: 'sat' },
                 { id: 'sathi', type: 'raster', source: 'sathi', minzoom: 17.5 }]
      },
      bounds: [[b[0], b[1]], [b[2], b[3]]],
      fitBoundsOptions: { padding: 90, maxZoom: 20 },
      maxPitch: 85, maxZoom: 21
    });

    // missing high-zoom tiles are expected: do not flood the console
    map.on('error', function () {});
    map.addControl(new maplibregl.NavigationControl({ visualizePitch: true }));
    map.addControl(new maplibregl.ScaleControl({ unit: 'metric' }), 'bottom-left');
    map.on('click', 'plots-3d', popup);
    map.on('click', 'plots-flat', popup);

    map.on('load', function () {
      map.setTerrain({ source: 'dem', exaggeration: d.exag || 1.5 });
      if (map.setSky) {
        try {
          map.setSky({ 'sky-color': '#8db8e8', 'horizon-color': '#dfe9f3',
                       'sky-horizon-blend': 0.6, 'horizon-fog-blend': 0.4,
                       'fog-color': '#dfe9f3', 'fog-ground-blend': 0.6 });
        } catch (e) {}
      }
      ready = true;
      draw(pending || d);
      // fly in tilted, like Google Earth
      map.easeTo({ pitch: 62, bearing: -25, duration: 2200 });
    });
  }

  function popup(e) {
    var p = e.features[0].properties;
    var txt = p.label + (p.value ? ' • ' + p.value : '');
    new maplibregl.Popup({ closeButton: false }).setLngLat(e.lngLat).setText(txt).addTo(map);
  }

  function clear() {
    ['plots-3d', 'plots-flat', 'plots-line', 'origin'].forEach(function (id) {
      if (map.getLayer(id)) map.removeLayer(id);
    });
    ['plots', 'origin'].forEach(function (id) {
      if (map.getSource(id)) map.removeSource(id);
    });
    markers.forEach(function (m) { m.remove(); });
    markers = [];
  }

  function draw(d) {
    clear();
    map.setTerrain({ source: 'dem', exaggeration: d.exag || 1.5 });
    map.addSource('plots', { type: 'geojson', data: JSON.parse(d.geojson) });

    if (d.var) {
      // plots raised as 3D blocks, height proportional to the variable
      map.addLayer({
        id: 'plots-3d', type: 'fill-extrusion', source: 'plots',
        paint: {
          'fill-extrusion-color': ['get', 'color'],
          'fill-extrusion-height': ['get', 'h'],
          'fill-extrusion-base': 0,
          'fill-extrusion-opacity': 0.9,
          'fill-extrusion-vertical-gradient': true
        }
      });
    } else {
      // plots painted on the ground: draped over the relief
      map.addLayer({
        id: 'plots-flat', type: 'fill', source: 'plots',
        paint: { 'fill-color': ['get', 'color'], 'fill-opacity': 0.6 }
      });
    }
    map.addLayer({
      id: 'plots-line', type: 'line', source: 'plots',
      paint: { 'line-color': '#ffffff', 'line-width': 1.4, 'line-opacity': 0.9 }
    });

    map.addSource('origin', { type: 'geojson', data: {
      type: 'Feature', properties: {},
      geometry: { type: 'Point', coordinates: d.origin } } });
    map.addLayer({
      id: 'origin', type: 'circle', source: 'origin',
      paint: { 'circle-radius': 6, 'circle-color': '#C0392B',
               'circle-stroke-color': '#ffffff', 'circle-stroke-width': 2 }
    });

    (d.labels || []).forEach(function (txt, i) {
      var el = document.createElement('div');
      el.className = 'saywa-3d-label';
      el.textContent = txt;
      markers.push(new maplibregl.Marker({ element: el })
        .setLngLat([d.lng[i], d.lat[i]]).addTo(map));
    });
  }

  function update() {
    if (!pending || !visible()) return;
    if (!map || pending.key !== mapKey) {
      create(pending);
    } else {
      map.resize();
      if (ready) draw(pending);
    }
  }

  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('saywa3d', function (d) {
      pending = d;
      update();
    });
  });

  // the panel was hidden when the data arrived: build the map once it shows
  $(document).on('shiny:inputchanged', function (e) {
    if (e.name === 'view' && e.value === '3d') setTimeout(update, 80);
  });
  $(document).on('shown.bs.tab', function () { setTimeout(update, 80); });
})();
