// SAYWA: workbench of the Terreno tab. Panels that open and close, layers with
// their look, the coordinates of the pointer, and the GPS of the phone.
(function () {
  function en() { return document.documentElement.getAttribute('data-lang') === 'en'; }
  function tx(es, ing) { return en() ? ing : es; }
  function $id(i) { return document.getElementById(i); }
  function el(tag, cls, txt) {
    var e = document.createElement(tag); if (cls) e.className = cls; if (txt != null) e.textContent = txt; return e;
  }
  function movil() { return window.matchMedia('(max-width: 991px)').matches; }
  function guarda(k, v) { try { localStorage.setItem('saywa-taller-' + k, v); } catch (e) {} }
  function lee(k) { try { return localStorage.getItem('saywa-taller-' + k); } catch (e) { return null; } }
  function mapaListo() { return window.saywa3dMap || null; }

  // ---- panels ---------------------------------------------------------------
  // the workbench goes from the bar of the app to the bottom of the window
  function mide() {
    var t = $id('taller'), n = document.querySelector('.navbar'); if (!t || !t.offsetParent || !n) return;
    t.style.marginTop = '0px';
    var abajo = n.querySelector('.navbar-collapse.show, .navbar-collapse.collapsing') ? 56 : n.offsetHeight;
    var y = t.getBoundingClientRect().top + window.scrollY;
    t.style.marginTop = (abajo - y) + 'px'; t.style.setProperty('--barra', abajo + 'px');
  }
  function ajusta() { mide(); setTimeout(function () { window.dispatchEvent(new Event('resize')); }, 60); }
  function panel(id, abrir) {
    var t = $id('taller'), cls = id === 'taller-izq' ? 'izq' : 'der';
    if (!t) return;
    if (movil()) {
      // a sheet from below, one at a time
      var ya = $id(id).classList.contains('abierta');
      ['taller-izq', 'taller-der'].forEach(function (i) { $id(i).classList.remove('abierta'); });
      if (abrir === undefined ? !ya : abrir) $id(id).classList.add('abierta');
    } else {
      var cerrada = abrir === undefined ? !t.classList.contains('sin-' + cls) : !abrir;
      t.classList.toggle('sin-' + cls, cerrada);
      guarda(cls, cerrada ? '0' : '1');
      ajusta();
    }
    marca();
  }
  function marca() {
    document.querySelectorAll('[data-panel]').forEach(function (b) {
      var p = $id(b.dataset.panel); if (!p) return;
      var on = movil() ? p.classList.contains('abierta') : !$id('taller').classList.contains(b.dataset.panel === 'taller-izq' ? 'sin-izq' : 'sin-der');
      b.classList.toggle('activo', on); b.setAttribute('aria-expanded', on);
    });
  }
  // the title of a card folds it
  function plegables() {
    document.querySelectorAll('#taller .saywa-panel .saywa-card').forEach(function (c, i) {
      var h = c.querySelector('.saywa-card-title'); if (!h || h.dataset.plegable) return;
      h.dataset.plegable = '1'; h.setAttribute('role', 'button'); h.tabIndex = 0;
      var f = function () { c.classList.toggle('plegada'); h.setAttribute('aria-expanded', !c.classList.contains('plegada')); };
      h.setAttribute('aria-expanded', 'true');
      h.addEventListener('click', f);
      h.addEventListener('keydown', function (e) { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); f(); } });
    });
  }

  // ---- layers ---------------------------------------------------------------
  var elegida = 'sat';
  var LISTA = [
    { k: 'labels', es: 'N\u00fameros', ing: 'Numbers' },
    { k: 'plots', es: 'Terreno y parcelas', ing: 'Field and plots' },
    { k: 'dron', es: 'Foto del dron', ing: 'Drone photo', falta: ['S\u00fabela en la pesta\u00f1a Dron', 'Upload it in the Drone tab'] },
    { k: 'fecha', es: 'NDVI del terreno, por fecha', ing: 'NDVI of the field, by date', falta: ['Pulsa NDVI, arriba del mapa', 'Press NDVI, above the map'] },
    { k: 'ndvi', es: 'NDVI (vista r\u00e1pida)', ing: 'NDVI (quick view)', falta: ['Elige NDVI en Mapa base', 'Choose NDVI in Basemap'] },
    { k: 'sat', es: 'Imagen de fondo', ing: 'Background image' }
  ];
  var MANDOS = {
    op: ['Transparencia', 'Transparency', 0, 1], brillo: ['Brillo', 'Brightness', -1, 1],
    contraste: ['Contraste', 'Contrast', -1, 1], saturacion: ['Saturaci\u00f3n', 'Saturation', -1, 1]
  };
  function capas() {
    var c = $id('taller-capas'); if (!c || !window.saywa3dCapa) return;
    var hay = window.saywa3dHay(); c.innerHTML = '';
    LISTA.forEach(function (x) {
      var no = x.falta && !hay[x.k], v = window.saywa3dCapa(x.k);
      var fila = el('div', 'saywa-capa' + (x.k === elegida ? ' elegida' : '') + (no ? ' falta' : ''));
      var o = document.createElement('input'); o.type = 'checkbox'; o.checked = v.on && !no; o.disabled = !!no; o.id = 'capa-' + x.k;
      o.setAttribute('aria-label', tx('Mostrar ', 'Show ') + tx(x.es, x.ing));
      o.addEventListener('change', function () { window.saywa3dCapa(x.k, { on: o.checked }); });
      var b = el('button', 'saywa-capa-nombre', tx(x.es, x.ing)); b.type = 'button';
      if (no) b.appendChild(el('small', null, tx(x.falta[0], x.falta[1])));
      b.addEventListener('click', function () { if (no) return; elegida = x.k; capas(); simbologia(); });
      fila.appendChild(o); fila.appendChild(b); c.appendChild(fila);
    });
  }
  function simbologia() {
    var c = $id('taller-simbologia'); if (!c || !window.saywa3dCapa) return;
    var x = LISTA.filter(function (q) { return q.k === elegida; })[0], v = window.saywa3dCapa(elegida);
    c.innerHTML = ''; c.appendChild(el('div', 'saywa-simb-capa', tx(x.es, x.ing)));
    var hay = Object.keys(MANDOS).filter(function (m) { return v[m] !== undefined; });
    if (!hay.length) { c.appendChild(el('small', 'text-muted', tx('Esta capa solo se muestra u oculta.', 'This layer is only shown or hidden.'))); return; }
    hay.forEach(function (m) {
      var d = MANDOS[m], id = 'simb-' + m, f = el('label', 'saywa-mando'); f.htmlFor = id;
      f.appendChild(el('span', null, tx(d[0], d[1])));
      var r = document.createElement('input'), n = el('output');
      r.type = 'range'; r.id = id; r.min = d[2]; r.max = d[3]; r.step = 0.05;
      // transparency goes the other way of opacity
      r.value = m === 'op' ? 1 - v.op : v[m];
      var pon = function () { n.textContent = Math.round(r.value * 100) + (m === 'op' ? ' %' : ''); };
      r.addEventListener('input', function () { var z = {}; z[m] = m === 'op' ? 1 - r.value : Number(r.value); window.saywa3dCapa(elegida, z); pon(); });
      pon(); f.appendChild(r); f.appendChild(n); c.appendChild(f);
    });
    var b = el('button', 'btn btn-sm btn-outline-primary', tx('Valores iniciales', 'Reset')); b.type = 'button';
    b.addEventListener('click', function () {
      window.saywa3dCapa(elegida, elegida === 'sat' ? { op: 1, brillo: 0, contraste: 0, saturacion: 0 } : { op: elegida === 'ndvi' ? 0.72 : 1 }); simbologia();
    });
    c.appendChild(b);
  }

  // ---- coordinates of the pointer: WGS 84 and UTM ------------------------------
  // transverse Mercator by the series of Kr\u00fcger (better than 1 mm in the zone)
  function utm(lon, lat) {
    var z = Math.min(60, Math.floor((lon + 180) / 6) + 1), r = Math.PI / 180, f = 1 / 298.257223563, n = f / (2 - f), A = 6378137 / (1 + n) * (1 + n * n / 4 + n * n * n * n / 64);
    var a = [n / 2 - 2 * n * n / 3 + 5 * n * n * n / 16, 13 * n * n / 48 - 3 * n * n * n / 5, 61 * n * n * n / 240];
    var l = (lon - (z * 6 - 183)) * r, s = Math.sin(lat * r), e = 2 * Math.sqrt(n) / (1 + n);
    var t = Math.sinh(Math.atanh(s) - e * Math.atanh(e * s)), xi = Math.atan2(t, Math.cos(l)), et = Math.atanh(Math.sin(l) / Math.sqrt(1 + t * t));
    var E = et, N = xi;
    a.forEach(function (k, i) { var j = 2 * (i + 1); E += k * Math.cos(j * xi) * Math.sinh(j * et); N += k * Math.sin(j * xi) * Math.cosh(j * et); });
    return { zona: z + (lat < 0 ? 'S' : 'N'), e: 500000 + 0.9996 * A * E, n: (lat < 0 ? 1e7 : 0) + 0.9996 * A * N };
  }
  window.saywaUtm = utm;
  function miles(x) { return Math.round(x).toString().replace(/\B(?=(\d{3})+(?!\d))/g, ' '); }
  function estado(ll) {
    var c = $id('taller-estado'), m = mapaListo(); if (!c || !m) return;
    ll = ll || m.getCenter(); var u = utm(ll.lng, ll.lat);
    // on a screen a pixel is taken as 0.28 mm (OGC)
    var esc = 78271.517 * Math.cos(m.getCenter().lat * Math.PI / 180) / Math.pow(2, m.getZoom()) / 0.00028;
    c.textContent = '';
    [ll.lat.toFixed(6) + ', ' + ll.lng.toFixed(6), 'UTM ' + u.zona + '  ' + miles(u.e) + ' E  ' + miles(u.n) + ' N',
     tx('Escala', 'Scale') + ' ~1:' + miles(Number(esc.toPrecision(2)))].forEach(function (q) { c.appendChild(el('span', null, q)); });
  }
  var visto = null;
  function engancha() {
    var m = mapaListo(); if (!m || m === visto) return;
    visto = m;
    estado();
    m.on('mousemove', function (e) { estado(e.lngLat); });
    m.on('move', function () { estado(); });
    // in the phone the credits start folded (the "i" opens them)
    if (movil()) setTimeout(function () { var a = document.querySelector('#map3d .maplibregl-ctrl-attrib'); if (a) { a.removeAttribute('open'); a.classList.remove('maplibregl-compact-show'); } }, 400);
    m.once('load', function () { capas(); simbologia(); estado(); });
  }

  // ---- NDVI by date ---------------------------------------------------------------
  var F = null, fSel = 0, fModo = 'ndvi';
  function corta(f) {
    var m = tx('ene feb mar abr may jun jul ago set oct nov dic', 'Jan Feb Mar Apr May Jun Jul Aug Sep Oct Nov Dec').split(' '), p = f.split('-');
    return Number(p[2]) + ' ' + m[p[1] - 1] + ' ' + p[0].slice(2);
  }
  // two decimals are shown: a change smaller than that is none
  function cambio(x) { return Math.abs(x) < 0.005 ? tx('igual', 'same') : signo(x); }
  function signo(x) { return (x > 0 ? '+' : x < 0 ? '\u2212' : '') + Math.abs(x).toFixed(2); }
  function fechas() {
    var c = $id('taller-fechas'); if (!c) return;
    c.innerHTML = ''; c.classList.toggle('ver', !!F); document.querySelectorAll('.saywa-ver-fechas').forEach(function (b) { b.classList.toggle('activo', !!F); });
    if (!F) { if (window.saywa3dFecha) window.saywa3dFecha(null); capas(); return; }
    var cierra = el('button', 'saywa-fechas-x', '\u00d7'); cierra.type = 'button'; cierra.setAttribute('aria-label', tx('Cerrar', 'Close'));
    cierra.addEventListener('click', function () { F = null; fechas(); });
    if (F.falta) {
      var q = el('div', 'saywa-fechas-msj'); q.appendChild(el('strong', null, tx('Falta marcar el terreno. ', 'The field is not marked. ')));
      q.appendChild(document.createTextNode(tx('El NDVI se calcula solo dentro de \u00e9l.', 'The NDVI is computed only inside it.')));
      var bs = el('div', 'saywa-fechas-que');
      [[tx('Dibujar mi terreno', 'Draw my field'), 'btn-primary', function () { F = null; fechas(); if (window.saywa3dDraw) window.saywa3dDraw(); }],
       [tx('Pegar sus esquinas', 'Paste its corners'), 'btn-outline-primary', function () { F = null; fechas(); panel('taller-izq', true); setTimeout(function () { var e = $id('esquinas'); e.scrollIntoView({ block: 'center' }); e.focus(); }, 300); }],
       [tx('Probar con un ejemplo', 'Try an example'), 'btn-outline-primary', function () {
         F = null; fechas(); trasCampo = true;
         $('#esquinas').val('18S\n393000 8966000\n393200 8966000\n393200 8966150\n393000 8966150').trigger('change'); setTimeout(function () { $('#esquinas_go').click(); }, 400);
       }]].forEach(function (z) { var b = el('button', 'btn btn-sm ' + z[1], z[0]); b.type = 'button'; b.addEventListener('click', z[2]); bs.appendChild(b); });
      q.appendChild(bs); c.appendChild(q); c.appendChild(cierra); return;
    }
    if (F.espera || F.error) {
      c.appendChild(el('div', 'saywa-fechas-msj' + (F.espera ? ' espera' : ''), F.error || F.texto || tx('Buscando fechas sin nubes sobre tu terreno. Si hay muchas nubes puede tardar un minuto o dos.', 'Looking for clear dates over your field. With many clouds it can take a minute or two.')));
      c.appendChild(cierra); return;
    }
    var l = F.fechas; fSel = Math.min(fSel, l.length - 1); var s = l[fSel];
    if (fModo === 'dif' && !s.dif) fModo = 'ndvi';
    var h = el('div', 'saywa-fechas-cab');
    h.appendChild(el('strong', null, 'NDVI ' + s.media.toFixed(2)));
    h.appendChild(el('span', null, corta(s.fecha) + (s.dif ? ' \u00b7 ' + (Math.abs(s.cambio) < 0.005 ? tx('sin cambio', 'no change') : signo(s.cambio)) + tx(' desde ', ' since ') + corta(l[fSel - 1].fecha) : '')));
    var g = el('div', 'saywa-fechas-modo');
    [['ndvi', 'NDVI', 'NDVI'], ['dif', 'Cambio', 'Change']].forEach(function (m) {
      var b = el('button', fModo === m[0] ? 'activo' : '', tx(m[1], m[2])); b.type = 'button'; b.disabled = m[0] === 'dif' && !s.dif; b.setAttribute('aria-pressed', fModo === m[0]);
      b.addEventListener('click', function () { fModo = m[0]; fechas(); }); g.appendChild(b);
    });
    h.appendChild(g); h.appendChild(cierra); c.appendChild(h);
    var r = el('div', 'saywa-fechas-tira');
    l.forEach(function (x, i) {
      var b = el('button', 'saywa-fecha' + (i === fSel ? ' activo' : '')); b.type = 'button'; b.setAttribute('aria-pressed', i === fSel);
      var im = document.createElement('img'); im.src = x.ndvi.url; im.alt = ''; b.appendChild(im);
      b.appendChild(el('span', 'dia', corta(x.fecha))); var v = el('span', 'valor', x.media.toFixed(2));
      if (x.dif) v.appendChild(el('i', Math.abs(x.cambio) < 0.005 ? '' : x.cambio < 0 ? 'baja' : 'sube', ' ' + cambio(x.cambio)));
      b.appendChild(v); b.addEventListener('click', function () { fSel = i; fechas(); }); r.appendChild(b);
    });
    c.appendChild(r);
    // few dates: it is the clouds, not a failure
    if (l.length < 3) c.appendChild(el('div', 'saywa-fechas-pocas', tx('Solo ' + l.length + (l.length === 1 ? ' fecha' : ' fechas') + ' sin nubes sobre tu terreno, revisando desde el ' + F.desde + '.', 'Only ' + l.length + ' clear dates over your field, looking back to ' + F.desde + '.')));
    var k = el('div', 'saywa-fechas-clave ' + fModo); k.appendChild(el('span', null, fModo === 'dif' ? tx('baj\u00f3 0.3', 'down 0.3') : '0'));
    k.appendChild(el('i')); k.appendChild(el('span', null, fModo === 'dif' ? tx('subi\u00f3 0.3', 'up 0.3') : '1')); c.appendChild(k);
    window.saywa3dFecha(fModo === 'dif' ? s.dif : s.ndvi); capas();
    var a = r.querySelector('.activo'); r.scrollLeft = a.offsetLeft - r.clientWidth / 2 + a.offsetWidth / 2;
  }
  // after the example is loaded, its NDVI is asked by itself
  var trasCampo = false;
  window.saywaCampoListo = function () { if (trasCampo) { trasCampo = false; setTimeout(function () { if (!F) pideFechas(); }, 900); } };
  function pideFechas() {
    if (F) { F = null; fechas(); return; }
    if (movil()) { ['taller-izq', 'taller-der'].forEach(function (i) { $id(i).classList.remove('abierta'); }); marca(); }
    F = { espera: true }; fechas(); Shiny.setInputValue('fechas_go', Date.now(), { priority: 'event' });
  }
  $(document).on('click', '.saywa-ver-fechas', pideFechas);
  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('saywafechas', function (d) {
      if (d.avance !== undefined) {
        if (!F || !F.espera) return;
        F.texto = d.por === 'leer' ? tx('Leyendo el NDVI de ' + d.avance + ' fechas...', 'Reading the NDVI of ' + d.avance + ' dates...')
          : tx('Fechas sin nubes: ' + d.avance + ' de 6. Revisando ' + d.por + ' hacia atr\u00e1s...', 'Clear dates: ' + d.avance + ' of 6. Looking back from ' + d.por + '...');
        var z = document.querySelector('.saywa-fechas-msj.espera'); if (z) z.textContent = F.texto; return;
      }
      if (d.borra) F = null; else F = d;
      if (F && F.fechas) { fSel = F.fechas.length - 1; fModo = 'ndvi'; }
      fechas();
      if (F && F.fechas && mapaListo()) { mapaListo().resize(); var e = F.fechas[0].ndvi.esquinas; mapaListo().fitBounds([[e[3][0], e[3][1]], [e[1][0], e[1][1]]], { padding: movil() ? { top: 24, bottom: 34, left: 24, right: 72 } : { top: 66, bottom: 40, left: 70, right: 70 }, maxZoom: 18, pitch: 0, bearing: 0, duration: 700 }); }
    });
  });

  // ---- GPS --------------------------------------------------------------------
  function aviso(txt, mal) { var i = $id('gps-info'); if (i) { i.textContent = txt; i.classList.toggle('mal', !!mal); } if (mal || (movil() && !$id('taller-izq').classList.contains('abierta'))) nota(txt); }
  function nota(txt) { if (window.Shiny && Shiny.notifications) Shiny.notifications.show({ html: $('<i>').text(txt).html(), id: 'gps', duration: 6000, type: 'message' }); }
  function falla(e) {
    aviso(e.code === 1 ? tx('No diste permiso para usar la ubicaci\u00f3n. Act\u00edvalo en el candado de la barra de direcciones.', 'Location permission was denied. Turn it on in the padlock of the address bar.') :
      !navigator.maxTouchPoints ? tx('Esta computadora no tiene GPS. Busca el lugar por su nombre o pega las coordenadas; las esquinas se marcan con el celular.', 'This computer has no GPS. Search the place by name or paste its coordinates; corners are marked with the phone.') :
      tx('No se pudo leer el GPS. Sal a cielo abierto y prueba otra vez.', 'The GPS could not be read. Go out in the open and try again.'), true);
  }
  // the best of the readings of some seconds: the first one of a phone is poor
  function lectura(seg, ok) {
    if (!navigator.geolocation) { aviso(tx('Este equipo no tiene GPS.', 'This device has no GPS.'), true); return; }
    var l = [], fin = false, id = navigator.geolocation.watchPosition(function (p) {
      l.push(p.coords); aviso(tx('Leyendo GPS... error \u00b1', 'Reading GPS... error \u00b1') + Math.round(p.coords.accuracy) + ' m');
    }, function (e) { if (!l.length && !fin) { fin = true; navigator.geolocation.clearWatch(id); falla(e); } }, { enableHighAccuracy: true, maximumAge: 0, timeout: 20000 });
    setTimeout(function cierra() {
      if (fin) return;
      if (!l.length) { setTimeout(cierra, 1000); return; }
      fin = true; navigator.geolocation.clearWatch(id);
      // mean weighted by the error that the phone declares
      var w = 0, a = 0, o = 0, mejor = Infinity;
      l.forEach(function (c) { var k = 1 / Math.max(1, c.accuracy * c.accuracy); w += k; a += k * c.latitude; o += k * c.longitude; mejor = Math.min(mejor, c.accuracy); });
      ok({ lat: a / w, lon: o / w, error: mejor });
    }, seg * 1000);
  }
  function duda(e) {
    return e > 10 ? tx(' Es mucho: sirve para ubicarte, no para medir.', ' That is a lot: good to find the place, not to measure.') : '';
  }
  function aqui() {
    if (movil()) { ['taller-izq', 'taller-der'].forEach(function (i) { $id(i).classList.remove('abierta'); }); marca(); }
    lectura(3, function (p) {
      $('#coords_paste').val(p.lat.toFixed(6) + ', ' + p.lon.toFixed(6)).trigger('change');
      setTimeout(function () { $('#coords_go').click(); }, 150);
      aviso(tx('Est\u00e1s aqu\u00ed, con un error de \u00b1', 'You are here, with an error of \u00b1') + Math.round(p.error) + ' m.' + duda(p.error));
    });
  }
  function esquina() {
    var b = $id('gps-esquina'); if (b.disabled) return;
    b.disabled = true; setTimeout(function () { b.disabled = false; }, 7000);
    aviso(tx('No te muevas: leyendo la esquina...', 'Stand still: reading the corner...'));
    lectura(6, function (p) {
      b.disabled = false;
      var t = $('#esquinas'), v = (t.val() || '').trim(), l = p.lat.toFixed(7) + ', ' + p.lon.toFixed(7);
      t.val(v ? v + '\n' + l : l).trigger('change').trigger('input');
      var n = t.val().trim().split('\n').length;
      aviso(tx('Esquina ', 'Corner ') + n + ', \u00b1' + Math.round(p.error) + ' m.' + duda(p.error) +
        (n >= 3 ? tx(' Ya puedes pulsar "Dibujar con estos puntos".', ' You can now press "Draw from these points".') : tx(' Camina a la siguiente.', ' Walk to the next one.')));
    });
  }

  function inicia() {
    var t = $id('taller'); if (!t || t.dataset.listo) return;
    t.dataset.listo = '1';
    ['izq', 'der'].forEach(function (k) { if (lee(k) === '0') t.classList.add('sin-' + k); });
    document.querySelectorAll('#taller [data-panel]').forEach(function (b) { b.addEventListener('click', function () { panel(b.dataset.panel); }); });
    $id('gps-aqui').addEventListener('click', aqui); $id('gps-mapa').addEventListener('click', aqui); $id('gps-esquina').addEventListener('click', esquina);
    // in the phone, touching the map takes the sheet away
    // (that touch is only for closing: it does not move the plots)
    var cerro = false, m3 = $id('map3d');
    m3.addEventListener('pointerdown', function () {
      cerro = movil() && !!document.querySelector('#taller .saywa-panel.abierta');
      if (cerro) { ['taller-izq', 'taller-der'].forEach(function (i) { $id(i).classList.remove('abierta'); }); marca(); }
    }, true);
    m3.addEventListener('click', function (e) { if (cerro) { cerro = false; e.stopPropagation(); e.preventDefault(); } }, true);
    plegables(); marca(); capas(); simbologia();
    setInterval(engancha, 700);
  }
  // ---- phone: the other tabs ----------------------------------------------------
  // the main button is always at hand, and pressing it goes to the result
  var HACER = { Lamina: ['make', 'Generar l\u00e1mina', 'Build map sheet'], Riego: ['riego_go', 'Calcular riego', 'Compute irrigation'],
                Dron: ['dron_go', 'Analizar vuelo', 'Analyse flight'], Carto: ['carto_go', 'Generar mapa', 'Generate map'] };
  function pestana() { var p = document.querySelector('.tab-content > .tab-pane.active'); return p ? p.dataset.value : ''; }
  function barra() {
    var b = $id('saywa-hacer'), h = HACER[pestana()];
    if (!b) {
      b = el('button', 'btn btn-primary'); b.id = 'saywa-hacer'; b.type = 'button'; document.body.appendChild(b);
      b.addEventListener('click', function () {
        var x = HACER[pestana()]; if (!x) return;
        var o = $id(x[0]); o.click();
        // the result is next to its own button (sheet), or in the second column
        var q = '.tab-content > .tab-pane.active > .row > ', col = document.querySelector(q + '.col-sm-6 .saywa-card') || document.querySelector(q + '[class*=col-]:nth-child(2)');
        if (col) window.scrollTo({ top: col.getBoundingClientRect().top + window.scrollY - 66, behavior: 'smooth' });
      });
    }
    b.classList.toggle('ver', !!h); document.body.classList.toggle('con-hacer', !!h);
    if (h) b.textContent = tx(h[1], h[2]);
  }
  // the field in use: not on Inicio nor on Terreno, that show it already
  function franja() { var p = pestana(); document.body.classList.toggle('con-franja', p !== '' && p !== 'Intro' && p !== 'Terreno'); }
  // long forms: only the first card is open at the start
  function formularios() {
    document.querySelectorAll('.tab-content > .tab-pane:not([data-value=Terreno]):not([data-value=Intro])').forEach(function (p) {
      // cards of options: those of the narrow columns that have no result nor main button
      var c = [].filter.call(p.querySelectorAll(':scope > .row > .col-sm-3 > .saywa-card, :scope > .row > .col-sm-4 > .saywa-card'), function (k) {
        return !k.querySelector('.datatables, #make, #carto_go, #riego_go, #dron_go, .shiny-download-link');
      });
      if (c.length < 2) return;
      c.forEach(function (k, i) {
        var h = k.querySelector('.saywa-card-title'); if (!h || h.dataset.movil) return;
        h.dataset.movil = '1'; k.classList.add('saywa-pliega'); if (i) k.classList.add('cerrada');
        h.addEventListener('click', function () { if (!movil()) return; k.classList.toggle('cerrada'); h.setAttribute('aria-expanded', !k.classList.contains('cerrada')); $(window).trigger('resize'); });
        if (movil()) { h.setAttribute('role', 'button'); h.setAttribute('aria-expanded', !i); }
      });
    });
  }
  // buttons with only a picture say what they are
  function nombres() {
    var n = { place_go: ['Buscar lugar', 'Search place'], coords_go: ['Ir a las coordenadas', 'Go to the coordinates'] };
    document.querySelectorAll('.saywa-view-btns .btn').forEach(function (b) { var s = b.querySelector(en() ? '.lang-en' : '.lang-es'); if (s && b.id !== 'saywa3d-light' && !b.getAttribute('title')) { b.setAttribute('aria-label', s.textContent.trim()); b.title = s.textContent.trim(); } });
    Object.keys(n).forEach(function (i) { var b = $id(i); if (b) { b.setAttribute('aria-label', tx(n[i][0], n[i][1])); b.title = tx(n[i][0], n[i][1]); } });
    document.querySelectorAll('.navbar-toggle, .navbar-toggler').forEach(function (b) { b.setAttribute('aria-label', tx('Men\u00fa', 'Menu')); });
  }
  $(document).on('shiny:connected', function () { inicia(); franja(); formularios(); barra(); nombres(); setTimeout(capas, 500); });
  function menu(abrir) {
    var m = document.querySelector('.navbar-collapse.show, .navbar-collapse.in'), b = document.querySelector('.navbar-toggle, .navbar-toggler');
    if (b && !!m !== abrir) b.click();
  }
  // Shiny says "shown" also when the menu itself opens: only a change of tab counts
  var ultima = null;
  $(document).on('shown.bs.tab', function () {
    setTimeout(function () {
      barra(); franja(); var p = pestana(); if (p === ultima) return;
      ultima = p; if (movil()) menu(false);
      document.querySelectorAll('#saywa-abajo button').forEach(function (b) { var on = b.dataset.ir === p; b.classList.toggle('activo', on); if (on) b.setAttribute('aria-current', 'page'); else b.removeAttribute('aria-current'); });
    }, 60);
  });
  $(document).on('click', '#saywa-abajo button', function () {
    if (this.dataset.ir) { menu(false); window.saywaGo(this.dataset.ir); } else menu(!document.querySelector('.navbar-collapse.show, .navbar-collapse.in'));
  });
  $(document).on('shiny:connected', function () { var b = document.querySelector('#saywa-abajo [data-ir=Intro]'); if (b && pestana() === 'Intro') b.classList.add('activo'); });
  // the list says what there is: it changes with the basemap and the drone photo
  $(document).on('change', 'input[name=base_map]', function () { setTimeout(function () { if (this.value === 'Sentinel2.NDVI') elegida = 'ndvi'; capas(); simbologia(); }.bind(this), 900); });
  $(document).on('shown.bs.tab', function () { setTimeout(function () { plegables(); capas(); simbologia(); ajusta(); }, 150); });
  $(document).on('click', '.saywa-lang-btn', function () { setTimeout(function () { capas(); simbologia(); estado(); barra(); nombres(); if (F) fechas(); }, 50); });
  $(window).on('resize', function () { marca(); mide(); });
})();
