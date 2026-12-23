// SAYWA: proyectos recientes en la pagina de inicio.
// Se guardan solo en este navegador (localStorage): el link del fieldbook,
// la hoja, el numero de parcelas y la fecha. Nada sale del navegador.
(function () {
  var KEY = 'saywa-recent';
  var MAX = 6;

  function read() {
    try { return JSON.parse(localStorage.getItem(KEY) || '[]'); } catch (e) { return []; }
  }
  function write(list) {
    try { localStorage.setItem(KEY, JSON.stringify(list.slice(0, MAX))); } catch (e) {}
  }
  function shortName(url) {
    var m = /\/d\/([A-Za-z0-9_-]{6})/.exec(url);
    return 'Google Sheet ' + (m ? m[1] + '\u2026' : '');
  }
  function render() {
    var box = document.getElementById('saywa-recent');
    if (!box) return;
    var list = read();
    if (!list.length) return;             // keeps the "will appear here" text
    var ul = document.createElement('ul');
    list.forEach(function (r, i) {
      var li = document.createElement('li');
      var a = document.createElement('a');
      a.textContent = shortName(r.url) + (r.tab ? ' (' + r.tab + ')' : '');
      a.addEventListener('click', function (e) {
        e.preventDefault();
        if (window.Shiny && Shiny.setInputValue) {
          Shiny.setInputValue('recent_open', { url: r.url, tab: r.tab, k: Date.now() },
                              { priority: 'event' });
        }
      });
      var small = document.createElement('small');
      small.textContent = (r.n ? r.n + ' parcelas \u00b7 ' : '') + (r.date || '');
      li.appendChild(a);
      li.appendChild(small);
      ul.appendChild(li);
    });
    box.innerHTML = '';
    box.appendChild(ul);
  }

  document.addEventListener('DOMContentLoaded', render);
  document.addEventListener('shiny:connected', function () {
    render();
    Shiny.addCustomMessageHandler('saywa-recent', function (r) {
      var list = read().filter(function (x) { return x.url !== r.url; });
      list.unshift(r);
      write(list);
      render();
    });
  });
})();

// SAYWA: busqueda de lugares con sugerencias (Peru y mundo).
// Consulta Photon (OpenStreetMap, komoot) desde el navegador: no pasa por el
// servidor de la app, asi no la bloquean los limites de shinyapps.io.
// Nunca se queda cargando: cada consulta se corta a los 6 s.
(function () {
  var PHOTON = 'https://photon.komoot.io/api/';
  var PERU_BBOX = '-81.4,-18.4,-68.6,0.1';
  var timer = null, ctrl = null, items = [], active = -1;
  var elegido = null, turno = 0;    // place chosen by name; last question asked

  function metros(a, b) {
    var r = Math.PI / 180, x = (b.lon - a.lon) * r * Math.cos((a.lat + b.lat) / 2 * r), y = (b.lat - a.lat) * r;
    return 6371000 * Math.sqrt(x * x + y * y);
  }
  // coordinates -> name: the district comes from R; the village, if there is one
  // near, from Photon. A name chosen by the person is not replaced
  function escribe(v) {
    var input = document.getElementById('place');
    if (!input || !v || document.activeElement === input) return;
    input.value = v;
    $(input).trigger('change');
  }
  function nombreDe(p) {
    if (elegido && metros(elegido, p) < 150) return;
    elegido = null;
    var yo = ++turno, c = new AbortController();
    var input = document.getElementById('place');
    // the old name is not of this point
    if (input && document.activeElement !== input) { input.value = p.base || ''; $(input).trigger('change'); }
    var stop = setTimeout(function () { c.abort(); }, 6000);
    get('https://photon.komoot.io/reverse?limit=5&radius=5&lat=' + p.lat + '&lon=' + p.lon, c.signal).then(function (j) {
      if (yo !== turno) return;
      var tipos = ['village', 'hamlet', 'town', 'city', 'suburb', 'neighbourhood', 'locality', 'isolated_dwelling'];
      var cerca = (j.features || []).map(function (f) {
        return { q: f.properties, d: metros(p, { lon: f.geometry.coordinates[0], lat: f.geometry.coordinates[1] }) };
      }).sort(function (a, b) { return a.d - b.d; });
      var pueblo = cerca.filter(function (x) { return x.q.osm_key === 'place' && tipos.indexOf(x.q.osm_value) >= 0 && x.d < 3000 && x.q.name; })[0];
      var sub = p.base || (cerca[0] ? label(cerca[0].q) : '');
      if (pueblo && sub.split(', ').indexOf(pueblo.q.name) < 0)
        escribe((pueblo.d > 500 ? 'Cerca de ' : '') + pueblo.q.name + (sub ? ', ' + sub : ''));
      else escribe(sub);
    }).catch(function () {}).then(function () { clearTimeout(stop); });
  }

  function el(tag, cls, txt) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (txt != null) e.textContent = txt;
    return e;
  }
  function label(p) {
    var parts = [p.district, p.city, p.county, p.state, p.country]
      .filter(function (x, i, a) { return x && x !== p.name && a.indexOf(x) === i; });
    return parts.join(', ');
  }
  function get(url, signal) {
    return fetch(url, { signal: signal }).then(function (r) {
      if (!r.ok) throw new Error('HTTP ' + r.status);
      return r.json();
    });
  }
  function pick(it, box, input) {
    input.value = it.name + (it.sub ? ', ' + it.sub : '');
    elegido = { lat: it.lat, lon: it.lon };
    box.style.display = 'none';
    box.innerHTML = ''; items = []; active = -1;
    if (ctrl) ctrl.abort();
    if (window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue('place_pick', { lat: it.lat, lon: it.lon, label: input.value, k: Date.now() },
                          { priority: 'event' });
    }
  }
  function render(box, input, peru, world, msg) {
    box.innerHTML = '';
    items = []; active = -1;
    function group(title, list) {
      if (!list.length) return;
      box.appendChild(el('div', 'saywa-suggest-h', title));
      list.forEach(function (it) {
        var row = el('div', 'saywa-suggest-item');
        row.appendChild(el('strong', null, it.name));
        if (it.sub) row.appendChild(el('small', null, it.sub));
        row.addEventListener('mousedown', function (e) { e.preventDefault(); pick(it, box, input); });
        items.push({ it: it, row: row });
        box.appendChild(row);
      });
    }
    group('Per\u00fa', peru);
    group('Mundo', world);
    if (!items.length) box.appendChild(el('div', 'saywa-suggest-empty', msg ||
      'Sin resultados. Prueba con distrito y regi\u00f3n, o pega las coordenadas de Google Maps.'));
    box.style.display = 'block';
  }
  function feats(json, skipPE) {
    return (json.features || []).filter(function (f) {
      return !(skipPE && f.properties.countrycode === 'PE');
    }).map(function (f) {
      var p = f.properties;
      return { name: p.name || p.street || p.city || p.state || '?', sub: label(p),
               lon: f.geometry.coordinates[0], lat: f.geometry.coordinates[1] };
    });
  }
  function search(q, box, input) {
    if (ctrl) ctrl.abort();
    ctrl = new AbortController();
    var c = ctrl;
    var stop = setTimeout(function () { c.abort(); }, 6000);
    var base = PHOTON + '?limit=6&q=' + encodeURIComponent(q);
    render(box, input, [], [], 'Buscando\u2026');
    Promise.allSettled([
      get(base + '&bbox=' + PERU_BBOX, c.signal),
      get(base, c.signal)
    ]).then(function (r) {
      clearTimeout(stop);
      if (c !== ctrl) return;                      // a newer search is running
      var peru = r[0].status === 'fulfilled' ? feats(r[0].value, false) : [];
      var world = r[1].status === 'fulfilled' ? feats(r[1].value, true) : [];
      var failed = r[0].status === 'rejected' && r[1].status === 'rejected';
      render(box, input, peru, world, failed ?
        'No se pudo buscar ahora (sin conexi\u00f3n con el buscador). Pega las coordenadas de Google Maps.' : null);
    });
  }
  function setActive(i) {
    items.forEach(function (x, j) { x.row.classList.toggle('active', j === i); });
    active = i;
  }
  function init() {
    var input = document.getElementById('place');
    if (!input || input.dataset.saywaSuggest) return;
    input.dataset.saywaSuggest = '1';
    input.setAttribute('autocomplete', 'off');
    var wrap = input.parentNode;
    wrap.style.position = 'relative';
    var box = el('div', 'saywa-suggest');
    box.style.display = 'none';
    wrap.appendChild(box);

    input.addEventListener('input', function () {
      clearTimeout(timer);
      var q = input.value.trim();
      if (q.length < 3) { box.style.display = 'none'; return; }
      timer = setTimeout(function () { search(q, box, input); }, 350);
    });
    input.addEventListener('keydown', function (e) {
      if (box.style.display !== 'block') return;
      if (e.key === 'ArrowDown') { e.preventDefault(); setActive(Math.min(active + 1, items.length - 1)); }
      else if (e.key === 'ArrowUp') { e.preventDefault(); setActive(Math.max(active - 1, 0)); }
      else if (e.key === 'Enter') {
        if (items.length) {
          e.preventDefault();
          e.stopPropagation();   // the Enter shortcut of saywa3d.js would search again
          pick(items[Math.max(active, 0)].it, box, input);
        }
      }
      else if (e.key === 'Escape') { box.style.display = 'none'; }
    });
    input.addEventListener('blur', function () { setTimeout(function () { box.style.display = 'none'; }, 150); });
    // the magnifier button takes the first suggestion when there is one
    var btn = document.getElementById('place_go');
    if (btn) btn.addEventListener('click', function (e) {
      if (items.length && box.innerHTML) { e.stopImmediatePropagation(); pick(items[0].it, box, input); }
    }, true);
  }
  document.addEventListener('DOMContentLoaded', init);
  // an event of jQuery: addEventListener does not hear it
  $(document).on('shiny:connected', function () {
    init();
    Shiny.addCustomMessageHandler('saywa-lugar', nombreDe);
    Shiny.addCustomMessageHandler('saywa-lugar-elegido', function (p) { elegido = p; });
  });
})();

// go to a tab of the navbar (cards and buttons of Inicio)
function saywaGo(value) {
  var a = document.querySelector('.navbar a[data-value="' + value + '"]');
  if (a) a.click();
  // Clima, Suelo and Riego are in a menu, that stayed open over the page
  document.querySelectorAll('.navbar .dropdown-menu.show, .navbar .dropdown-toggle.show').forEach(function (e) { e.classList.remove('show'); });
  window.scrollTo(0, 0);
}
$(document).on('shiny:connected', function () {
  Shiny.addCustomMessageHandler('saywa-go', function (v) { saywaGo(v); });
  Shiny.addCustomMessageHandler('saywa-reset-file', function (id) {
    var el = document.getElementById(id);
    if (!el) return;
    el.value = '';
    var g = el.closest('.form-group');
    if (!g) return;
    var t = g.querySelector('input[type=text]');
    if (t) t.value = '';
    var b = g.querySelector('.progress');
    if (b) b.style.visibility = 'hidden';
  });
});

// lamina en la web: el servidor manda su avance mientras trabaja
(function () {
  var t0 = null, last = null, timer = null;
  function draw() {
    var box = document.getElementById('sheet_progress');
    if (!box || !last) return;
    var pct = Math.max(2, Math.min(100, Math.round(100 * last.p)));
    var seg = Math.round((Date.now() - t0) / 1000);
    box.innerHTML = '<div class="saywa-progress"><div class="saywa-progress-top"><span>' +
      '<i class="fas fa-spinner fa-spin"></i> ' + last.m + '</span><span class="text-muted">' +
      pct + ' % \u00b7 ' + seg + ' s</span></div><div class="saywa-progress-track">' +
      '<div class="saywa-progress-bar" style="width:' + pct + '%"></div></div></div>';
  }
  function clear() {
    clearInterval(timer); last = null;
    var box = document.getElementById('sheet_progress');
    if (box && box.querySelector('.saywa-progress')) box.innerHTML = '';
  }
  // la lamina (o su error) llego: fuera la barra
  $(document).on('shiny:value shiny:error', function (e) {
    if (e.name === 'sheet_plot' && last) setTimeout(clear, 300);
  });
  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('saywa-sheet-prog', function (d) {
      if (!last || d.p <= 0.06) t0 = Date.now();
      last = d; draw();
      clearInterval(timer);
      timer = setInterval(function () {
        var box = document.getElementById('sheet_progress');
        if (!box || !box.querySelector('.saywa-progress')) { clearInterval(timer); last = null; return; }
        draw();
      }, 1000);
    });
  });
})();

// fecha de hoy en la computadora del usuario (el servidor web esta en UTC)
$(document).on('shiny:connected', function () {
  var d = new Date(), z = function (n) { return ('0' + n).slice(-2); };
  Shiny.setInputValue('hoy_local', z(d.getDate()) + '/' + z(d.getMonth() + 1) + '/' + d.getFullYear());
});
