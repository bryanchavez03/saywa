// SAYWA as a program: a window of its own over the app of the package, with the R
// that comes inside. Nothing of the R that the person may have is used or changed.
const { app, BrowserWindow, shell, dialog, Menu } = require('electron');
const { spawn, spawnSync } = require('child_process');
const http = require('http'), net = require('net'), path = require('path'), fs = require('fs');

const WIN = process.platform === 'win32';
const PRUEBA = process.env.SAYWA_FOTO;              // automatic test: picture of the window and out
const R = path.join(process.resourcesPath, 'R');
const RSCRIPT = process.env.SAYWA_RSCRIPT || path.join(R, 'bin', WIN ? 'Rscript.exe' : 'Rscript');
let r = null, ventana = null, saliendo = false, registro = '', archivo = '';

function puertoLibre() {
  return new Promise((ok, mal) => {
    const s = net.createServer(); s.on('error', mal);
    s.listen(0, '127.0.0.1', () => { const p = s.address().port; s.close(() => ok(p)); });
  });
}
function responde(p) {
  return new Promise(ok => {
    const q = http.get({ host: '127.0.0.1', port: p, path: '/', timeout: 30000 }, a => { a.resume(); ok(a.statusCode === 200); });
    q.on('error', () => ok(false)); q.on('timeout', () => { q.destroy(); ok(false); });
  });
}
function abreR(p) {
  const env = Object.assign({}, process.env, { SAYWA_PUERTO: String(p) });
  let args;
  if (process.env.SAYWA_RSCRIPT) args = ['-e', 'source(system.file("escritorio", "abrir.R", package = "saywa"), encoding = "UTF-8")'];
  else {
    // only the packages that come with the program
    ['R_HOME', 'R_LIBS', 'R_LIBS_SITE', 'R_PROFILE', 'R_PROFILE_USER', 'R_ENVIRON', 'R_ENVIRON_USER'].forEach(k => { delete env[k]; });
    env.R_LIBS_USER = path.join(R, 'library');
    args = ['--vanilla', path.join(R, 'library', 'saywa', 'escritorio', 'abrir.R')];
  }
  r = spawn(RSCRIPT, args, { env, windowsHide: true, cwd: app.getPath('userData') });
  const anota = d => { registro = (registro + d).slice(-20000); try { fs.appendFileSync(archivo, d); } catch (e) {} };
  r.stdout.on('data', anota); r.stderr.on('data', anota); r.on('error', e => anota('\n' + e.message));
  r.on('exit', c => { r = null; if (!saliendo) falla('SAYWA se detuvo (' + c + ').'); });
}
function cierraR() {
  saliendo = true;
  if (!r) return;
  // Rscript opens R as another process: the whole family is closed
  if (WIN) spawnSync('taskkill', ['/pid', String(r.pid), '/T', '/F'], { windowsHide: true }); else r.kill();
  r = null;
}
function falla(txt) {
  if (saliendo) return;
  saliendo = true;
  if (PRUEBA) { console.error(txt + '\n' + registro); app.exit(1); return; }
  dialog.showErrorBox('SAYWA', txt + '\n\nCierra y vuelve a abrir. Si se repite, manda este archivo:\n' + archivo + '\n\n' + registro.slice(-600));
  cierraR(); app.exit(1);
}

if (!PRUEBA && !app.requestSingleInstanceLock()) app.quit();
else {
  app.on('second-instance', () => { if (ventana) { if (ventana.isMinimized()) ventana.restore(); ventana.focus(); } });
  app.whenReady().then(async () => {
    archivo = path.join(app.getPath('userData'), 'saywa.log');
    try { fs.writeFileSync(archivo, ''); } catch (e) {}
    Menu.setApplicationMenu(Menu.buildFromTemplate([
      { label: 'Archivo', submenu: [{ role: 'quit', label: 'Salir' }] },
      { label: 'Editar', submenu: [{ role: 'undo', label: 'Deshacer' }, { role: 'cut', label: 'Cortar' }, { role: 'copy', label: 'Copiar' },
                                   { role: 'paste', label: 'Pegar' }, { role: 'selectAll', label: 'Seleccionar todo' }] },
      { label: 'Ver', submenu: [{ role: 'zoomIn', label: 'Acercar' }, { role: 'zoomOut', label: 'Alejar' }, { role: 'resetZoom', label: 'Tamaño normal' },
                                { role: 'togglefullscreen', label: 'Pantalla completa' }] },
      { label: 'Ayuda', submenu: [
        { label: 'Página de SAYWA', click: () => shell.openExternal('https://github.com/bryanchavez03/saywa') },
        { label: 'Avisar de un error', click: () => shell.openExternal('https://github.com/bryanchavez03/saywa/issues') },
        { label: 'Ver registro', click: () => shell.openPath(archivo) }] }
    ]));
    ventana = new BrowserWindow({ width: 1360, height: 860, minWidth: 400, minHeight: 600, show: false, title: 'SAYWA', backgroundColor: '#f7f7f5',
      icon: path.join(__dirname, 'saywa.png'), webPreferences: { nodeIntegration: false, contextIsolation: true, sandbox: true } });
    // the map is the screen: it opens as large as the screen is. Narrow, it is the app of the phone
    ventana.maximize(); ventana.show();
    ventana.loadFile('espera.html');
    const p = await puertoLibre(), casa = 'http://127.0.0.1:' + p + '/';
    // links to other sites go to the browser of the computer
    const web = u => { if (/^(https?|mailto):/i.test(u)) shell.openExternal(u); };
    ventana.webContents.setWindowOpenHandler(({ url }) => { web(url); return { action: 'deny' }; });
    ventana.webContents.on('will-navigate', (e, u) => { if (!u.startsWith(casa)) { e.preventDefault(); web(u); } });
    // work is lost if it is closed by mistake
    ventana.on('close', e => {
      if (PRUEBA || saliendo) return;
      const k = dialog.showMessageBoxSync(ventana, { type: 'question', buttons: ['Cerrar', 'Seguir trabajando'], defaultId: 1, cancelId: 1,
        title: 'SAYWA', message: '¿Cerrar SAYWA?', detail: 'Lo que no guardaste con "Guardar proyecto" se pierde.' });
      if (k === 1) e.preventDefault();
    });
    abreR(p);
    // the search of a new version, and its installation, happen before the app answers
    const fin = Date.now() + (PRUEBA ? 240000 : 900000);
    while (!saliendo && Date.now() < fin && !(await responde(p))) await new Promise(o => setTimeout(o, 400));
    if (saliendo) return;
    if (Date.now() >= fin) return falla('SAYWA tardó demasiado en abrir.');
    await ventana.loadURL(casa);
    if (PRUEBA) {
      await new Promise(o => setTimeout(o, 15000));
      const ok = await ventana.webContents.executeJavaScript('!!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())');
      fs.writeFileSync(PRUEBA, (await ventana.webContents.capturePage()).toPNG());
      console.log('conectado: ' + ok);
      cierraR(); app.exit(ok ? 0 : 1);
    }
  }).catch(e => falla(String(e && e.stack || e)));
  app.on('window-all-closed', () => { cierraR(); app.quit(); });
  app.on('before-quit', cierraR);
}
