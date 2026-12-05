// Serveur du simulateur. Aucune dépendance : node server.js
// Il garde l'état de la halle et l'historique dans le dossier data, et confie les calculs au Fortran.
const http = require('http');
const fs = require('fs');
const path = require('path');
const { execFile } = require('child_process');

const PORT = 4300;
const EXE = path.join(__dirname, process.platform === 'win32' ? 'pont.exe' : 'pont');
const PAGE = path.join(__dirname, 'web', 'index.html');
const DATA = path.join(__dirname, 'data');
const STATE_FILE = path.join(DATA, 'etat.json');
const HISTORY_FILE = path.join(DATA, 'historique.json');
const FORTRAN_FILE = path.join(DATA, 'etat.txt');
const SLOTS = 60, WAGONS = 10, LEVELS = 3;

fs.mkdirSync(DATA, { recursive: true });

const emptyState = () => ({
  nextCoil: 1,
  train: false,
  wagons: Array(WAGONS).fill(0),
  slots: Array.from({ length: SLOTS }, () => []),
  crane: { x: 4, y: 4 },
  sizes: {},            // taille de chaque bobine : 1 petite, 2 moyenne, 3 grosse
});

function readJson(file, fallback) {
  try { return JSON.parse(fs.readFileSync(file, 'utf8')); } catch { return fallback; }
}

// L'état est relu au démarrage : on retrouve la halle comme on l'a laissée.
let state = readJson(STATE_FILE, emptyState());
let history = readJson(HISTORY_FILE, []);
if (!state.sizes) state.sizes = {};   // un état d'avant les tailles : tout est en taille moyenne
const SIZE_NAMES = ['', 'petite', 'moyenne', 'grosse'];
const sizeOf = (coil) => state.sizes[coil] || 2;
// Pour le Fortran, une bobine s'écrit numéro x 10 + taille.
const code = (coil) => (coil ? coil * 10 + sizeOf(coil) : 0);
let busy = false;

function save() {
  fs.writeFileSync(STATE_FILE, JSON.stringify(state, null, 1));
  fs.writeFileSync(HISTORY_FILE, JSON.stringify(history, null, 1));
}

// Le même état, dans le format texte que lit le Fortran (voir src/stock.f90).
function writeFortranState() {
  const lines = [state.train ? '1' : '0', state.wagons.map(code).join(' '), `${state.crane.x} ${state.crane.y}`];
  for (const slot of state.slots) {
    lines.push(Array.from({ length: LEVELS }, (_, n) => code(slot[n])).join(' '));
  }
  fs.writeFileSync(FORTRAN_FILE, lines.join('\n') + '\n');
}

function fortran(args) {
  return new Promise((resolve) => {
    execFile(EXE, args, { maxBuffer: 64 * 1024 * 1024 }, (error, stdout) => {
      if (error) { resolve({ ok: false, reason: 'Le programme Fortran ne repond pas : ' + error.message }); return; }
      try { resolve(JSON.parse(stdout)); } catch { resolve({ ok: false, reason: 'Reponse illisible du programme Fortran.' }); }
    });
  });
}

const placeName = (kind, index, level) =>
  kind === 'wagon' ? `wagon ${index}` : `emplacement ${index}, niveau ${level}`;

// Applique les mouvements calculés à l'état, et les inscrit à l'historique.
function apply(moves, operation) {
  for (const move of moves) {
    let fromLevel = 0, toLevel = 0;
    if (move.fromKind === 'wagon') state.wagons[move.from - 1] = 0;
    else { fromLevel = state.slots[move.from - 1].length; state.slots[move.from - 1].pop(); }
    if (move.toKind === 'wagon') state.wagons[move.to - 1] = move.coil;
    else { state.slots[move.to - 1].push(move.coil); toLevel = state.slots[move.to - 1].length; }
    const last = move.points[move.points.length - 1];
    state.crane = { x: last[0], y: last[1] };
    history.push({
      date: new Date().toISOString(),
      operation,
      coil: move.coil,
      size: SIZE_NAMES[sizeOf(move.coil)],
      from: placeName(move.fromKind, move.from, fromLevel),
      to: placeName(move.toKind, move.to, toLevel),
      seconds: Math.round(move.time),
    });
  }
}

const LABELS = { unload: 'Déchargement', load: 'Chargement', move: 'Manuel' };

async function operation(name, extra = []) {
  const before = JSON.parse(JSON.stringify(state));
  writeFortranState();
  const result = await fortran([name, FORTRAN_FILE, ...extra]);
  if (!result.ok) return result;
  apply(result.moves, LABELS[name]);
  save();
  return { ok: true, before, moves: result.moves, state };
}

function send(response, code, body) {
  response.writeHead(code, { 'Content-Type': 'application/json; charset=utf-8' });
  response.end(JSON.stringify(body));
}

const server = http.createServer(async (request, response) => {
  const url = new URL(request.url, 'http://localhost');
  const route = url.pathname;

  if (route === '/') {
    response.writeHead(200, { 'Content-Type': 'text/html; charset=utf-8' });
    fs.createReadStream(PAGE).pipe(response);
    return;
  }
  if (route === '/api/layout') { send(response, 200, await fortran(['layout'])); return; }
  if (route === '/api/state') { send(response, 200, { ok: true, state }); return; }
  if (route === '/api/history') { send(response, 200, { ok: true, total: history.length, lines: history.slice(-200).reverse() }); return; }

  if (route === '/api/path') {
    const values = ['x1', 'y1', 'x2', 'y2'].map((name) => Number(url.searchParams.get(name)));
    if (values.some((value) => !Number.isFinite(value))) { send(response, 400, { ok: false, reason: 'Il faut x1, y1, x2, y2.' }); return; }
    writeFortranState();
    send(response, 200, await fortran(['path', FORTRAN_FILE, ...values.map((value) => value.toFixed(3))]));
    return;
  }

  // Les routes qui changent l'état : une seule à la fois.
  if (['/api/train', '/api/unload', '/api/load', '/api/move', '/api/reset'].includes(route)) {
    if (busy) { send(response, 409, { ok: false, reason: 'Un calcul est deja en cours.' }); return; }
    busy = true;
    try {
      if (route === '/api/train') {
        // Un train plein arrive : dix bobines neuves. Le train précédent est parti.
        state.train = true;
        state.wagons = state.wagons.map(() => {
          const coil = state.nextCoil++;
          state.sizes[coil] = 1 + Math.floor(Math.random() * 3);
          return coil;
        });
        save();
        send(response, 200, { ok: true, state });
      } else if (route === '/api/reset') {
        state = emptyState();
        history = [];
        save();
        send(response, 200, { ok: true, state });
      } else if (route === '/api/move') {
        // Un mouvement choisi dans la page. Seuls deux mots et deux entiers passent au programme.
        const kinds = ['wagon', 'slot'];
        const fromKind = url.searchParams.get('fromKind'), toKind = url.searchParams.get('toKind');
        const from = Number(url.searchParams.get('from')), to = Number(url.searchParams.get('to'));
        if (!kinds.includes(fromKind) || !kinds.includes(toKind) || !Number.isInteger(from) || !Number.isInteger(to)) {
          send(response, 400, { ok: false, reason: 'Demande incomplete.' });
        } else {
          send(response, 200, await operation('move', [fromKind, String(from), toKind, String(to)]));
        }
      } else if (route === '/api/unload') {
        if (!state.train || state.wagons.every((coil) => coil === 0)) send(response, 200, { ok: false, reason: 'Aucun train plein sur la voie.' });
        else send(response, 200, await operation('unload'));
      } else {
        // Charger : s'il n'y a pas de wagon vide sur la voie, un train vide arrive.
        if (!state.train || state.wagons.every((coil) => coil !== 0)) { state.train = true; state.wagons = state.wagons.map(() => 0); }
        if (state.slots.every((slot) => slot.length === 0)) { save(); send(response, 200, { ok: false, reason: 'La halle est vide.', state }); }
        else send(response, 200, await operation('load'));
      }
    } finally {
      busy = false;
    }
    return;
  }

  response.writeHead(404);
  response.end();
});

// Écoute sur ce poste seulement.
server.listen(PORT, '127.0.0.1', () => {
  const stored = state.slots.reduce((sum, slot) => sum + slot.length, 0);
  console.log('Simulateur de halle : http://localhost:' + PORT);
  console.log(`Etat retrouve : ${stored} bobines en halle, ${history.length} mouvements dans l'historique.`);
});
