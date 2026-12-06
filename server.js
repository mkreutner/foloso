// Serveur du simulateur. Aucune dépendance : node server.js
// Il garde l'état de la halle et l'historique dans le dossier data, et confie les calculs au Fortran.
const http = require('http');
const fs = require('fs');
const path = require('path');
const { execFile, execFileSync } = require('child_process');

const PORT = 4300;
const EXE = path.join(__dirname, process.platform === 'win32' ? 'pont.exe' : 'pont');
const PAGE = path.join(__dirname, 'web', 'index.html');
const DATA = path.join(__dirname, 'data');
const STATE_FILE = path.join(DATA, 'etat.json');
const HISTORY_FILE = path.join(DATA, 'historique.json');
const FORTRAN_FILE = path.join(DATA, 'etat.txt');

fs.mkdirSync(DATA, { recursive: true });

// La géométrie de la halle vient du Fortran : les valeurs ne sont écrites qu'à un endroit, src/const.f90.
let layout;
try {
  layout = JSON.parse(execFileSync(EXE, ['layout'], { encoding: 'utf8', maxBuffer: 16 * 1024 * 1024 }));
} catch (error) {
  console.error('Le programme Fortran est introuvable ou ne repond pas : ' + EXE);
  console.error('Compile-le d\'abord : just build');
  process.exit(1);
}
const WAGONS = layout.wagons.length, CRADLES = layout.cradles.length, SADDLES = layout.saddles.length, POSTS = layout.posts.length;
// Un wagon, un berceau (au sol), un creux (au sol + 1), un poste de cerclage ou d'emballage.
const KINDS = ['wagon', 'cradle', 'saddle', 'post'];

// Les zones où un humain peut entrer : les zones de rangement, le cerclage, l'emballage, la vérification.
// Chacune a un nom et un rectangle en mètres. La page les reçoit avec la géométrie.
const AREA_NAMES = { strapping: 'Cerclage', packing: 'Emballage', check: 'Vérification' };
layout.closable = layout.zones.map((zone) => ({
  name: zone.name,
  x1: zone.start, y1: zone.y - layout.rowPitch / 2,
  x2: zone.end, y2: zone.y + (zone.rows - 0.5) * layout.rowPitch,
})).concat(layout.areas.filter((area) => AREA_NAMES[area.kind]).map((area) => ({
  name: AREA_NAMES[area.kind], x1: area.x1, y1: area.y1, x2: area.x2, y2: area.y2,
})));
const inside = (zone, x, y) => x >= zone.x1 && x <= zone.x2 && y >= zone.y1 && y <= zone.y2;

// Une place en halle est un berceau, un creux ou un poste. Chacune porte une bobine, ou 0.
const emptyState = () => ({
  nextCoil: 1,
  train: false,
  wagons: Array(WAGONS).fill(0),
  cradles: Array(CRADLES).fill(0),
  saddles: Array(SADDLES).fill(0),
  posts: Array(POSTS).fill(0),
  crane: { x: 4, y: 4 },
  sizes: {},            // taille de chaque bobine : 1 petite, 2 moyenne, 3 grosse
  status: {},           // état de chaque bobine : absent ou 0 brute, 1 cerclée, 2 emballée
  verified: {},         // les bobines qu'un humain a vérifiées
  human: null,          // l'humain en halle : null, ou { zone: rang de sa zone dans layout.closable }
});

function readJson(file, fallback) {
  try { return JSON.parse(fs.readFileSync(file, 'utf8')); } catch { return fallback; }
}

// L'état est relu au démarrage : on retrouve la halle comme on l'a laissée.
let state = readJson(STATE_FILE, emptyState());
let history = readJson(HISTORY_FILE, []);
// Un état d'avant les zones, ou d'une autre géométrie, n'est plus lisible : la halle repart vide.
if (!Array.isArray(state.cradles) || state.cradles.length !== CRADLES
  || !Array.isArray(state.saddles) || state.saddles.length !== SADDLES || state.wagons.length !== WAGONS) {
  console.log('Etat garde illisible avec cette halle : on repart d\'une halle vide.');
  state = emptyState();
  history = [];
}
// Un état d'avant les postes reste lisible : les postes sont vides et toutes les bobines sont brutes.
if (!Array.isArray(state.posts) || state.posts.length !== POSTS) state.posts = Array(POSTS).fill(0);
if (!state.status) state.status = {};
if (!state.verified) state.verified = {};
if (state.human === undefined || (state.human && !layout.closable[state.human.zone])) state.human = null;
const SIZE_NAMES = ['', 'petite', 'moyenne', 'grosse'];
const sizeOf = (coil) => state.sizes[coil] || 2;
const STATUS_NAMES = ['brute', 'cerclée', 'emballée'];
const statusOf = (coil) => state.status[coil] || 0;
// Pour le Fortran, une bobine s'écrit numéro x 100 + état x 10 + taille.
const code = (coil) => (coil ? coil * 100 + statusOf(coil) * 10 + sizeOf(coil) : 0);
let busy = false;

function save() {
  fs.writeFileSync(STATE_FILE, JSON.stringify(state, null, 1));
  fs.writeFileSync(HISTORY_FILE, JSON.stringify(history, null, 1));
}

// Le même état, dans le format texte que lit le Fortran (voir src/stock.f90).
function writeFortranState() {
  const lines = [state.train ? '1' : '0', state.wagons.map(code).join(' '), `${state.crane.x} ${state.crane.y}`];
  // Les berceaux d'abord, puis les creux, puis les postes, dix par ligne. Le Fortran lit les valeurs à la suite :
  // le découpage en lignes ne sert qu'à garder le fichier lisible.
  const byTen = (places) => {
    for (let n = 0; n < places.length; n += 10) lines.push(places.slice(n, n + 10).map(code).join(' '));
  };
  byTen(state.cradles);
  byTen(state.saddles);
  byTen(state.posts);
  // Les zones fermées : leur nombre, puis un rectangle par ligne. Une seule pour l'instant, celle de l'humain.
  const closed = state.human ? [layout.closable[state.human.zone]] : [];
  lines.push(String(closed.length));
  for (const zone of closed) lines.push(`${zone.x1} ${zone.y1} ${zone.x2} ${zone.y2}`);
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

// Le tableau de l'état qui correspond à une sorte de place.
const placesOf = (kind) => ({ wagon: state.wagons, cradle: state.cradles, saddle: state.saddles, post: state.posts }[kind]);

// Le nom d'une place pour l'historique : "zone G1, rangée 2, berceau 7" ou "zone G1, rangée 2, creux 7-8".
function placeName(kind, index) {
  if (kind === 'wagon') return `wagon ${index}`;
  if (kind === 'post') {
    // Le rang du poste parmi ceux de sa sorte : "cerclage, poste 2".
    const sort = layout.posts[index - 1][2];
    const rank = layout.posts.slice(0, index).filter((post) => post[2] === sort).length;
    return `${sort === 'packing' ? 'emballage' : 'cerclage'}, poste ${rank}`;
  }
  const [, , zone, row, column] = (kind === 'cradle' ? layout.cradles : layout.saddles)[index - 1];
  const where = `zone ${layout.zones[zone - 1].name}, rangée ${row}`;
  return kind === 'cradle' ? `${where}, berceau ${column}` : `${where}, creux ${column}-${column + 1}`;
}

// Applique les mouvements calculés à l'état, et les inscrit à l'historique.
function apply(moves, operation) {
  for (const move of moves) {
    placesOf(move.fromKind)[move.from - 1] = 0;
    placesOf(move.toKind)[move.to - 1] = move.coil;
    state.status[move.coil] = move.status;
    const last = move.points[move.points.length - 1];
    state.crane = { x: last[0], y: last[1] };
    history.push({
      date: new Date().toISOString(),
      operation,
      coil: move.coil,
      size: SIZE_NAMES[sizeOf(move.coil)],
      status: STATUS_NAMES[move.status],
      from: placeName(move.fromKind, move.from),
      to: placeName(move.toKind, move.to),
      seconds: Math.round(move.time),
    });
  }
}

const LABELS = { unload: 'Déchargement', load: 'Chargement', prepare: 'Préparation', move: 'Manuel' };

// Un humain entre dans une zone. Elle est fermée au pont tant qu'il y est.
// Il vérifie toutes les bobines qui s'y trouvent.
function humanEnters(index) {
  const zone = layout.closable[index];
  if (!zone) return { ok: false, reason: 'Cette zone n\'existe pas.', state };
  if (state.human) return { ok: false, reason: 'Un humain est déjà dans la halle.', state };
  if (inside(zone, state.crane.x, state.crane.y)) {
    return { ok: false, reason: 'Le pont est au-dessus de cette zone. Déplace-le d\'abord (deux clics hors des bobines).', state };
  }
  const before = JSON.parse(JSON.stringify(state));
  state.human = { zone: index };
  let checked = 0;
  for (const kind of ['cradle', 'saddle', 'post']) {
    const places = placesOf(kind), points = kind === 'cradle' ? layout.cradles : kind === 'saddle' ? layout.saddles : layout.posts;
    places.forEach((coil, n) => {
      if (coil && inside(zone, points[n][0], points[n][1])) { state.verified[coil] = true; checked += 1; }
    });
  }
  history.push({ date: new Date().toISOString(), operation: 'Vérification', coil: '', from: 'zone ' + zone.name, to: `${checked} bobines vérifiées`, seconds: '' });
  save();
  return { ok: true, before, state, checked };
}

function humanLeaves() {
  if (!state.human) return { ok: false, reason: 'Aucun humain dans la halle.', state };
  const before = JSON.parse(JSON.stringify(state));
  state.human = null;
  save();
  return { ok: true, before, state };
}

// Ce qu'on répond quand le Fortran ne trouve aucun mouvement à faire.
const NOTHING = {
  unload: 'Aucune place en halle pour ces bobines.',
  load: 'Aucune bobine emballée à charger. Utilise "Préparer" d\'abord.',
  prepare: 'Aucune bobine brute à préparer, ou aucun poste libre.',
};

async function operation(name, extra = []) {
  const before = JSON.parse(JSON.stringify(state));
  writeFortranState();
  const result = await fortran([name, FORTRAN_FILE, ...extra]);
  if (!result.ok) return result;
  if (result.moves.length === 0) return { ok: false, reason: NOTHING[name] || 'Rien à faire.', state };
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
  if (route === '/api/layout') { send(response, 200, layout); return; }
  if (route === '/api/state') { send(response, 200, { ok: true, state }); return; }
  if (route === '/api/history') { send(response, 200, { ok: true, total: history.length, lines: history.slice(-200).reverse() }); return; }

  if (route === '/api/path') {
    const values = ['x1', 'y1', 'x2', 'y2'].map((name) => Number(url.searchParams.get(name)));
    if (values.some((value) => !Number.isFinite(value))) { send(response, 400, { ok: false, reason: 'Il faut x1, y1, x2, y2.' }); return; }
    writeFortranState();
    const result = await fortran(['path', FORTRAN_FILE, ...values.map((value) => value.toFixed(3))]);
    // Le pont reste là où ce trajet l'a mené.
    if (result.ok && result.moves.length > 0) {
      const last = result.moves[0].points[result.moves[0].points.length - 1];
      state.crane = { x: last[0], y: last[1] };
      save();
    }
    send(response, 200, result);
    return;
  }

  // Les routes qui changent l'état : une seule à la fois.
  if (['/api/train', '/api/unload', '/api/load', '/api/prepare', '/api/move', '/api/reset', '/api/human/enter', '/api/human/leave'].includes(route)) {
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
        // Un mouvement choisi dans la page. Seuls deux mots connus et deux entiers passent au programme.
        const fromKind = url.searchParams.get('fromKind'), toKind = url.searchParams.get('toKind');
        const from = Number(url.searchParams.get('from')), to = Number(url.searchParams.get('to'));
        if (!KINDS.includes(fromKind) || !KINDS.includes(toKind) || !Number.isInteger(from) || !Number.isInteger(to)) {
          send(response, 400, { ok: false, reason: 'Demande incomplete.' });
        } else {
          send(response, 200, await operation('move', [fromKind, String(from), toKind, String(to)]));
        }
      } else if (route === '/api/human/enter') {
        send(response, 200, humanEnters(Number(url.searchParams.get('zone'))));
      } else if (route === '/api/human/leave') {
        send(response, 200, humanLeaves());
      } else if (route === '/api/prepare') {
        send(response, 200, await operation('prepare'));
      } else if (route === '/api/unload') {
        if (!state.train || state.wagons.every((coil) => coil === 0)) send(response, 200, { ok: false, reason: 'Aucun train plein sur la voie.' });
        else send(response, 200, await operation('unload'));
      } else {
        // Charger : s'il n'y a pas de wagon vide sur la voie, un train vide arrive.
        if (!state.train || state.wagons.every((coil) => coil !== 0)) { state.train = true; state.wagons = state.wagons.map(() => 0); }
        if (state.cradles.concat(state.posts).every((coil) => coil === 0)) { save(); send(response, 200, { ok: false, reason: 'La halle est vide.', state }); }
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
  const stored = state.cradles.concat(state.saddles, state.posts).filter((coil) => coil !== 0).length;
  console.log('Simulateur de halle : http://localhost:' + PORT);
  console.log(`Etat retrouve : ${stored} bobines en halle, ${history.length} mouvements dans l'historique.`);
});
