// Serveur du simulateur. Aucune dépendance : node server.js
// Il garde l'état de la halle et l'historique dans le dossier data, et confie les calculs au Fortran.
const http = require('http');
const fs = require('fs');
const path = require('path');
const { execFile, execFileSync } = require('child_process');

const PORT = 4300;
const EXE = path.join(__dirname, process.platform === 'win32' ? 'pont.exe' : 'pont');
const PAGE = path.join(__dirname, 'web', 'index.html');
const SETTINGS_PAGE = path.join(__dirname, 'web', 'parametres.html');
const DATA = path.join(__dirname, 'data');
const STATE_FILE = path.join(DATA, 'etat.json');
const HISTORY_FILE = path.join(DATA, 'historique.json');
const FORTRAN_FILE = path.join(DATA, 'etat.txt');
// Deux fichiers de configuration, que le Fortran relit à chaque appel : la halle et les traitements.
// Pour chacun, la copie de travail est dans data, et la version par défaut dans config, suivie par git.
const HALL_FILE = path.join(DATA, 'halle.nml');
const DEFAULT_HALL = path.join(__dirname, 'config', 'halle.nml');
// La halle en service : la dernière version de data/halle.nml que le Fortran a acceptée.
// Tant qu'on n'a pas rechargé, modifier data/halle.nml ne change donc rien aux calculs.
const ACTIVE_HALL = path.join(DATA, 'halle.en-service.nml');
// Les partenaires (fournisseurs, clients, autres sites, aciérie) : même principe que la halle.
const PARTNERS_FILE = path.join(DATA, 'partenaires.nml');
const DEFAULT_PARTNERS = path.join(__dirname, 'config', 'partenaires.nml');
const ACTIVE_PARTNERS = path.join(DATA, 'partenaires.en-service.nml');
const CONFIG_FILE = path.join(DATA, 'traitements.nml');
const DEFAULT_CONFIG = path.join(__dirname, 'config', 'traitements.nml');

fs.mkdirSync(DATA, { recursive: true });
// Les réglages des traitements s'appelaient config.nml : on garde ceux qui existent.
const OLD_CONFIG = path.join(DATA, 'config.nml');
if (fs.existsSync(OLD_CONFIG) && !fs.existsSync(CONFIG_FILE)) fs.renameSync(OLD_CONFIG, CONFIG_FILE);
if (!fs.existsSync(CONFIG_FILE)) fs.copyFileSync(DEFAULT_CONFIG, CONFIG_FILE);
if (!fs.existsSync(HALL_FILE)) fs.copyFileSync(DEFAULT_HALL, HALL_FILE);
if (!fs.existsSync(PARTNERS_FILE)) fs.copyFileSync(DEFAULT_PARTNERS, PARTNERS_FILE);

// La géométrie de la halle vient du Fortran, qui la lit dans data/halle.nml : aucun nombre de la
// halle n'est écrit ici. "layout" est remplacé quand on recharge la halle.
const ENV = () => ({ ...process.env, FOLOSO_HALL: ACTIVE_HALL, FOLOSO_CONFIG: CONFIG_FILE, FOLOSO_PARTNERS: ACTIVE_PARTNERS });
let layout;
// WAGONS compte les berces du train, TRUCKS les places de camion, BERTHS les berces de tous les camions.
let WAGONS, CRADLES, SADDLES, POSTS, TRUCKS, BERTHS;
// La liste des partenaires, lue par le Fortran : { kind, name, train, truck }.
let partners = [];
// Un wagon, un berceau (au sol), un creux (au sol + 1), un poste.
// 'floor' : une bobine tombée du pont, restée là où elle est tombée.
const KINDS = ['wagon', 'truck', 'cradle', 'saddle', 'post', 'floor'];
const POST_NAMES = { strapping: 'cerclage', packing: 'emballage', check: 'vérification', scrap: 'rebuts' };

// Adopte une géométrie rendue par "pont layout", et y ajoute ce que le serveur en déduit.
function adopt(raw) {
  layout = raw;
  WAGONS = layout.wagons.length; CRADLES = layout.cradles.length; SADDLES = layout.saddles.length; POSTS = layout.posts.length;
  TRUCKS = layout.trucks.length; BERTHS = layout.truckBerths.length;
  layout.partners = partners;
  // Les zones où un humain peut entrer : les zones de rangement, et les autres zones sauf les places de camion.
  // Chacune a un nom et un rectangle en mètres. La page les reçoit avec la géométrie.
  layout.closable = layout.zones.map((zone) => ({
    name: zone.name,
    x1: zone.start, y1: zone.y - layout.rowPitch / 2,
    x2: zone.end, y2: zone.y + (zone.rows - 0.5) * layout.rowPitch,
  })).concat(layout.areas.filter((area) => area.kind !== 'truck').map((area) => ({
    name: area.name, x1: area.x1, y1: area.y1, x2: area.x2, y2: area.y2,
  })));
  layout.anomalyTypes = ANOMALY_TYPES;
  layout.decisions = DECISIONS;
}

// Les anomalies qu'on peut déclencher pendant un traitement, et les décisions qu'un humain peut prendre ensuite.
// La page les reçoit avec la géométrie.
const ANOMALY_TYPES = [
  { key: 'strap', label: 'cerclage détendu' },
  { key: 'telescope', label: 'télescopage' },
  { key: 'laps', label: 'spires lâches' },
  { key: 'edges', label: 'bords abîmés' },
  { key: 'wrap', label: 'emballage endommagé' },
  { key: 'shock', label: 'choc' },
];
const DECISIONS = [
  { key: 'accept', label: 'conforme', effect: 'fausse alerte : le traitement repart du début' },
  { key: 'rework', label: 'à retraiter', effect: 'le traitement repart du début' },
  { key: 'recondition', label: 'à reconditionner', effect: 'la bobine redevient brute : tout est à refaire' },
  { key: 'second', label: 'déclassée', effect: 'second choix : elle continue, marquée' },
  { key: 'scrap', label: 'rebut', effect: 'plus de traitement, pas de départ en train' },
];
// Le suivi des traitements garde ses dernières lignes. La page en montre au plus 100, ou toutes.
const LOG_KEPT = 200;
const labelOf = (list, key) => (list.find((item) => item.key === key) || {}).label;

try {
  const raw = JSON.parse(execFileSync(EXE, ['layout'], { encoding: 'utf8', maxBuffer: 16 * 1024 * 1024, env: { ...ENV(), FOLOSO_HALL: HALL_FILE } }));
  if (raw.ok === false) {
    console.error('La halle decrite dans ' + HALL_FILE + ' est refusee par le Fortran :');
    console.error('  ' + raw.reason);
    console.error('Corrige ce fichier, ou supprime-le pour repartir de la halle par defaut.');
    process.exit(1);
  }
  fs.copyFileSync(HALL_FILE, ACTIVE_HALL);
  const list = JSON.parse(execFileSync(EXE, ['partners'], { encoding: 'utf8', env: { ...ENV(), FOLOSO_PARTNERS: PARTNERS_FILE } }));
  if (list.ok === false) {
    console.error('Le fichier ' + PARTNERS_FILE + ' est refuse par le Fortran :');
    console.error('  ' + list.reason);
    console.error('Corrige ce fichier, ou supprime-le pour repartir de la liste par defaut.');
    process.exit(1);
  }
  fs.copyFileSync(PARTNERS_FILE, ACTIVE_PARTNERS);
  partners = list.partners;
  adopt(raw);
} catch (error) {
  console.error('Le programme Fortran est introuvable ou ne repond pas : ' + EXE);
  console.error('Compile-le d\'abord : just build');
  process.exit(1);
}
const inside = (zone, x, y) => x >= zone.x1 && x <= zone.x2 && y >= zone.y1 && y <= zone.y2;

// Une place en halle est un berceau, un creux ou un poste. Chacune porte une bobine, ou 0.
const emptyState = () => ({
  nextCoil: 1,
  // La date réelle, en millisecondes, qui correspond à l'heure zéro de l'horloge. L'horloge compte des
  // secondes de simulation ; la date affichée est ce départ plus ces secondes.
  epoch: Date.now(),
  train: false,
  wagons: Array(WAGONS).fill(0),
  cradles: Array(CRADLES).fill(0),
  saddles: Array(SADDLES).fill(0),
  posts: Array(POSTS).fill(0),
  // Par place de camion : null, ou le nom du partenaire du camion qui s'y trouve.
  trucks: Array(TRUCKS).fill(null),
  truckBerths: Array(BERTHS).fill(0),     // la bobine de chaque berce de camion
  trainFrom: null,      // d'où vient le train qui est sur la voie : un fournisseur, 'plusieurs fournisseurs', ou null s'il est arrivé vide
  trainDest: null,      // les destinataires que ce train accepte : null pour tous, sinon la liste de leurs noms
  origin: {},           // d'où vient chaque bobine : le nom de son fournisseur
  dest: {},             // où va chaque bobine : le nom de son destinataire
  crane: { x: layout.home[0], y: layout.home[1] },
  sizes: {},            // taille de chaque bobine : 1 petite, 2 moyenne, 3 grosse
  status: {},           // état de chaque bobine : absent ou 0 brute, 1 cerclée, 2 emballée
  verified: {},         // les bobines qu'un humain a vérifiées
  human: null,          // l'humain en halle : null, ou { zone: rang de sa zone dans layout.closable }
  clock: 0,             // l'horloge de la simulation, en secondes. Elle avance avec le travail du pont
  // Par poste, le traitement lancé par la dernière pose : null, ou { coil, before, start, end }.
  // "before" est l'état de la bobine avant le traitement ; elle le garde à l'affichage jusqu'à "end".
  treatments: Array(POSTS).fill(null),
  // Le journal des traitements, du plus ancien au plus récent : { coil, kind, post, start, end }.
  // "en cours" ou "terminé" se lit en comparant "end" à l'horloge.
  log: [],
  job: null,            // le travail du pont en cours : voir startJob
  // Les bobines tombées du pont : "floor" donne la bobine de chaque ligne (0 : déjà ramassée),
  // "floorAt" sa position et la hauteur de ce sur quoi elle repose, { x, y, base }.
  floor: [],
  floorAt: [],
  breakdown: null,      // la panne du pont en cours : null, ou { start, end, cause }
  repair: null,         // le pont hors service après une collision : null, ou { heavy, start, duration, end } ; end null tant qu'il n'est pas au garage
  manual: null,         // la prise manuelle du pont : null, ou { hook } où hook est la bobine au crochet
  // Le sort d'une bobine après une anomalie : absent, ou 'blocked' (en attente de décision),
  // 'scrap' (rebut), 'second' (déclassée).
  flags: {},
  // Le dossier d'une bobine qui a eu une anomalie ou qu'un humain a jugée : { anomaly, decision, at }.
  cases: {},
});

function readJson(file, fallback) {
  try { return JSON.parse(fs.readFileSync(file, 'utf8')); } catch { return fallback; }
}

// L'état est relu au démarrage : on retrouve la halle comme on l'a laissée.
let state = readJson(STATE_FILE, emptyState());
let history = readJson(HISTORY_FILE, []);
// Ajuste l'état gardé à la halle en cours. Rend vrai s'il a fallu repartir d'une halle vide.
function fitState() {
  let emptied = false;
  // Un état d'une autre géométrie n'est plus lisible : la halle repart vide.
  if (!Array.isArray(state.cradles) || state.cradles.length !== CRADLES
    || !Array.isArray(state.saddles) || state.saddles.length !== SADDLES
    || !Array.isArray(state.wagons) || state.wagons.length !== WAGONS
    || (Array.isArray(state.truckBerths) && state.truckBerths.length !== BERTHS)
    || (Array.isArray(state.posts) && state.posts.length > POSTS)) {
    state = emptyState();
    history = [];
    emptied = true;
  }
  // Les nouveaux postes s'ajoutent à la fin de la liste : un état qui en a moins est complété, pas effacé.
  const padded = (list, filler) => (Array.isArray(list) && list.length <= POSTS ? list.concat(Array(POSTS - list.length).fill(filler)) : Array(POSTS).fill(filler));
  state.posts = padded(state.posts, 0);
  state.treatments = padded(state.treatments, null);
  // Un état d'avant les camions et les partenaires reste lisible : pas de camion, pas de destination.
  if (!Array.isArray(state.trucks) || state.trucks.length !== TRUCKS) state.trucks = Array(TRUCKS).fill(null);
  if (!Array.isArray(state.truckBerths)) state.truckBerths = Array(BERTHS).fill(0);
  if (!state.origin) state.origin = {};
  if (!state.dest) state.dest = {};
  if (state.trainFrom === undefined) state.trainFrom = null;
  if (!Array.isArray(state.floor) || !Array.isArray(state.floorAt) || state.floor.length !== state.floorAt.length) { state.floor = []; state.floorAt = []; }
  // Un état d'avant la date réelle : l'heure affichée devient celle de maintenant.
  if (!Number.isFinite(state.epoch)) state.epoch = Date.now() - Math.round((state.clock || 0) * 1000);
  if (!Array.isArray(state.trainDest)) state.trainDest = null;
  // Un humain dans une zone qui n'existe plus, un pont hors de la halle : on les ramène.
  if (state.human === undefined || (state.human && !layout.closable[state.human.zone])) state.human = null;
    if (!state.crane || state.crane.x > layout.length || state.crane.y > layout.width) state.crane = { x: layout.home[0], y: layout.home[1] };
  return emptied;
}
if (fitState()) console.log('Etat garde illisible avec cette halle : on repart d\'une halle vide.');
if (!state.status) state.status = {};
if (!state.verified) state.verified = {};
if (!Number.isFinite(state.clock)) state.clock = 0;
if (!Array.isArray(state.log)) state.log = [];
if (!state.flags) state.flags = {};
if (!state.cases) state.cases = {};
const SIZE_NAMES = ['', 'petite', 'moyenne', 'grosse'];
const sizeOf = (coil) => state.sizes[coil] || 2;
const STATUS_NAMES = ['brute', 'cerclée', 'emballée'];
const statusOf = (coil) => state.status[coil] || 0;
// Pour le Fortran, une bobine s'écrit numéro x 1000 + sort x 100 + état x 10 + taille.
// Le sort : 1 en attente de décision, 2 au rebut. "Déclassée" ne change rien pour le pont.
const flagOf = (coil) => ({ blocked: 1, scrap: 2 }[state.flags[coil]] || 0);
const code = (coil) => (coil ? coil * 1000 + flagOf(coil) * 100 + statusOf(coil) * 10 + sizeOf(coil) : 0);
let busy = false;
// Le rang d'un partenaire dans la liste, celui que le Fortran connaît. 0 : aucun, ou nom inconnu.
const rankOf = (name) => partners.findIndex((partner) => partner.name === name) + 1;
// Toutes les bobines présentes : sur le train, en halle, sur les camions.
const present = () => (state.train ? state.wagons : []).concat(state.cradles, state.saddles, state.posts, state.truckBerths, state.floor).filter((coil) => coil !== 0);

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
  // L'horloge, puis l'heure de fin du traitement de chaque poste (0 = aucun).
  lines.push(state.clock.toFixed(3));
  lines.push(state.treatments.map((t) => (t ? t.end.toFixed(3) : '0')).join(' '));
  // Les camions : par place, le rang du partenaire (0 = pas de camion), puis la bobine de chaque berce.
  if (TRUCKS > 0) {
    lines.push(state.trucks.map((name) => rankOf(name)).join(' '));
    lines.push(state.truckBerths.map(code).join(' '));
  }
  // Les destinations des bobines présentes : leur nombre, puis "bobine rang" pour chacune.
  const known = present().filter((coil) => rankOf(state.dest[coil]) > 0);
  lines.push(String(known.length));
  for (const coil of known) lines.push(`${coil} ${rankOf(state.dest[coil])}`);
  // Les destinataires du train : -1 s'il les prend tous, sinon leur nombre, puis leurs rangs.
  if (state.trainDest === null) lines.push('-1');
  else {
    const ranks = state.trainDest.map(rankOf).filter((rank) => rank > 0);
    lines.push(String(ranks.length));
    if (ranks.length > 0) lines.push(ranks.join(' '));
  }
  // Les bobines tombées : leur nombre, puis pour chacune la bobine, x, y, et la hauteur de ce qui est dessous.
  lines.push(String(state.floor.length));
  state.floor.forEach((coil, n) => lines.push(`${code(coil)} ${state.floorAt[n].x.toFixed(3)} ${state.floorAt[n].y.toFixed(3)} ${state.floorAt[n].base.toFixed(3)}`));
  fs.writeFileSync(FORTRAN_FILE, lines.join('\n') + '\n');
}

// Appelle le programme Fortran. Il lit la halle dans le fichier désigné par FOLOSO_HALL,
// et les réglages des traitements dans celui que désigne FOLOSO_CONFIG.
function fortran(args, configFile = CONFIG_FILE, hallFile = ACTIVE_HALL) {
  return new Promise((resolve) => {
    const options = { maxBuffer: 64 * 1024 * 1024, env: { ...ENV(), FOLOSO_CONFIG: configFile, FOLOSO_HALL: hallFile } };
    execFile(EXE, args, options, (error, stdout) => {
      if (error) { resolve({ ok: false, reason: 'Le programme Fortran ne repond pas : ' + error.message }); return; }
      try { resolve(JSON.parse(stdout)); } catch { resolve({ ok: false, reason: 'Reponse illisible du programme Fortran.' }); }
    });
  });
}

// Le tableau de l'état qui correspond à une sorte de place.
const placesOf = (kind) => ({ wagon: state.wagons, truck: state.truckBerths, cradle: state.cradles, saddle: state.saddles, post: state.posts, floor: state.floor }[kind]);

// Le nom d'une place pour l'historique : "zone G1, rangée 2, berceau 7" ou "zone G1, rangée 2, creux 7-8".
function placeName(kind, index) {
  if (kind === 'floor') return `au sol, tombée en x = ${state.floorAt[index - 1].x.toFixed(1)} m, y = ${state.floorAt[index - 1].y.toFixed(1)} m`;
  // Une berce : "wagon 2, berce 5" ou "camion C01, berce 2".
  if (kind === 'wagon') return `wagon ${layout.wagons[index - 1][2]}, berce ${((index - 1) % layout.wagonCradles) + 1}`;
  if (kind === 'truck') return `camion ${layout.trucks[layout.truckBerths[index - 1][2] - 1].name}, berce ${((index - 1) % layout.truckCradles) + 1}`;
  if (kind === 'post') {
    // Le rang du poste parmi ceux de sa sorte : "cerclage, poste 2".
    const sort = layout.posts[index - 1][2];
    const rank = layout.posts.slice(0, index).filter((post) => post[2] === sort).length;
    return `${POST_NAMES[sort]}, poste ${rank}`;
  }
  const [, , zone, row, column] = (kind === 'cradle' ? layout.cradles : layout.saddles)[index - 1];
  const where = `zone ${layout.zones[zone - 1].name}, rangée ${row}`;
  return kind === 'cradle' ? `${where}, berceau ${column}` : `${where}, creux ${column}-${column + 1}`;
}

// Applique les mouvements calculés à l'état, et les inscrit à l'historique.
function apply(moves, operation) {
  for (const move of moves) {
    const last = move.points[move.points.length - 1];
    state.crane = { x: last[0], y: last[1] };
    if (!move.coil) {
      // Un trajet à vide : le pont se range à son garage.
      history.push({ date: new Date().toISOString(), clock: move.start + move.time, operation, coil: '', from: '', to: 'garage du pont', seconds: Math.round(move.time) });
      continue;
    }
    placesOf(move.fromKind)[move.from - 1] = 0;
    if (move.fromKind === 'post') state.treatments[move.from - 1] = null;
    placesOf(move.toKind)[move.to - 1] = move.coil;
    state.status[move.coil] = move.status;
    // Une pose sur un poste qui traite : le traitement court de la pose jusqu'à "ready".
    if (move.toKind === 'post') {
      state.treatments[move.to - 1] = move.ready > 0
        ? { coil: move.coil, before: move.before, start: move.start + move.time, end: move.ready } : null;
      if (move.ready > 0) {
        state.log.push({ coil: move.coil, kind: layout.posts[move.to - 1][2], post: move.to, start: move.start + move.time, end: move.ready });
        state.log = state.log.slice(-LOG_KEPT);
      }
    }
    history.push({
      date: new Date().toISOString(),
      clock: move.start + move.time,      // l'heure de la simulation à la fin du mouvement
      operation,
      coil: move.coil,
      size: SIZE_NAMES[sizeOf(move.coil)],
      status: STATUS_NAMES[move.status],
      dest: state.dest[move.coil] || '',
      from: placeName(move.fromKind, move.from),
      to: placeName(move.toKind, move.to),
      seconds: Math.round(move.time),
    });
  }
}

const LABELS = { unload: 'Déchargement', load: 'Chargement', truck: 'Chargement camion', prepare: 'Préparation', clear: 'Débarras', move: 'Manuel', park: 'Garage' };

// Un humain entre dans une zone. Elle est fermée au pont tant qu'il y est.
// Il vérifie toutes les bobines qui s'y trouvent.
function humanEnters(index) {
  const zone = layout.closable[index];
  if (!zone) return { ok: false, reason: 'Cette zone n\'existe pas.', state };
  if (state.human) return { ok: false, reason: 'Un humain est déjà dans la halle.', state };
  if (inside(zone, state.crane.x, state.crane.y)) {
    return { ok: false, reason: 'Le pont est au-dessus de cette zone. Range-le d\'abord avec le bouton "Ranger le pont".', state };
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
  history.push({ date: new Date().toISOString(), clock: state.clock, operation: 'Vérification', coil: '', from: 'zone ' + zone.name, to: `${checked} bobines vérifiées`, seconds: '' });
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
  load: 'Aucune bobine emballée à charger pour les destinataires de ce train. Utilise "Préparer" d\'abord.',
  truck: 'Aucune bobine à charger pour ce camion.',
  prepare: 'Aucune bobine brute à préparer, ou aucun poste libre.',
  clear: 'La bobine tombée ne peut pas être prise : une autre est posée dessus.',
  park: 'Le pont est déjà à son garage.',
};

// --- Le travail du pont, pas à pas ---------------------------------------------
// Une opération (décharger, préparer, charger...) est un "travail" : le Fortran en calcule le plan,
// le serveur en garde la liste, et n'applique qu'un mouvement à la fois, quand la page le demande.
// Entre deux mouvements la halle peut changer (anomalie, décision, traitement prolongé) :
// chaque mouvement est donc recalculé au moment de partir, et le plan est refait s'il ne tient plus.
//   state.job = { name, label, extra, queue, first, moving, done, replans }
//   queue  : les mouvements à faire, chacun { coil, fromKind, from, toKind, to }, ou { park: true }
//   first  : le premier mouvement, déjà calculé avec le plan, tant qu'il est valable
//   moving : le mouvement en cours d'exécution à l'écran, { coil, fromKind, from, end }
const brief = (move) => (move.coil ? { coil: move.coil, fromKind: move.fromKind, from: move.from, toKind: move.toKind, to: move.to } : { park: true });
const REPLANS = 20;     // un travail qu'on doit replanifier plus souvent que ça est abandonné

// Le temps que met le pont, à vide, pour arriver au-dessus d'un poste : il part d'autant plus tôt.
function travel(post) {
  const [x, y] = layout.posts[post - 1];
  return Math.max(Math.abs(x - state.crane.x) / layout.speed[0], Math.abs(y - state.crane.y) / layout.speed[1]);
}

// Lance un travail : calcule son plan, puis fait le premier pas.
async function startJob(name, extra = []) {
  if (state.job) return { ok: false, reason: 'Le pont travaille déjà. Attends la fin, ou clique "Arrêter".', state };
  if (state.manual) return { ok: false, reason: 'Le pont est en prise manuelle. Quitte-la d\'abord.', state };
  if (state.breakdown) return { ok: false, reason: 'Le pont est en panne. Attends la remise en marche.', state };
  if (state.repair) return { ok: false, reason: OUT_OF_SERVICE, state };
  sweepFloor();
  writeFortranState();
  const plan = await fortran([name, FORTRAN_FILE, ...extra]);
  if (!plan.ok) return { ...plan, state };
  const idle = plan.moves.length === 0 || (name === 'park' && plan.moves[0].time === 0);
  if (idle) return { ok: false, reason: NOTHING[name] || 'Rien à faire.', state };
  state.job = { name, label: LABELS[name], extra, queue: plan.moves.map(brief), first: plan.moves[0], moving: null, done: 0, replans: 0 };
  return step();
}

// Termine le travail. "reason" dit pourquoi, s'il ne s'est pas fini tout seul.
function endJob(reason) {
  state.job = null;
  // C'était le retour au garage après une collision : la réparation commence.
  if (state.repair && state.repair.end === null) { startRepair(); reason = ''; }
  sweepFloor();
  save();
  return { ok: true, done: true, reason, state };
}

// Un pas du travail : le mouvement suivant, ou une attente, ou la fin.
async function step() {
  const job = state.job;
  if (!job) return { ok: true, done: true, state };
  // Une panne en cours : le pont ne fait rien avant la remise en marche.
  if (state.breakdown) {
    if (state.clock < state.breakdown.end - 0.5) { save(); return { ok: true, wait: true, breakdown: true, until: state.breakdown.end, rank: job.done, total: job.done + job.queue.length, state }; }
    repair();
  }
  // Le mouvement précédent est fini : l'horloge est au moins à son heure de fin.
  if (job.moving) { state.clock = Math.max(state.clock, job.moving.end); job.moving = null; }
  for (;;) {
    if (job.queue.length === 0) return endJob(job.stopped ? 'Opération arrêtée.' : '');
    const head = job.queue[0];
    // Une bobine encore en traitement : le pont ne part que pour arriver à la fin du traitement.
    // D'ici là rien n'est engagé : on peut encore terminer, prolonger, ou déclarer une anomalie.
    if (head.fromKind === 'post') {
      const running = state.treatments[head.from - 1];
      const leave = running && running.coil === head.coil ? running.end - travel(head.from) : 0;
      if (leave > state.clock + 0.5) {
        job.first = null;        // le mouvement calculé avec le plan ne vaut plus : l'heure aura changé
        save();
        return { ok: true, wait: true, until: leave, post: head.from, coil: head.coil, rank: job.done + 1, total: job.done + job.queue.length, state };
      }
    }
    let move = job.first;
    job.first = null;
    if (!move) {
      writeFortranState();
      const args = head.park ? ['park', FORTRAN_FILE] : ['move', FORTRAN_FILE, head.fromKind, String(head.from), head.toKind, String(head.to)];
      const result = await fortran(args);
      // Le mouvement est-il toujours celui du plan ? Même bobine, sinon la halle a changé.
      if (result.ok && result.moves.length > 0 && (head.park || result.moves[0].coil === head.coil)) move = result.moves[0];
    }
    if (!move) {
      // Ce mouvement n'est plus possible : on refait le plan à partir de la halle telle qu'elle est.
      job.replans += 1;
      if (job.replans > REPLANS) return endJob('Opération abandonnée : le plan ne tient plus.');
      writeFortranState();
      const plan = await fortran([job.name, FORTRAN_FILE, ...job.extra]);
      if (!plan.ok || plan.moves.length === 0) return endJob(job.done > 0 ? 'Le reste du plan n\'est plus possible : opération terminée.' : (plan.reason || NOTHING[job.name]));
      job.queue = plan.moves.map(brief);
      job.replanned = true;
      continue;
    }
    // Un pont remorqué va lentement : toutes les heures du trajet sont étirées.
    if (job.slow > 1) move = slowed(move, job.slow);
    const before = JSON.parse(JSON.stringify(state));
    apply([move], job.label);
    job.queue.shift();
    job.done += 1;
    job.moving = { coil: move.coil || 0, fromKind: move.fromKind || '', from: move.from || 0, toKind: move.toKind || '', to: move.to || 0,
      start: move.start, picked: move.start + (move.pickTime || 0), before: move.before, end: move.start + move.time };
    // Le hasard : ce mouvement sera peut-être coupé par une panne, à un instant tiré au sort.
    // La page la déclenche quand son horloge y arrive.
    const chances = state.repair ? { ok: false } : await fortran(['config']);
    if (chances.ok && Math.random() * 100 < chances.breakdownPercent) move.incident = { kind: 'breakdown', at: move.start + (0.1 + 0.8 * Math.random()) * move.time };
    // Ou bien le pont lâchera sa bobine, entre la prise et la pose.
    else if (chances.ok && move.coil && Math.random() * 100 < chances.dropPercent) {
      move.incident = { kind: 'drop', at: move.start + move.pickTime + (0.1 + 0.8 * Math.random()) * (move.time - move.pickTime) };
    }
    const replanned = Boolean(job.replanned);
    job.replanned = false;
    save();
    return { ok: true, move, before, replanned, rank: job.done, total: job.done + job.queue.length, state };
  }
}

// Arrête le travail : le mouvement en cours se termine, les suivants sont abandonnés.
function stopJob() {
  const job = state.job;
  if (!job) return { ok: false, reason: 'Le pont ne travaille pas.', state };
  job.queue = [];
  job.first = null;
  job.stopped = true;
  if (!job.moving) return endJob('Opération arrêtée.');
  save();
  return { ok: true, state };
}

// --- Les incidents du pont ------------------------------------------------------
// Une panne électrique fige le pont là où il est, charge suspendue. L'horloge et les traitements
// continuent. Elle a une durée prévue, qu'on peut raccourcir ou prolonger comme un traitement.
//   state.breakdown = { start, end, cause }     cause : manual (le bouton), random (le hasard), collision
const CAUSES = { manual: 'déclenchée à la main', random: 'au hasard', collision: 'après un choc' };
// Une ligne d'historique qui parle du pont, sans bobine.
const noteCrane = (operation, to) => history.push({ date: new Date().toISOString(), clock: state.clock, operation, coil: '', from: 'pont', to, seconds: '' });

async function breakDown(cause) {
  if (state.breakdown) return { ok: false, reason: 'Le pont est déjà en panne.', state };
  if (!CAUSES[cause]) return { ok: false, reason: 'Cause inconnue.', state };
  // La durée est tirée au sort entre le minimum et le maximum des réglages, lus par le Fortran.
  const settings = await fortran(['config']);
  const low = settings.ok ? settings.breakdownMin : 120, high = settings.ok ? settings.breakdownMax : 600;
  const duration = Math.round(low + Math.random() * (high - low));
  state.breakdown = { start: state.clock, end: state.clock + duration, cause };
  noteCrane('Panne', `arrêt prévu ${duration} s, ${CAUSES[cause]}`);
  save();
  return { ok: true, state };
}

// Raccourcit la panne (seconds null : elle finit tout de suite) ou la prolonge.
function adjustBreakdown(seconds) {
  if (!state.breakdown) return { ok: false, reason: 'Le pont n\'est pas en panne.', state };
  if (seconds === null) { state.breakdown.end = state.clock; repair(); } else state.breakdown.end += seconds;
  save();
  return { ok: true, state };
}

// La page dit que l'heure de la remise en marche est arrivée.
function breakdownOver() {
  if (state.breakdown && state.clock >= state.breakdown.end - 0.5) repair();
  save();
  return { ok: true, state };
}

// Remet le pont en marche. Le mouvement qu'il faisait a pris du retard : son heure de fin recule
// d'autant, et avec elle le traitement de la bobine qu'il allait poser sur un poste.
function repair() {
  const lasted = Math.max(0, state.clock - state.breakdown.start);
  const moving = state.job && state.job.moving;
  if (moving && state.breakdown.start < moving.end) {
    moving.end += lasted;
    if (moving.toKind === 'post') {
      const treatment = state.treatments[moving.to - 1];
      if (treatment && treatment.coil === moving.coil) {
        treatment.start += lasted; treatment.end += lasted;
        const line = logEntry(moving.to, moving.coil);
        if (line) { line.start += lasted; line.end += lasted; }
      }
    }
    // La ligne d'historique de ce mouvement : son heure et sa durée comptent la panne.
    const line = [...history].reverse().find((entry) => entry.coil === moving.coil && entry.coil !== '' && entry.seconds > 0);
    if (line && moving.coil) { line.clock += lasted; line.seconds += Math.round(lasted); }
  }
  noteCrane('Remise en marche', `panne de ${Math.round(lasted)} s`);
  state.breakdown = null;
}

// Marque une bobine heurtée, par une bobine qui tombe ou par le pont. Dans le stock ou sur un poste, elle
// attend un humain ; sur un wagon ou un camion, où l'humain ne va pas, le choc est seulement noté.
// Rend le numéro de la bobine, ou 0 s'il n'y en a pas à cette place.
function shock(kind, index, by) {
  const other = placesOf(kind)[index - 1];
  if (!other) return 0;
  if (!['cradle', 'saddle', 'post'].includes(kind)) { note('Choc', other, placeName(kind, index), `heurtée par ${by}`); return other; }
  if (state.flags[other] === 'scrap' || state.flags[other] === 'blocked') return other;
  const running = kind === 'post' && state.treatments[index - 1] && state.clock < state.treatments[index - 1].end;
  if (running) raiseAnomaly(index, 'shock');
  else {
    state.flags[other] = 'blocked';
    state.cases[other] = { anomaly: 'shock', decision: null, at: state.clock };
    note('Anomalie', other, placeName(kind, index), `choc : heurtée par ${by}`);
  }
  return other;
}

// La bobine "coil" tombe du pont en (x, y). Rend les bobines qu'elle heurte.
async function fallAt(coil, x, y, cause) {
  state.crane = { x, y };
  writeFortranState();
  const fall = await fortran(['fall', FORTRAN_FILE, String(sizeOf(coil)), x.toFixed(3), y.toFixed(3)]);
  const base = fall.ok ? fall.base : 0;
  state.floor.push(coil);
  state.floorAt.push({ x, y, base });
  state.flags[coil] = 'scrap';
  state.cases[coil] = { anomaly: 'shock', decision: 'scrap', at: state.clock };
  note('Chute', coil, 'pont', `tombée en x = ${x.toFixed(1)} m, y = ${y.toFixed(1)} m, ${CAUSES[cause]} : rebut à ramasser`);
  const hit = [];
  for (const touched of fall.ok ? fall.touched : []) {
    if (placesOf(touched.kind)[touched.index - 1] === coil) continue;
    const other = shock(touched.kind, touched.index, `la bobine ${coil}`);
    if (other) hit.push(other);
  }
  return hit;
}

// Le pont lâche la bobine qu'il porte, en (x, y) : la page dit où est le crochet.
// La bobine reste là où elle tombe : un rebut, et un obstacle, qu'il faudra ramasser.
// Le Fortran dit sur quoi elle tombe ; les bobines heurtées attendent la décision d'un humain.
async function dropLoad(cause, url) {
  const x = Number(url.searchParams.get('x')), y = Number(url.searchParams.get('y'));
  if (!url.searchParams.has('x') || !url.searchParams.has('y') || !(x >= 0 && x <= layout.length && y >= 0 && y <= layout.width)) {
    return { ok: false, reason: 'Position de la chute illisible.', state };
  }
  const hook = state.manual && state.manual.hook;
  const moving = !state.manual && state.job && state.job.moving && state.job.moving.coil ? state.job.moving : null;
  if (!hook && !(moving && state.clock >= moving.picked - 1)) return { ok: false, reason: 'Le pont ne porte pas de bobine.', state };
  const coil = hook ? hook.coil : moving.coil;
  if (hook) {
    // En manuel, la bobine était encore inscrite à sa place de départ.
    placesOf(hook.fromKind)[hook.from - 1] = 0;
    if (hook.fromKind === 'post') state.treatments[hook.from - 1] = null;
    state.manual.hook = null;
  } else {
    // En automatique, le mouvement était déjà appliqué : on défait la pose, et l'opération s'arrête là.
    placesOf(moving.toKind)[moving.to - 1] = 0;
    state.status[coil] = moving.before;
    if (moving.toKind === 'post') {
      state.treatments[moving.to - 1] = null;
      const at = state.log.lastIndexOf(logEntry(moving.to, coil));
      if (at >= 0) state.log.splice(at, 1);
    }
    const line = [...history].reverse().find((entry) => entry.coil === coil && entry.seconds > 0);
    if (line) { line.to = 'tombée en route'; line.clock = state.clock; line.seconds = Math.round(state.clock - moving.start); }
    state.job = null;
  }
  const hit = await fallAt(coil, x, y, cause);
  save();
  return { ok: true, dropped: coil, hit, state };
}

// Les lignes des bobines ramassées sont retirées quand le pont ne travaille pas : pendant un travail,
// le plan désigne les bobines tombées par leur rang, qui ne doit pas changer.
function sweepFloor() {
  if (state.job || state.manual) return;
  state.floorAt = state.floorAt.filter((spot, n) => state.floor[n] !== 0);
  state.floor = state.floor.filter((coil) => coil !== 0);
}

// --- La collision en prise manuelle, et la réparation au garage -----------------------
// Sécurité anti-collision coupée, le pont en manuel peut heurter une bobine, un wagon, un camion.
// Légère : à vide et à l'allure x1. Le pont rentre seul au garage, pour quelques heures de contrôle.
// Grave : avec une bobine au crochet, ou plus vite. La bobine tombe, le pont est remorqué, pour des jours.
//   state.repair = { heavy, start, duration, end }     end : null tant que le pont n'est pas au garage
const OUT_OF_SERVICE = 'Le pont est hors service après une collision. Attends sa remise en service.';
// Un pont remorqué met quatre fois plus de temps.
const TOWING = 4;
const span = (seconds) => (seconds < 86400 ? `${Math.floor(seconds / 3600)} h ${String(Math.round(seconds % 3600 / 60)).padStart(2, '0')}`
  : `${Math.floor(seconds / 86400)} j ${Math.round(seconds % 86400 / 3600)} h`);

// Le même mouvement, "factor" fois plus lent.
function slowed(move, factor) {
  return { ...move, time: move.time * factor, pickTime: (move.pickTime || 0) * factor, wait: (move.wait || 0) * factor,
    points: move.points.map((point) => [point[0], point[1], point[2], point[3] * factor]) };
}

// La page signale un choc : le pont est en (x, y), à l'allure "allure", et "hit" liste les places heurtées.
async function collide(url) {
  if (!state.manual) return { ok: false, reason: 'Une collision n\'arrive qu\'en prise manuelle.', state };
  if (state.breakdown) return { ok: false, reason: 'Le pont est en panne.', state };
  if (state.repair) return { ok: false, reason: OUT_OF_SERVICE, state };
  const x = Number(url.searchParams.get('x')), y = Number(url.searchParams.get('y')), pace = Number(url.searchParams.get('allure'));
  if (!url.searchParams.has('x') || !url.searchParams.has('y') || !(x >= 0 && x <= layout.length && y >= 0 && y <= layout.width)) {
    return { ok: false, reason: 'Position du choc illisible.', state };
  }
  const hook = state.manual.hook;
  const heavy = Boolean(hook) || pace > 1;
  state.crane = { x, y };
  noteCrane('Collision', `${heavy ? 'grave' : 'légère'}, en x = ${x.toFixed(1)} m, y = ${y.toFixed(1)} m, `
    + (hook ? `bobine ${hook.coil} au crochet` : `à vide, allure x${pace > 0 ? pace : 1}`));
  // Les bobines heurtées : la page les désigne par leur place, "sorte:numéro".
  const hit = [];
  const by = hook ? `la bobine ${hook.coil}, portée par le pont` : 'le pont';
  for (const word of String(url.searchParams.get('hit') || '').split(',').slice(0, 12)) {
    const [kind, text] = word.split(':'), index = Number(text);
    if (!KINDS.includes(kind) || kind === 'floor' || !Number.isInteger(index) || index < 1 || index > placesOf(kind).length) continue;
    if (hook && kind === hook.fromKind && index === hook.from) continue;      // c'est la bobine au crochet elle-même
    const other = shock(kind, index, by);
    if (other && !hit.includes(other)) hit.push(other);
  }
  // La bobine portée tombe là où est le pont.
  let dropped = 0;
  if (hook) {
    dropped = hook.coil;
    placesOf(hook.fromKind)[hook.from - 1] = 0;
    if (hook.fromKind === 'post') state.treatments[hook.from - 1] = null;
    state.manual.hook = null;
    for (const other of await fallAt(dropped, x, y, 'collision')) if (!hit.includes(other)) hit.push(other);
  }
  state.manual = null;
  // La durée de la réparation est tirée au sort dès maintenant ; elle ne court qu'une fois le pont au garage.
  const settings = await fortran(['config']);
  const unit = heavy ? 86400 : 3600;
  const low = settings.ok ? (heavy ? settings.heavyRepairMin : settings.lightRepairMin) : 2;
  const high = settings.ok ? (heavy ? settings.heavyRepairMax : settings.lightRepairMax) : (heavy ? 4 : 12);
  state.repair = { heavy, start: state.clock, duration: Math.round((low + Math.random() * (high - low)) * unit), end: null };
  // Le retour au garage : seul si le choc est léger, remorqué s'il est grave.
  writeFortranState();
  const plan = await fortran(['park', FORTRAN_FILE]);
  let first;
  if (plan.ok && plan.moves.length > 0 && plan.moves[0].time > 0) {
    state.job = { name: 'park', label: heavy ? 'Remorquage' : 'Retour au garage', extra: [], queue: plan.moves.map(brief), first: plan.moves[0], moving: null, done: 0, replans: 0, slow: heavy ? TOWING : 1 };
    first = await step();
  } else {
    // Déjà au garage, ou aucun trajet : il est réparé là où il est.
    startRepair();
    save();
    first = { ok: true, done: true, state };
  }
  return { ...first, collision: { heavy, hit, dropped }, state };
}

// Le pont est arrivé : la réparation commence.
function startRepair() {
  const repair = state.repair;
  repair.arrived = state.clock;
  repair.end = state.clock + repair.duration;
  noteCrane('Réparation', `au garage après une collision ${repair.heavy ? 'grave' : 'légère'}, durée prévue ${span(repair.duration)}`);
}

// Raccourcit la réparation (seconds null : elle finit tout de suite) ou la prolonge.
function adjustRepair(seconds) {
  const repair = state.repair;
  if (!repair) return { ok: false, reason: 'Le pont n\'est pas en réparation.', state };
  if (repair.end === null) return { ok: false, reason: 'Le pont n\'est pas encore au garage.', state };
  if (seconds === null) repair.end = state.clock; else repair.end += seconds;
  repairOver();
  return { ok: true, state };
}

// La page dit que l'heure de la remise en service est arrivée.
function repairOver() {
  const repair = state.repair;
  if (repair && repair.end !== null && state.clock >= repair.end - 0.5) {
    noteCrane('Remise en service', `réparation de ${span(Math.max(0, state.clock - repair.arrived))}`);
    state.repair = null;
  }
  save();
  return { ok: true, state };
}

// --- La prise manuelle du pont -------------------------------------------------
// En manuel, c'est la page qui déplace le pont et dit où il est. Le serveur garde la position,
// et fait juger chaque prise et chaque pose par le Fortran, avec les mêmes règles qu'en automatique.
// La bobine au crochet reste inscrite à sa place de départ jusqu'à la pose :
//   state.manual = { hook: null | { coil, fromKind, from, at } }     "at" : l'heure de la prise
const LABEL_MANUAL = 'Manuel';

// La page dit où est le pont. Sans position dans l'adresse, ou hors de la halle, le pont ne bouge pas.
function craneAt(url) {
  if (!url.searchParams.has('x') || !url.searchParams.has('y')) return;
  const x = Number(url.searchParams.get('x')), y = Number(url.searchParams.get('y'));
  if (Number.isFinite(x) && Number.isFinite(y) && x >= 0 && x <= layout.length && y >= 0 && y <= layout.width) state.crane = { x, y };
}

function manualOn() {
  if (state.manual) return { ok: true, state };
  if (state.repair) return { ok: false, reason: OUT_OF_SERVICE, state };
  state.manual = { hook: null };
  save();
  return { ok: true, state };
}

function manualOff() {
  if (!state.manual) return { ok: true, state };
  if (state.manual.hook) return { ok: false, reason: 'Le pont porte une bobine : pose-la d\'abord.', state };
  state.manual = null;
  sweepFloor();
  save();
  return { ok: true, state };
}

// Lit la place visée dans l'adresse. Rend null si elle n'existe pas.
function placeIn(url) {
  const kind = url.searchParams.get('kind'), index = Number(url.searchParams.get('index'));
  if (!KINDS.includes(kind) || !Number.isInteger(index) || index < 1 || index > placesOf(kind).length) return null;
  return { kind, index };
}

async function manualTake(place) {
  if (!state.manual) return { ok: false, reason: 'Le pont n\'est pas en prise manuelle.', state };
  if (state.manual.hook) return { ok: false, reason: 'Le pont porte déjà une bobine.', state };
  if (state.breakdown) return { ok: false, reason: 'Le pont est en panne.', state };
  if (!place) return { ok: false, reason: 'Cette place n\'existe pas.', state };
  writeFortranState();
  const verdict = await fortran(['check', FORTRAN_FILE, place.kind, String(place.index)]);
  if (!verdict.ok) return { ...verdict, state };
  state.manual.hook = { coil: placesOf(place.kind)[place.index - 1], fromKind: place.kind, from: place.index, at: state.clock };
  save();
  return { ok: true, state };
}

async function manualPut(place) {
  const hook = state.manual && state.manual.hook;
  if (!hook) return { ok: false, reason: 'Le pont ne porte pas de bobine.', state };
  if (state.breakdown) return { ok: false, reason: 'Le pont est en panne.', state };
  if (!place) return { ok: false, reason: 'Cette place n\'existe pas.', state };
  // Reposée là où elle était : rien ne change.
  if (place.kind === hook.fromKind && place.index === hook.from) {
    state.manual.hook = null;
    save();
    return { ok: true, state, back: true };
  }
  writeFortranState();
  const verdict = await fortran(['check', FORTRAN_FILE, hook.fromKind, String(hook.from), place.kind, String(place.index)]);
  if (!verdict.ok) return { ...verdict, state };
  const crane = { ...state.crane };
  apply(verdict.moves, LABEL_MANUAL);
  state.crane = crane;                                  // le pont est là où la page l'a mené
  history[history.length - 1].seconds = Math.round(state.clock - hook.at);   // la durée réelle, de la prise à la pose
  state.manual.hook = null;
  save();
  return { ok: true, state, move: undefined, put: verdict.moves[0] };
}

// --- Les traitements pilotés à la main ---------------------------------------
// Depuis le suivi de la page : finir plus tôt, prolonger, déclencher une anomalie, puis décider.

// La dernière ligne du journal pour ce poste et cette bobine.
const logEntry = (post, coil) => [...state.log].reverse().find((line) => line.post === post && line.coil === coil);

// Le traitement en cours sur un poste (numéroté à partir de 1), ou une raison de refus.
function runningTreatment(post) {
  const treatment = state.treatments[post - 1];
  if (!Number.isInteger(post) || !treatment) return { reason: 'Aucun traitement sur ce poste.' };
  if (state.clock >= treatment.end) return { reason: 'Ce traitement est déjà terminé.' };
  return { treatment };
}

function note(operation, coil, from, to) {
  history.push({ date: new Date().toISOString(), clock: state.clock, operation, coil, size: SIZE_NAMES[sizeOf(coil)], status: STATUS_NAMES[statusOf(coil)], from, to, seconds: '' });
}

// Termine tout de suite, ou prolonge de "seconds".
function adjustTreatment(post, seconds) {
  const { treatment, reason } = runningTreatment(post);
  if (!treatment) return { ok: false, reason, state };
  treatment.end = seconds === null ? state.clock : treatment.end + seconds;
  const line = logEntry(post, treatment.coil);
  if (line) { line.end = treatment.end; line.note = seconds === null ? 'terminé plus tôt' : 'prolongé'; }
  note(seconds === null ? 'Fin anticipée' : 'Prolongation', treatment.coil, placeName('post', post), seconds === null ? 'traitement terminé' : `+ ${seconds} s`);
  save();
  return { ok: true, state };
}

// Une anomalie : le traitement s'arrête, la bobine garde son état d'avant et attend une décision.
function raiseAnomaly(post, type) {
  const { treatment, reason } = runningTreatment(post);
  if (!treatment) return { ok: false, reason, state };
  if (!labelOf(layout.anomalyTypes, type)) return { ok: false, reason: 'Anomalie inconnue.', state };
  const coil = treatment.coil;
  state.status[coil] = treatment.before;
  state.flags[coil] = 'blocked';
  state.treatments[post - 1] = null;
  const line = logEntry(post, coil);
  if (line) { line.anomaly = type; line.stopped = state.clock; }
  state.cases[coil] = { anomaly: type, decision: null, at: state.clock };
  note('Anomalie', coil, placeName('post', post), labelOf(layout.anomalyTypes, type));
  save();
  return { ok: true, state };
}

// La décision de l'humain sur une bobine en anomalie. Il doit être dans la zone du poste.
async function decide(coil, decision) {
  const post = state.posts.indexOf(coil) + 1;
  if (!Number.isInteger(coil) || post === 0 || state.flags[coil] !== 'blocked') return { ok: false, reason: 'Cette bobine n\'attend pas de décision.', state };
  if (!labelOf(layout.decisions, decision)) return { ok: false, reason: 'Décision inconnue.', state };
  const [x, y, kind] = layout.posts[post - 1];
  if (!state.human || !inside(layout.closable[state.human.zone], x, y)) {
    return { ok: false, reason: 'Il faut d\'abord faire entrer un humain dans la zone de ce poste.', state };
  }
  const line = logEntry(post, coil);
  if (line) { line.decision = decision; line.decided = state.clock; }
  delete state.flags[coil];
  if (decision === 'scrap') state.flags[coil] = 'scrap';
  if (decision === 'second') state.flags[coil] = 'second';
  if (decision === 'recondition') state.status[coil] = 0;
  // Conforme, à retraiter, déclassée : le traitement repart du début sur le même poste,
  // avec la durée des réglages.
  if (['accept', 'rework', 'second'].includes(decision)) {
    const config = await fortran(['config']);
    if (!config.ok) return { ok: false, reason: config.reason, state };
    const duration = config[kind][sizeOf(coil) - 1] * config.postFactor[post - 1];
    const before = statusOf(coil);
    state.status[coil] = kind === 'packing' ? 2 : Math.max(before, 1);
    state.treatments[post - 1] = { coil, before, start: state.clock, end: state.clock + duration };
    state.log.push({ coil, kind, post, start: state.clock, end: state.clock + duration, note: decision === 'rework' ? 'retraitée' : decision === 'second' ? 'second choix' : '' });
  }
  state.verified[coil] = true;
  state.cases[coil] = { ...state.cases[coil], decision, at: state.clock };
  note('Décision', coil, placeName('post', post), labelOf(layout.decisions, decision));
  save();
  return { ok: true, state };
}

// Où est une bobine dans la halle : sa sorte de place, son numéro et son centre. null si elle n'y est pas.
function findCoil(coil) {
  for (const [kind, points] of [['cradle', layout.cradles], ['saddle', layout.saddles], ['post', layout.posts]]) {
    const n = placesOf(kind).indexOf(coil);
    if (n >= 0) return { kind, index: n + 1, x: points[n][0], y: points[n][1] };
  }
  return null;
}

// Un humain juge une bobine de la zone où il se trouve : n'importe laquelle, déjà jugée ou non.
// "type" est le défaut constaté ; il est demandé pour une bobine sans dossier, sauf si elle est conforme.
async function judge(coil, decision, type) {
  const place = Number.isInteger(coil) && coil > 0 ? findCoil(coil) : null;
  if (!place) return { ok: false, reason: 'Cette bobine n\'est pas dans la halle.', state };
  if (!labelOf(layout.decisions, decision)) return { ok: false, reason: 'Décision inconnue.', state };
  if (!state.human || !inside(layout.closable[state.human.zone], place.x, place.y)) {
    return { ok: false, reason: 'Il faut un humain dans la zone où se trouve cette bobine.', state };
  }
  // Une bobine arrêtée sur son poste par une anomalie : c'est la première décision, le traitement peut repartir.
  // Une bobine bloquée après un choc, hors d'un traitement, se juge par la voie ordinaire, plus bas.
  const stopped = place.kind === 'post' ? logEntry(place.index, coil) : null;
  if (state.flags[coil] === 'blocked' && stopped && stopped.anomaly && !stopped.decision) return decide(coil, decision);

  const file = state.cases[coil];
  if (!file && decision !== 'accept' && !labelOf(layout.anomalyTypes, type)) {
    return { ok: false, reason: 'Il faut dire quel défaut a été constaté.', state };
  }
  const old = file && file.decision ? labelOf(layout.decisions, file.decision) : 'aucune';
  // Un traitement encore en cours sur son poste : la bobine n'a pas encore son nouvel état.
  const post = place.kind === 'post' ? place.index : 0;
  const running = post && state.treatments[post - 1] && state.clock < state.treatments[post - 1].end ? state.treatments[post - 1] : null;
  const stops = ['rework', 'recondition', 'scrap'].includes(decision);
  if (running && stops) {
    state.status[coil] = running.before;
    state.treatments[post - 1] = null;
    const line = logEntry(post, coil);
    if (line) { line.end = state.clock; line.note = 'interrompu par l\'humain'; }
  }
  delete state.flags[coil];
  if (decision === 'scrap') state.flags[coil] = 'scrap';
  if (decision === 'second') state.flags[coil] = 'second';
  if (decision === 'recondition') state.status[coil] = 0;
  // À retraiter : la dernière étape est à refaire. Si on vient d'interrompre un traitement, c'est déjà le cas.
  if (decision === 'rework' && !running) state.status[coil] = Math.max(0, statusOf(coil) - 1);
  state.verified[coil] = true;
  if (file || decision !== 'accept') state.cases[coil] = { anomaly: file ? file.anomaly : type, decision, at: state.clock };
  note('Révision', coil, placeName(place.kind, place.index), `${old} -> ${labelOf(layout.decisions, decision)}`);
  save();
  return { ok: true, state };
}

// --- Les réglages -----------------------------------------------------------
// Le Fortran est seul juge : il lit le fichier et dit s'il est bon. Le serveur ne fait qu'écrire.

// Le texte d'un fichier de réglages (une "namelist" Fortran) à partir de trois listes de nombres.
function configText(strapping, packing, factors, incidents) {
  const list = (values) => values.map((value) => String(Number(value))).join(', ');
  return [
    '! FoLoSo - réglages des traitements. Écrit par la page de paramétrage.',
    '! Les valeurs par défaut sont dans config/traitements.nml.',
    '&treatments',
    '  ! Durée de base d\'un cerclage, en secondes : petite, moyenne, grosse.',
    `  strapping = ${list(strapping)}`,
    '  ! Durée de base d\'un emballage, en secondes : petite, moyenne, grosse.',
    `  packing = ${list(packing)}`,
    '  ! Coefficient de chaque poste, dans l\'ordre des postes de la halle (halle.nml).',
    `  post_factor = ${list(factors)}`,
    '/',
    '',
    '! Les incidents du pont.',
    '&incidents',
    '  ! La chance, en pour cent, qu\'un mouvement du pont soit coupé par une panne électrique. 0 : jamais.',
    `  breakdown_percent = ${Number(incidents.breakdownPercent)}`,
    '  ! La durée d\'une panne est tirée au sort entre ces deux valeurs, en secondes.',
    `  breakdown_min = ${Number(incidents.breakdownMin)}`,
    `  breakdown_max = ${Number(incidents.breakdownMax)}`,
    '  ! La chance, en pour cent, que le pont lâche la bobine qu\'il porte pendant un mouvement. 0 : jamais.',
    `  drop_percent = ${Number(incidents.dropPercent)}`,
    '  ! Après une collision légère, le pont est réparé au garage : durée tirée au sort entre ces deux valeurs, en heures.',
    `  light_repair_min = ${Number(incidents.lightRepairMin)}`,
    `  light_repair_max = ${Number(incidents.lightRepairMax)}`,
    '  ! Après une collision grave : durée tirée au sort entre ces deux valeurs, en jours.',
    `  heavy_repair_min = ${Number(incidents.heavyRepairMin)}`,
    `  heavy_repair_max = ${Number(incidents.heavyRepairMax)}`,
    '/',
    '',
  ].join('\n');
}

// Lit dans l'adresse une liste de "count" nombres séparés par des virgules. null si ce n'en est pas une.
function numberList(text, count) {
  const values = String(text || '').split(',').map(Number);
  return values.length === count && values.every((value) => Number.isFinite(value)) ? values : null;
}

// Enregistre de nouveaux réglages. Ils sont d'abord écrits à côté et soumis au Fortran :
// le fichier en cours n'est remplacé que s'il les accepte.
// Enregistre les réglages. L'adresse donne les traitements, ou les incidents, ou les deux :
// ce qu'elle ne donne pas est repris du fichier en cours. Le Fortran contrôle avant qu'on remplace.
async function saveConfig(url) {
  const current = await fortran(['config']);
  if (!current.ok) return current;
  const has = (name) => url.searchParams.has(name);
  const strapping = has('strapping') ? numberList(url.searchParams.get('strapping'), 3) : current.strapping;
  const packing = has('packing') ? numberList(url.searchParams.get('packing'), 3) : current.packing;
  const factors = has('factors') ? numberList(url.searchParams.get('factors'), POSTS) : current.postFactor;
  const one = (name, kept) => (has(name) ? (url.searchParams.get(name).trim() === '' ? NaN : Number(url.searchParams.get(name))) : kept);
  const incidents = { breakdownPercent: one('breakdownPercent', current.breakdownPercent), breakdownMin: one('breakdownMin', current.breakdownMin), breakdownMax: one('breakdownMax', current.breakdownMax),
    dropPercent: one('dropPercent', current.dropPercent),
    lightRepairMin: one('lightRepairMin', current.lightRepairMin), lightRepairMax: one('lightRepairMax', current.lightRepairMax),
    heavyRepairMin: one('heavyRepairMin', current.heavyRepairMin), heavyRepairMax: one('heavyRepairMax', current.heavyRepairMax) };
  if (!strapping || !packing || !factors || Object.values(incidents).some((value) => !Number.isFinite(value))) return { ok: false, reason: 'Il faut des nombres dans toutes les cases.' };
  const candidate = CONFIG_FILE + '.essai';
  fs.writeFileSync(candidate, configText(strapping, packing, factors, incidents));
  const verdict = await fortran(['config'], candidate);
  if (verdict.ok) fs.renameSync(candidate, CONFIG_FILE); else fs.rmSync(candidate, { force: true });
  return verdict;
}

// --- Le train et les camions --------------------------------------------------
const pick = (list) => list[Math.floor(Math.random() * list.length)];

// Les bobines qui quittent la halle : on oublie ce qu'on savait d'elles.
function forget(coils) {
  for (const coil of coils) {
    for (const table of [state.sizes, state.status, state.verified, state.flags, state.cases, state.origin, state.dest]) delete table[coil];
  }
}

// Un train arrive sur une voie libre. "full" : plein de bobines neuves, sinon vide.
// "rank" est le rang du fournisseur dans la liste ; 0 : plusieurs fournisseurs, tirés au sort bobine par bobine.
// Chaque bobine reçoit sa taille et son destinataire, tirés au sort.
function trainArrives(full, rank) {
  if (state.train) return { ok: false, reason: 'Il y a déjà un train sur la voie. Fais-le partir d\'abord.', state };
  const suppliers = partners.filter((partner) => partner.kind === 'supplier');
  const receivers = partners.filter((partner) => partner.kind === 'client' || partner.kind === 'site');
  if (full && rank > 0 && (!partners[rank - 1] || partners[rank - 1].kind !== 'supplier')) return { ok: false, reason: 'Ce partenaire n\'est pas un fournisseur.', state };
  if (full && suppliers.length === 0) return { ok: false, reason: 'Aucun fournisseur dans la liste des partenaires.', state };
  state.train = true;
  state.trainDest = null;
  state.trainFrom = !full ? null : rank > 0 ? partners[rank - 1].name : 'plusieurs fournisseurs';
  state.wagons = state.wagons.map(() => {
    if (!full) return 0;
    const coil = state.nextCoil++;
    state.sizes[coil] = 1 + Math.floor(Math.random() * 3);
    state.origin[coil] = rank > 0 ? partners[rank - 1].name : pick(suppliers).name;
    if (receivers.length > 0) state.dest[coil] = pick(receivers).name;
    return coil;
  });
  history.push({ date: new Date().toISOString(), clock: state.clock, operation: 'Arrivée', coil: '', from: state.trainFrom || '', to: full ? `train de ${state.wagons.length} bobines` : 'train vide', seconds: 0 });
  save();
  return { ok: true, state };
}

// Les destinataires que le train accepte : "ranks" est une liste de rangs, ou null pour tous.
// Seuls les clients livrés par train y ont leur place.
function trainDestinations(ranks) {
  if (!state.train) return { ok: false, reason: 'Aucun train sur la voie.', state };
  if (ranks === null) state.trainDest = null;
  else {
    const chosen = ranks.map((rank) => partners[rank - 1]);
    if (chosen.some((partner) => !partner || !partner.train || partner.kind === 'supplier')) return { ok: false, reason: 'Un de ces partenaires ne se livre pas par train.', state };
    state.trainDest = chosen.map((partner) => partner.name);
  }
  save();
  return { ok: true, state };
}

// Le train quitte la voie avec ce qu'il porte : plein, vide ou à moitié.
function trainLeaves() {
  if (!state.train) return { ok: false, reason: 'Aucun train sur la voie.', state };
  const gone = state.wagons.filter((coil) => coil !== 0);
  // Où part chaque bobine, pour l'historique : "Tôlerie Martin 4, Emboutissage Durand 2".
  const count = {};
  for (const coil of gone) count[state.dest[coil] || 'sans destinataire'] = (count[state.dest[coil] || 'sans destinataire'] || 0) + 1;
  const detail = Object.entries(count).map(([name, n]) => `${name} ${n}`).join(', ');
  history.push({ date: new Date().toISOString(), clock: state.clock, operation: 'Départ', coil: '', from: 'train', to: gone.length > 0 ? `${gone.length} bobines : ${detail}` : 'à vide', seconds: 0 });
  forget(gone);
  state.wagons = state.wagons.map(() => 0);
  state.train = false;
  state.trainFrom = null;
  state.trainDest = null;
  save();
  return { ok: true, state, gone: gone.length };
}

// Les berces de la place de camion numéro "spot" : leurs rangs dans state.truckBerths.
const berthsOf = (spot) => layout.truckBerths.map((berth, n) => [berth[2], n]).filter(([owner]) => owner === spot).map(([, n]) => n);

// Un camion arrive sur une place libre, pour un partenaire qui se sert par camion.
function truckArrives(spot, rank) {
  if (!Number.isInteger(spot) || spot < 1 || spot > TRUCKS) return { ok: false, reason: 'Cette place de camion n\'existe pas.' };
  if (state.trucks[spot - 1]) return { ok: false, reason: `Il y a déjà un camion sur la place ${layout.trucks[spot - 1].name}.`, state };
  const partner = partners[rank - 1];
  if (!partner || !partner.truck || partner.kind === 'supplier') return { ok: false, reason: 'Ce partenaire ne se sert pas par camion.', state };
  state.trucks[spot - 1] = partner.name;
  history.push({ date: new Date().toISOString(), clock: state.clock, operation: 'Arrivée', coil: '', from: partner.name, to: `camion vide, place ${layout.trucks[spot - 1].name}`, seconds: 0 });
  save();
  return { ok: true, state };
}

// Le camion repart avec ce qu'il porte.
function truckLeaves(spot) {
  if (!Number.isInteger(spot) || spot < 1 || spot > TRUCKS) return { ok: false, reason: 'Cette place de camion n\'existe pas.' };
  const name = state.trucks[spot - 1];
  if (!name) return { ok: false, reason: 'Aucun camion sur cette place.', state };
  const gone = berthsOf(spot).map((n) => state.truckBerths[n]).filter((coil) => coil !== 0);
  history.push({ date: new Date().toISOString(), clock: state.clock, operation: 'Départ', coil: '', from: `camion, place ${layout.trucks[spot - 1].name}`, to: `${name} : ${gone.length} bobines`, seconds: 0 });
  forget(gone);
  for (const n of berthsOf(spot)) state.truckBerths[n] = 0;
  state.trucks[spot - 1] = null;
  save();
  return { ok: true, state, gone: gone.length };
}

// --- Les partenaires ----------------------------------------------------------
// Recharge la liste depuis data/partenaires.nml. Le Fortran la contrôle ; s'il la refuse, la liste en service reste.
async function reloadPartners() {
  const options = { encoding: 'utf8', env: { ...ENV(), FOLOSO_PARTNERS: PARTNERS_FILE } };
  const list = await new Promise((resolve) => execFile(EXE, ['partners'], options, (error, stdout) => {
    try { resolve(JSON.parse(stdout)); } catch { resolve({ ok: false, reason: 'Le programme Fortran ne repond pas.' }); }
  }));
  if (list.ok === false) return list;
  fs.copyFileSync(PARTNERS_FILE, ACTIVE_PARTNERS);
  partners = list.partners;
  layout.partners = partners;
  // Un camion dont le partenaire a disparu de la liste repart à vide.
  state.trucks.forEach((name, n) => { if (name && rankOf(name) === 0) { for (const b of berthsOf(n + 1)) state.truckBerths[b] = 0; state.trucks[n] = null; } });
  save();
  return { ok: true };
}

const partnersSummary = (extra = {}) => ({
  ok: true,
  file: path.relative(__dirname, PARTNERS_FILE),
  text: fs.readFileSync(PARTNERS_FILE, 'utf8'),
  isDefault: fs.readFileSync(PARTNERS_FILE, 'utf8') === fs.readFileSync(DEFAULT_PARTNERS, 'utf8'),
  pending: fs.readFileSync(PARTNERS_FILE, 'utf8') !== fs.readFileSync(ACTIVE_PARTNERS, 'utf8'),
  partners,
  ...extra,
});

// --- La halle ---------------------------------------------------------------
// Recharge la halle depuis data/halle.nml. Le Fortran la lit et la contrôle ;
// s'il la refuse, la halle en cours reste en place.
async function reloadHall() {
  const raw = await fortran(['layout'], CONFIG_FILE, HALL_FILE);
  if (raw.ok === false) return { ok: false, reason: raw.reason };
  fs.copyFileSync(HALL_FILE, ACTIVE_HALL);
  adopt(raw);
  const emptied = fitState();
  save();
  return { ok: true, emptied };
}

// Ce que la page de paramétrage montre de la halle : le texte du fichier et quelques comptes.
function hallSummary(extra = {}) {
  return {
    ok: true,
    file: path.relative(__dirname, HALL_FILE),
    text: fs.readFileSync(HALL_FILE, 'utf8'),
    isDefault: fs.readFileSync(HALL_FILE, 'utf8') === fs.readFileSync(DEFAULT_HALL, 'utf8'),
    // Le fichier a-t-il changé depuis le dernier rechargement ?
    pending: fs.readFileSync(HALL_FILE, 'utf8') !== fs.readFileSync(ACTIVE_HALL, 'utf8'),
    length: layout.length, width: layout.width, top: layout.top,
    zones: layout.zones, areas: layout.areas,
    cradles: CRADLES, saddles: SADDLES, posts: POSTS, wagons: WAGONS, doors: layout.doors.length,
    trucks: TRUCKS, wagonCradles: layout.wagonCradles, truckCradles: layout.truckCradles,
    stored: state.cradles.concat(state.saddles, state.posts).filter((coil) => coil !== 0).length,
    ...extra,
  };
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
  if (route === '/parametres') {
    response.writeHead(200, { 'Content-Type': 'text/html; charset=utf-8' });
    fs.createReadStream(SETTINGS_PAGE).pipe(response);
    return;
  }
  if (route === '/api/hall') { send(response, 200, hallSummary()); return; }
  if (route === '/api/partners') { send(response, 200, partnersSummary()); return; }
  // Les réglages : lire (le Fortran relit le fichier), enregistrer, revenir aux valeurs par défaut.
  if (route === '/api/config') { send(response, 200, await fortran(['config'])); return; }
  if (route === '/api/config/save') { send(response, 200, await saveConfig(url)); return; }
  if (route === '/api/config/default') {
    fs.copyFileSync(DEFAULT_CONFIG, CONFIG_FILE);
    send(response, 200, await fortran(['config']));
    return;
  }
  if (route === '/api/layout') { send(response, 200, layout); return; }
  // L'horloge tourne dans la page, qui la rapporte ici. Elle ne recule jamais.
  if (route === '/api/clock/set') {
    // Règle la date et l'heure affichées : "epoch" est la date réelle de l'heure zéro, en millisecondes.
    // C'est la page qui la calcule, d'après l'heure qu'elle affiche. Seul ce départ change :
    // l'horloge, les durées et les traitements en cours ne bougent pas, et tout ce qui est
    // déjà daté se décale d'autant.
    const epoch = Number(url.searchParams.get('epoch'));
    if (!url.searchParams.has('epoch') || !Number.isFinite(epoch) || Math.abs(epoch) > 8.64e15) { send(response, 400, { ok: false, reason: 'Date illisible.' }); return; }
    state.epoch = Math.round(epoch);
    save();
    send(response, 200, { ok: true, state });
    return;
  }
  if (route === '/api/clock') {
    const t = Number(url.searchParams.get('t'));
    if (Number.isFinite(t) && t > state.clock && !busy) { state.clock = t; save(); }
    send(response, 200, { ok: true, clock: state.clock });
    return;
  }
  if (route === '/api/state') { send(response, 200, { ok: true, state }); return; }
  if (route === '/api/history') {
    // "max" : le nombre de lignes voulues, les plus récentes d'abord. 0 : toutes. Sans "max" : 200.
    const asked = url.searchParams.get('max');
    const max = asked === null ? 200 : Math.max(0, Math.floor(Number(asked)) || 0);
    send(response, 200, { ok: true, total: history.length, lines: (max === 0 ? history.slice() : history.slice(-max)).reverse() });
    return;
  }

  if (route === '/api/path') {
    if (state.job || state.manual) { send(response, 200, { ok: false, reason: state.manual ? 'Le pont est en prise manuelle.' : 'Le pont travaille. Attends la fin, ou clique "Arrêter".' }); return; }
    if (state.repair) { send(response, 200, { ok: false, reason: OUT_OF_SERVICE }); return; }
    const values = ['x1', 'y1', 'x2', 'y2'].map((name) => Number(url.searchParams.get(name)));
    if (values.some((value) => !Number.isFinite(value))) { send(response, 400, { ok: false, reason: 'Il faut x1, y1, x2, y2.' }); return; }
    writeFortranState();
    const result = await fortran(['path', FORTRAN_FILE, ...values.map((value) => value.toFixed(3))]);
    // Le pont reste là où ce trajet l'a mené.
    if (result.ok && result.moves.length > 0) {
      const last = result.moves[0].points[result.moves[0].points.length - 1];
      state.crane = { x: last[0], y: last[1] };
      state.clock = result.clock;
      save();
    }
    send(response, 200, result);
    return;
  }

  if (route === '/api/job') { send(response, 200, { ok: true, job: state.job ? { name: state.job.name, label: state.job.label, moving: Boolean(state.job.moving), left: state.job.queue.length } : null }); return; }

  // Les routes qui changent l'état : une seule à la fois.
  const guarded = ['/api/train', '/api/unload', '/api/load', '/api/prepare', '/api/clear', '/api/park', '/api/move', '/api/reset', '/api/human/enter', '/api/human/leave',
    '/api/treatment/finish', '/api/treatment/extend', '/api/treatment/anomaly', '/api/treatment/decide', '/api/coil/judge', '/api/hall/reload', '/api/hall/default',
    '/api/job/step', '/api/job/stop', '/api/incident', '/api/breakdown/finish', '/api/breakdown/extend', '/api/breakdown/over', '/api/repair/finish', '/api/repair/extend', '/api/repair/over', '/api/manual/on', '/api/manual/off', '/api/manual/at', '/api/manual/take', '/api/manual/put', '/api/train/empty', '/api/train/leave', '/api/train/dest', '/api/truck/arrive', '/api/truck/load', '/api/truck/leave', '/api/partners/reload', '/api/partners/default'];
  if (guarded.includes(route)) {
    if (busy) { send(response, 409, { ok: false, reason: 'Un calcul est deja en cours.' }); return; }
    busy = true;
    try {
      // Pendant un travail du pont, seuls passent : le pas suivant, l'arrêt, le pilotage des traitements,
      // le jugement d'une bobine, et l'humain quand le pont ne bouge pas.
      const always = ['/api/job/step', '/api/job/stop', '/api/incident', '/api/breakdown/finish', '/api/breakdown/extend', '/api/breakdown/over', '/api/treatment/finish', '/api/treatment/extend', '/api/treatment/anomaly', '/api/treatment/decide', '/api/coil/judge'];
      const still = ['/api/human/enter', '/api/human/leave'];
      if (state.job && !always.includes(route) && !(still.includes(route) && !state.job.moving)) {
        send(response, 200, { ok: false, reason: state.job.moving ? 'Le pont est en mouvement. Attends qu\'il s\'arrête.' : 'Le pont travaille. Attends la fin, ou clique "Arrêter".', state });
      } else if (state.manual && !always.includes(route) && !still.includes(route) && !route.startsWith('/api/manual/')) {
        // En prise manuelle, mêmes exceptions : les traitements, le jugement, l'humain, et les commandes manuelles.
        send(response, 200, { ok: false, reason: 'Le pont est en prise manuelle. Quitte-la d\'abord.', state });
      } else if (route.startsWith('/api/manual/')) {
        craneAt(url);
        if (route === '/api/manual/on') send(response, 200, manualOn());
        else if (route === '/api/manual/off') send(response, 200, manualOff());
        else if (route === '/api/manual/take') send(response, 200, await manualTake(placeIn(url)));
        else if (route === '/api/manual/put') send(response, 200, await manualPut(placeIn(url)));
        else { save(); send(response, 200, { ok: true }); }
      } else if (route === '/api/incident') {
        // Un incident du pont. "kind" : breakdown (panne électrique), ou drop (chute de la charge, en x, y).
        // "cause" : manual ou random.
        const kind = url.searchParams.get('kind'), cause = url.searchParams.get('cause') || 'manual';
        if (state.repair) send(response, 200, { ok: false, reason: OUT_OF_SERVICE, state });
        else if (kind === 'collision') send(response, 200, await collide(url));
        else if (kind === 'breakdown') send(response, 200, await breakDown(cause === 'random' ? 'random' : 'manual'));
        else if (kind === 'drop') send(response, 200, await dropLoad(cause === 'random' ? 'random' : 'manual', url));
        else send(response, 400, { ok: false, reason: 'Incident inconnu.' });
      } else if (route === '/api/breakdown/finish') {
        send(response, 200, adjustBreakdown(null));
      } else if (route === '/api/breakdown/extend') {
        send(response, 200, adjustBreakdown(60));
      } else if (route === '/api/breakdown/over') {
        send(response, 200, breakdownOver());
      } else if (route === '/api/repair/finish') {
        send(response, 200, adjustRepair(null));
      } else if (route === '/api/repair/extend') {
        send(response, 200, adjustRepair(3600));
      } else if (route === '/api/repair/over') {
        send(response, 200, repairOver());
      } else if (route === '/api/job/step') {
        send(response, 200, await step());
      } else if (route === '/api/job/stop') {
        send(response, 200, stopJob());
      } else if (route === '/api/train') {
        // "supplier" : le rang du fournisseur dans la liste. Sans lui, ou à 0 : plusieurs fournisseurs.
        send(response, 200, trainArrives(true, Number(url.searchParams.get('supplier')) || 0));
      } else if (route === '/api/train/empty') {
        send(response, 200, trainArrives(false, 0));
      } else if (route === '/api/train/leave') {
        send(response, 200, trainLeaves());
      } else if (route === '/api/train/dest') {
        // "list" : les rangs des destinataires acceptés, séparés par des virgules. "all" : tous.
        const list = url.searchParams.get('list');
        const ranks = list === 'all' ? null : (list || '').split(',').filter((word) => word !== '').map(Number);
        if (ranks !== null && ranks.some((rank) => !Number.isInteger(rank))) send(response, 400, { ok: false, reason: 'Liste illisible.' });
        else send(response, 200, trainDestinations(ranks));
      } else if (route === '/api/truck/arrive') {
        send(response, 200, truckArrives(Number(url.searchParams.get('spot')), Number(url.searchParams.get('partner'))));
      } else if (route === '/api/truck/leave') {
        send(response, 200, truckLeaves(Number(url.searchParams.get('spot'))));
      } else if (route === '/api/truck/load') {
        const spot = Number(url.searchParams.get('spot'));
        if (!Number.isInteger(spot) || spot < 1 || spot > TRUCKS) send(response, 400, { ok: false, reason: 'Cette place de camion n\'existe pas.' });
        else send(response, 200, await startJob('truck', [String(spot)]));
      } else if (route === '/api/partners/reload' || route === '/api/partners/default') {
        const before = fs.readFileSync(PARTNERS_FILE, 'utf8');
        if (route === '/api/partners/default') fs.copyFileSync(DEFAULT_PARTNERS, PARTNERS_FILE);
        const result = await reloadPartners();
        if (!result.ok && route === '/api/partners/default') fs.writeFileSync(PARTNERS_FILE, before);
        send(response, 200, result.ok ? partnersSummary() : result);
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
          send(response, 200, await startJob('move', [fromKind, String(from), toKind, String(to)]));
        }
      } else if (route === '/api/treatment/finish') {
        send(response, 200, adjustTreatment(Number(url.searchParams.get('post')), null));
      } else if (route === '/api/treatment/extend') {
        send(response, 200, adjustTreatment(Number(url.searchParams.get('post')), 60));
      } else if (route === '/api/treatment/anomaly') {
        send(response, 200, raiseAnomaly(Number(url.searchParams.get('post')), url.searchParams.get('type')));
      } else if (route === '/api/treatment/decide') {
        send(response, 200, await decide(Number(url.searchParams.get('coil')), url.searchParams.get('decision')));
      } else if (route === '/api/hall/reload' || route === '/api/hall/default') {
        // "Par défaut" recopie d'abord la halle du dépôt. Si le rechargement échoue, on remet le fichier d'avant.
        const before = fs.readFileSync(HALL_FILE, 'utf8');
        if (route === '/api/hall/default') fs.copyFileSync(DEFAULT_HALL, HALL_FILE);
        const result = await reloadHall();
        if (!result.ok && route === '/api/hall/default') fs.writeFileSync(HALL_FILE, before);
        send(response, 200, result.ok ? hallSummary({ emptied: result.emptied }) : result);
      } else if (route === '/api/coil/judge') {
        send(response, 200, await judge(Number(url.searchParams.get('coil')), url.searchParams.get('decision'), url.searchParams.get('type')));
      } else if (route === '/api/human/enter') {
        send(response, 200, humanEnters(Number(url.searchParams.get('zone'))));
      } else if (route === '/api/human/leave') {
        send(response, 200, humanLeaves());
      } else if (route === '/api/park') {
        // Le pont est-il déjà à son garage ? À une case près, car le crochet se tient au centre d'une case.
        const [gx, gy] = layout.parking;
        if (Math.hypot(state.crane.x - gx, state.crane.y - gy) < 0.6) send(response, 200, { ok: false, reason: NOTHING.park, state });
        else send(response, 200, await startJob('park'));
      } else if (route === '/api/prepare') {
        send(response, 200, await startJob('prepare'));
      } else if (route === '/api/clear') {
        send(response, 200, await startJob('clear'));
      } else if (route === '/api/unload') {
        if (!state.train || state.wagons.every((coil) => coil === 0)) send(response, 200, { ok: false, reason: 'Aucun train plein sur la voie.' });
        else send(response, 200, await startJob('unload'));
      } else {
        // Charger le train : il faut un train sur la voie, et une berce libre.
        if (!state.train) send(response, 200, { ok: false, reason: 'Aucun train sur la voie. Fais arriver un train vide.', state });
        else if (state.wagons.every((coil) => coil !== 0)) send(response, 200, { ok: false, reason: 'Le train est plein.', state });
        else if (state.trainDest !== null && state.trainDest.length === 0) send(response, 200, { ok: false, reason: 'Ce train n\'accepte aucun destinataire : coches-en au moins un.', state });
        else send(response, 200, await startJob('load'));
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
