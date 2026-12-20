// Play Skat against the leaderboard's bots, in the browser: German and English.
//
// The engine and the bots run in a Web Worker (worker.js → skat.wasm, crates/skat-wasm), the
// page only draws. Everything the engine does not tell the human (other hands, the Skat of a
// bot declarer) stays inside the engine until the game is over.
//
// Mount: <div id="skat-play"></div> <script type="module" src="play/play.js"></script>
// URL hash: #seed=N&seat=S replays deal N with the human in seat S (0 Forehand, 1 Middlehand,
// 2 Rearhand).

const HERE = new URL('.', import.meta.url);
// The bundle's version (play.js?v=HASH, from build.sh): passed on to the worker, the engine and
// the images, so that a browser never mixes cached files of two versions.
const VERSION = new URL(import.meta.url).searchParams.get('v');
const asset = (p) => {
  const u = new URL(p, HERE);
  if (VERSION && /^[0-9a-f]{1,64}$/.test(VERSION)) u.searchParams.set('v', VERSION);
  return u.href;
};

// ---------------------------------------------------------------- texts

const TEXT = {
  de: {
    title: 'Skat gegen die Engines',
    intro: 'Eine Runde Skat gegen zwei Bots der Rangliste, direkt im Browser. Wie in der Play-Liga steht vor dem Ausspielen fest, wer was spielt: eine Faustregel wählt Alleinspieler, Trumpf und Drücken (nur einfache Farbspiele, kein Reizen). Du kannst stattdessen selbst spielen.',
    loading: 'Engine wird geladen …',
    loadFailed: 'Die Engine konnte nicht geladen werden: {e}',
    crashed: 'Die Engine ist abgestürzt ({e}).',
    reload: 'Neu laden',
    lang: 'Sprache',
    left: 'Links',
    right: 'Rechts',
    speed: 'Tempo',
    slow: 'langsam', normal: 'normal', fast: 'schnell',
    newGame: 'Neues Spiel',
    replay: 'Dieses Spiel neu',
    seed: 'Spiel Nr. {seed}',
    seats: ['Vorhand', 'Mittelhand', 'Hinterhand'],
    you: 'Du',
    declarer: 'Alleinspieler',
    defender: 'Gegenspieler',
    tricks: '{n} Stiche',
    trick1: '1 Stich',
    cardsLeft: '{n} Karten',
    games: { clubs: 'Kreuz', spades: 'Pik', hearts: 'Herz', diamonds: 'Karo' },
    suits: { C: 'Kreuz', S: 'Pik', H: 'Herz', D: 'Karo' },
    ranks: { 7: 'Sieben', 8: 'Acht', 9: 'Neun', 10: 'Zehn', J: 'Bube', Q: 'Dame', K: 'König', A: 'Ass' },
    proposal: 'Vorschlag: {who} spielt {game}.',
    proposalYou: 'Vorschlag: Du spielst {game}.',
    play: 'So spielen',
    declareMyself: 'Selbst spielen',
    back: 'Zurück',
    yourHand: 'Deine Karten',
    chooseGame: 'Trumpf wählen',
    chooseDiscard: 'Skat aufgenommen: wähle zwei Karten zum Drücken (vorgeschlagen sind markiert).',
    discardCount: '{n} von 2 gewählt',
    start: 'Losspielen',
    yourTurn: 'Du bist dran.',
    thinking: '{who} überlegt …',
    playsGame: '{who} spielt {game}',
    youPlay: 'Du spielst {game}',
    skat: 'Gedrückt',
    lastTrick: 'Letzter Stich',
    none: '–',
    hint: 'Tipp',
    hintFrom: 'Tipp von {bot}',
    takes: '{who} sticht',
    won: '{who} gewinnt',
    lost: '{who} verliert',
    youWon: 'Gewonnen!',
    youLost: 'Verloren.',
    defWon: 'Ihr habt gewonnen: der Alleinspieler verliert.',
    defLost: 'Der Alleinspieler gewinnt.',
    pointsLine: 'Augen: Alleinspieler {d}, Gegenspieler {f} · Stiche {dt} : {ft}',
    with: 'mit {n}', without: 'ohne {n}',
    gameLevel: 'Spiel {n}', schneider: 'Schneider {n}', schwarz: 'Schwarz {n}',
    valueLine: 'Spielwert: {parts} → {mult} × {base} = {value}',
    scoreLine: 'Wertung (Seeger-Fabian): Alleinspieler {d}{def}',
    scoreDef: ', Gegenspieler je +40',
    allHands: 'Die Karten aller Spieler',
    origSkat: 'Skat (vor dem Aufnehmen)',
    next: 'Nächstes Spiel',
    scoreboard: 'Spielliste',
    reset: 'Zurücksetzen',
    colGame: 'Spiel', colDecl: 'Alleinspieler', colRes: 'Ergebnis', colPts: 'Augen', total: 'Summe',
    wonShort: 'gew.', lostShort: 'verl.',
    noGames: 'Noch keine Spiele.',
    bots: {
      house: 'Hausagent der Rangliste (PIMC: 8 gezogene Kartenverteilungen pro Karte, offen gelöst)',
      faustregel: 'Regelbot V4: Entscheidungsbaum mit Gewinnchancen aus Stichproben',
      stammtisch: 'Transformer-Netz, trainiert auf Millionen menschlicher Züge',
      random: 'Spielt eine zufällige erlaubte Karte',
    },
    netMissing: '(Netz nicht geladen)',
    credits: 'Kartenbilder: „English pattern playing cards deck PLUS CC0“ (Loren Osborn, nach Dmitry Fomin und Guy vandegrift, CC0).',
  },
  en: {
    title: 'Play Skat against the engines',
    intro: 'A game of Skat against two of the leaderboard\u2019s bots, right in your browser. As in the play league, the setup is fixed before the first card: a rule of thumb picks the declarer, trumps and discard (plain suit games only, no bidding). You can declare yourself instead.',
    loading: 'Loading the engine …',
    loadFailed: 'The engine could not be loaded: {e}',
    crashed: 'The engine crashed ({e}).',
    reload: 'Reload',
    lang: 'Language',
    left: 'Left',
    right: 'Right',
    speed: 'Speed',
    slow: 'slow', normal: 'normal', fast: 'fast',
    newGame: 'New game',
    replay: 'Replay this deal',
    seed: 'Deal #{seed}',
    seats: ['Forehand', 'Middlehand', 'Rearhand'],
    you: 'You',
    declarer: 'Declarer',
    defender: 'Defender',
    tricks: '{n} tricks',
    trick1: '1 trick',
    cardsLeft: '{n} cards',
    games: { clubs: 'Clubs', spades: 'Spades', hearts: 'Hearts', diamonds: 'Diamonds' },
    suits: { C: 'Clubs', S: 'Spades', H: 'Hearts', D: 'Diamonds' },
    ranks: { 7: 'Seven', 8: 'Eight', 9: 'Nine', 10: 'Ten', J: 'Jack', Q: 'Queen', K: 'King', A: 'Ace' },
    proposal: 'Proposed: {who} plays {game}.',
    proposalYou: 'Proposed: you play {game}.',
    play: 'Play it',
    declareMyself: 'Declare myself',
    back: 'Back',
    yourHand: 'Your cards',
    chooseGame: 'Choose trumps',
    chooseDiscard: 'You picked up the Skat: choose two cards to discard (the suggestion is marked).',
    discardCount: '{n} of 2 chosen',
    start: 'Start',
    yourTurn: 'Your turn.',
    thinking: '{who} is thinking …',
    playsGame: '{who} plays {game}',
    youPlay: 'You play {game}',
    skat: 'Discarded',
    lastTrick: 'Last trick',
    none: '–',
    hint: 'Hint',
    hintFrom: 'Hint from {bot}',
    takes: '{who} takes the trick',
    won: '{who} wins',
    lost: '{who} loses',
    youWon: 'You won!',
    youLost: 'You lost.',
    defWon: 'You won: the declarer loses.',
    defLost: 'The declarer wins.',
    pointsLine: 'Card points: declarer {d}, defenders {f} · tricks {dt} : {ft}',
    with: 'with {n}', without: 'without {n}',
    gameLevel: 'game {n}', schneider: 'schneider {n}', schwarz: 'schwarz {n}',
    valueLine: 'Game value: {parts} → {mult} × {base} = {value}',
    scoreLine: 'Score (Seeger-Fabian): declarer {d}{def}',
    scoreDef: ', each defender +40',
    allHands: 'Everyone\u2019s cards',
    origSkat: 'Skat (before pickup)',
    next: 'Next game',
    scoreboard: 'Score sheet',
    reset: 'Reset',
    colGame: 'Game', colDecl: 'Declarer', colRes: 'Result', colPts: 'Points', total: 'Total',
    wonShort: 'won', lostShort: 'lost',
    noGames: 'No games yet.',
    bots: {
      house: 'The leaderboard\u2019s house agent (PIMC: 8 sampled deals per card, solved open-handed)',
      faustregel: 'Rule bot V4: a decision tree with win chances from sampled deals',
      stammtisch: 'Transformer network trained on millions of human moves',
      random: 'Plays a random legal card',
    },
    netMissing: '(network not loaded)',
    credits: 'Card images: \u201cEnglish pattern playing cards deck PLUS CC0\u201d (Loren Osborn, after Dmitry Fomin and Guy vandegrift, CC0).',
  },
};

const SUIT_SYMBOL = { C: '♣', S: '♠', H: '♥', D: '♦' };
const GAME_SUIT = { clubs: 'C', spades: 'S', hearts: 'H', diamonds: 'D' };
const BASE = { diamonds: 9, hearts: 10, spades: 11, clubs: 12 };
const GAMES = ['clubs', 'spades', 'hearts', 'diamonds'];
const BOT_ORDER = ['stammtisch', 'house', 'faustregel', 'random'];
const SPEEDS = { slow: [1100, 1800], normal: [600, 1200], fast: [150, 600] };

// ---------------------------------------------------------------- settings

const store = {
  get(k, d) {
    try { const v = localStorage.getItem('skat-play.' + k); return v === null ? d : JSON.parse(v); } catch { return d; }
  },
  set(k, v) {
    try { localStorage.setItem('skat-play.' + k, JSON.stringify(v)); } catch { /* private mode */ }
  },
};

const prefLang = () => {
  const l = (navigator.languages && navigator.languages[0]) || navigator.language || 'en';
  return l.toLowerCase().startsWith('de') ? 'de' : 'en';
};

const S = {
  lang: store.get('lang', prefLang()),
  opp: store.get('opp', { left: 'stammtisch', right: 'house' }),
  speed: store.get('speed', 'normal'),
  sheet: store.get('sheet', []),
  gameNo: store.get('gameNo', 0),
  bots: [], // [{name, available}]
  phase: 'loading', // loading | setup | declare | play | over | error
  deal: null, // new_deal answer
  declare: null, // {game, cards, skat, chosen:Set}
  st: null, // engine state
  shownTrick: null, // a completed trick kept on the table for a moment
  message: null, // [text key, params]
  hint: null,
  busy: false,
  error: null,
  gen: 0,
};

const t = (key, params = {}) => {
  let s = TEXT[S.lang][key];
  if (s === undefined) s = TEXT.en[key];
  if (typeof s !== 'string') return s;
  return s.replace(/\{(\w+)\}/g, (_, k) => (params[k] !== undefined ? params[k] : `{${k}}`));
};

// ---------------------------------------------------------------- engine

let worker = null;
let nextId = 1;
const pending = new Map();
let readyResolve;
const ready = new Promise((r) => { readyResolve = r; });

function startWorker() {
  worker = new Worker(asset('worker.js'));
  worker.onmessage = (ev) => {
    const m = ev.data;
    if (m.ready !== undefined) { readyResolve(m); return; }
    const p = pending.get(m.id);
    if (p) { pending.delete(m.id); p(m.res); }
  };
  worker.onerror = (ev) => readyResolve({ ready: false, error: ev.message || 'worker error' });
}

function call(req) {
  return new Promise((resolve, reject) => {
    const id = nextId++;
    pending.set(id, (res) => {
      if (res && res.error) {
        const e = new Error(res.error);
        e.fatal = !!res.fatal;
        reject(e);
      } else resolve(res);
    });
    worker.postMessage({ id, req });
  });
}

const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

// ---------------------------------------------------------------- helpers

const el = (tag, attrs = {}, ...kids) => {
  const e = document.createElement(tag);
  for (const [k, v] of Object.entries(attrs)) {
    if (v === undefined || v === null || v === false) continue;
    if (k === 'class') e.className = v;
    else if (k.startsWith('on')) e.addEventListener(k.slice(2), v);
    else if (k === 'text') e.textContent = v;
    else e.setAttribute(k, v === true ? '' : v);
  }
  for (const c of kids.flat()) if (c !== null && c !== undefined && c !== false) e.append(c);
  return e;
};

const cardSuit = (c) => c[0];
const cardRank = (c) => c.slice(1);
const cardName = (c) => (S.lang === 'de'
  ? `${t('suits')[cardSuit(c)]}-${t('ranks')[cardRank(c)]}`
  : `${t('ranks')[cardRank(c)]} of ${t('suits')[cardSuit(c)]}`);
const gameName = (g) => `${SUIT_SYMBOL[GAME_SUIT[g]]} ${t('games')[g]}`;

function cardImg(c, cls = '') {
  return el('img', { class: `sp-card ${cls}`, src: asset(`cards/${c}.svg`), alt: cardName(c), title: cardName(c), draggable: 'false' });
}

function backImg(cls = '') {
  return el('img', { class: `sp-card sp-back ${cls}`, src: asset('cards/back.svg'), alt: '', draggable: 'false' });
}

// seats relative to the human: the next player in turn sits on the left
const slotOf = (seat, human) => (seat === human ? 'bottom' : seat === (human + 1) % 3 ? 'left' : 'right');
const seatOfSlot = (slot, human) => (slot === 'bottom' ? human : slot === 'left' ? (human + 1) % 3 : (human + 2) % 3);

function playerName(seat, human) {
  if (seat === human) return t('you');
  return S.opp[slotOf(seat, human)];
}

function randomSeed() {
  const a = new Uint32Array(1);
  crypto.getRandomValues(a);
  return a[0] & 0x7fffffff;
}

function parseHash() {
  const h = new URLSearchParams(location.hash.slice(1));
  const seed = Number(h.get('seed'));
  const seat = Number(h.get('seat'));
  if (!h.has('seed') || !Number.isSafeInteger(seed) || seed < 0) return null;
  return { seed, seat: [0, 1, 2].includes(seat) ? seat : 0 };
}

function botAvailable(name) {
  const b = S.bots.find((x) => x.name === name);
  return !!(b && b.available);
}

function fail(e) {
  S.phase = 'error';
  S.error = e && e.fatal ? t('crashed', { e: e.message }) : String(e && e.message ? e.message : e);
  render();
}

// ---------------------------------------------------------------- game flow

async function newDeal(fixed) {
  const gen = ++S.gen;
  const f = fixed || { seed: randomSeed(), seat: S.gameNo % 3 };
  S.hint = null;
  S.message = null;
  S.shownTrick = null;
  S.st = null;
  S.declare = null;
  try {
    S.deal = await call({ cmd: 'new_deal', seed: f.seed, human: f.seat });
  } catch (e) { fail(e); return; }
  if (gen !== S.gen) return;
  history.replaceState(null, '', `#seed=${f.seed}&seat=${f.seat}`);
  if (S.deal.proposal.declarer === S.deal.human) {
    await openDeclare(S.deal.proposal.game);
  } else {
    S.phase = 'setup';
    render();
  }
}

async function openDeclare(game) {
  try {
    const p = await call({ cmd: 'pickup', game });
    S.declare = { game, cards: p.cards, skat: p.skat, chosen: new Set(p.discard) };
    S.phase = 'declare';
    render();
  } catch (e) { fail(e); }
}

function botsArray(human) {
  const b = ['', '', ''];
  b[(human + 1) % 3] = botAvailable(S.opp.left) ? S.opp.left : 'house';
  b[(human + 2) % 3] = botAvailable(S.opp.right) ? S.opp.right : 'house';
  return b;
}

async function startGame(asDeclarer) {
  const d = S.deal;
  const req = { cmd: 'start', bots: botsArray(d.human) };
  if (asDeclarer) {
    Object.assign(req, { declarer: d.human, game: S.declare.game, discard: [...S.declare.chosen] });
  } else {
    req.declarer = d.proposal.declarer;
  }
  // the opponents of this game, for the score sheet
  S.oppOfGame = { left: req.bots[(d.human + 1) % 3], right: req.bots[(d.human + 2) % 3] };
  try {
    S.st = await call(req);
  } catch (e) { fail(e); return; }
  S.phase = 'play';
  S.gameNo += 1;
  store.set('gameNo', S.gameNo);
  render();
  run(S.gen);
}

// Bots play until it is the human's turn or the game is over.
async function run(gen) {
  for (;;) {
    if (gen !== S.gen) return;
    const st = S.st;
    if (st.over) { finish(); return; }
    if (st.to_move === st.human) {
      S.message = ['yourTurn'];
      S.busy = false;
      render();
      return;
    }
    S.busy = true;
    S.message = ['thinking', { who: playerName(st.to_move, st.human) }];
    render();
    const [botPause] = SPEEDS[S.speed] || SPEEDS.normal;
    const t0 = performance.now();
    let mv;
    try {
      mv = await call({ cmd: 'step' });
    } catch (e) { fail(e); return; }
    const spent = performance.now() - t0;
    if (spent < botPause) await sleep(botPause - spent);
    if (gen !== S.gen) return;
    await afterMove(mv, gen);
  }
}

async function afterMove(mv, gen) {
  try {
    S.st = await call({ cmd: 'state' });
  } catch (e) { fail(e); return; }
  if (mv.trick) {
    S.shownTrick = mv.trick;
    S.message = ['takes', { who: playerName(mv.trick.winner, S.st.human) }];
    render();
    await sleep((SPEEDS[S.speed] || SPEEDS.normal)[1]);
    if (gen !== S.gen) return;
    S.shownTrick = null;
  }
  render();
}

async function humanPlays(card) {
  if (S.phase !== 'play' || S.busy) return;
  const st = S.st;
  if (st.to_move !== st.human || !st.legal.includes(card)) return;
  S.busy = true;
  S.hint = null;
  const gen = S.gen;
  let mv;
  try {
    mv = await call({ cmd: 'play', card });
  } catch (e) { fail(e); return; }
  await afterMove(mv, gen);
  run(gen);
}

async function askHint() {
  const bot = botAvailable('stammtisch') ? 'stammtisch' : 'faustregel';
  try {
    const h = await call({ cmd: 'hint', bot });
    S.hint = { card: h.card, bot };
    render();
  } catch (e) { fail(e); }
}

function finish() {
  S.phase = 'over';
  S.busy = false;
  const st = S.st;
  const r = st.result;
  const human = st.human;
  const scores = { me: 0, left: 0, right: 0 };
  for (const slot of ['bottom', 'left', 'right']) {
    const seat = seatOfSlot(slot, human);
    const v = seat === r.declarer ? r.declarer_score : r.defender_score;
    scores[slot === 'bottom' ? 'me' : slot] = v;
  }
  const declSlot = slotOf(r.declarer, human);
  S.sheet.push({
    seed: S.deal.seed,
    seat: human,
    game: r.game,
    decl: declSlot === 'bottom' ? 'me' : declSlot,
    declBot: declSlot === 'bottom' ? null : S.oppOfGame[declSlot],
    won: r.declarer_won,
    pts: r.declarer_points,
    scores,
  });
  store.set('sheet', S.sheet);
  render();
}

// ---------------------------------------------------------------- drawing

let root = null;

function render() {
  if (!root) return;
  document.documentElement.lang = S.lang;
  const h1 = document.querySelector('main > h1');
  if (h1) h1.textContent = t('title');
  root.replaceChildren(
    toolbar(),
    el('p', { class: 'sp-intro', text: t('intro') }),
    body(),
    scoreSheet(),
    el('p', { class: 'sp-credits', text: t('credits') }),
  );
}

function body() {
  switch (S.phase) {
    case 'loading': return el('div', { class: 'sp-panel', text: t('loading') });
    case 'error': return el('div', { class: 'sp-panel sp-error' }, el('p', { text: S.error }),
      el('button', { onclick: () => location.reload(), text: t('reload') }));
    case 'setup': return setupPanel();
    case 'declare': return declarePanel();
    default: return tableView();
  }
}

function select(label, value, options, onchange) {
  return el('label', { class: 'sp-field' }, el('span', { text: label }),
    el('select', { onchange: (e) => onchange(e.target.value) },
      options.map(([v, text, disabled]) => el('option', { value: v, selected: v === value, disabled }, text))));
}

function botOptions() {
  return BOT_ORDER.filter((n) => S.bots.some((b) => b.name === n)).map((n) =>
    [n, botAvailable(n) ? n : `${n} ${t('netMissing')}`, !botAvailable(n)]);
}

function toolbar() {
  const langs = el('div', { class: 'sp-lang', role: 'group', 'aria-label': t('lang') },
    ['de', 'en'].map((l) => el('button', {
      class: l === S.lang ? 'sp-on' : '', 'aria-pressed': String(l === S.lang),
      onclick: () => { S.lang = l; store.set('lang', l); if (S.st && S.phase === 'play' && !S.busy) S.message = ['yourTurn']; render(); },
      text: l.toUpperCase(),
    })));
  const opp = (slot) => select(t(slot), S.opp[slot], botOptions(), (v) => { S.opp[slot] = v; store.set('opp', S.opp); render(); });
  const speed = select(t('speed'), S.speed, ['slow', 'normal', 'fast'].map((s) => [s, t(s)]),
    (v) => { S.speed = v; store.set('speed', v); });
  const ready = S.phase !== 'loading' && S.phase !== 'error';
  return el('div', { class: 'sp-toolbar' },
    langs, opp('left'), opp('right'), speed,
    el('button', { class: 'sp-primary', disabled: !ready, onclick: () => newDeal(), text: t('newGame') }),
    S.deal && ready ? el('button', { onclick: () => newDeal({ seed: S.deal.seed, seat: S.deal.human }), text: t('replay') }) : null,
    S.deal ? el('a', { class: 'sp-seed', href: `#seed=${S.deal.seed}&seat=${S.deal.human}`, text: t('seed', { seed: S.deal.seed }) }) : null);
}

function botTitle(name) {
  return t('bots')[name] || name;
}

function handRow(cards, opts = {}) {
  return el('div', { class: 'sp-hand' }, cards.map((c) => {
    const legal = opts.legal ? opts.legal.includes(c) : true;
    const chosen = opts.chosen && opts.chosen.has(c);
    const hinted = opts.hint === c;
    const cls = ['sp-slot', opts.legal ? (legal ? 'sp-legal' : 'sp-illegal') : '', chosen ? 'sp-chosen' : '', hinted ? 'sp-hinted' : ''].join(' ');
    if (!opts.onpick) return el('span', { class: cls }, cardImg(c));
    return el('button', {
      class: cls, disabled: opts.legal ? !legal : false, 'aria-label': cardName(c),
      'aria-pressed': opts.chosen ? String(!!chosen) : undefined, onclick: () => opts.onpick(c),
    }, cardImg(c));
  }));
}

function setupPanel() {
  const d = S.deal;
  const who = `${S.opp[slotOf(d.proposal.declarer, d.human)]} (${t('seats')[d.proposal.declarer]})`;
  return el('div', { class: 'sp-panel' },
    el('p', { class: 'sp-seatline', text: `${t('you')}: ${t('seats')[d.human]}` }),
    el('h3', { text: t('yourHand') }),
    handRow(d.hand),
    el('p', { class: 'sp-proposal', text: t('proposal', { who, game: gameName(d.proposal.game) }) }),
    el('div', { class: 'sp-actions' },
      el('button', { class: 'sp-primary', onclick: () => startGame(false), text: t('play') }),
      el('button', { onclick: () => openDeclare(d.proposal.game), text: t('declareMyself') })));
}

function declarePanel() {
  const d = S.deal;
  const dc = S.declare;
  const proposedMine = d.proposal.declarer === d.human;
  const toggle = (c) => {
    if (dc.chosen.has(c)) dc.chosen.delete(c);
    else if (dc.chosen.size < 2) dc.chosen.add(c);
    render();
  };
  return el('div', { class: 'sp-panel' },
    el('p', { class: 'sp-seatline', text: `${t('you')}: ${t('seats')[d.human]}` }),
    proposedMine ? el('p', { class: 'sp-proposal', text: t('proposalYou', { game: gameName(d.proposal.game) }) }) : null,
    el('h3', { text: t('chooseGame') }),
    el('div', { class: 'sp-games', role: 'group' }, GAMES.map((g) => el('button', {
      class: `sp-game sp-suit-${GAME_SUIT[g]} ${g === dc.game ? 'sp-on' : ''}`, 'aria-pressed': String(g === dc.game),
      onclick: () => { if (g !== dc.game) openDeclare(g); }, text: gameName(g),
    }))),
    el('p', { text: t('chooseDiscard') }),
    handRow(dc.cards, { chosen: dc.chosen, onpick: toggle }),
    el('p', { class: 'sp-muted', text: t('discardCount', { n: dc.chosen.size }) }),
    el('div', { class: 'sp-actions' },
      el('button', { class: 'sp-primary', disabled: dc.chosen.size !== 2, onclick: () => startGame(true), text: t('start') }),
      proposedMine ? null : el('button', { onclick: () => { S.phase = 'setup'; render(); }, text: t('back') })));
}

function seatBox(seat, st) {
  const human = st.human;
  const isDecl = seat === st.declarer;
  const name = seat === human ? t('you') : (S.oppOfGame ? S.oppOfGame[slotOf(seat, human)] : S.opp[slotOf(seat, human)]);
  const n = st.tricks_won[seat];
  const played = st.tricks_won.reduce((a, b) => a + b, 0) + st.trick.filter(([s]) => s === seat).length;
  const left = 10 - played;
  const toMove = !st.over && st.to_move === seat;
  return el('div', { class: `sp-seat ${toMove ? 'sp-tomove' : ''}`, title: seat === human ? null : botTitle(name) },
    el('div', { class: 'sp-name' }, el('strong', { text: name }), ' ',
      el('span', { class: 'sp-role', text: t('seats')[seat] })),
    el('div', { class: `sp-badge ${isDecl ? 'sp-decl' : ''}`, text: isDecl ? t('declarer') : t('defender') }),
    el('div', { class: 'sp-muted', text: n === 1 ? t('trick1') : t('tricks', { n }) }),
    seat === human || st.over ? null : el('div', { class: 'sp-backs', 'aria-label': t('cardsLeft', { n: left }) },
      Array.from({ length: left }, () => backImg('sp-mini'))));
}

// cards drawn on the table by the previous render: only new ones fade in
let onTable = new Set();

function trickView(st) {
  const cards = S.shownTrick ? S.shownTrick.cards : st.trick;
  const winner = S.shownTrick ? S.shownTrick.winner : null;
  const before = onTable;
  onTable = new Set(cards.map(([, c]) => c));
  return el('div', { class: 'sp-trick', 'aria-live': 'polite' },
    cards.map(([seat, c]) => el('div', {
      class: `sp-tc sp-at-${slotOf(seat, st.human)} ${winner === seat ? 'sp-win' : ''} ${before.has(c) ? '' : 'sp-new'}`,
    }, cardImg(c))));
}

function infoBar(st) {
  const who = st.declarer === st.human ? null : playerName(st.declarer, st.human);
  const game = gameName(st.game);
  const last = st.last_trick;
  return el('div', { class: 'sp-info' },
    el('div', { class: 'sp-contract' },
      el('span', { class: `sp-trump sp-suit-${GAME_SUIT[st.game]}`, text: SUIT_SYMBOL[GAME_SUIT[st.game]] }),
      el('span', { text: who ? t('playsGame', { who, game }) : t('youPlay', { game }) })),
    st.skat && !st.over ? el('div', { class: 'sp-mini-row' }, el('span', { class: 'sp-muted', text: t('skat') }), st.skat.map((c) => cardImg(c, 'sp-mini'))) : null,
    el('div', { class: 'sp-mini-row' }, el('span', { class: 'sp-muted', text: t('lastTrick') }),
      last ? last.cards.map(([s, c]) => cardImg(c, `sp-mini ${s === last.winner ? 'sp-win' : ''}`)) : el('span', { text: t('none') })));
}

function tableView() {
  const st = S.st;
  if (!st) return el('div', { class: 'sp-panel', text: t('loading') });
  const human = st.human;
  const myTurn = S.phase === 'play' && !S.busy && st.to_move === human;
  const left = (human + 1) % 3;
  const right = (human + 2) % 3;
  return el('div', { class: 'sp-game-area' },
    infoBar(st),
    el('div', { class: 'sp-table' },
      el('div', { class: 'sp-left' }, seatBox(left, st)),
      el('div', { class: 'sp-center' }, trickView(st)),
      el('div', { class: 'sp-right' }, seatBox(right, st)),
      el('div', { class: 'sp-bottom' },
        el('div', { class: 'sp-mebar' }, seatBox(human, st),
          el('div', { class: 'sp-message', role: 'status', text: S.phase === 'over' || !S.message ? '' : t(...S.message) }),
          myTurn ? el('button', { onclick: askHint, text: t('hint') }) : null,
          S.hint && myTurn ? el('span', { class: 'sp-muted', text: `${t('hintFrom', { bot: S.hint.bot })}: ${cardName(S.hint.card)}` }) : null),
        handRow(st.hand, { legal: myTurn ? st.legal : [], onpick: humanPlays, hint: myTurn && S.hint ? S.hint.card : null }))),
    S.phase === 'over' ? resultPanel(st) : null);
}

function resultPanel(st) {
  const r = st.result;
  const human = st.human;
  const declName = playerName(r.declarer, human);
  let head;
  if (r.declarer === human) head = r.declarer_won ? t('youWon') : t('youLost');
  else head = r.declarer_won ? t('defLost') : t('defWon');
  const base = BASE[r.game];
  const mult = Math.round(r.game_value / base);
  const parts = [];
  if (r.matadors) {
    const m = r.matadors.count;
    parts.push(r.matadors.with ? t('with', { n: m }) : t('without', { n: m }));
    let level = m + 1;
    parts.push(t('gameLevel', { n: level }));
    if (r.schneider) parts.push(t('schneider', { n: ++level }));
    if (r.schwarz) parts.push(t('schwarz', { n: ++level }));
  }
  const sign = (v) => (v > 0 ? `+${v}` : String(v));
  return el('div', { class: `sp-result ${(r.declarer === human) === r.declarer_won ? 'sp-good' : 'sp-bad'}` },
    el('h3', { text: head }),
    el('p', { text: (r.declarer_won ? t('won', { who: declName }) : t('lost', { who: declName })) + ` · ${gameName(r.game)}` }),
    el('p', { text: t('pointsLine', { d: r.declarer_points, f: r.defender_points, dt: r.declarer_tricks, ft: r.defender_tricks }) }),
    el('p', { text: t('valueLine', { parts: parts.join(', '), mult, base, value: r.game_value }) }),
    el('p', { text: t('scoreLine', { d: sign(r.declarer_score), def: r.declarer_won ? '' : t('scoreDef') }) }),
    el('h4', { text: t('allHands') }),
    el('div', { class: 'sp-reveal' },
      [human, (human + 1) % 3, (human + 2) % 3].map((s) => el('div', { class: 'sp-reveal-row' },
        el('span', { class: 'sp-reveal-name', text: `${playerName(s, human)} · ${t('seats')[s]}${s === r.declarer ? ` · ${t('declarer')}` : ''}` }),
        st.deal.hands[s].map((c) => cardImg(c, 'sp-mini')))),
      el('div', { class: 'sp-reveal-row' }, el('span', { class: 'sp-reveal-name', text: t('origSkat') }), st.deal.skat.map((c) => cardImg(c, 'sp-mini'))),
      el('div', { class: 'sp-reveal-row' }, el('span', { class: 'sp-reveal-name', text: t('skat') }), st.skat.map((c) => cardImg(c, 'sp-mini')))),
    el('div', { class: 'sp-actions' }, el('button', { class: 'sp-primary', onclick: () => newDeal(), text: t('next') })));
}

function scoreSheet() {
  const rows = S.sheet;
  const tot = { me: 0, left: 0, right: 0 };
  for (const g of rows) for (const k of Object.keys(tot)) tot[k] += g.scores[k];
  const head = el('tr', {}, ['#', t('colGame'), t('colDecl'), t('colRes'), t('colPts'), t('you'), t('left'), t('right')].map((h) => el('th', { text: h })));
  const declText = (g) => (g.decl === 'me' ? t('you') : `${g.declBot} (${t(g.decl)})`);
  const body = rows.map((g, i) => el('tr', {},
    el('td', {}, el('a', { href: `#seed=${g.seed}&seat=${g.seat}`, onclick: (e) => { e.preventDefault(); newDeal({ seed: g.seed, seat: g.seat }); }, text: String(i + 1) })),
    el('td', { text: gameName(g.game) }),
    el('td', { text: declText(g) }),
    el('td', { class: g.won ? 'sp-pos' : 'sp-neg', text: g.won ? t('wonShort') : t('lostShort') }),
    el('td', { text: String(g.pts) }),
    ...['me', 'left', 'right'].map((k) => el('td', { class: g.scores[k] > 0 ? 'sp-pos' : g.scores[k] < 0 ? 'sp-neg' : '', text: g.scores[k] ? String(g.scores[k]) : '' }))));
  const foot = el('tr', { class: 'sp-total' }, el('td', { colspan: '5', text: t('total') }),
    ...['me', 'left', 'right'].map((k) => el('td', { text: String(tot[k]) })));
  return el('details', { class: 'sp-sheet', open: rows.length > 0 },
    el('summary', { text: `${t('scoreboard')} (${rows.length})` }),
    rows.length ? el('div', { class: 'sp-scroll' }, el('table', {}, el('thead', {}, head), el('tbody', {}, body, foot))) : el('p', { class: 'sp-muted', text: t('noGames') }),
    rows.length ? el('button', { onclick: () => { S.sheet = []; store.set('sheet', []); render(); }, text: t('reset') }) : null);
}

// ---------------------------------------------------------------- start

async function boot() {
  root = document.getElementById('skat-play');
  if (!root) return;
  root.classList.add('sp-root');
  render();
  startWorker();
  const r = await ready;
  if (!r.ready) {
    S.phase = 'error';
    S.error = t('loadFailed', { e: r.error });
    render();
    return;
  }
  try {
    S.bots = (await call({ cmd: 'bots' })).bots;
  } catch (e) { fail(e); return; }
  for (const slot of ['left', 'right']) {
    if (!botAvailable(S.opp[slot])) S.opp[slot] = 'house';
  }
  window.addEventListener('hashchange', () => {
    const f = parseHash();
    if (f && (!S.deal || f.seed !== S.deal.seed || f.seat !== S.deal.human)) newDeal(f);
  });
  await newDeal(parseHash() || undefined);
}

boot();
