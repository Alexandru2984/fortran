// Application state and wiring: which planet is shown, how time runs, what a tap does.

import { tr, num, base, spoken, northSouth, eastWest } from './lang.js';
import * as net from './net.js';
import { View, attachGestures, wrap } from './view.js';
import { Scene, pack, sample } from './scene.js';
import { Streaks, Annotations } from './overlay.js';
import { FIELD_ORDER, field as fieldInfo, theme as readTheme, colour } from './palette.js';
import { el } from './plots.js';
import { Panels, CLIMATE } from './panels.js';
import { Challenge } from './challenge.js';
import { Missions } from './missions.js';

const $ = (id) => document.getElementById(id);
const LIVE_MS = 2000;
const STEP_MS = 600;
const SPEEDS = [1, 3, 12];

export const TOOLS = {
  low: { help: tr('Tap the map to drop a low. It starts in balance, so it lives on as weather.') },
  high: { help: tr('Tap to build a high. Large ones block the westerlies for days.') },
  jet: { help: tr('Tap to push the air eastwards at up to 60 m/s.') },
  heat: { help: tr('Tap to warm the air and the ground by up to 22 °C.') },
  cold: { help: tr('Tap to cool the air and the ground by up to 22 °C.') },
  wet: { help: tr('Tap to saturate the air. The rain releases heat and stirs the wind.') },
  dry: { help: tr('Tap to remove water vapour.') },
  volcano: { help: tr('Tap to erupt. Ash spreads with the wind and shades the ground.') },
  ice: { help: tr('Tap to freeze the surface. White ground reflects sunlight and stays cold.') },
  raise: { help: tr('Tap to raise land. The flow has to climb it and leaves waves behind.') },
  sink: { help: tr('Tap to drown land.') },
  balloon: { help: tr('Tap to release a balloon that drifts with the wind.') },
  butterfly: { help: tr('Tap where a butterfly flaps. A twin planet starts with a 3 m/s puff there and nothing else.') },
};

export const app = {
  mode: 'live', playing: true, speed: 0, field: 'synoptic', tool: null, size: 900, strength: 0.6,
  frame: null, wind: null, pin: null, hover: null, catalogue: null, recipe: null,
  strands: null, routes: null, marks: null, tracks: null, difference: false, twinLog: [], tab: 'planet',
};

let scene = null;
let theme = readTheme();
let packed = { a: null, b: null };
let started = 0;
let duration = LIVE_MS;
let timer = 0;
let chain = Promise.resolve();
let terrainAge = 0;
let dirty = true;

const view = new View();
const streaks = new Streaks($('streaks'));
const notes = new Annotations($('notes'));

// ------------------------------------------------------------------ messages

let noticeTimer = 0;
export function notice(message, sticky = false) {
  $('notice').textContent = message;
  $('notice').hidden = !message;
  clearTimeout(noticeTimer);
  if (message && !sticky) noticeTimer = setTimeout(() => notice(''), 7000);
}

export function failure(e) {
  if (!(e instanceof net.ApiError)) {
    console.error(e);
    notice(tr('Something went wrong on this page. Reload it to continue.'));
    return;
  }
  if (e.code === 'gone') {
    net.setWorld('');
    app.recipe = null;
    show('live');
    notice(tr('Your planet is gone: it was idle for 40 minutes, or you started three newer ones. This is the public planet.'));
  } else notice(e.message);
}

/** Requests that touch the private planet go out one at a time. */
export function enqueue(job) {
  const p = chain.then(job);
  chain = p.catch(() => {});
  return p;
}

// ------------------------------------------------------------------ frames

function contourStep(z) {
  let lo = Infinity;
  let hi = -Infinity;
  for (const v of z) { if (v < lo) lo = v; if (v > hi) hi = v; }
  let step = 60;
  while ((hi - lo) / step > 22) step *= 2;
  return step;
}

/** Show a frame, fading from the previous one over `ms`. */
export function present(frame, ms = 0) {
  const layer = app.difference && frame.layers.d ? 'd' : 'f';
  const next = pack(frame, layer);
  const same = app.frame && app.frame.meta.field === frame.meta.field && app.frame.meta.scenario === frame.meta.scenario;
  packed = { a: ms && same && packed.b ? packed.b : next, b: next };
  app.frame = frame;
  app.wind = frame.layers;
  app.step = contourStep(frame.layers.z);
  scene?.setField(layer === 'd' ? 'diff' : frame.meta.field, range(frame));
  scene?.setFrames(packed.a, packed.b, frame.meta.depth, app.step);
  started = performance.now();
  duration = ms;
  dirty = true;
  if (!scene) flat(frame);
  missions.onFrame(frame);
  adapt(frame.meta.surface);
  clock();
  panels.onFrame(frame);
}

/** Offer only what the planet has, no ice on Jupiter, no rain on Mars, and what the mission allows. */
function adapt(surface) {
  const rules = missions.rules();
  const key = `${surface} ${rules?.key} ${rules?.left}`;
  if (adapt.key === key) return;
  adapt.key = key;
  const has = CLIMATE[surface];
  const dry = ['water', 'ice'];
  const gone = { field: [...(has.water ? [] : dry), ...(has.warmth ? [] : ['temp'])], tool: [...(has.water ? [] : ['wet', 'dry', 'ice']), ...(has.warmth ? [] : ['heat', 'cold'])] };
  for (const b of $('fields').children) {
    b.hidden = gone.field.includes(b.value);
    if (b.value === 'synoptic') b.textContent = has.water ? fieldInfo('synoptic').short : tr('Chart');
  }
  const allowed = rules?.tools.split(' ');
  for (const b of $('tools').querySelectorAll('button')) {
    b.hidden = allowed ? !allowed.includes(b.value) : gone.tool.includes(b.value);
    b.disabled = app.mode === 'challenge' || rules?.left === 0;
    if (app.tool === b.value && (b.hidden || b.disabled)) setTool(app.tool);
  }
  $('size').max = rules ? rules.reach : 4000;
  setSize(Number($('size').value));
  if (gone.field.includes(app.field)) setField('synoptic');
}

function clock() {
  const { meta } = app.frame;
  const h = Math.round(meta.hours);
  $('day').textContent = tr('Day {0}, {1}:00', Math.floor(h / 24), String(h % 24).padStart(2, '0'));
  $('which').textContent = app.mode === 'live' ? tr('Public planet') : app.mode === 'challenge' ? tr('Daily challenge')
    : tr('Your planet: {0}', app.catalogue.scenarios.find((s) => s.key === meta.scenario).title);
  legend();
}

/** Colour scale: fixed on Earth, fitted by the server elsewhere, growing with the twins. */
function range(frame) {
  if (!(app.difference && frame.layers.d)) return frame.meta.range;
  const half = 4 * 2 ** Math.max(0, Math.ceil(Math.log2((2.5 * frame.meta.twin_rms) / 4)));
  return [-half, half];
}

function legend() {
  const { meta } = app.frame;
  const key = app.difference && app.frame.layers.d ? 'diff' : meta.field;
  const [lo, hi] = range(app.frame);
  const stamp = `${key} ${lo} ${hi}`;
  document.querySelector('.legend-box').hidden = key === 'synoptic' && !CLIMATE[meta.surface].water;
  if (legend.key === stamp) return;
  legend.key = stamp;
  const f = fieldInfo(key);
  const c = $('ramp');
  const g = c.getContext('2d');
  const sea = theme.seaRgb;
  for (let x = 0; x < c.width; x += 1) {
    const [r, gr, b, a] = colour(key, f.lo + ((f.hi - f.lo) * x) / (c.width - 1));
    const k = theme.night ? 0.62 : 1;
    g.fillStyle = `rgb(${[r, gr, b].map((v, i) => Math.round(sea[i] + (v * k - sea[i]) * a)).join()})`;
    g.fillRect(x, 0, 1, c.height);
  }
  $('ramp-name').textContent = `${f.name}, ${f.unit}`;
  $('ramp-ticks').replaceChildren(...Array.from({ length: f.ticks + 1 }, (_, i) => {
    const v = lo + ((hi - lo) * i) / f.ticks;
    return el('span', {}, num(v, Math.abs(hi - lo) < 8 && Math.abs(v - Math.round(v)) > 0.05 ? 1 : 0));
  }));
}

async function terrain(shared, isBase) {
  const job = () => net.getFrame('terrain', {}, { shared });
  const t = await (shared ? job() : enqueue(job));
  scene?.setTerrain(t.layers, t.meta.surface, isBase);
  dirty = true;
  terrainAge = 0;
}

/** The heartbeat: fetch or compute the next frame, then schedule itself. */
async function beat() {
  clearTimeout(timer);
  if (document.hidden) return;
  const t = performance.now();
  let wait = LIVE_MS;
  const { mode } = app;
  try {
    if (mode === 'live') {
      const f = await net.getFrame('frame', { field: app.field }, { shared: true });
      if (app.mode !== mode) return;
      if (app.frame && f.meta.tick === app.frame.meta.tick && f.meta.field === app.frame.meta.field) wait = 500;
      else present(f, LIVE_MS);
    } else if (mode === 'own' && app.playing) {
      wait = STEP_MS;
      const f = await enqueue(() => net.postFrame('world/step', { n: SPEEDS[app.speed], field: app.field }));
      if (app.mode !== mode) return;
      present(f, STEP_MS);
    } else return;
    if (navigator.onLine !== false && $('notice').dataset.offline) { delete $('notice').dataset.offline; notice(''); }
    terrainAge += 1;
    if (terrainAge > 40) await terrain(app.mode === 'live', false);
  } catch (e) {
    if (e.retry) {
      wait = 5000;
      notice(e.code === 'network' ? tr('No connection to the server. Trying again.') : e.message, true);
      $('notice').dataset.offline = '1';
    } else {
      failure(e);
      if (e.code === 'gone') return;
    }
  }
  timer = setTimeout(beat, Math.max(30, wait - (performance.now() - t)));
}

// ------------------------------------------------------------------ planets

export function show(mode) {
  const paused = mode === 'own' && Boolean(app.recipe?.mission);      // plan first, then run
  app.mode = mode;
  app.strands = null; app.routes = null; app.marks = null; app.tracks = null; app.difference = false; app.mute = null;
  app.twinLog = [];
  document.body.dataset.mode = mode;
  $('back-live').hidden = mode === 'live';
  $('play').disabled = mode !== 'own';
  $('speed').disabled = mode !== 'own';
  for (const b of $('tools').querySelectorAll('button')) b.disabled = mode === 'challenge';
  for (const b of $('fields').children) b.setAttribute('aria-pressed', String(b.value === app.field));
  adapt.key = '';
  if (mode === 'challenge') {
    if (app.tool) setTool(app.tool);
    $('hint').hidden = true;
  }
  setPlaying(!paused);
  panels.onMode();
  clearTimeout(timer);
  if (mode === 'challenge') return;
  if (paused) refreshFrame();
  else beat();
  terrain(mode === 'live', false).catch(failure);
}

/** Go to a planet the server has just made for us. */
function enter(world, recipe) {
  net.setWorld(world);
  app.recipe = recipe;
  address();
  show('own');
}

/** Make sure there is a private planet, copying the public one if necessary. */
export async function own() {
  if (app.mode === 'own') return;
  const r = await net.postJson('world', { scenario: 'live' }, { shared: true });
  enter(r.world, null);
  notice(tr('This is now your own copy of the planet. Do what you like with it.'));
}

export async function begin(scenario, seed) {
  const r = await net.postJson('world', seed === undefined ? { scenario } : { scenario, seed }, { shared: true });
  enter(r.world, { scenario, seed: r.seed });
}

/** A planet somebody shared, from the moment it was shared. */
async function openCard(card) {
  const r = await net.postJson('world', { scenario: 'card', id: card }, { shared: true });
  enter(r.world, { card });
  notice(tr('This is your own copy of the shared planet. Its future is up to you.'));
}

/** The address bar names the start of the planet; the tab remembers which start its planet had. */
function address() {
  const q = new URLSearchParams(app.recipe || {});
  sessionStorage.setItem('recipe', JSON.stringify(app.recipe));
  if (app.field !== 'synoptic') q.set('field', app.field);
  const s = q.toString();
  history.replaceState(null, '', `${base}/${s ? `?${s}` : ''}`);
}

export function leave() {
  net.setWorld('');
  app.recipe = null;
  address();
  show('live');
}

async function refresh() {
  if (app.mode === 'challenge') { challenge.refresh(); return; }
  const f = app.mode === 'live' ? await net.getFrame('frame', { field: app.field }, { shared: true })
    : await enqueue(() => net.getFrame('frame', { field: app.field }));
  present(f, 0);
}
export const redraw = () => { dirty = true; };
export const refreshFrame = () => refresh().catch(failure);

function setPlaying(on) {
  app.playing = on;
  $('play').setAttribute('aria-pressed', String(on));
  $('play').querySelector('span').textContent = on ? tr('Pause') : tr('Run');
  document.body.dataset.playing = on;
}

function toggle() {
  setPlaying(!app.playing);
  if (app.playing) beat();
}

function setSpeed(n) {
  app.speed = n;
  $('speed').querySelector('span').textContent = [tr('Slow'), tr('Medium'), tr('Fast')][n];
}

function setSize(km) {
  app.size = km;
  $('size-out').textContent = `${km} km`;
  dirty = true;
}

export function setField(key) {
  app.field = key;
  app.difference = false;
  for (const b of $('fields').children) b.setAttribute('aria-pressed', String(b.value === key));
  address();
  refresh().catch(failure);
}

function setTool(key) {
  app.tool = app.tool === key ? null : key;
  for (const b of $('tools').querySelectorAll('button')) b.setAttribute('aria-pressed', String(b.value === app.tool));
  $('options').hidden = !app.tool;
  if (app.tool) {
    $('help').textContent = TOOLS[app.tool].help;
    $('sliders').hidden = app.tool === 'balloon' || app.tool === 'butterfly';
    $('hint').hidden = true;
  }
  dirty = true;
}

async function tap(lat, lon) {
  if (app.mode === 'challenge') { challenge.tap(lat, lon); return; }
  const place = { lat: lat.toFixed(2), lon: wrap(lon).toFixed(2) };
  const { tool } = app;
  if (!tool) {
    app.pin = { lat, lon };
    dirty = true;
    panels.place(true);
    return;
  }
  await own();
  if (tool === 'balloon') await enqueue(() => net.postJson('world/balloon', place));
  else if (tool === 'butterfly') {
    await enqueue(() => net.postJson('world/butterfly', place));
    app.twinLog = [];
    app.difference = true;
    setTool('butterfly');
    panels.open('planet');
    notice(tr('Two planets now run side by side. The map shows how far apart they are.'));
  } else {
    const f = await enqueue(() => net.postFrame('world/brush', { tool, ...place, radius: app.size, strength: app.strength, field: app.field }));
    present(f, 250);
    if (tool === 'raise' || tool === 'sink') await terrain(false, false);
    return;
  }
  await refresh();
}

// ------------------------------------------------------------------ drawing

/** Delta-encoded hundredths of a degree to plain lat, lon lists. */
function unpackCoast(coast) {
  return [...coast.land, ...coast.lakes].map((enc) => {
    const pts = new Float32Array(enc.length);
    let x = 0;
    let y = 0;
    for (let i = 0; i < enc.length; i += 2) {
      x += enc[i];
      y += enc[i + 1];
      pts[i] = y / 100;
      pts[i + 1] = x / 100;
    }
    return pts;
  });
}

function flat(frame) {                                 // without WebGL 2: colours only
  const c = $('map');
  const g = c.getContext('2d');
  const w = Math.round(view.w / 3);
  const h = Math.round(view.h / 3);
  c.width = w; c.height = h;
  const img = g.createImageData(w, h);
  const f = fieldInfo(frame.meta.field);
  const [lo, hi] = frame.meta.range;
  const scaled = (v) => f.lo + ((v - lo) * (f.hi - f.lo)) / (hi - lo);
  for (let y = 0; y < h; y += 1) {
    for (let x = 0; x < w; x += 1) {
      const p = view.unproject(x * 3, y * 3);
      const o = 4 * (y * w + x);
      const c4 = p ? colour(frame.meta.field, scaled(sample(frame.layers.f, p[0], p[1]))) : [0, 0, 0, 0];
      const base = p ? theme.seaRgb : theme.paperRgb;
      for (let i = 0; i < 3; i += 1) img.data[o + i] = base[i] + (c4[i] - base[i]) * c4[3];
      img.data[o + 3] = 255;
    }
  }
  g.putImageData(img, 0, 0);
}

let drawn = -1;
function draw(now) {
  requestAnimationFrame(draw);
  if (!app.frame || document.hidden) return;
  const dpr = Math.min(2, devicePixelRatio || 1);
  const t = duration ? Math.min(1, (now - started) / duration) : 1;
  const moved = view.version !== drawn;
  if (scene && (t < 1 || moved || dirty || draw.t < 1)) scene.draw(view, t, theme, dpr);
  if (!scene && moved) flat(app.frame);
  draw.t = t;
  streaks.draw(view, app.wind, theme, dpr);
  if (moved || dirty) {
    notes.draw(view, {
      frame: app.frame, step: app.step, cities: app.frame.meta.surface === 'earth' ? app.catalogue?.cities : null,
      coast: app.frame.meta.surface === 'earth' ? app.coast : null, mute: app.mute, pin: app.pin, hover: app.hover, strands: app.strands, routes: app.routes, marks: app.marks, tracks: app.tracks,
      brush: app.tool ? { radius: app.tool === 'balloon' || app.tool === 'butterfly' ? 300 : app.size, planet: app.frame.meta.radius } : null,
    }, theme, dpr);
    drawn = view.version;
    dirty = false;
  }
}

function setNight(mode) {
  if (mode) document.documentElement.dataset.theme = mode;
  theme = readTheme();
  legend.key = '';
  if (app.frame) legend();
  $('night').setAttribute('aria-pressed', String(theme.night));
  document.querySelector('meta[name=theme-color]').content = theme.paper;
  dirty = true;
  view.version += 1;
}

// ------------------------------------------------------------------ start

const panels = new Panels(app, { net, view, own, begin, leave, notice, failure, enqueue, redraw, refreshFrame, show });
const missions = new Missions(app, { net, view, panels, notice, failure, enter, setPlaying, setSpeed });
const challenge = new Challenge(app, { net, view, present, notice, failure, redraw, show, panels, missions });
panels.missions = missions;

function wire() {
  $('fields').replaceChildren(...FIELD_ORDER.map((k) => el('button', {
    type: 'button', value: k, 'aria-pressed': String(k === app.field), onclick: () => setField(k), title: fieldInfo(k).name }, fieldInfo(k).short)));
  for (const b of $('tools').querySelectorAll('button')) b.addEventListener('click', () => setTool(b.value));
  $('size').addEventListener('input', (e) => setSize(Number(e.target.value)));
  $('strength').addEventListener('input', (e) => { app.strength = Number(e.target.value); $('strength-out').textContent = `${Math.round(app.strength * 100)}%`; });
  $('play').addEventListener('click', toggle);
  $('speed').addEventListener('click', () => setSpeed((app.speed + 1) % SPEEDS.length));
  $('back-live').addEventListener('click', leave);
  $('globe').addEventListener('click', () => {
    view.globe = !view.globe;
    $('globe').setAttribute('aria-pressed', String(view.globe));
    $('globe').querySelector('span').textContent = view.globe ? tr('Flat map') : tr('Globe');
    view.zoom = 1;
    view.settle();
  });
  $('zoom-in').addEventListener('click', () => view.zoomAt(1.5, view.w / 2, view.h / 2));
  $('zoom-out').addEventListener('click', () => view.zoomAt(1 / 1.5, view.w / 2, view.h / 2));
  $('streaks-toggle').addEventListener('click', (e) => {
    streaks.enabled = !streaks.enabled;
    e.currentTarget.setAttribute('aria-pressed', String(streaks.enabled));
    view.version += 1;
  });
  $('night').addEventListener('click', () => {
    const next = theme.night ? 'day' : 'night';
    try { localStorage.setItem('theme', next); } catch { /* private mode */ }
    setNight(next);
  });
  matchMedia('(prefers-color-scheme: dark)').addEventListener('change', () => setNight());
  $('hint-close').addEventListener('click', () => {
    $('hint').hidden = true;
    try { localStorage.setItem('hint', '1'); } catch { /* private mode */ }
  });
  attachGestures($('stage'), view, {
    tap: (lat, lon) => tap(lat, lon).catch(failure),
    hover: (place) => {
      app.hover = place;
      if (app.tool) dirty = true;
      const f = app.frame;
      $('readout').textContent = place && f
        ? `${num(Math.abs(place[0]), 1)}°${northSouth(place[0])} ${num(Math.abs(place[1]), 1)}°${eastWest(place[1])}  `
          + `${num(sample(f.layers.f, place[0], place[1]), 1)} ${fieldInfo(f.meta.field).unit}` : '';
    },
  });
  document.addEventListener('keydown', (e) => {
    if (e.ctrlKey || e.metaKey || e.altKey || /^(INPUT|SELECT|TEXTAREA)$/.test(e.target.tagName)) return;
    if (e.key === ' ' && e.target.tagName !== 'BUTTON' && e.target.tagName !== 'SUMMARY') {
      e.preventDefault();
      if (app.mode === 'own') toggle();
    } else if (e.key >= '1' && e.key <= '8') {
      const b = $('fields').children[Number(e.key) - 1];
      if (!b.hidden) b.click();
    }
    else if (e.key === 'g') $('globe').click();
    else if (e.key === '+' || e.key === '=') $('zoom-in').click();
    else if (e.key === '-') $('zoom-out').click();
    else if (e.key === 'Escape' && app.tool) setTool(app.tool);
  });
  document.addEventListener('visibilitychange', () => { if (!document.hidden && app.mode !== 'challenge') beat(); });
  new ResizeObserver(([e]) => {
    view.resize(e.contentRect.width, e.contentRect.height);
    dirty = true;
  }).observe($('stage'));
}

/** Links to #challenge go straight to today's storm. */
function daily() {
  if (location.hash !== '#challenge') return;
  challenge.begin();
  panels.open('challenge');
}

async function start() {
  let saved = '';
  try {
    saved = localStorage.getItem('theme') || '';
    $('hint').hidden = localStorage.getItem('hint') === '1';
  } catch { /* private mode */ }
  setNight(saved);
  wire();
  try {
    scene = new Scene($('map'));
  } catch (e) {
    console.warn(e);
    notice(tr('This browser has no WebGL 2, so the map is simplified.'));
  }
  const q = new URLSearchParams(location.search);
  if (FIELD_ORDER.includes(q.get('field'))) app.field = q.get('field');

  const [coast, catalogue] = await Promise.all([
    fetch('/data/coast.json').then((r) => r.json()), net.getJson('catalogue', spoken, { shared: true }), terrain(true, true)]);
  scene?.setCoast(coast);
  app.coast = unpackCoast(coast);
  app.catalogue = catalogue;
  panels.ready();
  const scenario = q.get('scenario');
  const seed = /^\d{1,9}$/.test(q.get('seed') || '') ? Number(q.get('seed')) : undefined;
  let asked = null;
  if (q.has('card')) asked = { card: q.get('card') };
  else if (missions.about(q.get('mission'))) asked = { mission: q.get('mission') };
  else if (catalogue.scenarios.some((s) => s.key === scenario)) asked = { scenario, seed };
  let had = null;
  try { had = JSON.parse(sessionStorage.getItem('recipe')); } catch { /* not ours */ }
  // A reload keeps the planet of this tab; a link to another one starts that one.
  if (net.hasWorld() && (!asked || (had && ['card', 'mission', 'scenario', 'seed'].every((k) => had[k] === asked[k])))) {
    app.recipe = had;
    address();
    show('own');
  } else {
    try {
      if (asked?.card) await openCard(asked.card);
      else if (asked?.mission) await missions.start(asked.mission);
      else if (asked) await begin(scenario, seed);
      else show('live');
    } catch (e) {
      leave();
      failure(e);
    }
  }
  daily();
  requestAnimationFrame(draw);
}

start().catch((e) => {
  failure(e);
  $('retry').hidden = false;
});
$('retry').addEventListener('click', () => location.reload());
window.addEventListener('hashchange', daily);
