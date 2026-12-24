// The live map inside pages of other sites: the public planet to look at, light on data and power.

import { tr, num, base, northSouth, eastWest } from './lang.js';
import * as net from './net.js';
import { View, attachGestures } from './view.js';
import { Scene, pack, sample, flat } from './scene.js';
import { Streaks, Annotations, unpackCoast } from './overlay.js';
import { FIELD_ORDER, field as fieldInfo, theme as readTheme, drawRamp } from './palette.js';

const $ = (id) => document.getElementById(id);
const EVERY = 10000;                       // ms between two frames, in which the planet moves on by five hours
const TURN = 0.003;                        // degrees per ms
const root = document.documentElement;

const q = new URLSearchParams(location.search);
const number = (key, lo, hi, other) => {
  const v = parseFloat(q.get(key));
  return v >= lo && v <= hi ? v : other;
};
const key = FIELD_ORDER.includes(q.get('field')) ? q.get('field') : 'synoptic';
const info = fieldInfo(key);
if (['day', 'night'].includes(q.get('theme'))) root.dataset.theme = q.get('theme');

const view = new View();
view.globe = q.get('view') === 'globe';
view.lat = number('lat', -90, 90, view.lat);
view.lon = number('lon', -180, 180, view.lon);
view.zoom = number('zoom', 1, 8, 1);
const turning = view.globe && !q.has('lon') && !matchMedia('(prefers-reduced-motion: reduce)').matches;

const streaks = new Streaks($('streaks'));
const notes = new Annotations($('notes'));
let scene = null;
let theme = readTheme();
let coast = null;
let frame = null;
let packed = null;
let started = 0;
let fade = 0;
let dirty = true;

// ------------------------------------------------------------------ data

async function terrain(isBase) {
  const t = await net.getFrame('terrain', {}, { shared: true });
  scene?.setTerrain(t.layers, t.meta.surface, isBase);
}

async function ground() {
  const r = await fetch('/data/coast.json');
  const rings = await r.json();
  await terrain(true);
  scene?.setCoast(rings);
  coast = unpackCoast(rings);
}

function present(f) {
  const next = pack(f);
  const gap = frame ? f.meta.hours - frame.meta.hours : 0;
  fade = gap > 0 && gap <= 12 ? EVERY : 0;               // after a long break there is nothing to fade from
  scene?.setField(key, f.meta.range);
  scene?.setFrames(fade ? packed : next, next, f.meta.depth, view.h < 260 ? 120 : 60);
  packed = next;
  frame = f;
  started = performance.now();
  dirty = true;
  const h = Math.round(f.meta.hours);
  $('day').textContent = tr('Day {0}, {1}:00', Math.floor(h / 24), String(h % 24).padStart(2, '0'));
  [$('low').textContent, $('high').textContent] = f.meta.range.map((v) => num(v));
}

function status(text) {
  $('notice').textContent = text;
  $('notice').hidden = !text;
}

let seen = false;
let busy = false;
let asked = -EVERY;
let count = 0;
let timer = 0;
const awake = () => seen && !document.hidden;

async function beat() {
  busy = true;
  asked = performance.now();
  try {
    if (!coast) await ground();
    present(await net.getFrame('frame', { field: key }, { shared: true }));
    count += 1;
    if (count % 30 === 0) await terrain(false);          // the ice has moved
    status('');
  } catch (e) {
    console.warn(e);
    status(e.code && e.code !== 'network' ? e.message : tr('No connection to the server. Trying again.'));
  }
  busy = false;
  wake();
}

/** Work only while somebody can see the map. */
function wake() {
  clearTimeout(timer);
  if (!awake()) return;
  if (!busy) timer = setTimeout(beat, Math.max(0, asked + EVERY - performance.now()));
  if (!drawing) requestAnimationFrame(draw);
  drawing = true;
}

// ------------------------------------------------------------------ drawing

let drawing = false;
let last = 0;
let drawn = -1;
let still = 0;                             // the globe rests until then

function draw(now) {
  drawing = awake();
  if (!drawing) return;
  requestAnimationFrame(draw);
  if (now - last < 30 || !frame) return;                 // thirty pictures a second are enough here
  const turn = turning && now > still;
  if (turn) {
    view.lon -= Math.min(100, now - last) * TURN;
    view.settle();
  }
  last = now;
  const dpr = Math.min(2, devicePixelRatio || 1);
  const moved = view.version !== drawn || dirty;
  const t = fade ? Math.min(1, (now - started) / fade) : 1;
  if (scene) scene.draw(view, t, theme, dpr);
  else if (moved) flat($('map'), view, frame, theme);
  streaks.draw(view, frame.layers, theme, dpr, turn);
  if (moved) notes.draw(view, { frame, coast }, theme, dpr);
  drawn = view.version;
  dirty = false;
}

function paint() {
  theme = readTheme();
  drawRamp($('ramp'), key, theme);
  dirty = true;
}

/** The value at a place while the visitor points at it, otherwise what the colours mean. */
function describe(place) {
  $('what').textContent = place && frame
    ? `${num(Math.abs(place[0]))}°${northSouth(place[0])} ${num(Math.abs(place[1]))}°${eastWest(place[1])}, ${num(sample(frame.layers.f, ...place), 1)} ${info.unit}`
    : info.name;
}

// ------------------------------------------------------------------ start

try {
  scene = new Scene($('map'));
} catch (e) { console.warn(e); }
paint();
describe(null);
$('unit').textContent = info.unit;
if (key !== 'synoptic') $('home').href = `${base}/?field=${key}`;
attachGestures($('stage'), view, { tap: (lat, lon) => describe([lat, lon]), hover: describe, wheel: false });
for (const type of ['pointerdown', 'pointermove', 'keydown']) {
  $('stage').addEventListener(type, () => { still = performance.now() + 5000; });
}
matchMedia('(prefers-color-scheme: dark)').addEventListener('change', paint);
new ResizeObserver(([e]) => {
  view.resize(e.contentRect.width, e.contentRect.height);
  const degree = (view.scale / view.zoom) * (view.globe ? Math.PI / 180 : 1);
  streaks.gain = Math.min(5, Math.max(2, 5 / degree));     // twice for half the pictures a second
  dirty = true;
}).observe($('stage'));
new IntersectionObserver((entries) => {
  seen = entries.at(-1).isIntersecting;
  wake();
}).observe($('stage'));
document.addEventListener('visibilitychange', wake);
