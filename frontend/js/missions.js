// Missions: a fixed start, a few moves, a goal. The server applies the rules and measures
// the planet; this file shows where things stand.

import { tr, count, num, base } from './lang.js';
import { el } from './plots.js';
import { send } from './share.js';
import { hours } from './panels.js';

const $ = (id) => document.getElementById(id);

/** How to look at each mission: the map to start with, where, how fast, and what the number means. */
const SCENES = {
  sahara: { field: 'synoptic', lat: 24, lon: 12, zoom: 1.6, speed: 1, what: tr('Rain so far'), area: { box: [18, 28, -1, 25] } },
  flight: { field: 'wind', lat: 46, lon: -38, zoom: 1.6, speed: 0, what: tr('London to New York') },
  london: { field: 'synoptic', lat: 48, lon: -5, zoom: 1.6, speed: 1, what: tr('Rain so far') },
  typhoon: { field: 'wind', lat: 24, lon: 132, zoom: 1.6, speed: 1, what: tr('Strongest wind so far'), area: { km: 400 } },
  thaw: { field: 'ice', lat: 0, lon: 0, zoom: 1, speed: 2, what: tr('Ice and snow') },
  balloon: { field: 'wind', lat: 35, lon: 90, zoom: 1, speed: 1, what: tr('Way around the planet') },
  cairo: { field: 'temp', lat: 42, lon: 30, zoom: 1.6, speed: 1, what: tr('Ground under snow') },
};

function load() {
  try { return JSON.parse(localStorage.getItem('missions')) || {}; } catch { return {}; }
}

export class Missions {
  constructor(app, tools) {
    this.app = app;
    Object.assign(this, tools);
    $('mission-again').addEventListener('click', (e) => this.panels.busy(e.currentTarget, () => this.start(this.shown)));
    $('mission-list').addEventListener('click', () => this.menu());
    $('mission-share').addEventListener('click', () => {
      const m = this.about(this.shown);
      send(tr('Fortran Weather, "{0}": done in {1}, par is {2}. {3}', m.title, count(this.last.moves, 'move'), m.par,
        `${location.origin}${base}/?mission=${m.key}`), this.notice);
    });
  }

  about(key) { return this.app.catalogue.missions.find((m) => m.key === key); }

  /** The rules in force, or nothing when the planet is free. */
  rules() {
    const { frame, mode } = this.app;
    const now = mode === 'own' ? frame?.meta.mission : null;
    return now?.state === 'running' ? { ...this.about(now.key), left: this.about(now.key).moves - now.moves } : null;
  }

  value(m, v) {
    if (m.unit === 'h') return hours(v);
    return `${num(v, m.decimals)}${m.unit === 'degrees' ? '°' : m.unit === '%' ? '%' : ` ${m.unit}`}`;
  }

  async menu() {
    this.panels.game('menu');
    this.list({});
    const records = await this.net.getJson('missions', {}, { shared: true });
    this.list(Object.fromEntries(records.map((r) => [r.key, r])));
  }

  list(records) {
    const mine = load();
    $('missions').replaceChildren(...this.app.catalogue.missions.map((m) => {
      const r = records[m.key];
      const facts = [mine[m.key] ? tr('You did it in {0}', count(mine[m.key], 'move')) : tr('Up to {0}', count(m.moves, 'move')), tr('par {0}', m.par)];
      if (r?.played) facts.push(r.won ? tr('solved in {0} of {1}, best {2}', r.won, count(r.played, 'attempt'), r.best) : tr('{0}, not solved yet', count(r.played, 'attempt')));
      const now = this.rules()?.key === m.key;
      return el('li', {}, el('button', { type: 'button', value: m.key, 'aria-current': String(now),
        onclick: (e) => (now ? this.panels.game('mission') : this.panels.busy(e.currentTarget, () => this.start(m.key))) },
        el('b', {}, m.title), el('span', {}, m.brief), el('span', { class: 'facts' }, facts.join(', '))));
    }));
  }

  async start(key) {
    const scene = SCENES[key];
    const r = await this.net.postJson('world', { scenario: 'mission', id: key }, { shared: true });
    this.app.field = scene.field;
    this.enter(r.world, { mission: key });
    this.resume(key);
    $('mission-title').focus({ preventScroll: true });
    scrollTo(0, 0);                                      // on phones Run is above the panel
    this.notice(tr('The time stands still. Look around, plan your moves, then press Run.'));
  }

  /** Show the mission of the planet at hand, with the time stopped. */
  resume(key) {
    const m = this.about(key);
    this.shown = key;
    this.last = null;
    this.setSpeed(SCENES[key].speed);
    this.look(SCENES[key]);
    $('hint').hidden = true;
    $('mission-title').textContent = m.title;
    $('mission-brief').textContent = m.brief;
    $('mission-what').textContent = SCENES[key].what;
    this.panels.open('challenge');
    this.panels.game('mission');
  }

  look({ lat, lon, zoom }) {
    const { view } = this;
    view.globe = false;
    $('globe').setAttribute('aria-pressed', 'false');
    $('globe').querySelector('span').textContent = tr('Globe');
    view.lat = lat; view.lon = lon;
    view.zoom = zoom;
    view.settle();
  }

  onFrame({ meta }) {
    const now = this.app.mode === 'own' ? meta.mission : null;
    $('goal').hidden = !now;
    if (!now) return;
    if (now.key !== this.shown) this.resume(now.key);
    const m = this.about(now.key);
    const decided = now.state !== 'running' && this.last?.state === 'running';
    this.last = now;
    const falling = !m.keep && now.first > m.target;
    const share = falling ? (now.first - now.value) / (now.first - m.target) : now.value / m.target;
    const left = 24 * m.days - now.hour;
    const time = left >= 48 ? count(Math.round(left / 24), 'day') : count(left, 'hour');
    const stand = m.keep ? tr('{0}, limit {1}', this.value(m, now.value), this.value(m, m.target))
      : tr('{0}, goal {1}', this.value(m, now.value), this.value(m, m.target));
    $('mission-value').textContent = stand;
    $('mission-bar').value = Math.max(0, Math.min(1, share));
    $('mission-bar').classList.toggle('limit', Boolean(m.keep));
    $('mission-moves').textContent = String(m.moves - now.moves);
    $('mission-time').textContent = now.state === 'running' ? time : '–';
    $('goal').textContent = now.state === 'running'
      ? tr('{0}. {1} and {2} left.', stand, count(m.moves - now.moves, 'move'), time)
      : now.state === 'won' ? tr('Mission done in {0}.', count(now.moves, 'move')) : tr('Mission failed.');
    if (m.place) this.app.marks = [{ lat: m.lat, lon: m.lon, ring: true, label: m.place, ...SCENES[m.key].area }];
    if (m.key === 'flight') this.app.marks = [{ lat: 51.5, lon: -0.5, ring: true, label: tr('London') }, { lat: 40.6, lon: -73.8, ring: true, label: 'New York' }];
    $('mission-result').hidden = now.state === 'running';
    if (now.state !== 'running') this.verdict(m, now, decided);
  }

  verdict(m, now, decided) {
    const won = now.state === 'won';
    const day = Math.max(1, Math.ceil(now.hour / 24));
    $('mission-score').textContent = won ? tr('Done in {0}', count(now.moves, 'move')) : tr('Not this time');
    $('mission-text').textContent = won
      ? `${now.moves < m.par ? tr('That beats par, which is {0}.', m.par) : now.moves === m.par ? tr('That is par.') : tr('Par is {0}.', m.par)} ${
        tr('The planet is yours now: every tool works.')}`
      : `${m.keep ? tr('The limit was passed on day {0}.', day) : tr('Time is up at {0}.', this.value(m, now.value))} ${tr('Try another place or an earlier hour.')}`;
    $('mission-share').hidden = !won;
    if (!decided) return;
    this.setPlaying(false);
    if (won) {
      const all = load();
      all[m.key] = Math.min(all[m.key] || Infinity, now.moves);
      try { localStorage.setItem('missions', JSON.stringify(all)); } catch { /* private mode */ }
    }
    this.notice(won ? tr('{0}: done in {1}.', m.title, count(now.moves, 'move')) : tr('{0}: not this time.', m.title));
  }
}
