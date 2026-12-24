// The daily challenge: watch a storm for two days, say where it will be three days later.

import { el, bars } from './plots.js';
import { wrap } from './view.js';

const $ = (id) => document.getElementById(id);
const sleep = (ms) => new Promise((r) => { setTimeout(r, ms); });
const pairs = (lat, lon, n = lat.length) => lat.slice(0, n).flatMap((v, i) => [v, lon[i]]);

function load() {
  try { return JSON.parse(localStorage.getItem('challenge')) || {}; } catch { return {}; }
}

export class Challenge {
  constructor(app, tools) {
    this.app = app;
    Object.assign(this, tools);
    this.run = 0;
    tools.panels.onChallenge = () => this.enter().catch((e) => this.fail(e));
    tools.panels.onLeaveChallenge = () => {
      this.run += 1;
      this.show(this.net.hasWorld() ? 'own' : 'live');
    };
    $('guess-send').addEventListener('click', (e) => this.panels.busy(e.currentTarget, () => this.send()));
    $('player-next').addEventListener('click', () => this.rename(Math.floor(Math.random() * this.app.catalogue.names[0].length ** 2)));
    $('replay').addEventListener('click', () => this.enter().catch((e) => this.fail(e)));
  }

  fail(e) {
    if (e.code === 'preparing') {
      $('challenge-text').textContent = 'Fortran is computing today’s storm. This takes a few seconds.';
      setTimeout(() => { if (this.app.mode === 'challenge') this.enter().catch((x) => this.fail(x)); }, 3000);
    } else this.failure(e);
  }

  /** Names are two words from lists the server knows; only their number is sent. */
  rename(k) {
    const [first, second] = this.app.catalogue.names;
    this.player = Number.isInteger(k) && k >= 0 && k < first.length * second.length ? k : Math.floor(Math.random() * first.length * second.length);
    this.name = `${first[Math.floor(this.player / second.length)]} ${second[this.player % second.length]}`;
    $('player-name').textContent = this.name;
    try { localStorage.setItem('player', this.player); } catch { /* private mode */ }
  }

  async enter() {
    const run = ++this.run;
    let saved = null;
    try { saved = localStorage.getItem('player'); } catch { /* private mode */ }
    if (this.name === undefined) this.rename(saved === null ? -1 : Number(saved));
    if (this.app.mode !== 'challenge') this.show('challenge');
    this.guess = null;
    this.result = null;
    $('guess-send').disabled = true;
    $('guess-send').hidden = false;
    $('result').hidden = true;
    $('result-plot').replaceChildren();
    $('player').hidden = false;
    const d = await this.net.getJson('daily', {}, { shared: true });
    if (run !== this.run) return;
    this.day = d;
    this.app.mute = d.storm;
    $('challenge-date').textContent = new Date(`${d.date}T12:00:00Z`).toLocaleDateString('en-GB', { day: 'numeric', month: 'long', year: 'numeric' });
    $('challenge-text').textContent = `Low ${d.storm} has been on the map for two days. Watch how it moved, then tap where its centre will be in three days.`;
    this.stats();
    this.boards(d.top);
    const frames = await this.fetch(1, d.frames);
    if (run !== this.run) return;
    this.frames = frames;
    const [lat, lon] = [d.lat.at(-1), d.lon.at(-1)];
    this.view.globe = false;
    $('globe').setAttribute('aria-pressed', 'false');
    $('globe').querySelector('span').textContent = 'Globe';
    this.view.lat = lat * 0.8;
    this.view.lon = lon + 25;
    this.view.zoom = Math.max(1, 0.8 * Math.min(2.2, 1500 / this.view.w));
    this.view.settle();
    await this.play(frames, 0, run);
  }

  /** Frames from..to, three at a time. */
  async fetch(from, to, key) {
    const out = [];
    for (let n = from; n <= to; n += 3) {
      const some = Array.from({ length: Math.min(3, to - n + 1) }, (_, i) => n + i);
      out.push(...await Promise.all(some.map((k) => this.net.getFrame('daily/frame', key ? { n: k, key } : { n: k }, { shared: true }))));
    }
    return out;
  }

  tracks(n) {
    const { lat, lon } = this.result || this.day;
    const list = [{ pts: pairs(lat, lon, Math.min(n, this.day.frames)), colour: undefined }];
    if (n > this.day.frames) list.push({ pts: pairs(lat.slice(this.day.frames - 1, n), lon.slice(this.day.frames - 1, n)), dash: true });
    return list;
  }

  async play(frames, offset, run) {
    for (let i = 0; i < frames.length; i += 1) {
      this.app.tracks = this.tracks(offset + i + 1);
      this.present(frames[i], i ? 420 : 0);
      this.shown = frames[i];
      await sleep(450);
      if (run !== this.run) return false;
    }
    this.markers();
    return true;
  }

  markers() {
    const d = this.day;
    const marks = [{ lat: d.lat.at(-1), lon: d.lon.at(-1), ring: true, label: `${d.storm} now` }];
    if (this.guess) marks.push({ lat: this.guess[0], lon: this.guess[1], label: this.result ? 'You' : 'Your forecast, +72 h' });
    if (this.result) {
      marks[0].label = 'Start';
      marks.push({ lat: this.result.lat.at(-1), lon: this.result.lon.at(-1), ring: true, label: `${d.storm}, +72 h`, dy: -14 });
    }
    this.app.marks = marks;
    this.redraw();
  }

  refresh() {
    if (this.shown) this.present(this.shown, 0);
  }

  tap(lat, lon) {
    if (this.result || !this.day) return;
    this.guess = [lat, wrap(lon)];
    $('guess-send').disabled = false;
    this.markers();
  }

  async send() {
    if (!this.guess) return;
    const run = ++this.run;
    const r = await this.net.postJson('daily/guess', { lat: this.guess[0].toFixed(2), lon: this.guess[1].toFixed(2), name: this.player }, { shared: true });
    if (r.date !== this.day.date) {
      this.notice('A new day has started, and with it a new storm.');
      await this.enter();
      return;
    }
    this.result = r;
    $('guess-send').hidden = true;
    $('player').hidden = true;
    const all = load();
    const first = !all[r.date];
    if (first) {
      all[r.date] = { km: r.km, points: r.points, name: r.name };
      try { localStorage.setItem('challenge', JSON.stringify(all)); } catch { /* private mode */ }
    }
    $('challenge-text').textContent = 'This is what happened.';
    const frames = await this.fetch(this.day.frames + 1, r.frames, r.key);
    if (run !== this.run) return;
    await this.play(frames, this.day.frames, run);
    if (run === this.run) this.verdict(r, first);
  }

  verdict(r, first) {
    $('result').hidden = false;
    $('result-km').textContent = `${Math.round(r.km).toLocaleString('en-GB')} km off`;
    const beat = r.km < r.persistence_km;
    const lines = [`${r.points} of 100 points.`,
      beat ? `You beat the simplest forecast, "it will keep going as before", which misses by ${r.persistence_km.toLocaleString('en-GB')} km.`
        : `The simplest forecast, "it will keep going as before", misses by only ${r.persistence_km.toLocaleString('en-GB')} km.`];
    if (r.guesses > 4) lines.push(`Better than ${r.beaten}% of today’s ${r.guesses} forecasts.`);
    if (r.rank) lines.push(`That is number ${r.rank} of the day.`);
    if (!r.counted) lines.push('Only the first forecast of the day from your network counts.');
    $('result-text').textContent = lines.join(' ');
    // At most a dozen bars, each as wide as needed.
    const width = Math.ceil(Math.max(12, r.histogram.reduce((m, v, i) => (v ? i + 1 : m), 0)) / 12);
    const rows = Array.from({ length: Math.ceil(r.histogram.length / width) }, (_, i) => ({
      name: `${i * width * 100}–${(i + 1) * width * 100} km`, value: r.histogram.slice(i * width, (i + 1) * width).reduce((a, b) => a + b, 0) })).slice(0, 12);
    $('result-plot').replaceChildren(r.guesses > 4 ? bars({ title: 'Everybody’s error today', unit: 'forecasts', rows, mark: Math.min(rows.length - 1, Math.floor(r.km / 100 / width)) }) : '');
    $('result-share').onclick = async () => {
      const text = `Fortran Weather, ${r.date}: my 72-hour forecast for low ${this.day.storm} was ${Math.round(r.km)} km off (${r.points}/100). ${location.origin}/#challenge`;
      if (navigator.share && matchMedia('(pointer: coarse)').matches) await navigator.share({ text }).catch(() => {});
      else {
        try { await navigator.clipboard.writeText(text); this.notice('Result copied.'); } catch { this.notice(text); }
      }
    };
    this.stats();
    this.boards(r.top);
  }

  /** The best forecasts of today and of the last day before. */
  boards(today) {
    const mine = load();
    const table = (title, date, top) => {
      const me = mine[date] || {};
      return el('section', {}, el('h3', {}, title), el('ol', { class: 'board' }, ...top.map((t) => el('li',
        t.name === me.name && t.km === Math.round(me.km) ? { class: 'me' } : {},
        el('span', {}, t.name), el('span', { class: 'num' }, `${t.km.toLocaleString('en-GB')} km`)))));
    };
    const { date, previous } = this.day;
    const out = [];
    if (today.length) out.push(table('Best forecasts today', date, today));
    if (previous) {
      const day = new Date(`${previous.date}T12:00:00Z`).toLocaleDateString('en-GB', { day: 'numeric', month: 'long' });
      out.push(table(`Best on ${day}, low ${previous.storm}`, previous.date, previous.top));
    }
    $('boards').replaceChildren(...out);
  }

  stats() {
    const all = load();
    const days = Object.keys(all).sort();
    if (!days.length) { $('challenge-stats').replaceChildren(); return; }
    let streak = 0;
    const d = new Date(`${this.day.date}T12:00:00Z`);
    if (!all[this.day.date]) d.setUTCDate(d.getUTCDate() - 1);
    while (all[d.toISOString().slice(0, 10)]) { streak += 1; d.setUTCDate(d.getUTCDate() - 1); }
    const mean = days.reduce((s, k) => s + all[k].km, 0) / days.length;
    $('challenge-stats').replaceChildren(...[['Days played', days.length], ['Days in a row', streak],
      ['Average miss', `${Math.round(mean).toLocaleString('en-GB')} km`]].map(([k, v]) => el('div', {}, el('dt', {}, k), el('dd', {}, String(v)))));
  }
}
