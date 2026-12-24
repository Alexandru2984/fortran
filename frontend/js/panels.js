// The side panel: planet, place, analysis, bulletin. The games have their own files.

import { tr, num, list, compass, northSouth, eastWest, base, spoken, lang, locale } from './lang.js';
import { el, lineChart, bars } from './plots.js';
import { zonalCharts, spectrumChart } from './climate.js';
import { wrap } from './view.js';

const $ = (id) => document.getElementById(id);
const deg = (lat, lon) => `${num(Math.abs(lat), 1)}° ${northSouth(lat)}, ${num(Math.abs(lon), 1)}° ${eastWest(lon)}`;
export const hours = (h) => {
  const m = Math.round(h * 60);
  return `${Math.floor(m / 60)} h ${String(m % 60).padStart(2, '0')} min`;
};

function km(a, b) {
  const r = Math.PI / 180;
  const s = Math.sin(((b.lat - a.lat) * r) / 2) ** 2
    + Math.cos(a.lat * r) * Math.cos(b.lat * r) * Math.sin(((b.lon - a.lon) * r) / 2) ** 2;
  return 12742 * Math.asin(Math.min(1, Math.sqrt(s)));
}

/** Model hours as "day 12" at midnight and "06:00" otherwise. */
const when = (h) => (Math.round(h) % 24 === 0 ? tr('day {0}', Math.round(h) / 24) : `${String(Math.floor(h % 24)).padStart(2, '0')}:00`);
function timeTicks(a, b) {
  const step = [1, 3, 6, 12, 24, 48, 96].find((s) => (b - a) / s <= 5.5) || 240;
  const out = [];
  for (let t = Math.ceil(a / step) * step; t <= b; t += step) out.push(t);
  return out;
}

/** What there is to see on each kind of planet. */
export const CLIMATE = {
  earth: { warmth: true, water: true }, water: { warmth: true, water: true }, mars: { warmth: true, water: false }, gas: { warmth: false, water: false },
};

const DIALS = {
  rotation: { step: 0.05, show: (v) => `${num(v, 2)} ×` },
  sun: { step: 0.01, show: (v) => `${Math.round(v * 100)}%` },
  co2: { show: (v) => `${num(v)} ppm`, from: (x) => Math.round(100 * 100 ** x), to: (v) => Math.log(v / 100) / Math.log(100) },
  decl: { step: 1, show: (v) => (v === 0 ? tr('equinox') : tr('sun over {0}° {1}', num(Math.abs(v)), northSouth(v))) },
  storminess: { step: 0.05, show: (v) => `${num(v, 2)} ×` },
};

export class Panels {
  constructor(app, tools) {
    this.app = app;
    Object.assign(this, tools);
    this.stamp = 0;
    this.log = [];
    this.tabs = [...document.querySelectorAll('[role=tab]')];
    this.tabs.forEach((t, i) => {
      t.addEventListener('click', () => this.open(t.dataset.tab));
      t.addEventListener('keydown', (e) => {
        const d = { ArrowRight: 1, ArrowLeft: -1 }[e.key];
        if (!d) return;
        const n = this.tabs[(i + d + this.tabs.length) % this.tabs.length];
        n.focus();
        this.open(n.dataset.tab);
      });
    });
    for (const [k, d] of Object.entries(DIALS)) {
      const input = $(`dial-${k}`);
      input.addEventListener('input', () => { $(`out-${k}`).textContent = d.show(d.from ? d.from(Number(input.value)) : Number(input.value)); });
      input.addEventListener('change', () => this.turn(k, d.from ? d.from(Number(input.value)) : Number(input.value)).catch(this.failure));
    }
    $('save-chart').addEventListener('click', (e) => this.busy(e.currentTarget, () => this.chart()));
    $('make-film').addEventListener('click', (e) => this.busy(e.currentTarget, () => this.film()));
    $('share-planet').addEventListener('click', (e) => this.busy(e.currentTarget, () => this.share()));
    $('forecast-go').addEventListener('click', (e) => this.busy(e.currentTarget, () => this.forecast()));
    $('read-aloud').addEventListener('click', () => this.speak());
    $('twin-off').addEventListener('click', () => this.twinOff().catch(this.failure));
    $('twin-view').addEventListener('click', () => {
      app.difference = !app.difference;
      this.refreshFrame();
    });
  }

  ready() {
    $('scenarios').replaceChildren(...this.app.catalogue.scenarios.map((s) => el('li', {}, el('button', {
      type: 'button', value: s.key, onclick: (e) => this.busy(e.currentTarget, () => this.begin(s.key)) },
    el('b', {}, s.title), el('span', {}, s.blurb)))));
    const options = () => this.app.catalogue.cities.map((c, i) => el('option', { value: i }, c.name));
    $('flight-from').replaceChildren(...options());
    $('flight-to').replaceChildren(...options());
    const find = (icao) => Math.max(0, this.app.catalogue.cities.findIndex((c) => c.icao === icao));
    $('flight-from').value = find('EGLL');
    $('flight-to').value = find('KJFK');
    $('flight-go').addEventListener('click', (e) => this.busy(e.currentTarget, () => this.flight()));
  }

  open(name) {
    const was = this.app.tab;
    this.app.tab = name;
    for (const t of this.tabs) {
      const on = t.dataset.tab === name;
      t.setAttribute('aria-selected', String(on));
      t.tabIndex = on ? 0 : -1;
      $(`panel-${t.dataset.tab}`).hidden = !on;
    }
    if (was === 'challenge' && name !== 'challenge' && this.app.mode === 'challenge') this.onLeaveChallenge?.();
    if (name === 'challenge') this.onPlay();
    if (name === 'place') this.place(false);
    if (name === 'analysis') this.analysis();
    if (name === 'bulletin') this.bulletin();
  }

  /** One of the three pages of the Play tab: menu, daily, mission. */
  game(name) {
    for (const k of ['menu', 'daily', 'mission']) $(`game-${k}`).hidden = k !== name;
  }

  onPlay() {
    if (this.app.mode === 'challenge') this.game('daily');
    else if (this.app.mode === 'own' && this.app.recipe?.mission) this.game('mission');
    else this.missions.menu().catch(this.failure);
  }

  async busy(button, job) {
    if (button.getAttribute('aria-busy') === 'true') return;
    button.setAttribute('aria-busy', 'true');
    try { await job(); } catch (e) { this.failure(e); } finally { button.removeAttribute('aria-busy'); }
  }

  onMode() {
    this.log = [];
    this.stamp = 0;
    $('twin').hidden = true;
    $('film').replaceChildren();
    $('shared').replaceChildren();
    $('plume').replaceChildren();
    $('flight-out').replaceChildren();
    const live = this.app.mode === 'live';
    $('planet-title').textContent = live ? tr('The public planet') : tr('Your planet');
    $('planet-text').textContent = live
      ? tr('Everybody sees this one. It has been running on the server since the last reset, one model hour every two seconds. Touch any tool or dial and you get a private copy.')
      : tr('Only you can see and change this planet. It is deleted after 40 minutes without a visit.');
    if (this.app.tab === 'bulletin') this.bulletin();
    if (this.app.tab === 'challenge') this.onPlay();
  }

  onFrame({ meta }) {
    const { app } = this;
    const s = meta.stats;
    const cell = (k, v) => { $(k).textContent = v; };
    const has = CLIMATE[meta.surface];
    $('s-temp').parentNode.hidden = !has.warmth;
    for (const k of ['s-rain', 's-ice']) $(k).parentNode.hidden = !has.water;
    for (const k of ['sun', 'co2', 'decl']) for (const e of [$(`dial-${k}`), $(`out-${k}`), document.querySelector(`[for=dial-${k}]`)]) e.hidden = !has.warmth;
    cell('s-temp', `${num(s.temp, 1)} °C`);
    cell('s-wind', `${num(s.wind)} m/s`);
    cell('s-rain', `${num(s.rain, 1)} ${tr('mm/day')}`);
    cell('s-ice', `${num(s.ice)}%`);
    const fixed = Boolean(this.missions.rules());
    $('dials-fixed').hidden = !fixed;
    for (const k of Object.keys(DIALS)) $(`dial-${k}`).disabled = fixed;
    if (document.activeElement?.type !== 'range') {
      for (const [k, d] of Object.entries(DIALS)) {
        $(`dial-${k}`).value = d.to ? d.to(meta.dials[k]) : meta.dials[k];
        $(`out-${k}`).textContent = d.show(meta.dials[k]);
      }
    }
    for (const b of $('scenarios').querySelectorAll('button')) {
      b.setAttribute('aria-current', String(app.mode === 'own' && b.value === meta.scenario));
    }
    if (meta.twin_rms !== undefined) {
      if (app.twinLog.at(-1)?.[0] !== meta.hours) app.twinLog.push([meta.hours, Math.max(0.01, meta.twin_rms)]);
      this.twin(meta.twin_rms);
    } else $('twin').hidden = true;
    const now = performance.now();
    if (app.tab === 'place' && app.pin && now - this.stamp > 2500) this.place(false);
    if (app.tab === 'analysis' && now - this.stamp > 15000) this.analysis();
  }

  // ---------------------------------------------------------------- planet

  async turn(key, value) {
    await this.own();
    await this.enqueue(() => this.net.postJson('world/dials', { [key]: value }));
  }

  twin(rms) {
    const { twinLog } = this.app;
    $('twin').hidden = false;
    $('twin-now').textContent = rms < 10 ? `${num(rms, 1)} m` : `${num(rms)} m`;
    $('twin-view').textContent = this.app.difference ? tr('Show the weather') : tr('Show the difference');
    if (twinLog.length < 3 || (twinLog.length % 3 && $('twin-plot').childElementCount)) return;
    $('twin-plot').replaceChildren(lineChart({
      title: tr('How far the twins have drifted apart'), unit: 'm', x: twinLog.map((p) => p[0] / 24),
      series: [{ name: tr('difference'), y: twinLog.map((p) => p[1]) }], log: 'y', min: 0.1, max: 1000, xName: tr('Day'), xFormat: (v) => num(v, v % 1 ? 1 : 0),
      note: tr('Root mean square difference in height. On this scale a steady climb is chaos: the gap doubles every few days until the two planets have nothing in common. A fall means the planet forgets.') }));
  }

  async twinOff() {
    await this.enqueue(() => this.net.postJson('world/butterfly', { off: 1 }));
    this.app.difference = false;
    this.app.twinLog = [];
    this.refreshFrame();
  }

  save(blob, name) {
    const file = new File([blob], name, { type: blob.type });
    if (matchMedia('(pointer: coarse)').matches && navigator.canShare?.({ files: [file] })) {
      return navigator.share({ files: [file], title: 'Fortran Weather' }).catch(() => {});
    }
    const a = el('a', { href: URL.createObjectURL(blob), download: name });
    a.click();
    setTimeout(() => URL.revokeObjectURL(a.href), 10000);
    return null;
  }

  async chart() {
    const shared = this.app.mode === 'live';
    const job = () => this.net.getBlob('chart.png', { field: this.app.field, ...spoken }, { shared });
    this.save(await (shared ? job() : this.enqueue(job)), 'fortran-weather.png');
  }

  async film() {
    const shared = this.app.mode === 'live';
    const job = () => this.net.postBlob('film.gif', { field: this.app.field, ...spoken }, { shared });
    const blob = await (shared ? job() : this.enqueue(job));
    const src = URL.createObjectURL(blob);
    $('film').replaceChildren(el('img', { src, alt: tr('The next three days as an animated chart'), width: 600, height: 290 }),
      el('button', { type: 'button', onclick: () => this.save(blob, 'fortran-weather.gif') }, tr('Save the film')));
  }

  /** Store the planet as it is now and hand out the address of that moment. */
  async share() {
    const shared = this.app.mode === 'live';
    const job = () => this.net.postJson('share', {}, { shared });
    const { path } = await (shared ? job() : this.enqueue(job));
    const url = location.origin + base + path;
    const box = el('input', { type: 'text', readonly: '', value: url, 'aria-label': tr('Link to this moment'), onfocus: (e) => e.target.select() });
    const copy = async () => {
      try {
        await navigator.clipboard.writeText(url);
        this.notice(tr('Link copied.'));
      } catch { box.focus(); }
    };
    const phone = navigator.share && matchMedia('(pointer: coarse)').matches;
    $('shared').replaceChildren(
      el('p', { class: 'link' }, box, el('button', { type: 'button', onclick: phone ? () => navigator.share({ url }).catch(() => {}) : copy }, phone ? tr('Send') : tr('Copy'))),
      el('p', { class: 'small' }, tr('Whoever opens it gets a copy of the planet as it was just now. The link is kept for at least a week after the last visit.')));
  }

  // ---------------------------------------------------------------- place

  /** Show the pinned place; `fresh` when the user has just picked it. */
  async place(fresh) {
    const { app, net } = this;
    if (!app.pin || app.mode === 'challenge') return;
    this.stamp = performance.now();
    const { lat, lon } = app.pin;
    const at = { lat: lat.toFixed(2), lon: wrap(lon).toFixed(2) };
    try {
      if (fresh) {
        this.log = [];
        app.strands = null;
        $('plume').replaceChildren();
        if (app.tab !== 'place') this.open('place');
      }
      const { mode } = app;
      let r;
      if (mode === 'own') r = await this.enqueue(() => (fresh || this.pinned !== `${at.lat} ${at.lon}` ? net.postJson('world/pin', at) : net.getJson('point')));
      else r = await net.getJson('point', at, { shared: true });
      if (app.mode !== mode) return;
      this.pinned = mode === 'own' ? `${at.lat} ${at.lon}` : '';
      if (!r.history) {
        const t = app.frame.meta.hours;
        if (this.log.at(-1)?.t !== t) this.log.push({ t, ...r });
        if (this.log.length > 240) this.log.shift();
      }
      this.report(r);
    } catch (e) { this.failure(e); }
  }

  report(r) {
    const near = this.app.frame.meta.surface === 'earth'
      ? this.app.catalogue.cities.map((c) => [km(c, r), c]).sort((a, b) => a[0] - b[0])[0] : null;
    $('place-empty').hidden = true;
    $('place-body').hidden = false;
    $('place-title').textContent = near && near[0] < 600 ? (near[0] < 120 ? near[1].name : tr('{0} km from {1}', num(near[0]), near[1].name)) : deg(r.lat, r.lon);
    $('place-where').textContent = `${near && near[0] < 600 ? `${deg(r.lat, r.lon)}. ` : ''}${this.ground(r)}`;
    const has = CLIMATE[this.app.frame.meta.surface];
    const rows = [[tr('Wind aloft'), `${compass(r.from)} ${num(r.wind, 1)} m/s`], [has.water ? tr('500 hPa height') : tr('Height of the layer'), `${num(r.height)} m`]];
    if (has.warmth) rows.unshift([tr('Air'), `${num(r.air, 1)} °C`], [has.water ? tr('Ground or sea') : tr('Ground'), `${num(r.surface, 1)} °C`]);
    if (has.water) rows.push([tr('Dew point'), `${num(r.dew, 1)} °C`], [tr('Humidity'), `${num(r.humidity)}%`], [tr('Rain'), `${num(r.rain, 2)} mm/h`], [tr('Cloud'), `${num(r.cloud)}%`]);
    if (r.ash > 0.05) rows.push([tr('Ash, optical depth'), num(r.ash, 1)]);
    $('place-now').replaceChildren(...rows.map(([k, v]) => el('div', {}, el('dt', {}, k), el('dd', {}, v))));

    let x;
    let h;
    if (r.history) {
      const n = r.history.air.length;
      const end = this.app.frame.meta.hours;
      x = r.history.air.map((_, i) => end - (n - 1 - i) * r.history.step_hours);
      h = r.history;
    } else {
      x = this.log.map((p) => p.t);
      h = Object.fromEntries(['height', 'air', 'wind', 'rain'].map((k) => [k, this.log.map((p) => p[k])]));
    }
    if (x.length < 3) {
      $('barograph').replaceChildren(el('p', { class: 'small' }, tr('The recorder has just started. Traces appear after a few hours of model time.')));
      return;
    }
    const f = { x, xTicks: timeTicks(x[0], x.at(-1)), xFormat: when, height: 96 };
    $('barograph').replaceChildren(
      lineChart({ ...f, title: has.water ? tr('500 hPa height') : tr('Height of the layer'), unit: 'm', digits: 0, series: [{ name: tr('height'), y: h.height }] }),
      has.warmth ? lineChart({ ...f, title: tr('Air temperature'), unit: '°C', series: [{ name: tr('air'), y: h.air }] })
        : lineChart({ ...f, title: tr('Wind'), unit: 'm/s', zero: true, series: [{ name: tr('wind'), y: h.wind }] }),
      has.water ? lineChart({ ...f, title: tr('Rain'), unit: 'mm/h', digits: 2, zero: true, series: [{ name: tr('rain'), y: h.rain }] }) : '');
  }

  ground(r) {
    const { surface } = this.app.frame.meta;
    if (surface === 'gas') return tr('Cloud tops. There is no ground below.');
    if (surface === 'mars') {
      const m = num(Math.abs(r.elevation));
      return r.elevation < 0 ? tr('{0} m below the reference level.', m) : tr('{0} m above the reference level.', m);
    }
    return r.land > 0.5 ? tr('Land, {0} m above the sea.', num(Math.max(0, r.elevation))) : r.ice > 50 ? tr('Frozen sea.') : tr('Open water.');
  }

  async forecast() {
    const { app } = this;
    const { lat, lon } = app.pin;
    const p = { lat: lat.toFixed(2), lon: wrap(lon).toFixed(2), days: 5, members: 6 };
    const shared = app.mode === 'live';
    const job = () => this.net.postFrame('forecast', p, { shared });
    const { meta } = await (shared ? job() : this.enqueue(job));
    app.strands = meta.strands;
    this.redraw();
    const x = meta.growth.map((_, i) => i / 4);
    const plot = (title, unit, key, digits, o = {}) => lineChart({ title, unit, x, digits, height: 110, xName: tr('Day'), xFormat: (v) => `+${num(v, v % 1 ? 2 : 0)}`,
      series: [...meta.plume[key].slice(1).map((y) => ({ y, tone: 'faint' })), { name: tr('main run'), y: meta.plume[key][0] }], ...o });
    const has = CLIMATE[app.frame.meta.surface];
    const [measure, unit] = has.warmth ? ['air', '°C'] : ['wind', 'm/s'];
    const last = meta.plume[measure].map((m) => m.at(-1));
    const gap = Math.max(...last) - Math.min(...last);
    const rainy = meta.plume.rain.filter((m) => m.some((v) => v > 0.2)).length;
    $('plume').replaceChildren(
      el('p', {}, tr('Six runs, each started from slightly different weather. After five days they disagree by {0} here.', `${num(gap, 1)} ${unit}`),
        ' ', !has.water ? '' : rainy === 0 ? tr('None of them brings rain.') : rainy === meta.members ? tr('All of them bring rain.')
          : rainy === 1 ? tr('One of the {0} brings rain.', meta.members) : tr('{0} of {1} bring rain.', rainy, meta.members)),
      has.warmth ? plot(tr('Air temperature'), '°C', 'air', 1) : '', plot(tr('Wind aloft'), 'm/s', 'wind', 1, { zero: true }), has.water ? plot(tr('Rain'), 'mm/h', 'rain', 2, { zero: true }) : '',
      lineChart({ title: tr('Disagreement over the whole planet'), unit: 'm', x, digits: 0, zero: true, height: 96, xName: tr('Day'),
        xFormat: (v) => `+${num(v, v % 1 ? 2 : 0)}`, series: [{ name: tr('spread'), y: meta.growth }] }),
      el('p', { class: 'small' }, tr('The magenta lines on the map are the {0} dam contour of every run on day 5. Where they fan out, the forecast is a guess.', num(meta.level / 10))),
      el('button', { type: 'button', onclick: () => { app.strands = null; this.redraw(); $('plume').replaceChildren(); } }, tr('Clear')));
  }

  // ---------------------------------------------------------------- analysis

  async analysis() {
    const { app } = this;
    if (app.mode === 'challenge') return;
    this.stamp = performance.now();
    const { mode } = app;
    try {
      const shared = mode === 'live';
      const job = () => this.net.getJson('analysis', {}, { shared });
      const a = await (shared ? job() : this.enqueue(job));
      if (app.mode !== mode) return;
      const out = [];
      $('flight-box').hidden = !a.cities;
      if (a.energy) {
        out.push(bars({ title: tr('Energy budget'), unit: 'W/m²', rows: [
          { name: tr('Sunlight in'), value: a.energy.incoming }, { name: tr('Reflected'), value: a.energy.reflected },
          { name: tr('Heat radiated'), value: a.energy.outgoing }] }),
        el('p', { class: 'small' }, (a.energy.imbalance >= 0 ? tr('The planet is gaining {0} W/m².', num(a.energy.imbalance, 1))
          : tr('The planet is losing {0} W/m².', num(-a.energy.imbalance, 1))), ' ', tr('Outside the equinoxes most of that goes into or out of the ocean.')));
      }
      out.push(...zonalCharts(a), spectrumChart(a));
      if (a.cities) {
        const name = (c) => app.catalogue.cities.find((k) => k.icao === c.icao).name;
        out.push(el('figure', { class: 'chart' }, el('figcaption', {}, el('b', {}, tr('Cities'))), el('div', { class: 'scroll' },
          el('table', { class: 'cities' }, el('thead', {}, el('tr', {}, ...['', tr('Air'), tr('Wind'), tr('Rain')].map((h) => el('th', { scope: 'col' }, h)))),
            el('tbody', {}, ...a.cities.map((c) => el('tr', {}, el('th', { scope: 'row' }, el('button', { type: 'button', onclick: () => {
              app.pin = { lat: c.lat, lon: c.lon };
              this.view.reveal(c.lat, c.lon);
              this.redraw();
              this.place(true);
            } }, name(c))), el('td', {}, `${num(c.air)} °C`), el('td', {}, `${compass(c.from)} ${num(c.wind)}`),
            el('td', {}, num(c.rain, 1)))))))));
      }
      const open = $('analysis-out').querySelector('details[open]') || document.activeElement?.closest?.('#analysis-out svg');
      if (!open) $('analysis-out').replaceChildren(...out);
    } catch (e) { this.failure(e); }
  }

  async flight() {
    const { app } = this;
    const a = app.catalogue.cities[$('flight-from').value];
    const b = app.catalogue.cities[$('flight-to').value];
    if (a === b) { this.notice(tr('Pick two different cities.')); return; }
    const shared = app.mode === 'live';
    const job = () => this.net.getJson('flight', { lat1: a.lat, lon1: a.lon, lat2: b.lat, lon2: b.lon }, { shared });
    const f = await (shared ? job() : this.enqueue(job));
    app.routes = [{ pts: f.direct, dash: true }, { pts: f.best }];
    this.view.reveal((a.lat + b.lat) / 2, f.best[2 * Math.floor(f.best.length / 4) + 1]);
    this.redraw();
    const saved = Math.round((f.direct_hours - f.best_hours) * 60);
    const wind = Math.round((f.direct_hours - f.still_air_hours) * 60);
    $('flight-out').replaceChildren(el('dl', { class: 'pairs' }, ...[
      [tr('Shortest route'), `${num(f.distance_km)} km, ${hours(f.direct_hours)}`], [tr('Best route'), `${num(f.best_km)} km, ${hours(f.best_hours)}`],
      [tr('Without wind'), hours(f.still_air_hours)]].map(([k, v]) => el('div', {}, el('dt', {}, k), el('dd', {}, v)))),
    el('p', {}, wind >= 0 ? tr('The wind costs {0} min on the shortest route.', wind) : tr('The wind saves {0} min on the shortest route.', -wind), ' ',
      saved > 0 ? tr('Going around saves {0} min.', saved) : tr('There is nothing to gain by going around.')));
  }

  // ---------------------------------------------------------------- bulletin

  async bulletin() {
    const { app } = this;
    if (app.mode === 'challenge') return;
    try {
      const shared = app.mode === 'live';
      const job = () => this.net.getJson('bulletin', spoken, { shared });
      const b = await (shared ? job() : this.enqueue(job));
      const warn = b.warnings.map((w) => w.area);
      const warning = warn.length ? tr('There are warnings of gales in {0}.', list(warn)) : tr('There are no gale warnings.');
      this.words = [b.issued, warning, tr('The general synopsis. {0}', b.synopsis), ...b.areas.map((a) => `${a.name}. ${a.text}`)];
      $('bulletin-out').replaceChildren(el('p', { class: 'issued' }, `${b.issued}.`), el('p', { class: warn.length ? 'gale' : '' }, warning),
        el('h3', {}, tr('General synopsis')), el('p', {}, b.synopsis), b.areas.length ? el('h3', {}, tr('Area forecasts for the next 24 hours')) : '',
        el('dl', { class: 'areas' }, ...b.areas.map((a) => el('div', {}, el('dt', {}, el('button', { type: 'button', onclick: () => {
          app.pin = { lat: a.lat, lon: a.lon };
          this.view.reveal(a.lat, a.lon);
          this.redraw();
        } }, a.name)), el('dd', {}, a.text)))));
      $('read-aloud').hidden = !('speechSynthesis' in window);
    } catch (e) { this.failure(e); }
  }

  speak() {
    const s = window.speechSynthesis;
    const button = $('read-aloud');
    const done = () => { button.textContent = tr('Read aloud'); button.setAttribute('aria-pressed', 'false'); };
    if (s.speaking) { s.cancel(); done(); return; }
    if (!this.words) return;
    const voices = s.getVoices();
    const voice = voices.find((v) => v.lang.replace('_', '-') === locale) || voices.find((v) => v.lang.startsWith(lang)) || null;
    if (voices.length && !voice) { this.notice(tr('This device has no voice for English.')); return; }
    this.words.forEach((t, i) => {
      const u = new SpeechSynthesisUtterance(t);
      u.lang = locale;
      u.voice = voice;
      u.rate = 0.92;
      if (i === this.words.length - 1) u.onend = done;
      s.speak(u);
    });
    button.textContent = tr('Stop reading');
    button.setAttribute('aria-pressed', 'true');
  }
}
