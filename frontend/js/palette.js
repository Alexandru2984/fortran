// Colour ramps for the fields. The stops are the same as in src/engine/chart.f90, so the
// printed chart and the screen agree. Also reads the theme colours from the style sheet.

import { tr } from './lang.js';

const RAMPS = {
  temp: { short: tr('Temperature'), name: tr('Air temperature'), unit: '°C', lo: -48, hi: 40, ticks: 4,
    stops: [[-50, 44, 42, 107], [-30, 63, 99, 174], [-15, 127, 176, 214], [0, 228, 238, 240], [10, 243, 230, 184],
      [20, 239, 184, 103], [30, 217, 105, 60], [42, 142, 31, 50]], alpha: () => 0.86 },
  wind: { short: tr('Wind'), name: tr('Wind speed'), unit: 'm/s', lo: 0, hi: 80, ticks: 4,
    stops: [[0, 225, 234, 226], [15, 183, 214, 198], [30, 105, 170, 156], [50, 44, 106, 126], [75, 59, 42, 99]],
    alpha: (x) => Math.min(0.88, 0.1 + x / 22) },
  height: { short: tr('Height'), name: tr('Height of 500 hPa'), unit: 'dam', lo: 480, hi: 600, ticks: 4,
    stops: [[480, 110, 134, 168], [516, 157, 185, 201], [540, 214, 224, 220], [564, 240, 226, 192], [590, 232, 190, 140]],
    alpha: () => 0.8 },
  vort: { short: tr('Vorticity'), name: tr('Relative vorticity'), unit: '10⁻⁵/s', lo: -12, hi: 12, ticks: 4,
    stops: [[-12, 20, 94, 84], [-5, 122, 182, 168], [0, 242, 243, 238], [5, 200, 150, 196], [12, 108, 34, 110]],
    alpha: (x) => Math.min(0.9, 0.15 + Math.abs(x) / 5) },
  water: { short: tr('Moisture'), name: tr('Water in the air'), unit: 'mm', lo: 0, hi: 60, ticks: 4,
    stops: [[0, 240, 236, 214], [15, 158, 204, 188], [35, 58, 132, 150], [60, 28, 62, 104]], alpha: () => 0.86 },
  ash: { short: tr('Ash'), name: tr('Ash and dust'), unit: tr('optical depth'), lo: 0, hi: 8, ticks: 4,
    stops: [[0, 196, 178, 150], [0.5, 164, 138, 112], [3, 104, 80, 66], [10, 46, 34, 34]],
    alpha: (x) => Math.min(0.94, 1.15 * (1 - Math.exp(-1.6 * Math.max(0, x)))) },
  ice: { short: tr('Ice'), name: tr('Ice and snow'), unit: '%', lo: 0, hi: 100, ticks: 4,
    stops: [[0, 252, 253, 254], [100, 252, 253, 254]], alpha: (x) => Math.min(0.95, Math.max(0, x) / 80) },
  synoptic: { short: tr('Rain'), name: tr('Rain and fronts'), unit: 'mm/h', lo: 0, hi: 8, ticks: 4,
    stops: [[0.05, 156, 201, 222], [0.3, 95, 160, 205], [1, 47, 96, 170], [3, 118, 48, 142], [8, 210, 60, 119]],
    alpha: (x) => Math.min(0.92, Math.max(0, (x - 0.03) / 0.35)) },
  diff: { name: tr('Difference between the twins'), unit: 'm', lo: -1, hi: 1, ticks: 4,
    stops: [[-1, 20, 94, 84], [-0.4, 122, 182, 168], [0, 242, 243, 238], [0.4, 200, 150, 196], [1, 108, 34, 110]],
    alpha: (x) => Math.min(0.92, Math.abs(x) * 2.2) },
};

export const FIELD_ORDER = ['synoptic', 'temp', 'wind', 'height', 'vort', 'water', 'ash', 'ice'];
export const field = (key) => RAMPS[key];

export function colour(key, x) {
  const r = RAMPS[key];
  const s = r.stops;
  let k = 0;
  while (k < s.length - 2 && x > s[k + 1][0]) k += 1;
  const t = Math.min(1, Math.max(0, (x - s[k][0]) / (s[k + 1][0] - s[k][0])));
  const mix = (i) => s[k][i] + (s[k + 1][i] - s[k][i]) * t;
  return [mix(1), mix(2), mix(3), r.alpha(x)];
}

/** 512 RGBA8 texels from lo to hi. */
export function rampTexels(key) {
  const r = RAMPS[key];
  const out = new Uint8Array(512 * 4);
  for (let i = 0; i < 512; i += 1) {
    const c = colour(key, r.lo + ((r.hi - r.lo) * i) / 511);
    out.set([c[0], c[1], c[2], c[3] * 255], i * 4);
  }
  return out;
}

/** The colour scale as it looks on the sea. */
export function drawRamp(c, key, theme) {
  const f = RAMPS[key];
  const g = c.getContext('2d');
  const sea = theme.seaRgb;
  for (let x = 0; x < c.width; x += 1) {
    const [r, gr, b, a] = colour(key, f.lo + ((f.hi - f.lo) * x) / (c.width - 1));
    const k = theme.night ? 0.62 : 1;
    g.fillStyle = `rgb(${[r, gr, b].map((v, i) => Math.round(sea[i] + (v * k - sea[i]) * a)).join()})`;
    g.fillRect(x, 0, 1, c.height);
  }
}

/** Map colours from CSS custom properties, as [r, g, b] in 0..255 and as strings. */
export function theme() {
  const css = getComputedStyle(document.documentElement);
  const out = {};
  for (const name of ['paper', 'ink', 'sea', 'land', 'coast', 'contour', 'cold', 'warm', 'accent', 'streak']) {
    const v = css.getPropertyValue(`--${name}`).trim();
    out[name] = v;
    out[`${name}Rgb`] = [1, 3, 5].map((i) => parseInt(v.slice(i, i + 2), 16));
  }
  out.night = css.getPropertyValue('--night').trim() === '1';
  return out;
}
