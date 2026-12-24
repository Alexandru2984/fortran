// Charts of the general circulation, shared by the Analysis panel and "How it works".
import { tr, northSouth } from './lang.js';
import { lineChart } from './plots.js';

const latitude = (v) => (Math.abs(v) < 0.05 ? '0°' : `${Math.round(Math.abs(v))}°${northSouth(v)}`);

/** Averages around the globe: west wind, temperature and, where it rains, rain. */
export function zonalCharts(a) {
  const order = [...a.zonal.lat.keys()].reverse();
  const row = (key) => order.map((i) => a.zonal[key][i]);
  const f = { x: row('lat'), xName: tr('Latitude'), xTicks: [-60, -30, 0, 30, 60], xFormat: latitude, height: 110 };
  const out = [
    lineChart({ ...f, title: tr('West wind by latitude'), unit: 'm/s', series: [{ name: tr('west wind'), y: row('wind') }] }),
    lineChart({ ...f, title: tr('Temperature by latitude'), unit: '°C', series: [{ name: tr('temperature'), y: row('temp') }] })];
  if (a.zonal.rain.some((v) => v > 0.01)) {
    out.push(lineChart({ ...f, title: tr('Rain by latitude'), unit: tr('mm/day'), zero: true, series: [{ name: tr('rain'), y: row('rain') }] }));
  }
  return out;
}

export function spectrumChart(a) {
  const rot = a.spectrum.rotational.slice(0, 40);
  const n = rot.map((_, i) => i + 1);
  const ref = n.map((k) => (k >= 8 && k <= 34 ? rot[7] * 1.8 * (k / 8) ** -3 : NaN));
  return lineChart({ title: tr('Kinetic energy by scale'), unit: 'm²/s²', x: n, log: 'both', height: 170, min: 1e-3, max: 300,
    xTicks: [1, 2, 5, 10, 20, 40], xName: tr('Wavenumber'),
    series: [{ name: tr('spinning flow'), y: rot }, { name: tr('spreading flow'), y: a.spectrum.divergent.slice(0, 40), tone: 'second' }, { y: ref, tone: 'ref' }],
    note: tr('Large weather systems on the left, small ones on the right. The dotted line falls with the third power of the wavenumber, as in the real atmosphere at these scales.') });
}
