// Live figures for "How it works": the public planet at the moment the page was opened.
import './page.js';
import { tr } from './lang.js';
import { getJson } from './net.js';
import { spectrumChart, zonalCharts } from './climate.js';

const box = document.getElementById('live');
try {
  const a = await getJson('analysis', {}, { shared: true });
  box.replaceChildren(...zonalCharts(a), spectrumChart(a));
} catch {
  box.querySelector('p').textContent = tr('The planet cannot be reached right now, so the charts are missing.');
}
