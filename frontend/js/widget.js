// The page that puts together the HTML for the live map on another site.
import './page.js';
import { tr, base } from './lang.js';
import { FIELD_ORDER, field } from './palette.js';
import { el } from './plots.js';

const $ = (id) => document.getElementById(id);
const title = tr('Live map of a simulated planet, Fortran Weather');

function update() {
  const q = new URLSearchParams();
  const globe = $('shape').value === 'globe';
  if (globe) q.set('view', 'globe');
  if ($('field').value !== 'synoptic') q.set('field', $('field').value);
  if ($('centre').value) {
    const [lat, lon, zoom] = $('centre').value.split(' ');
    q.set('lat', lat);
    q.set('lon', lon);
    if (!globe) q.set('zoom', zoom);
  }
  if ($('colours').value) q.set('theme', $('colours').value);
  const src = `${location.origin}${base}/embed${`${q}` ? `?${q}` : ''}`;
  const [width, height] = $('size').value.split(' ');
  $('code').value = `<iframe src="${src.replaceAll('&', '&amp;')}" width="${width}" height="${height}" title="${title}" loading="lazy" style="border:0;max-width:100%"></iframe>`;
  $('copied').textContent = '';
  $('preview').replaceChildren(el('iframe', { src, width, height, title }));     // a new element leaves no entry in the history
}

$('field').replaceChildren(...FIELD_ORDER.map((k) => el('option', { value: k }, field(k).name)));
$('maker').addEventListener('change', update);
$('copy').addEventListener('click', async () => {
  $('code').select();
  try {
    await navigator.clipboard.writeText($('code').value);
    $('copied').textContent = tr('Copied.');
  } catch { /* the text is selected, so the keyboard can copy it */ }
});
update();
