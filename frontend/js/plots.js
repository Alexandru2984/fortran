// Small SVG charts with a shared look: thin lines, few grid lines, a crosshair with exact
// values and a table for everybody who prefers numbers.

const NS = 'http://www.w3.org/2000/svg';

export function el(tag, attrs = {}, ...kids) {
  const e = document.createElement(tag);
  for (const [k, v] of Object.entries(attrs)) {
    if (k === 'class') e.className = v;
    else if (k.startsWith('on')) e.addEventListener(k.slice(2), v);
    else if (v !== false && v !== null && v !== undefined) e.setAttribute(k, v === true ? '' : v);
  }
  e.append(...kids.filter((k) => k !== null && k !== undefined));
  return e;
}

function svg(tag, attrs = {}, text) {
  const e = document.createElementNS(NS, tag);
  for (const [k, v] of Object.entries(attrs)) e.setAttribute(k, v);
  if (text !== undefined) e.textContent = text;
  return e;
}

export function ticks(lo, hi, n = 4) {
  const raw = (hi - lo) / n || 1;
  const p = 10 ** Math.floor(Math.log10(raw));
  const step = [1, 2, 2.5, 5, 10].map((m) => m * p).find((s) => s >= raw - 1e-12);
  const out = [];
  for (let v = Math.ceil(lo / step - 1e-9) * step; v <= hi + step * 1e-6; v += step) out.push(Math.abs(v) < step * 1e-6 ? 0 : v);
  return out;
}

/** The fewest decimals that write the step between ticks exactly. */
function decimals(t) {
  const step = t.length > 1 ? Math.abs(t[1] - t[0]) : 1;
  return [0, 1, 2].find((d) => Math.abs(step * 10 ** d - Math.round(step * 10 ** d)) < 1e-6 && step * 10 ** d > 0.5) ?? 3;
}

const format = (v, d) => (v === null || v === undefined || Number.isNaN(v) ? '–' : v.toLocaleString('en-GB',
  { minimumFractionDigits: d, maximumFractionDigits: d }));

/**
 * Lines over a shared x axis.
 * log: false, 'y' or 'both' axes. series: [{ name, y, tone: 'main' | 'second' | 'faint' | 'ref', label }]
 */
export function lineChart({ title, unit = '', x, series, height = 120, xName = '', xTicks, xFormat = (v) => String(v),
  digits = 1, log = false, zero = false, min, max, note }) {
  const W = 340;
  const H = height;
  const m = { l: 36, r: 8, t: 8, b: 20 };
  const fx = log ? Math.log10 : (v) => v;
  const all = series.flatMap((s) => s.y).filter((v) => Number.isFinite(v) && (!log || v > 0));
  let lo = min ?? Math.min(...all, zero ? 0 : Infinity);
  let hi = max ?? Math.max(...all, zero ? 0 : -Infinity);
  if (!all.length) { lo = 0; hi = 1; }
  if (hi - lo < 1e-9) { hi += 1; lo -= zero ? 0 : 1; }
  if (!log && min === undefined && max === undefined) {
    const pad = (hi - lo) * 0.08;
    hi += pad;
    if (!(zero && lo >= 0)) lo -= pad;
  }
  const gx = log === 'both' ? Math.log10 : (v) => v;
  const X = (v) => m.l + ((gx(v) - gx(x[0])) / (gx(x[x.length - 1]) - gx(x[0]) || 1)) * (W - m.l - m.r);
  const Y = (v) => H - m.b - ((fx(Math.max(v, log ? lo : -Infinity)) - fx(lo)) / (fx(hi) - fx(lo))) * (H - m.t - m.b);

  const root = svg('svg', { viewBox: `0 0 ${W} ${H}`, class: 'plot', role: 'img', 'aria-label': `${title}${unit ? `, ${unit}` : ''}` });
  const yTicks = log ? [-3, -2, -1, 0, 1, 2, 3].map((p) => 10 ** p).filter((v) => v >= lo && v <= hi) : ticks(lo, hi, H < 110 ? 2 : 3);
  const yDecimals = decimals(yTicks);
  for (const v of yTicks) {
    root.append(svg('line', { x1: m.l, x2: W - m.r, y1: Y(v), y2: Y(v), class: v === 0 ? 'axis' : 'grid' }));
    root.append(svg('text', { x: m.l - 5, y: Y(v) + 3.5, class: 'num', 'text-anchor': 'end' },
      log ? `10${['⁻³', '⁻²', '⁻¹', '⁰', '¹', '²', '³'][Math.round(Math.log10(v)) + 3]}` : format(v, yDecimals).replace('-', '−')));
  }
  for (const v of xTicks || ticks(x[0], x[x.length - 1], 5)) {
    root.append(svg('line', { x1: X(v), x2: X(v), y1: H - m.b, y2: H - m.b + 3, class: 'axis' }));
    root.append(svg('text', { x: Math.min(W - 12, X(v)), y: H - 6, class: 'num', 'text-anchor': 'middle' }, xFormat(v)));
  }
  root.append(svg('line', { x1: m.l, x2: W - m.r, y1: H - m.b, y2: H - m.b, class: 'axis' }));
  for (const s of series) {
    let d = '';
    let pen = false;
    s.y.forEach((v, i) => {
      if (!Number.isFinite(v) || (log && v <= 0)) { pen = false; return; }
      d += `${pen ? 'L' : 'M'}${X(x[i]).toFixed(1)} ${Y(v).toFixed(1)}`;
      pen = true;
    });
    root.append(svg('path', { d, class: `line ${s.tone || 'main'}` }));
  }

  const cross = svg('line', { y1: m.t, y2: H - m.b, class: 'cross', visibility: 'hidden' });
  root.append(cross);
  const tip = el('div', { class: 'tip', hidden: true });
  const named = series.filter((s) => s.name && s.tone !== 'ref');
  const show = (e) => {
    const r = root.getBoundingClientRect();
    const px = ((e.clientX - r.left) / r.width) * W;
    let k = 0;
    x.forEach((v, i) => { if (Math.abs(X(v) - px) < Math.abs(X(x[k]) - px)) k = i; });
    cross.setAttribute('x1', X(x[k]));
    cross.setAttribute('x2', X(x[k]));
    cross.setAttribute('visibility', 'visible');
    const members = series.filter((s) => s.tone === 'faint').map((s) => s.y[k]).filter(Number.isFinite);
    const parts = named.map((s) => `${named.length > 1 ? `${s.name} ` : ''}${log ? s.y[k].toPrecision(2) : format(s.y[k], digits)}`);
    if (members.length > 1) parts.push(`range ${format(Math.min(...members), digits)} to ${format(Math.max(...members), digits)}`);
    tip.textContent = `${xName ? `${xName} ` : ''}${xFormat(x[k])}: ${parts.join(', ')} ${unit}`;
    tip.hidden = false;
  };
  const hide = () => { cross.setAttribute('visibility', 'hidden'); tip.hidden = true; };
  root.addEventListener('pointermove', show);
  root.addEventListener('pointerdown', show);
  root.addEventListener('pointerleave', hide);

  const legend = named.length > 1
    ? el('div', { class: 'legend' }, ...named.map((s) => el('span', {}, el('i', { class: `key ${s.tone || 'main'}` }), s.name)))
    : null;
  return el('figure', { class: 'chart' },
    el('figcaption', {}, el('b', {}, title), unit ? el('span', {}, ` ${unit}`) : null, tip), legend, root,
    note ? el('p', { class: 'small' }, note) : null,
    named.length ? numbers(x, named, xName, xFormat, digits, log) : null);
}

function numbers(x, series, xName, xFormat, digits, log) {
  const d = el('details', { class: 'numbers' }, el('summary', {}, 'Numbers'));
  d.addEventListener('toggle', () => {
    if (!d.open || d.querySelector('table')) return;
    const step = Math.max(1, Math.ceil(x.length / 40));
    const rows = x.map((v, i) => [v, i]).filter(([, i]) => i % step === 0).map(([v, i]) => el('tr', {},
      el('th', { scope: 'row' }, xFormat(v)), ...series.map((s) => el('td', {}, log ? s.y[i].toPrecision(3) : format(s.y[i], digits)))));
    d.append(el('div', { class: 'scroll' }, el('table', {},
      el('thead', {}, el('tr', {}, el('th', { scope: 'col' }, xName || ''), ...series.map((s) => el('th', { scope: 'col' }, s.name)))),
      el('tbody', {}, ...rows))));
  });
  return d;
}

/** Horizontal bars with the value written at the end. */
export function bars({ title, unit = '', rows, max, digits = 0, mark }) {
  const top = max ?? Math.max(...rows.map((r) => Math.abs(r.value)), 1e-9);
  return el('figure', { class: 'chart' }, el('figcaption', {}, el('b', {}, title), unit ? el('span', {}, ` ${unit}`) : null),
    el('div', { class: 'bars' }, ...rows.map((r, i) => {
      const bar = el('i', { class: i === mark ? 'bar on' : 'bar' });
      bar.style.width = `${Math.max(0.5, (100 * Math.abs(r.value)) / top)}%`;
      return el('div', { class: 'row', title: `${r.name}: ${format(r.value, digits)} ${unit}` }, el('span', {}, r.name),
        el('span', { class: 'track' }, bar), el('span', { class: 'num' }, format(r.value, digits)));
    })));
}
