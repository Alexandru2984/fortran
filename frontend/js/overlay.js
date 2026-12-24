// Everything drawn on top of the shaded map with a 2D canvas: wind streaks on one layer;
// pressure centres, fronts, storm tracks, markers and the chart border on another.

import { tr, northSouth, eastWest } from './lang.js';
import { sample } from './scene.js';
import { wrap } from './view.js';

const RAD = Math.PI / 180;
const still = matchMedia('(prefers-reduced-motion: reduce)');

function fit(canvas, view, dpr) {
  const w = Math.round(view.w * dpr);
  const h = Math.round(view.h * dpr);
  if (canvas.width !== w || canvas.height !== h) {
    canvas.width = w;
    canvas.height = h;
    return true;
  }
  return false;
}

/** Delta-encoded hundredths of a degree to plain lat, lon lists. */
export function unpackCoast(coast) {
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

export class Streaks {
  constructor(canvas) {
    this.canvas = canvas;
    this.g = canvas.getContext('2d');
    this.parts = [];
    this.version = -1;
    this.enabled = true;
    this.gain = 1;                         // more than 1 for small maps, where the same wind crosses fewer pixels
  }

  spawn(p, view) {
    for (let k = 0; k < 8; k += 1) {
      const place = view.unproject(Math.random() * view.w, Math.random() * view.h);
      if (place && Math.abs(place[0]) < 88) {
        [p.lat, p.lon] = place;
        p.age = Math.floor(Math.random() * 70);
        return;
      }
    }
    p.age = 0;
  }

  /** `turning`: the view moves slowly on its own, so what is already drawn may fade out in its place. */
  draw(view, wind, theme, dpr, turning = false) {
    const { g } = this;
    const px = Math.min(dpr, 1.5);
    const reset = fit(this.canvas, view, px) || (view.version !== this.version && !turning);
    this.version = view.version;
    g.setTransform(px, 0, 0, px, 0, 0);
    if (reset || !this.enabled || !wind) g.clearRect(0, 0, view.w, view.h);
    if (!this.enabled || !wind) return;
    const count = Math.round(Math.min(2600, (view.w * view.h) / 260));
    while (this.parts.length < count) this.parts.push({ age: 0, lat: 0, lon: 0 });
    this.parts.length = count;
    if (still.matches) {
      if (reset || wind !== this.wind) this.freeze(view, wind, theme);
      this.wind = wind;
      return;
    }
    g.globalCompositeOperation = 'destination-in';
    g.fillStyle = 'rgba(0,0,0,0.93)';
    g.fillRect(0, 0, view.w, view.h);
    g.globalCompositeOperation = 'source-over';
    this.step(view, wind, theme, this.gain);
  }

  /** One integration step for every particle; long streaks when nothing may move. */
  step(view, wind, theme, gain) {
    const { g } = this;
    const k = (0.0062 * gain) / view.zoom ** 0.6;
    const bins = [[], [], []];
    for (const p of this.parts) {
      p.age -= 1;
      if (p.age <= 0) {
        this.spawn(p, view);
        continue;
      }
      const u = sample(wind.u, p.lat, p.lon);
      const v = sample(wind.v, p.lat, p.lon);
      const a = view.project(p.lat, p.lon);
      p.lat += v * k;
      p.lon += (u * k) / Math.max(0.12, Math.cos(p.lat * RAD));
      if (Math.abs(p.lat) > 88.5) {
        p.age = 0;
        continue;
      }
      const b = view.project(p.lat, p.lon);
      if (!a[2] || !b[2] || Math.abs(a[0] - b[0]) > 60) continue;
      if (b[0] < -5 || b[1] < -5 || b[0] > view.w + 5 || b[1] > view.h + 5) {
        p.age = Math.min(p.age, 3);
        continue;
      }
      const speed = Math.hypot(u, v);
      bins[speed < 12 ? 0 : speed < 28 ? 1 : 2].push(a[0], a[1], b[0], b[1]);
    }
    g.strokeStyle = theme.streak;
    [[0.35, 0.8], [0.6, 1.05], [0.85, 1.4]].forEach(([alpha, width], i) => {
      g.globalAlpha = alpha;
      g.lineWidth = width;
      g.beginPath();
      const s = bins[i];
      for (let n = 0; n < s.length; n += 4) {
        g.moveTo(s[n], s[n + 1]);
        g.lineTo(s[n + 2], s[n + 3]);
      }
      g.stroke();
    });
    g.globalAlpha = 1;
  }

  freeze(view, wind, theme) {
    this.g.clearRect(0, 0, view.w, view.h);
    this.parts.length = Math.round(this.parts.length / 6);
    for (const p of this.parts) {
      this.spawn(p, view);
      p.age = 99;
    }
    for (let k = 0; k < 26; k += 1) this.step(view, wind, theme, this.gain);
  }
}

export class Annotations {
  constructor(canvas) {
    this.canvas = canvas;
    this.g = canvas.getContext('2d');
  }

  /**
   * s: { frame, step (none: no numbers on the contours), cities, pin, brush, hover, routes, strands, tracks, marks, labels }
   */
  draw(view, s, theme, dpr) {
    const { g } = this;
    fit(this.canvas, view, dpr);
    g.setTransform(dpr, 0, 0, dpr, 0, 0);
    g.clearRect(0, 0, view.w, view.h);
    g.lineJoin = 'round';
    g.lineCap = 'round';
    this.view = view;
    this.theme = theme;
    if (s.coast) this.coast(s.coast);
    if (s.frame) {
      const { meta } = s.frame;
      if (s.step) this.heights(s.frame, s.step);
      if (s.strands) this.spaghetti(s.strands);              // needs the room of fronts and tracks
      else {
        for (const f of meta.fronts) this.front(f);
        this.named = [];
        for (const st of [...meta.storms].sort((a, b) => b.wind - a.wind)) if (st.name !== s.mute) this.storm(st);
      }
      for (const c of meta.centres) this.centre(c);
      for (const b of meta.balloons) this.balloon(b);
    }
    for (const r of s.routes || []) this.path(r.pts, r.dash ? theme.ink : theme.accent, r.dash ? 1.4 : 2.6, r.dash);
    for (const t of s.tracks || []) {
      this.path(t.pts, t.colour || theme.accent, 2.6, t.dash);
      this.beads(t.pts, t.colour || theme.accent, t.every || 4);
    }
    if (s.cities) this.cities(s.cities);
    for (const m of s.marks || []) {
      if (m.km) this.brush([m.lat, m.lon], { radius: m.km, planet: s.frame.meta.radius }, theme.accent);
      if (m.box) this.box(m.box, theme.accent);
      this.mark(m);
    }
    if (s.pin) this.pin(s.pin);
    if (s.brush && s.hover) this.brush(s.hover, s.brush);
    if (!view.globe) this.border();
  }

  text(t, x, y, size, colour, { weight = 500, align = 'center', mono = false } = {}) {
    const { g } = this;
    g.font = mono ? `400 ${size}px "B612 Mono", monospace` : `${weight} ${size}px Archivo, sans-serif`;
    g.textAlign = align;
    g.textBaseline = 'middle';
    g.lineWidth = 3.2;
    g.strokeStyle = this.theme.paper;
    g.globalAlpha = 0.8;
    g.strokeText(t, x, y);
    g.globalAlpha = 1;
    g.fillStyle = colour;
    g.fillText(t, x, y);
  }

  inside(x, y, m = 14) {
    return x > m && y > m && x < this.view.w - m && y < this.view.h - m;
  }

  /** Values on every fifth contour, found by walking down a few meridians. */
  heights(frame, step) {
    const { z } = frame.layers;
    const gap = this.view.zoom > 2.2 ? 24 : 48;
    const big = step * 5;
    const used = [];
    for (let lon = -180; lon < 180; lon += gap) {
      let last = sample(z, 84, lon);
      for (let lat = 82; lat >= -84; lat -= 2) {
        const now = sample(z, lat, lon);
        const level = Math.max(Math.floor(last / big), Math.floor(now / big)) * big;
        if (Math.floor(last / big) !== Math.floor(now / big)) {
          const [x, y, ok] = this.view.project(lat + (2 * (now - level)) / (now - last || 1), lon);
          if (ok && this.inside(x, y, 24) && !used.some((p) => Math.hypot(p[0] - x, p[1] - y) < 46)) {
            used.push([x, y]);
            this.text(String(Math.round(level / 10)), x, y, 10.5, this.theme.contour, { mono: true });
          }
        }
        last = now;
      }
    }
  }

  path(pts, colour, width, dash) {
    const { g, view } = this;
    g.strokeStyle = colour;
    g.lineWidth = width;
    g.setLineDash(dash ? [5, 5] : []);
    g.beginPath();
    let open = false;
    let px = 0;
    for (let i = 0; i < pts.length; i += 2) {
      const [x, y, ok] = view.project(pts[i], pts[i + 1]);
      if (ok && open && Math.abs(x - px) < view.w / 2) g.lineTo(x, y);
      else if (ok) g.moveTo(x, y);
      open = ok;
      px = x;
    }
    g.stroke();
    g.setLineDash([]);
  }

  beads(pts, colour, every) {
    const { g, view } = this;
    g.fillStyle = colour;
    for (let i = 0; i < pts.length; i += 2 * every) {
      const [x, y, ok] = view.project(pts[i], pts[i + 1]);
      if (!ok) continue;
      g.beginPath();
      g.arc(x, y, 3.2, 0, 7);
      g.fill();
    }
  }

  coast(rings) {
    const { g, view, theme } = this;
    g.strokeStyle = theme.coast;
    g.lineWidth = view.zoom > 2.5 ? 1.3 : 1;
    g.globalAlpha = 0.9;
    g.beginPath();
    for (const pts of rings) {
      let open = false;
      let px = 0;
      let py = 0;
      let pinned = false;
      for (let i = 0; i < pts.length; i += 2) {
        const edge = Math.abs(pts[i + 1]) > 179.99 || pts[i] < -89;      // cut lines of the data set, not coasts
        const [x, y, ok] = view.project(pts[i], pts[i + 1]);
        if (ok && open && !(edge && pinned) && Math.abs(x - px) < view.w / 2) {
          if (Math.abs(x - px) + Math.abs(y - py) < 1.2 && i < pts.length - 2) continue;
          g.lineTo(x, y);
        } else if (ok) g.moveTo(x, y);
        open = ok;
        pinned = edge;
        px = x;
        py = y;
      }
    }
    g.stroke();
    g.globalAlpha = 1;
  }

  spaghetti(strands) {
    this.g.globalAlpha = 0.85;
    strands.forEach((member, i) => member.forEach((pts) => this.path(pts, this.theme.accent, i ? 1.1 : 2.6)));
    this.g.globalAlpha = 1;
  }

  front(f) {
    const { g, view, theme } = this;
    const colour = f.cold ? theme.cold : theme.warm;
    this.path(f.pts, colour, 2.4);
    g.fillStyle = colour;
    const gap = 26;
    let run = gap / 2;
    let old = null;
    for (let i = 0; i < f.pts.length; i += 2) {
      const [x, y, ok] = view.project(f.pts[i], f.pts[i + 1]);
      if (!ok || (old && Math.abs(old[0] - x) > view.w / 2)) { old = null; continue; }
      if (old) {
        const len = Math.hypot(x - old[0], y - old[1]);
        while (len > 0.1 && run <= len) {
          const t = run / len;
          const ux = (x - old[0]) / len;
          const uy = (y - old[1]) / len;
          const cx = old[0] + (x - old[0]) * t;
          const cy = old[1] + (y - old[1]) * t;
          const nx = uy * f.side;                 // screen y points down
          const ny = -ux * f.side;
          g.beginPath();
          if (f.cold) {
            g.moveTo(cx - ux * 5.5, cy - uy * 5.5);
            g.lineTo(cx + ux * 5.5, cy + uy * 5.5);
            g.lineTo(cx + nx * 9, cy + ny * 9);
          } else {
            const a = Math.atan2(ny, nx);
            g.arc(cx, cy, 5.5, a - Math.PI / 2, a + Math.PI / 2);
          }
          g.fill();
          run += gap;
        }
        run -= len;
      }
      old = [x, y];
    }
  }

  storm(s) {
    const { theme, view } = this;
    this.g.globalAlpha = 0.8;
    this.path(s.track, theme.accent, 1.5);
    this.g.globalAlpha = 1;
    const [x, y, ok] = view.project(s.lat, s.lon);
    const edge = x > view.w - 120;                                         // no room on the right
    const start = edge ? x - 107 : x + 12;
    const taken = this.named.some((p) => Math.abs(p[0] - start) < 95 && Math.abs(p[1] - y) < 13);      // the stronger storm keeps its name
    if (ok && s.name && !taken && this.inside(x, y)) {
      this.named.push([start, y]);
      this.text(`${s.name} ${Math.round(s.wind)} m/s`, edge ? x - 12 : x + 12, y - 13, 11.5, theme.accent, { weight: 650, align: edge ? 'right' : 'left' });
    }
  }

  centre(c) {
    const [x, y, ok] = this.view.project(c.lat, c.lon);
    if (!ok || !this.inside(x, y)) return;
    this.text(c.h ? tr('H') : tr('L'), x, y, 21, c.h ? this.theme.cold : this.theme.warm, { weight: 800 });
  }

  balloon(b) {
    const { g, theme, view } = this;
    this.path(b.track, theme.ink, 1.3, true);
    const [x, y, ok] = view.project(b.lat, b.lon);
    if (!ok) return;
    g.fillStyle = theme.paper;
    g.strokeStyle = theme.ink;
    g.lineWidth = 1.6;
    g.beginPath();
    g.arc(x, y - 6, 5.5, 0, 7);
    g.fill();
    g.moveTo(x, y - 0.5);
    g.lineTo(x, y + 5);
    g.stroke();
  }

  cities(list) {
    const { g, theme, view } = this;
    if (view.zoom < 1.8 && !view.globe && view.w < 700) return;
    const used = [];
    for (const c of list) {
      const [x, y, ok] = view.project(c.lat, c.lon);
      if (!ok || !this.inside(x, y) || used.some((p) => Math.hypot(p[0] - x, (p[1] - y) * 2.5) < 60)) continue;
      used.push([x, y]);
      g.fillStyle = theme.ink;
      g.fillRect(x - 1.5, y - 1.5, 3, 3);
      this.text(c.name, x + 6, y, 11, theme.ink, { align: 'left' });
    }
  }

  mark(m) {
    const { g, theme, view } = this;
    const [x, y, ok] = view.project(m.lat, m.lon);
    if (!ok) return;
    g.strokeStyle = m.colour || theme.accent;
    g.lineWidth = 2.4;
    g.beginPath();
    if (m.ring) g.arc(x, y, 9, 0, 7);
    else {
      g.moveTo(x - 7, y - 7); g.lineTo(x + 7, y + 7);
      g.moveTo(x + 7, y - 7); g.lineTo(x - 7, y + 7);
    }
    g.stroke();
    if (m.label) this.text(m.label, x + 13, y + (m.dy || 0), 12, m.colour || theme.accent, { weight: 650, align: 'left' });
  }

  pin(p) {
    const { g, theme, view } = this;
    const [x, y, ok] = view.project(p.lat, p.lon);
    if (!ok) return;
    g.strokeStyle = theme.accent;
    g.lineWidth = 2;
    g.beginPath();
    g.arc(x, y, 6, 0, 7);
    for (const [a, b] of [[0, -1], [0, 1], [1, 0], [-1, 0]]) {
      g.moveTo(x + a * 6, y + b * 6);
      g.lineTo(x + a * 13, y + b * 13);
    }
    g.stroke();
  }

  /** The area a brush will touch, as a circle on the sphere. */
  brush([lat0, lon0], { radius, planet }, colour = this.theme.ink) {
    const d = radius / planet;
    const a = lat0 * RAD;
    this.outline(Array.from({ length: 49 }, (_, k) => {
      const t = (k / 48) * 2 * Math.PI;
      const lat = Math.asin(Math.sin(a) * Math.cos(d) + Math.cos(a) * Math.sin(d) * Math.cos(t));
      const lon = Math.atan2(Math.sin(t) * Math.sin(d) * Math.cos(a), Math.cos(d) - Math.sin(a) * Math.sin(lat));
      return [lat / RAD, lon0 + lon / RAD];
    }), colour);
  }

  /** The area between two parallels and two meridians. */
  box([south, north, west, east], colour) {
    const side = (a, b, f) => Array.from({ length: 13 }, (_, k) => f(a + ((b - a) * k) / 12));
    this.outline([...side(west, east, (x) => [south, x]), ...side(south, north, (y) => [y, east]),
      ...side(east, west, (x) => [north, x]), ...side(north, south, (y) => [y, west])], colour);
  }

  outline(points, colour) {
    const { g, view } = this;
    g.strokeStyle = colour;
    g.lineWidth = 1.4;
    g.setLineDash([4, 4]);
    g.beginPath();
    let old = null;
    for (const [lat, lon] of points) {
      const [x, y, ok] = view.project(lat, wrap(lon));
      if (ok && old && Math.abs(x - old) < view.w / 2) g.lineTo(x, y);
      else if (ok) g.moveTo(x, y);
      old = ok ? x : null;
    }
    g.stroke();
    g.setLineDash([]);
  }

  /** The graduated border of a printed sea chart. */
  border() {
    const { g, theme, view } = this;
    const { w, h, scale } = view;
    const b = 7;
    g.fillStyle = theme.paper;
    g.fillRect(0, 0, w, b); g.fillRect(0, h - b, w, b); g.fillRect(0, 0, b, h); g.fillRect(w - b, 0, b, h);
    const unit = scale > 9 ? 2 : scale > 4.5 ? 5 : 10;
    g.fillStyle = theme.ink;
    const west = view.lon - w / 2 / scale;
    for (let d = Math.floor(west / unit) * unit; d < west + w / scale; d += unit) {
      if ((((d / unit) % 2) + 2) % 2) continue;
      const x = Math.max(b, (d - west) * scale);
      const x2 = Math.min(w - b, (d + unit - west) * scale);
      if (x2 > x) { g.fillRect(x, 2, x2 - x, 3); g.fillRect(x, h - 5, x2 - x, 3); }
    }
    const north = view.lat + h / 2 / scale;
    for (let d = Math.ceil(north / unit) * unit; d > north - h / scale; d -= unit) {
      if ((((d / unit) % 2) + 2) % 2) continue;
      const y = Math.max(b, (north - d) * scale);
      const y2 = Math.min(h - b, (north - d + unit) * scale);
      if (y2 > y) { g.fillRect(2, y, 3, y2 - y); g.fillRect(w - 5, y, 3, y2 - y); }
    }
    g.strokeStyle = theme.ink;
    g.lineWidth = 1;
    g.strokeRect(b + 0.5, b + 0.5, w - 2 * b - 1, h - 2 * b - 1);
    g.strokeRect(0.5, 0.5, w - 1, h - 1);
    const spread = (px) => [2, 5, 10, 20, 30, 60].find((d) => d * scale >= px) || 60;
    let every = spread(64);
    for (let d = Math.ceil(west / every) * every; d < west + w / scale; d += every) {
      const x = (d - west) * scale;
      if (x < 60 || x > w - 60) continue;
      const l = Math.round(wrap(d));
      this.text(l === 0 || Math.abs(l) === 180 ? `${Math.abs(l)}°` : `${Math.abs(l)}°${eastWest(l)}`, x, 16, 9.5, theme.ink, { mono: true });
    }
    every = spread(44);
    for (let d = Math.floor(north / every) * every; d > north - h / scale; d -= every) {
      const y = (north - d) * scale;
      if (y < 30 || y > h - 24) continue;
      this.text(d === 0 ? '0°' : `${Math.abs(d)}°${northSouth(d)}`, w - 11, y, 9.5, theme.ink, { mono: true, align: 'right' });
    }
  }
}
