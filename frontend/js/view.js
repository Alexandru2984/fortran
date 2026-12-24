// The two projections (plate carrée and orthographic globe) and the gestures that move them.

const RAD = Math.PI / 180;
export const wrap = (lon) => ((((lon + 180) % 360) + 360) % 360) - 180;
const clamp = (x, a, b) => Math.min(b, Math.max(a, x));

export class View {
  constructor() {
    this.globe = false;
    this.lon = 5;
    this.lat = 18;
    this.zoom = 1;
    this.w = 1;
    this.h = 1;
    this.version = 0;
  }

  resize(w, h) {
    this.w = Math.max(1, w);
    this.h = Math.max(1, h);
    this.settle();
  }

  /** Pixels per degree on the map, or the radius of the globe. */
  get scale() {
    if (this.globe) return 0.455 * Math.min(this.w, this.h) * this.zoom;
    return Math.max(this.w / 360, this.h / 172) * this.zoom;
  }

  settle() {
    this.zoom = clamp(this.zoom, 1, 8);
    this.lon = wrap(this.lon);
    if (this.globe) this.lat = clamp(this.lat, -89, 89);
    else {
      const half = this.h / 2 / this.scale;
      const room = Math.max(0, 86 - half);
      this.lat = clamp(this.lat, -room, room);
    }
    this.version += 1;
  }

  project(lat, lon) {
    if (!this.globe) {
      const s = this.scale;
      return [this.w / 2 + wrap(lon - this.lon) * s, this.h / 2 - (lat - this.lat) * s, true];
    }
    const a = lat * RAD;
    const b = (lon - this.lon) * RAD;
    const c = this.lat * RAD;
    const ca = Math.cos(a);
    const x = ca * Math.sin(b);
    const y = Math.sin(a) * Math.cos(c) - ca * Math.cos(b) * Math.sin(c);
    const z = Math.sin(a) * Math.sin(c) + ca * Math.cos(b) * Math.cos(c);
    return [this.w / 2 + x * this.scale, this.h / 2 - y * this.scale, z > 0.02];
  }

  unproject(px, py) {
    const x = px - this.w / 2;
    const y = this.h / 2 - py;
    if (!this.globe) {
      const lat = this.lat + y / this.scale;
      if (Math.abs(lat) > 90) return null;
      return [lat, wrap(this.lon + x / this.scale)];
    }
    const u = x / this.scale;
    const v = y / this.scale;
    const r2 = u * u + v * v;
    if (r2 > 1) return null;
    const z = Math.sqrt(1 - r2);
    const c = this.lat * RAD;
    const s = z * Math.sin(c) + v * Math.cos(c);
    return [Math.asin(clamp(s, -1, 1)) / RAD, wrap(this.lon + Math.atan2(u, z * Math.cos(c) - v * Math.sin(c)) / RAD)];
  }

  panBy(dx, dy) {
    const k = this.globe ? 1 / (this.scale * RAD) : 1 / this.scale;
    this.lon -= dx * k / (this.globe ? Math.max(0.3, Math.cos(this.lat * RAD)) : 1);
    this.lat += dy * k;
    this.settle();
  }

  zoomAt(factor, px, py) {
    const before = this.unproject(px, py);
    this.zoom *= factor;
    this.settle();
    const after = this.unproject(px, py);
    if (before && after) {
      this.lon += wrap(before[1] - after[1]);
      this.lat += before[0] - after[0];
      this.settle();
    }
  }

  /** Bring a place into view if it is hidden or close to an edge. */
  reveal(lat, lon) {
    const [x, y, ok] = this.project(lat, lon);
    if (ok && x > 40 && y > 40 && x < this.w - 40 && y < this.h - 40) return;
    this.lon = lon;
    this.lat = lat;
    this.settle();
  }
}

/**
 * Pointer, wheel and keyboard handling. Calls tap(lat, lon), hover(lat, lon | null).
 * One finger drags, two fingers pinch, a short press without movement is a tap.
 * Without `wheel` the page around the map keeps scrolling.
 */
export function attachGestures(el, view, { tap, hover, wheel = true }) {
  const active = new Map();
  let moved = 0;
  let pinch = 0;
  const at = (e) => {
    const r = el.getBoundingClientRect();
    return [e.clientX - r.left, e.clientY - r.top];
  };
  el.addEventListener('pointerdown', (e) => {
    if (e.button > 0) return;
    el.setPointerCapture(e.pointerId);
    active.set(e.pointerId, at(e));
    if (active.size === 1) moved = 0;
    else moved = 99;
    pinch = 0;
  });
  el.addEventListener('pointermove', (e) => {
    const p = at(e);
    const old = active.get(e.pointerId);
    if (!old) {
      if (e.pointerType === 'mouse') hover(view.unproject(p[0], p[1]), p);
      return;
    }
    active.set(e.pointerId, p);
    if (active.size === 1) {
      moved += Math.hypot(p[0] - old[0], p[1] - old[1]);
      if (moved > 6) view.panBy(p[0] - old[0], p[1] - old[1]);
    } else if (active.size === 2) {
      const [a, b] = [...active.values()];
      const d = Math.hypot(a[0] - b[0], a[1] - b[1]);
      if (pinch > 0) view.zoomAt(d / pinch, (a[0] + b[0]) / 2, (a[1] + b[1]) / 2);
      view.panBy((p[0] - old[0]) / 2, (p[1] - old[1]) / 2);
      pinch = d;
    }
  });
  const end = (e) => {
    if (!active.has(e.pointerId)) return;
    active.delete(e.pointerId);
    pinch = 0;
    if (e.type === 'pointerup' && active.size === 0 && moved <= 6) {
      const p = at(e);
      const place = view.unproject(p[0], p[1]);
      if (place) tap(place[0], place[1]);
    }
  };
  el.addEventListener('pointerup', end);
  el.addEventListener('pointercancel', end);
  el.addEventListener('pointerleave', () => hover(null));
  if (wheel) el.addEventListener('wheel', (e) => {
    e.preventDefault();
    const p = at(e);
    view.zoomAt(Math.exp(-e.deltaY * (e.deltaMode === 1 ? 0.05 : 0.0016)), p[0], p[1]);
  }, { passive: false });
  el.addEventListener('keydown', (e) => {
    const step = 60;
    const act = {
      ArrowLeft: () => view.panBy(step, 0),
      ArrowRight: () => view.panBy(-step, 0),
      ArrowUp: () => view.panBy(0, step),
      ArrowDown: () => view.panBy(0, -step),
      Enter: () => tap(view.lat, view.lon),
    }[e.key];
    if (!act) return;
    e.preventDefault();
    act();
  });
}
