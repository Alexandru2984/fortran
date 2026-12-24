// The map itself: one WebGL 2 shader that shades land, sea, a field and height contours,
// interpolating between two model frames. Works for both projections.

import { rampTexels, colour, field } from './palette.js';

const NLON = 128;
const NLAT = 64;

const VERTEX = `#version 300 es
in vec2 p; void main() { gl_Position = vec4(p, 0.0, 1.0); }`;

const FRAGMENT = `#version 300 es
precision highp float;
uniform vec2 uSize; uniform vec2 uCentre; uniform float uScale; uniform bool uGlobe;
uniform sampler2D uA, uB, uTerrain, uBase, uCoast, uRamp;
uniform float uMix, uLod, uStep, uDepth, uNight, uPx; uniform vec2 uRange; uniform int uSurface; uniform bool uHasField;
uniform vec3 uPaper, uSea, uLand, uShore, uLine, uInk;
out vec4 colour;
const float PI = 3.14159265;

vec4 cubic(sampler2D t, vec2 uv) {              // B-spline from four bilinear fetches
  vec2 size = vec2(${NLON}.0, ${NLAT}.0), st = uv * size - 0.5, i = floor(st), f = st - i;
  vec2 w0 = (1.0 - f) * (1.0 - f) * (1.0 - f) / 6.0, w1 = (4.0 - 6.0 * f * f + 3.0 * f * f * f) / 6.0;
  vec2 w3 = f * f * f / 6.0, w2 = 1.0 - w0 - w1 - w3, g0 = w0 + w1, g1 = w2 + w3;
  vec2 a = (i - 0.5 + w1 / g0) / size, b = (i + 1.5 + w3 / g1) / size;
  return g0.y * (g0.x * texture(t, a) + g1.x * texture(t, vec2(b.x, a.y)))
       + g1.y * (g0.x * texture(t, vec2(a.x, b.y)) + g1.x * texture(t, b));
}
float line(float x, float width) {              // distance to the nearest integer, in pixels
  float d = min(fwidth(x), fwidth(fract(x + 0.25)));
  return 1.0 - smoothstep(width - 0.5, width + 0.5, abs(fract(x - 0.5) - 0.5) / max(d, 1e-6));
}
void main() {
  vec2 q = (gl_FragCoord.xy - 0.5 * uSize) / uPx;
  float lat, lon, rim = 1.0;
  if (uGlobe) {
    q /= uScale;
    float r2 = dot(q, q);
    rim = clamp((1.0 - sqrt(r2)) * uScale * uPx + 0.5, 0.0, 1.0);
    if (rim <= 0.0) { colour = vec4(uPaper, 1.0); return; }
    float z = sqrt(max(0.0, 1.0 - r2));
    lat = asin(clamp(z * sin(uCentre.y) + q.y * cos(uCentre.y), -1.0, 1.0));
    lon = uCentre.x + atan(q.x, z * cos(uCentre.y) - q.y * sin(uCentre.y));
  } else {
    lat = uCentre.y + q.y / uScale; lon = uCentre.x + q.x / uScale;
    if (abs(lat) > PI / 2.0) { colour = vec4(uPaper, 1.0); return; }
  }
  float turn = lon / (2.0 * PI), colat = PI / 2.0 - lat;
  vec2 grid = vec2(turn + 0.5 / ${NLON}.0, (colat * ${NLAT}.5 / PI - 0.25) / ${NLAT}.0);
  vec4 s = mix(cubic(uA, grid), cubic(uB, grid), uMix);         // height anomaly, u, v, field
  vec4 t = cubic(uTerrain, grid);                               // land, elevation (km), ice
  vec3 base;
  float shore = 0.0;
  if (uSurface == 3) {
    base = mix(vec3(0.70, 0.45, 0.33), vec3(0.93, 0.80, 0.66), smoothstep(-5.0, 9.0, t.y)) * mix(1.0, 0.5, uNight);
  } else if (uSurface == 4) {
    float band = 0.5 + 0.5 * sin(s.y * 0.11 + lat * 9.0);
    base = mix(vec3(0.86, 0.76, 0.64), vec3(0.96, 0.93, 0.86), band) * mix(1.0, 0.45, uNight);
  } else {
    float fine = textureLod(uCoast, vec2(fract(turn + 0.5), colat / PI), uLod).r;
    float land = uSurface == 1 ? fine + 1.15 * (t.x - cubic(uBase, grid).x) : t.x;
    float w = max(fwidth(land), 1e-4);
    float on = smoothstep(-0.7, 0.7, (land - 0.5) / w);
    float high = clamp(t.y / 4.5, 0.0, 1.0);
    vec3 soil = mix(uLand, mix(uLand, uInk, 0.42), high);
    base = mix(uSea, soil, on);
    // The coastline proper is drawn as a line; this one marks land that was raised or sunk.
    if (uSurface == 2 || abs(t.x - cubic(uBase, grid).x) > 0.12) shore = 1.0 - smoothstep(0.35, 1.25, abs(land - 0.5) / w);
  }
  base = mix(base, mix(vec3(0.98, 0.985, 0.99), vec3(0.48, 0.55, 0.58), uNight), 0.75 * clamp(t.z, 0.0, 1.0));
  if (uHasField) {
    vec4 f = texture(uRamp, vec2(clamp((s.w - uRange.x) / (uRange.y - uRange.x), 0.0, 1.0) * (511.0 / 512.0) + 0.5 / 512.0, 0.5));
    base = mix(base, f.rgb * mix(1.0, 0.62, uNight), f.a);
  }
  base = mix(base, uShore, 0.8 * shore);
  float space = uGlobe || uScale * PI / 6.0 < 260.0 ? 30.0 : 10.0;
  float net = max(line(degrees(lon) / space, 0.5), line(degrees(lat) / space, 0.5)) * step(abs(degrees(lat)), 89.0);
  base = mix(base, uInk, 0.14 * net);
  float h = (s.x + uDepth) / uStep;
  float slope = fwidth(h);
  float thin = line(h, 0.55) * smoothstep(0.75, 0.3, slope), bold = line(h / 5.0, 0.95);
  base = mix(base, uLine, max(0.62 * thin, 0.85 * bold));
  if (uGlobe) base = mix(uInk, base, smoothstep(0.0, 1.6, (1.0 - length(q)) * uScale * uPx));
  colour = vec4(mix(uPaper, base, rim), 1.0);
}`;

export class Scene {
  constructor(canvas) {
    const gl = canvas.getContext('webgl2', { antialias: false, powerPreference: 'low-power' });
    if (!gl) throw new Error('WebGL 2 is not available');
    this.canvas = canvas;
    this.gl = gl;
    this.surface = 1;
    this.ready = false;
    this.setup();
    canvas.addEventListener('webglcontextlost', (e) => { e.preventDefault(); this.ready = false; });
    canvas.addEventListener('webglcontextrestored', () => {
      this.setup();
      if (this.last) this.restore();
    });
  }

  setup() {
    const { gl } = this;
    const shader = (type, src) => {
      const s = gl.createShader(type);
      gl.shaderSource(s, src);
      gl.compileShader(s);
      if (!gl.getShaderParameter(s, gl.COMPILE_STATUS) && !gl.isContextLost()) throw new Error(gl.getShaderInfoLog(s));
      return s;
    };
    const p = gl.createProgram();
    gl.attachShader(p, shader(gl.VERTEX_SHADER, VERTEX));
    gl.attachShader(p, shader(gl.FRAGMENT_SHADER, FRAGMENT));
    gl.linkProgram(p);
    if (!gl.getProgramParameter(p, gl.LINK_STATUS) && !gl.isContextLost()) throw new Error(gl.getProgramInfoLog(p));
    gl.useProgram(p);
    this.u = new Proxy({}, { get: (c, k) => (k in c ? c[k] : (c[k] = gl.getUniformLocation(p, k))) });
    gl.bindBuffer(gl.ARRAY_BUFFER, gl.createBuffer());
    gl.bufferData(gl.ARRAY_BUFFER, new Float32Array([-1, -1, 3, -1, -1, 3]), gl.STATIC_DRAW);
    const loc = gl.getAttribLocation(p, 'p');
    gl.enableVertexAttribArray(loc);
    gl.vertexAttribPointer(loc, 2, gl.FLOAT, false, 0, 0);
    this.tex = {};
    ['uA', 'uB', 'uTerrain', 'uBase', 'uCoast', 'uRamp'].forEach((name, unit) => {
      this.tex[name] = { unit, handle: gl.createTexture() };
      this.bind(name);
      const filter = name === 'uCoast' ? gl.LINEAR_MIPMAP_LINEAR : gl.LINEAR;
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, filter);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.LINEAR);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, name === 'uRamp' ? gl.CLAMP_TO_EDGE : gl.REPEAT);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
      gl.uniform1i(this.u[name], unit);
    });
    this.upload('uTerrain', new Float32Array(NLON * NLAT * 4));
    this.upload('uBase', new Float32Array(NLON * NLAT * 4));
    this.coastReady = false;
  }

  bind(name) {
    const t = this.tex[name];
    this.gl.activeTexture(this.gl.TEXTURE0 + t.unit);
    this.gl.bindTexture(this.gl.TEXTURE_2D, t.handle);
  }

  upload(name, data) {
    const { gl } = this;
    this.bind(name);
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA16F, NLON, NLAT, 0, gl.RGBA, gl.FLOAT, data);
  }

  /** Rasterise the coastline polygons once into a mask. */
  setCoast(coast) {
    this.coast = coast;
    const { gl } = this;
    const width = Math.min(4096, gl.getParameter(gl.MAX_TEXTURE_SIZE));
    const c = document.createElement('canvas');
    c.width = width;
    c.height = width / 2;
    const g = c.getContext('2d');
    const k = width / 360;
    const fill = (rings, style) => {
      g.fillStyle = style;
      for (const enc of rings) {
        let x = 0;
        let y = 0;
        g.beginPath();
        for (let i = 0; i < enc.length; i += 2) {
          x += enc[i];
          y += enc[i + 1];
          g.lineTo((x / 100 + 180) * k, (90 - y / 100) * k);
        }
        g.closePath();
        g.fill();
      }
    };
    fill(coast.land, '#f00');
    fill(coast.lakes, '#000');
    this.bind('uCoast');
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.R8, gl.RED, gl.UNSIGNED_BYTE, c);
    gl.generateMipmap(gl.TEXTURE_2D);
    this.coastWidth = width;
    this.coastReady = true;
  }

  setTerrain(layers, surface, isBase) {
    const d = new Float32Array(NLON * NLAT * 4);
    for (let i = 0; i < NLON * NLAT; i += 1) {
      d[4 * i] = layers.land[i];
      d[4 * i + 1] = layers.oro[i] / 1000;
      d[4 * i + 2] = layers.ice[i];
    }
    this.terrain = d;
    this.surface = { earth: 1, water: 2, mars: 3, gas: 4 }[surface] || 1;
    this.upload('uTerrain', d);
    if (isBase) {
      this.base = d;
      this.upload('uBase', d);
    }
  }

  setField(key, range) {
    this.range = range;
    if (this.key === key && !this.lost) return;
    this.key = key;
    this.lost = false;
    const { gl } = this;
    this.bind('uRamp');
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA8, 512, 1, 0, gl.RGBA, gl.UNSIGNED_BYTE, rampTexels(key));
  }

  /** `a` fades into `b`; both are packed as height anomaly, u, v, field. */
  setFrames(a, b, depth, step) {
    this.last = [a, b, depth, step];
    this.upload('uA', a);
    this.upload('uB', b);
    this.depth = depth;
    this.step = step;
    this.ready = true;
  }

  restore() {
    this.setCoast(this.coast);
    this.upload('uTerrain', this.terrain);
    this.upload('uBase', this.base);
    this.lost = true;
    this.setField(this.key, this.range);
    this.setFrames(...this.last);
  }

  draw(view, mix, theme, dpr) {
    if (!this.ready || !this.coastReady) return;
    const { gl, u } = this;
    const w = Math.round(view.w * dpr);
    const h = Math.round(view.h * dpr);
    if (this.canvas.width !== w || this.canvas.height !== h) {
      this.canvas.width = w;
      this.canvas.height = h;
    }
    gl.viewport(0, 0, w, h);
    const rad = Math.PI / 180;
    const rgb = (name) => gl.uniform3fv(u[name[0]], theme[`${name[1]}Rgb`].map((x) => x / 255));
    gl.uniform2f(u.uSize, w, h);
    gl.uniform1f(u.uPx, w / view.w);
    gl.uniform2f(u.uCentre, view.lon * rad, view.lat * rad);
    gl.uniform1f(u.uScale, view.globe ? view.scale : view.scale / rad);
    gl.uniform1i(u.uGlobe, view.globe ? 1 : 0);
    gl.uniform1f(u.uMix, mix);
    gl.uniform1f(u.uStep, this.step);
    gl.uniform1f(u.uDepth, this.depth);
    gl.uniform1f(u.uNight, theme.night ? 1 : 0);
    gl.uniform2f(u.uRange, this.range[0], this.range[1]);
    gl.uniform1i(u.uSurface, this.surface);
    gl.uniform1i(u.uHasField, 1);
    const perPixel = (this.coastWidth / 360) / ((view.globe ? view.scale * rad : view.scale) * (w / view.w));
    gl.uniform1f(u.uLod, Math.max(0, Math.log2(perPixel) - 1));
    [['uPaper', 'paper'], ['uSea', 'sea'], ['uLand', 'land'], ['uShore', 'coast'], ['uLine', 'contour'], ['uInk', 'ink']].forEach(rgb);
    gl.drawArrays(gl.TRIANGLES, 0, 3);
  }
}

/** Interleave a decoded frame for the shader. */
export function pack(frame, layer = 'f') {
  const { z, u, v } = frame.layers;
  const f = frame.layers[layer] || frame.layers.f;
  const { depth } = frame.meta;
  const d = new Float32Array(NLON * NLAT * 4);
  for (let i = 0; i < NLON * NLAT; i += 1) {
    d[4 * i] = z[i] - depth;
    d[4 * i + 1] = u[i];
    d[4 * i + 2] = v[i];
    d[4 * i + 3] = f[i];
  }
  return d;
}

/** Bilinear value of a grid at a place, in the grid's own units. */
export function sample(grid, lat, lon) {
  const x = ((((lon / 360) % 1) + 1) % 1) * NLON;
  const y = Math.min(NLAT - 1, Math.max(0, ((90 - lat) / 180) * (NLAT + 0.5) - 0.75));
  const i = Math.floor(x) % NLON;
  const j = Math.min(NLAT - 2, Math.floor(y));
  const fx = x - Math.floor(x);
  const fy = y - j;
  const i2 = (i + 1) % NLON;
  const a = grid[j * NLON + i] * (1 - fx) + grid[j * NLON + i2] * fx;
  const b = grid[(j + 1) * NLON + i] * (1 - fx) + grid[(j + 1) * NLON + i2] * fx;
  return a * (1 - fy) + b * fy;
}

/** Metres between contours, so that a map never has more than about twenty. */
export function contourStep(z) {
  let lo = Infinity;
  let hi = -Infinity;
  for (const v of z) { if (v < lo) lo = v; if (v > hi) hi = v; }
  let step = 60;
  while ((hi - lo) / step > 22) step *= 2;
  return step;
}

/** The map without WebGL 2: colours only. */
export function flat(c, view, frame, theme) {
  const g = c.getContext('2d');
  const w = Math.round(view.w / 3);
  const h = Math.round(view.h / 3);
  c.width = w; c.height = h;
  const img = g.createImageData(w, h);
  const f = field(frame.meta.field);
  const [lo, hi] = frame.meta.range;
  const scaled = (v) => f.lo + ((v - lo) * (f.hi - f.lo)) / (hi - lo);
  for (let y = 0; y < h; y += 1) {
    for (let x = 0; x < w; x += 1) {
      const p = view.unproject(x * 3, y * 3);
      const o = 4 * (y * w + x);
      const c4 = p ? colour(frame.meta.field, scaled(sample(frame.layers.f, p[0], p[1]))) : [0, 0, 0, 0];
      const base = p ? theme.seaRgb : theme.paperRgb;
      for (let i = 0; i < 3; i += 1) img.data[o + i] = base[i] + (c4[i] - base[i]) * c4[3];
      img.data[o + 3] = 255;
    }
  }
  g.putImageData(img, 0, 0);
}
