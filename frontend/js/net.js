// Talks to the Fortran server and decodes its binary frames.

import { tr } from './lang.js';

export class ApiError extends Error {
  constructor(status, code, message, retry) {
    super(message);
    this.status = status;
    this.code = code;
    this.retry = retry;
  }
}

let token = '';
try { token = sessionStorage.getItem('world') || ''; } catch { /* a frame on another site may have no storage */ }
export const hasWorld = () => token !== '';
export function setWorld(t) {
  token = t;
  if (t) sessionStorage.setItem('world', t);
  else sessionStorage.removeItem('world');
}

const sleep = (ms) => new Promise((r) => { setTimeout(r, ms); });

/** Reading may be repeated safely, so a busy server gets a second and a third chance. */
async function request(method, path, params, options) {
  for (let attempt = 1; ; attempt += 1) {
    try {
      return await once(method, path, params, options);
    } catch (e) {
      if (method !== 'GET' || attempt === 3 || (e.status !== 429 && e.status !== 503) || e.code === 'preparing') throw e;
      await sleep(700 * attempt);
    }
  }
}

async function once(method, path, params, { shared = false } = {}) {
  const q = new URLSearchParams(params || {}).toString();
  const init = { method, headers: {}, cache: 'no-store' };
  if (method === 'POST') {
    init.headers['X-World'] = shared || !token ? 'none' : token;
    init.headers['Content-Type'] = 'application/x-www-form-urlencoded';
    init.body = q;
  } else if (token && !shared) {
    init.headers['X-World'] = token;
  }
  let r;
  try {
    r = await fetch(`/api/${path}${method === 'GET' && q ? `?${q}` : ''}`, init);
  } catch {
    throw new ApiError(0, 'network', tr('The server cannot be reached.'), true);
  }
  if (!r.ok) {
    let e = {};
    try { e = await r.json(); } catch { /* not ours: a proxy page */ }
    throw new ApiError(r.status, e.error || 'http', e.message ? tr(e.message) : tr('The server answered {0}.', r.status),
      r.status === 429 || r.status >= 500);
  }
  return r;
}

export const getJson = async (path, params, o) => (await request('GET', path, params, o)).json();
export const postJson = async (path, params, o) => (await request('POST', path, params, o)).json();
export const getFrame = async (path, params, o) => decode(await (await request('GET', path, params, o)).arrayBuffer());
export const postFrame = async (path, params, o) => decode(await (await request('POST', path, params, o)).arrayBuffer());
export const getBlob = async (path, params, o) => (await request('GET', path, params, o)).blob();
export const postBlob = async (path, params, o) => (await request('POST', path, params, o)).blob();

export function decode(buf) {
  const view = new DataView(buf);
  if (view.getUint32(0, false) !== 0x46575831) throw new ApiError(0, 'format', tr('Unexpected answer from the server.'), false);
  const n = view.getInt32(4, true);
  const meta = JSON.parse(new TextDecoder().decode(new Uint8Array(buf, 8, n)));
  const cells = (meta.nlon || 128) * (meta.nlat || 64);
  const layers = {};
  let pos = 8 + n;
  for (const l of meta.layers) {
    const wide = l.t === 'i16';
    const raw = wide ? new Int16Array(buf.slice(pos, pos + cells * 2)) : new Int8Array(buf, pos, cells);
    const out = new Float32Array(cells);
    for (let i = 0; i < cells; i += 1) out[i] = l.a + l.b * raw[i];
    layers[l.id] = out;
    pos += cells * (wide ? 2 : 1);
  }
  return { meta, layers };
}
