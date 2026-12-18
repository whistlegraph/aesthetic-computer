// HTTP carries the old paint. The game socket still owns live edits, waves,
// and the fallback for a missing page. Tile IDs stay the same on disk.
import { BOWL_SIZE, BOWL_SPAN, BowlPaint, LocalBowlPaint, PAINT_HALF, PAINT_TILE, PAINT_TILES, paintSlot, settledAlpha } from './bowl-paint.mjs';
import { WALK } from './bowl-walk.mjs';
import { paintScale } from './bowl-surface.mjs';
import { originalSamples } from './bowl-samples.mjs';
import { bowlPaintRay } from './skate-bowl.mjs';

// Keep the central 5x5 pages and their IDs stable. The extra rows around
// the walk belong to the edge pages, without another ring of requests.
const across = BOWL_SIZE / PAINT_TILE;
export const PAGE_SIDE = 6, PAGE_GRID = 7;
export const PAGE_PAD = (PAGE_GRID * PAGE_SIDE - across) / 2;
export const PAGE_TILES = (PAGE_SIDE - Math.min(0,PAGE_PAD)) ** 2;
export const PAGE_COUNT = PAGE_GRID ** 2;
const span = PAGE_SIDE * BOWL_SPAN / across;
export const pageEdge = n => n === 0 ? 0 : n === PAGE_GRID ? BOWL_SIZE : (n*PAGE_SIDE-PAGE_PAD)*PAINT_TILE;
const pageAxis = n => Math.max(0,Math.min(PAGE_GRID-1,Math.floor((n+PAGE_PAD)/PAGE_SIDE)));
const pageIndex = new Uint8Array(PAINT_TILES);
export const pageTiles = Array.from({length: PAGE_COUNT}, () => []);
for (let id = 0; id < PAINT_TILES; id++) {
  const slot = paintSlot(id);
  const col = pageAxis(slot % across);
  const row = pageAxis(Math.floor(slot / across));
  const page = row * PAGE_GRID + col;
  pageTiles[page].push(id);
  pageIndex[id] = page;
}
export const pageOf = id => pageIndex[id];

// The sight can hit the sloping bank well before it would hit a flat
// floor. A gaze into the sky still favours the ground ahead of the rider.
export function bowlFocus(eye, ray, rider = eye, tip) {
  // A free cursor can paint well away from the camera's centre.
  if (tip && !tip.air && tip.platform == null)
    return {x:tip.x, z:tip.z, feetX:rider.x, feetZ:rider.z, brush:true};
  const hit = bowlPaintRay(eye, ray, 80, PAINT_HALF, WALK);
  const t = hit?.t ?? 5;
  return {x: eye.x + ray.x * t, z: eye.z + ray.z * t, feetX: rider.x, feetZ: rider.z};
}

export function nextRegion(queue, focus) {
  const {x, z, feetX, feetZ} = focus || {x:0, z:0, feetX:0, feetZ:0};
  const gaze = paintScale(Math.hypot(x,z)), rider = paintScale(Math.hypot(feetX,feetZ));
  let best = Infinity, index = 0;
  for (let i = 0; i < queue.length; i++) {
    const page = queue[i][0];
    const cx = (page % PAGE_GRID + .5 - PAGE_GRID / 2) * span;
    const cz = (Math.floor(page / PAGE_GRID) + .5 - PAGE_GRID / 2) * span;
    const look = (cx-x*gaze)**2 + (cz-z*gaze)**2, feet = (cx-feetX*rider)**2 + (cz-feetZ*rider)**2;
    const score = Math.min(look, feet + (focus?.brush ? .6 : .2) * span**2);
    if (score < best) { best = score; index = i; }
  }
  return queue.splice(index, 1)[0];
}

const pixels = PAINT_TILE ** 2, header = 10; // uint16 id, float64 revision
export const RECORD_BYTES = header + 4 * pixels;
// A server restart changes every HTTP address and can reuse revision
// numbers. Digest the actual tile IDs, revisions and RGBA in tile order,
// independent of insertion order, compression or the previous server.
export function regionBytes(tiles, [index, version, count]) {
  if (!pageTiles[index] || !Number.isInteger(count) || count < 1 || count > pageTiles[index].length) return;
  const raw = new Uint8Array(RECORD_BYTES * count), view = new DataView(raw.buffer);
  let at = 0, latest = 0;
  for (const id of pageTiles[index]) {
    const tile = tiles.get(id);
    if (!tile || tile.rev === 0) continue;
    if (at >= raw.length || !(tile.bytes instanceof Uint8Array) || tile.bytes.length !== 4 * pixels ||
        tile.bytes.buffer.byteLength !== 4 * pixels ||
        !Number.isSafeInteger(tile.rev) || tile.rev <= 0) return;
    view.setUint16(at, id);
    view.setFloat64(at + 2, tile.rev);
    raw.set(tile.bytes, at + header);
    at += RECORD_BYTES;
    latest = Math.max(latest, tile.rev);
  }
  if (at === raw.length && latest === version) return raw;
}

export function differentBoot(a, b) {
  const path = /^(.*\/bowl-paint\/)([^/]+)\/\d+\/$/;
  if (typeof a !== 'string' || typeof b !== 'string') return false;
  const old = path.exec(a), next = path.exec(b);
  return !!old && !!next && old[1] === next[1] && old[2] !== next[2];
}

const samples = 4, step = PAINT_TILE / samples;
export const PREVIEW_SIZE = BOWL_SIZE / step;
const width = PREVIEW_SIZE;
export const PREVIEW_BYTES = width * width * 4;
function previewCorner(id) {
  const slot = paintSlot(id);
  return [slot % across * samples, Math.floor(slot / across) * samples];
}

// Swap the two common residues (current and imported) with 1 and 2
// respectively. Both swaps are their own inverse, including literal 1/2.
function swapAlpha(id, pixel, source, alpha) {
  if (!alpha) return 0;
  const settled = settledAlpha(id, pixel);
  if (alpha === settled) return 1;
  if (alpha === 1) return settled;
  if (alpha !== 2 && (alpha < 64 || alpha > 95)) return alpha;
  const old = settledAlpha(source >> 10, source & 1023);
  if (old === settled) return alpha;
  return alpha === old ? 2 : alpha === 2 ? old : alpha;
}

// A point added on the bank often shares a colour with its neighbour.
// Send those differences at the back of each plane, so gzip can compress
// the long runs of zeroes. The predictor depends only on position. Both
// sides can recover the order without a mask, even for a one-tile patch.
function neighbour(refs, i) {
  const p = refs[i];
  if (p === refs[i-1]) return i-1;
  if (p === refs[i-32]) return i-32;
  if (p === refs[i-31]) return i-31;
  if (p === refs[i-33]) return i-33;
  return -1;
}

// A page has a small directory followed by four byte planes. Predict each
// colour from its previous pixel, sharing the green delta across channels.
// The typed arrays wrap modulo 256 in both directions.
export function packPage(tiles) {
  const count = tiles.length, out = new Uint8Array(count * RECORD_BYTES);
  const directory = new DataView(out.buffer), plane = count * pixels;
  const refs = new Int32Array(pixels);
  for (let i = 0; i < count; i++) {
    const [id, {rev, bytes}] = tiles[i];
    directory.setUint16(i * header, id);
    directory.setFloat64(i * header + 2, rev);
    originalSamples(id,refs);
    let first = count*header+i*pixels, last = first+pixels, previous = -1;
    for (let k=0; k<pixels; k++) {
      const j = k*4, near = neighbour(refs,k);
      const pos = near < 0 ? first++ : --last;
      const base = near < 0 ? previous : near*4;
      const green = bytes[j+1] - (base < 0 ? 0 : bytes[base+1]);
      out[pos] = bytes[j] - (base < 0 ? 0 : bytes[base]) - green;
      out[pos+plane] = green;
      out[pos+2*plane] = bytes[j+2] - (base < 0 ? 0 : bytes[base+2]) - green;
      out[pos+3*plane] = swapAlpha(id,k,refs[k],bytes[j+3]);
      if (near < 0) previous = j;
    }
  }
  return out;
}

export function unpackPage(data, [page, revision, expected], since = 0) {
  const count = data.length / RECORD_BYTES;
  if (!pageTiles[page] || !Number.isInteger(count) || count < expected || count > pageTiles[page].length)
    throw Error('Incomplete paint page');
  const directory = new DataView(data.buffer, data.byteOffset, data.byteLength), plane = count * pixels;
  const tiles = new Map();
  const refs = new Int32Array(pixels);
  let latest = 0;
  for (let i = 0; i < count; i++) {
    const id = directory.getUint16(i * header), rev = directory.getFloat64(i * header + 2);
    if (id >= PAINT_TILES || pageOf(id) !== page || tiles.has(id) ||
        !Number.isSafeInteger(rev) || rev <= since) throw Error('Invalid paint tile');
    latest = Math.max(latest, rev);
    const bytes = new Uint8Array(pixels * 4);
    originalSamples(id,refs);
    let first = count*header+i*pixels, last = first+pixels, previous = -1;
    for (let k=0; k<pixels; k++) {
      const j = k*4, near = neighbour(refs,k);
      const pos = near < 0 ? first++ : --last;
      const base = near < 0 ? previous : near*4;
      const green = data[pos+plane];
      bytes[j] = (base < 0 ? 0 : bytes[base]) + data[pos] + green;
      bytes[j+1] = (base < 0 ? 0 : bytes[base+1]) + green;
      bytes[j+2] = (base < 0 ? 0 : bytes[base+2]) + data[pos+2*plane] + green;
      bytes[j+3] = swapAlpha(id,k,refs[k],data[pos+3*plane]);
      if (near < 0) previous = j;
    }
    tiles.set(id, {rev, bytes});
  }
  // A brush can add tiles between the offer and GET, but never remove one
  // without changing the epoch (and therefore the URL).
  if (latest < revision) throw Error('Stale paint page');
  return tiles;
}

// Average premultiplied colour so a thin stroke isn't darkened by the
// transparent marble around it. The stored pixels use straight alpha.
export function sampleTile(source, out, id) {
  const [left, top] = previewCorner(id);
  for (let y = 0; y < PAINT_TILE; y += step) for (let x = 0; x < PAINT_TILE; x += step) {
    let r = 0, g = 0, b = 0, a = 0;
    for (let j = 0; j < step; j++) {
      let k = ((j + y) * PAINT_TILE + x) * 4;
      for (let i = 0; i < step; i++, k += 4) {
        const w = source[k + 3];
        r += source[k] * w;
        g += source[k + 1] * w;
        b += source[k + 2] * w;
        a += w;
      }
    }
    let at = ((top + y / step) * width + left + x / step) * 4;
    out[at++] = a ? Math.round(r / a) : 0;
    out[at++] = a ? Math.round(g / a) : 0;
    out[at++] = a ? Math.round(b / a) : 0;
    out[at++] = Math.round(a / (step * step));
  }
}

// Interpolate across tile boundaries, including the seam at the walkway.
// One sample per 2x2 block keeps the first frame cheap. Weight by alpha
// to keep a faint line bright against clear stone.
export function showPreview(paint, grid) {
  if (grid.length !== PREVIEW_BYTES) throw Error('Incomplete paint preview');
  for (let id = 0; id < PAINT_TILES; id++) {
    if (paint.tiles.has(id)) continue;
    const [left, top] = previewCorner(id);
    let coverage = 0;
    for (let y = top; y < top + samples; y++)
      for (let x = left; x < left + samples; x++) coverage |= grid[(y * width + x) * 4 + 3];
    if (!coverage) continue;
    const bytes = new Uint8ClampedArray(pixels * 4), tile = new Uint32Array(bytes.buffer);
    for (let y = 0; y < PAINT_TILE; y += 2) {
      const v = Math.max(0, Math.min(width - 1, top + (y+1) / step - .5));
      const row = Math.floor(v), fy = v - row;
      for (let x = 0; x < PAINT_TILE; x += 2) {
        const u = Math.max(0, Math.min(width - 1, left + (x+1) / step - .5));
        const col = Math.floor(u), fx = u - col;
        const a = (row * width + col) * 4, b = col + 1 < width ? a + 4 : a;
        const c = row + 1 < width ? a + width * 4 : a, d = c + b - a;
        const wa = (1-fx)*(1-fy)*grid[a+3], wb = fx*(1-fy)*grid[b+3];
        const wc = (1-fx)*fy*grid[c+3], wd = fx*fy*grid[d+3], alpha = wa + wb + wc + wd;
        if (!alpha) continue;
        const i = y * PAINT_TILE + x;
        for (let k = 0; k < 3; k++)
          bytes[4*i+k] = (wa*grid[a+k] + wb*grid[b+k] + wc*grid[c+k] + wd*grid[d+k]) / alpha;
        bytes[4*i+3] = alpha;
        tile[i+1] = tile[i+PAINT_TILE] = tile[i+PAINT_TILE+1] = tile[i];
      }
    }
    // Revision zero is display-only. Even the earliest real tile wins.
    paint.tiles.set(id, {rev: 0, bytes: new Uint8Array(bytes.buffer)});
  }
  paint.previewed = true;
  paint.generation++;
}

// Decode on the browser's image path. The exact regions still use the
// byte stream, so colour conversion only ever touches the soft preview.
async function previewGrid(url, signal) {
  signal.throwIfAborted();
  const image = new Image();
  image.crossOrigin = 'anonymous';
  image.fetchPriority = 'high';
  const abort = () => image.removeAttribute('src');
  const timer = setTimeout(abort, 3000);
  signal.addEventListener('abort', abort, {once:true});
  try {
    image.src = url;
    await image.decode();
    if (image.naturalWidth !== width || image.naturalHeight !== width) throw Error('Invalid paint preview');
    const canvas = new OffscreenCanvas(width, width);
    const context = canvas.getContext('2d');
    context.drawImage(image, 0, 0);
    return context.getImageData(0, 0, width, width).data;
  } finally {
    clearTimeout(timer);
    signal.removeEventListener('abort', abort);
  }
}

// Remember the old colours only for display. An incoming stroke, local
// prediction or wash immediately takes precedence over the transition.
export function mergeRegion(paint, index, tiles, now = performance.now()) {
  const detail = paint.detail;
  if (detail) {
    detail.arrived[index] = now;
    for (const [id, tile] of tiles) {
      const old = paint.tiles.get(id);
      if (old?.rev === 0) detail.tiles.set(id, {before:old.bytes, after:tile.bytes});
    }
  }
  paint.mergeTiles(tiles);
}

// A reconnect to the same server and scrub epoch can keep its last picture.
// Never carry an unconfirmed spray across a change of input session.
export function openBowl(previous, snapshot) {
  const base = snapshot?.slice(0, snapshot.lastIndexOf('/') + 1);
  if (base && previous?.base === base && (previous.restoredThrough || previous.regions)) {
    previous.expire(Infinity);
    previous.last = previous.fade = previous.detail = null;
    previous.loading = false;
    return previous;
  }
  const paint = new LocalBowlPaint();
  paint.base = base;
  if (differentBoot(previous?.base, base)) {
    previous.expire(Infinity);
    paint.beforeRestart = previous.tiles;
  }
  return paint;
}

// Bound memory and time *without progress*, rather than cutting off a
// healthy slow transfer at a deadline measured from the first byte.
async function download(url, limit, signal, retry = false, idle = 10000) {
  signal.throwIfAborted();
  const request = new AbortController();
  const abort = () => request.abort();
  signal.addEventListener('abort', abort, {once: true});
  let timer = setTimeout(abort, idle);
  try {
    const response = await fetch(url, {signal: request.signal, cache: retry ? 'reload' : 'force-cache'});
    if (!response.ok) throw Error('Paint HTTP ' + response.status);
    const reader = response.body.getReader();
    const data = new Uint8Array(limit);
    let length = 0;
    for (;;) {
      const {done, value} = await reader.read();
      if (done) return data.subarray(0, length);
      data.set(value, length);
      length += value.length;
      clearTimeout(timer);
      timer = setTimeout(abort, idle);
    }
  } catch (error) {
    abort();
    throw error;
  } finally {
    clearTimeout(timer);
    signal.removeEventListener('abort', abort);
  }
}

// A cache entry or a response can be incomplete. Validate before returning
// and bypass the cache on the second try.
async function readPart(url, limit, signal, decode, idle) {
  for (const retry of [false, true]) {
    try {
      const bytes = await download(url, limit, signal, retry, idle);
      if (!signal.aborted) return await decode(bytes);
    } catch {
      if (signal.aborted) break;
    }
  }
  return null;
}

async function loadPreview(url, revision, signal) {
  const path = 'preview/' + revision;
  if (globalThis.Image?.prototype.decode && globalThis.OffscreenCanvas) {
    try {
      return await previewGrid(new URL(path + '.webp', url), signal);
    } catch { /* No native encoder or decoder. Use the raw grid. */ }
  }
  return readPart(new URL(path, url), PREVIEW_BYTES, signal, data => {
    if (data.length !== PREVIEW_BYTES) throw Error('Incomplete paint preview');
    return data;
  }, 3000);
}

async function matchesRegion(tiles, page, expected) {
  try {
    const raw = regionBytes(tiles, page);
    if (!raw) return false;
    const digest = new Uint8Array(await crypto.subtle.digest('SHA-256', raw));
    return Array.from(digest, byte => byte.toString(16).padStart(2, '0')).join('') === expected;
  } catch { return false; }
}

// Choose the smallest offered update whose cutoff still exists in our
// copy. Its unchanged tiles are just candidates until the whole page
// matches the current server, even if no revision number changed on boot.
function olderPatch(source, [index, version, count], options, digest) {
  if (!source || !digest || !globalThis.crypto?.subtle) return;
  const tiles = new Map(), stamps = new Set();
  for (const id of pageTiles[index]) {
    const tile = source.get(id);
    if (!(tile?.rev > 0)) continue;
    if (tile.rev >= version) return;
    stamps.add(tile.rev);
    tiles.set(id, tile);
  }
  for (const [since, changed] of options) {
    if (stamps.has(since) && tiles.size + changed >= count)
      return {tiles, since, changed, digest};
  }
}

// A sparse revision names a complete cached region plus the tiles
// changed since it. A reconnect can already have that base in memory.
// Validate both parts before publishing either. If the server has moved
// on, fetch a self-contained page from the ordinary address.
async function readRegion(url, page, paint, signal, older) {
  const [index, version, count, since, oldCount, changed] = page;
  // Allow a concurrent stroke to grow the response up to this page's
  // actual capacity. Only the four corners need space for 64 tiles.
  const capacity = pageTiles[index]?.length;
  if (!capacity) return;
  const request = (path, revision, n, after = 0) =>
    readPart(new URL('page/' + index + '/' + path, url), capacity * RECORD_BYTES, signal,
      data => unpackPage(data, [index, revision, n], after));
  if (older) {
    const patch = await request('since/' + older.since + '/' + version, version, older.changed, older.since);
    if (patch && !signal.aborted) {
      for (const [id, tile] of patch) older.tiles.set(id, tile);
      // The patch has already arrived. Give WebCrypto time to run during
      // a busy rejoin before paying for a second, full-region transfer.
      if (await headStart(matchesRegion(older.tiles, page, older.digest), 750)) return older.tiles;
    }
    if (signal.aborted) return;
  } else if (since) {
    const retained = paint.regions[index] >= since || paint.restoredThrough >= since;
    const base = retained ? null : await request(since, since, oldCount);
    if (base?.size >= count && [...base.values()].some(tile => tile.rev >= version)) return base;
    if (base || retained) {
      const patch = await request('since/' + since + '/' + version, version, changed, since);
      if (patch && retained) return patch;
      if (patch) {
        for (const [id, tile] of patch)
          if ((base.get(id)?.rev || 0) < tile.rev) base.set(id, tile);
        if (base.size >= count) return base;
      }
    }
  }
  return request(version, version, count);
}

async function headStart(request, ms) {
  let timer;
  try {
    return await Promise.race([request, new Promise(resolve => { timer = setTimeout(resolve, ms); })]);
  } finally { clearTimeout(timer); }
}

// Replay missed waves on private copies. Only an exact digest can accept
// a candidate, including the revision at which each tile settled.
function* candidateRegions(source, [index, version, count], washes) {
  const tiles = new Map();
  let latest = 0;
  for (const id of pageTiles[index]) {
    const tile = source.get(id);
    if (!tile || tile.rev === 0) continue;
    if (!(tile.bytes instanceof Uint8Array) || tile.bytes.length !== pixels * 4 ||
        !Number.isSafeInteger(tile.rev) || tile.rev < 1 || tile.rev > version) return;
    tiles.set(id, tile);
    latest = Math.max(latest, tile.rev);
  }
  if (tiles.size !== count) return;
  if (latest === version) {
    yield tiles;
    return;
  }
  const pass = new BowlPaint();
  for (const [id, {rev, bytes}] of tiles) pass.tiles.set(id, {rev, bytes:new Uint8Array(bytes)});
  if (washes.includes(version)) {
    for (const rev of washes) {
      if (rev <= latest || rev > version) continue;
      pass.revision = rev - 1;
      pass.weather();
      if (pass.revision !== rev) return;
    }
    yield pass.tiles;
    return;
  }
  // A checkpoint has pixels but no history. On an idle roof the last
  // changes can be consecutive waves. Each extra pass moves the earlier
  // washes back one revision, leaving the original dry tiles alone.
  for (let n = 1; n <= Math.min(5, version - latest); n++) {
    if (n > 1) {
      for (const tile of pass.tiles.values()) if (tile.rev > latest) tile.rev--;
    }
    pass.revision = version - 1;
    pass.weather();
    if (pass.revision !== version) return;
    yield pass.tiles;
  }
}

// Keep old pixels off the surface until the server vouches for the
// entire region. A missing digest, damaged record or older browser simply
// leaves that region to the normal loader.
async function verifyRegions(pages, digests, previous, cache, base, washes, signal) {
  if (!Array.isArray(digests) || !globalThis.crypto?.subtle) return;
  const verified = new Map();
  let checking = true;
  const work = pages.map(async page => {
    if (signal.aborted) return;
    const [index, , , since, oldCount, , baseDigest] = page;
    const candidates = [[page, digests[index]]];
    if (baseDigest) candidates.push([[index,since,oldCount],baseDigest]);
    for (const [entry, expected] of candidates) {
      const source = previous || cache?.candidate?.(base, entry);
      if (!source || !expected) continue;
      try {
        for (const tiles of candidateRegions(source, entry, washes)) {
          const matches = await matchesRegion(tiles, entry, expected);
          if (!checking || signal.aborted) return;
          if (!matches) continue;
          verified.set(index, {version:entry[1], tiles});
          return;
        }
      } catch { /* The server can still send this region. */ }
    }
  });
  // A busy browser can finish most of its checks within the budget.
  // Only the outstanding regions need to fall back to the network.
  await headStart(Promise.all(work), 150);
  checking = false;
  return verified;
}

export async function loadBowl(socket, paint, {snapshot, pages, digests, washes, patches}, signal, platform = true, prepared) {
  if (signal.aborted) return;
  const send = message => {
    if (!signal.aborted && socket.readyState === 1) socket.send(JSON.stringify(message));
  };
  const previous = paint.beforeRestart;
  delete paint.beforeRestart;
  const streaming = snapshot && Array.isArray(pages) && pages.length > 0;
  const ready = {type: 'bowl-wash-ready', strokes: true, platform, snapshot: streaming ? snapshot : undefined};
  send(ready);
  if (!snapshot) return;
  const url = new URL('.' + snapshot, socket.url);
  url.protocol = url.protocol === 'wss:' ? 'https:' : 'http:';
  if (!streaming) {
    // During a rolling deploy an older server still offers the JSON file
    // and keeps sending the same tiles on the socket until acknowledged.
    try {
      const response = await fetch(url, {signal});
      if (!response.ok) return;
      const rows = await response.json();
      if (signal.aborted) return;
      const revision = paint.restore(rows);
      if (revision) send({type: 'bowl-restored', snapshot, revision});
    } catch { /* The socket continues. */ }
    return;
  }

  const revision = Number(snapshot.slice(snapshot.lastIndexOf('/') + 1));
  const loaded = [], queue = [], bases = new Map();
  const base = new URL('.', url).href;
  // This read starts before the connection. Never let blocked storage
  // hold up a cold join or let a late read replace a new room's paint.
  const cache = prepared && await headStart(prepared, 120);
  if (signal.aborted) return;
  const recent = Array.isArray(washes) ? washes.slice(-5).filter(Number.isSafeInteger) : [];
  const source = previous || (paint.regions || paint.restoredThrough ? paint.tiles : null);
  const check = previous || cache?.restarting?.(base) ? pages : pages.filter(([index, version]) =>
    recent.includes(version) && version > (paint.restoredThrough || 0) && version > (paint.regions?.[index] || 0));
  const verified = check.length && (source || cache)
    ? await verifyRegions(check, digests, source, cache, base, recent, signal) : null;
  if (signal.aborted) return;
  // A dropped connection can interrupt the transfer between any two
  // regions. Keep the confirmed pixels as long as the epoch matches.
  paint.regions ??= new Float64Array(PAGE_COUNT);
  for (const page of pages) {
    const [index, version] = page;
    const retained = version <= paint.restoredThrough || version <= paint.regions[index];
    const checked = verified?.get(index);
    const cached = !retained && (checked || cache?.read(base, page));
    if (checked?.version === version) cache?.write(page, checked.tiles);
    if (cached && cached.version > paint.regions[index]) {
      paint.mergeTiles(cached.tiles);
      paint.regions[index] = cached.version;
      if (cached.version < version) bases.set(index, cached.tiles);
    }
    if (retained || cached?.version === version) loaded.push(index);
    else queue.push(page);
  }
  let failures = 0, confirmed = 0, lastReady = performance.now(), lanes = 4;
  paint.loading = true;
  function finish() {
    paint.loading = false;
    if (!paint.detail) return;
    const {arrived} = paint.detail;
    paint.detail.finished = performance.now();
    // Release feathered edges even when the socket must repair a neighbour.
    for (let i=0; i<arrived.length; i++)
      if (arrived[i] === Infinity) arrived[i] = paint.detail.finished;
  }
  signal.addEventListener('abort', finish, {once:true});
  function startDetail() {
    if (paint.fade) return;
    const arrived = new Float64Array(PAGE_COUNT).fill(-Infinity);
    for (const [index] of pages) arrived[index] = Infinity;
    for (const index of loaded) arrived[index] = -Infinity;
    paint.detail = {arrived, tiles:new Map()};
  }
  // With just one hole in a saved surface the exact region is already
  // the next request. Skip a whole-bowl preview and its extra round trip.
  if (!paint.restoredThrough && queue.length - bases.size > 1) {
    if (paint.previewed) startDetail();
    else {
      // A stalled preview mustn't delay the area under the brush.
      const preview = loadPreview(url, revision, signal).then(grid => {
        if (!grid || signal.aborted || !paint.loading) return;
        showPreview(paint, grid);
        startDetail();
      });
      await headStart(preview, 350);
    }
  }

  async function fetchRegion() {
    const page = nextRegion(queue, paint.focus), [index, version, , since] = page;
    const hasBase = since && (paint.regions[index] >= since || paint.restoredThrough >= since);
    const older = !hasBase && patches?.[index] &&
      olderPatch(source || cache?.candidate?.(base, page), page, patches[index], digests?.[index]);
    const part = await readRegion(url, page, paint, signal, older);
    if (!part) { failures++; return; }
    if (signal.aborted) return;
    // A wave temporarily needs the other texture half. Resume sharpening
    // later arrivals as soon as the water has finished with it.
    if (paint.previewed && !paint.detail && !paint.restoredThrough) startDetail();
    mergeRegion(paint, index, part);
    if (cache) {
      // Cache HTTP pixels alone, never the composited local preview.
      const prior = bases.get(index);
      if (prior) for (const [id, tile] of part)
        if ((prior.get(id)?.rev || 0) < tile.rev) prior.set(id, tile);
      cache.write(page, prior || part);
    }
    paint.regions[index] = version;
    loaded.push(index);
    // Confirm the focal patch immediately. The room can replay live
    // strokes on it while the rest of the raster is still in flight.
    const now = performance.now();
    if (loaded.length < pages.length && (!confirmed || now-lastReady >= 250)) {
      send({...ready, pages:loaded.slice(confirmed)});
      confirmed = loaded.length;
      lastReady = now;
    }
  }
  async function fetchPages() {
    while (!signal.aborted && queue.length && failures < 3) await fetchRegion();
  }
  // Give the first region the connection to itself for up to one
  // 100 kB transfer at 2 Mbps. A cache hit releases the other lanes at once.
  if (!signal.aborted && queue.length) {
    const start = performance.now(), count = loaded.length;
    const first = fetchRegion();
    await headStart(first, 450);
    // A cache hit or fast link can serve several pages between frames.
    // Keep a cold, bandwidth-limited join responsive to turns.
    if (loaded.length > count && performance.now()-start < 250) lanes = 12;
    await Promise.all([first.then(fetchPages), ...Array.from({length:Math.min(lanes-1,queue.length)}, fetchPages)]);
  }
  if (signal.aborted) return;
  signal.removeEventListener('abort', finish);
  finish();
  cache?.commit(base);
  if (loaded.length === pages.length) {
    paint.restoredThrough = revision;
    send({type: 'bowl-restored', snapshot, revision});
  } else {
    send({type: 'bowl-resume', snapshot, pages: loaded});
  }
}
