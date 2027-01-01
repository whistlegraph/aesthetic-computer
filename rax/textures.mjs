// 🖼️ Where textures come from. A texture is named, and the name says what
// makes it:
//
//   #code          a painting, by its short code (fetched once, kept)
//   $code          a KidLisp piece, running: stepped and sent up as it goes
//   $code:still    a KidLisp piece run a moment and then held (cached)
//   $code:64       either, at a fixed size (pixels a side) and not by distance
//   $code:skin     a piece worn by a body: painted over white, so the body's
//                  ink shows wherever the piece has painted nothing
//   url:https://…  any picture
//   fn:name        a picture drawn by a function `register`ed under that name
//
// Models carry a texture's key (`keyOf(name)`, a small number, the same in
// every model). The projector asks `resolve(key)` for its layer each time it
// draws a triangle wearing it: -1 until the picture is there, and the asking
// is what starts it. Once a frame `tick` steps what is running and sends
// what changed, inside a budget of milliseconds and bytes, nearest first.
//
// 📏 Level of detail (as screen-lod.mjs does for screens): how far off a
// texture is seen (`hint`) picks its size and how often it steps. A texture
// out of sight is not stepped; one not drawn for a while gives up its layer.
//
// The GPU side is the host's (lens-host.mjs `texture(layer, picture)`), and
// the loaders are passed in, so this runs under node for its tests.

import { joinPatchNight, joinPatchQr, labelFuzz } from './hud.mjs';
import { raxMarkTiny } from './rax-mark.mjs';
import { keyOf, nameOf } from './texture-keys.mjs';
import { TRAMP_SIDE, trampTexture } from './videotramp.mjs';
export { keyOf, nameOf };

// Size (pixels a side) and steps a second, by how far off it is seen (metres).
export const TEXTURE_TIERS = [
  { within: 3, size: 256, hz: 30 },
  { within: 8, size: 128, hz: 20 },
  { within: 20, size: 64, hz: 12 },
  { within: 45, size: 32, hz: 6 },
  { within: Infinity, size: 16, hz: 2 },
];
export const tierOf = (distance) => TEXTURE_TIERS.find((t) => distance < t.within) || TEXTURE_TIERS.at(-1);
const UNHINTED = 5; // (a texture nobody says the distance of is taken to be this near: 128 a side, 20 a second)
const STILL_FRAMES = 30; // (a held piece runs this long first, so what it builds up is there)

// What a name asks for: { kind, ref, still, size }.
export function parseName(name) {
  const [head, ...options] = String(name).split(':');
  if (head === 'url') return { kind: 'url', ref: String(name).slice(4), still: true, size: 0 };
  if (head === 'fn') return { kind: 'fn', ref: options[0] || '', still: false, size: Number(options[1]) || 0 };
  const still = options.includes('still'), size = Number(options.find((o) => /^\d+$/.test(o))) || 0;
  if (head.startsWith('#')) return { kind: 'painting', ref: head.slice(1), still: true, size };
  if (head.startsWith('$')) return { kind: 'kidlisp', ref: head.slice(1), still, size, ...(options.includes('skin') && { skin: true }) };
  return { kind: 'unknown', ref: head, still: true, size };
}

// Map the entire badge above the .925 m torso ring, where the back
// starts rounding under the hips. Leave the QR square in rest space.
export const SHIRT = { width: .41, center: 1.114, margin: 12 };
export function shirtCode(cells) {
  const span = cells.length + 2 * SHIRT.margin;
  const paint = (pixels, w, h) => {
    pixels.fill(255);
    for (let y = 0; y < h; y++) {
      const row = cells[Math.floor((y + .5) * span / h) - SHIRT.margin];
      if (!row) continue;
      for (let x = 0; x < w; x++) {
        if (!row[Math.floor((x + .5) * span / w) - SHIRT.margin]) continue;
        const i = 4 * (y * w + x);
        pixels[i] = pixels[i + 1] = pixels[i + 2] = 0;
      }
    }
  };
  paint.still = true;
  return paint;
}

// Rasterize the HUD invite in module coordinates once per shirt colour.
function shirtBadge(pixels, w, h, size) {
  const span = size + 2 * SHIRT.margin;
  const qr = joinPatchQr({ length: size }), mark = raxMarkTiny({ suffix: '.ac' });
  const { plate, sides } = joinPatchNight;
  const left = SHIRT.margin - qr.marginX - 1, top = SHIRT.margin - qr.margin - 1;
  // The waist tapers. Inset the label and shorten its rows to keep
  // all of the mark on the rear faces, clear of the hips.
  const label = top + qr.size + 2.5;
  const rect = (x, y, width, height, ink) => {
    if (y >= label) {
      x = (qr.width + 2) * .1 + x * .8;
      width *= .8;
      y = label + (y - label) * .6;
      height *= .6;
    }
    const x0 = Math.round((left + x) * w / span), x1 = Math.round((left + x + width) * w / span);
    const y0 = Math.round(y * h / span), y1 = Math.round((y + height) * h / span);
    for (let v = y0; v < y1; v++) for (let u = x0; u < x1; u++) {
      const i = (v * w + u) * 4;
      pixels[i] = ink >> 16; pixels[i + 1] = (ink >> 8) & 255; pixels[i + 2] = ink & 255;
    }
  };
  const frame = (y, rows) => {
    rect(0, y + 1, 1, rows, sides[0]);
    rect(qr.width + 1, y + 1, 1, rows, sides[1]);
    rect(1, y + rows + 1, qr.width, 1, sides[2]);
    rect(1, y, qr.width, 1, sides[3]);
  };
  frame(top, qr.size);
  const rows = mark.h + 2, inset = (qr.width - mark.w) / 2;
  frame(label, rows);
  rect(1, label + 1, qr.width, rows, plate);
  const quiet = [[inset - 1, 1, inset + mark.w + 2, rows]];
  for (const [x, y, n, ink] of labelFuzz(qr.width, rows, { plate, sides, quiet }))
    rect(1 + x, label + 1 + y, n, 1, ink);
  for (const p of mark.pixels)
    rect(1 + inset + p.x, label + 2 + p.y, 1, 1, parseInt(p.color.slice(1), 16));
}

// A coloured border is for a decal drawn over the fabric. On the tee the
// vertex colours tint the print itself, so leave the outside white.
export function backPatchEdge(size, torsoInk) {
  return (pixels, w, h) => {
    if (torsoInk == null) return shirtBadge(pixels, w, h, size);
    const span = size + 2 * SHIRT.margin, edge = size / 2 + 2;
    for (let y = 0; y < h; y++) {
      const v = (y + .5) / h - .5;
      const ink = typeof torsoInk === 'function' ? torsoInk([0, SHIRT.center - SHIRT.width * v, 0]) : torsoInk;
      const dy = Math.max(0, Math.abs(v) * span - edge);
      for (let x = 0; x < w; x++) {
        const dx = Math.max(0, Math.abs((x + .5) / w - .5) * span - edge);
        if (!dx && !dy) continue;
        const i = (y * w + x) * 4;
        const t = Math.min(1, Math.hypot(dx, dy) / 2);
        const blend = t * (2 - t);
        for (let c = 0; c < 3; c++) {
          const shirt = .8 * ((ink >> (16 - 8 * c)) & 255);
          pixels[i + c] += (shirt - pixels[i + c]) * blend;
        }
      }
    }
    shirtBadge(pixels, w, h, size);
  };
}

// host: { texture(layer, picture) → bytes } · layers, maxSize: the array's
// loaders: { kidlisp(code, { width, height }) → { step() → pixels, width, height },
//            painting(code, size) → picture, image(url, size) → picture }
export function createTextures({ host, layers = 64, maxSize = 256, loaders = {}, now = () => performance.now() } = {}) {
  const sources = new Map(); // key → source
  const resident = new Array(layers).fill(null); // layer → key
  const drawn = {}; // functions by name, for fn: textures
  const finishes = new Map();
  let frame = 0, destroyed = false;
  const totals = { uploads: 0, bytes: 0, steps: 0, stepMs: 0, evictions: 0 };
  // 🎛️ Overrides for the bench: a size or a rate for all, still for all, or no budget.
  const config = { size: 0, hz: 0, still: false, budgetMs: 4, budgetBytes: 2 << 20, keepFrames: 120 };

  function source(key) {
    let s = sources.get(key);
    if (s) return s;
    const name = nameOf(key), want = parseName(name);
    s = { key, name, ...want, layer: -1, picture: null, runner: null, runnerSize: 0, state: 'new', usedAt: -1, dueAt: 0,
      distance: Infinity, hinted: -1, frames: 0, error: null };
    sources.set(key, s);
    return s;
  }
  const sizeOf = (s) => Math.min(maxSize, config.size || s.size || tierOf(s.hinted >= 0 && s.hinted >= frame - 1 ? s.distance : UNHINTED).size);
  const hzOf = (s) => config.hz || tierOf(s.hinted >= 0 && s.hinted >= frame - 1 ? s.distance : UNHINTED).hz;
  const stillOf = (s) => s.still || config.still;

  // A free layer, or the one used longest ago (not this frame's).
  function claim(s) {
    let at = resident.indexOf(null);
    if (at < 0) {
      let oldest = Infinity;
      for (let i = 0; i < layers; i++) {
        const o = sources.get(resident[i]);
        if (o && o.usedAt < frame && o.usedAt < oldest) { oldest = o.usedAt; at = i; }
      }
      if (at < 0) return -1; // every layer is on screen this frame
      const old = sources.get(resident[at]);
      old.layer = -1; old.latest = null; totals.evictions++;
    }
    resident[at] = s.key;
    s.layer = at;
    return at;
  }
  function send(s, picture) {
    if (s.layer < 0 && claim(s) < 0) return 0;
    s.latest = picture;
    const bytes = host?.texture?.(s.layer, picture, !!s.held) || 0;
    totals.uploads++; totals.bytes += bytes;
    return bytes;
  }

  // 🐅 A skin has no holes: a texel under half alpha is cut from its triangle
  // (lens-host.mjs), and the picture multiplies the ink. So a worn piece goes
  // up over white, in a buffer of its own (the piece reads its own pixels back).
  function worn(s, pixels) {
    if (!s.skin) return pixels;
    const out = s.coat?.length === pixels.length ? s.coat : (s.coat = new Uint8ClampedArray(pixels.length));
    for (let i = 0; i < pixels.length; i += 4) {
      const a = pixels[i + 3], bare = 255 - a;
      out[i] = (pixels[i] * a) / 255 + bare;
      out[i + 1] = (pixels[i + 1] * a) / 255 + bare;
      out[i + 2] = (pixels[i + 2] * a) / 255 + bare;
      out[i + 3] = 255;
    }
    return out;
  }

  async function load(s) {
    s.state = 'loading';
    try {
      const size = sizeOf(s);
      if (s.kind === 'painting') s.picture = await loaders.painting(s.ref, size);
      else if (s.kind === 'url') s.picture = await loaders.image(s.ref, size);
      else if (s.kind === 'kidlisp') {
        // Start the active interpreter first. Each instance consumes a random
        // seed at construction, including the CPU screen kept for fallback.
        if (!destroyed && s.name === trampTexture(s.ref) && size === TRAMP_SIDE && !stillOf(s) &&
            host?.device && host.pictures && host.textureScale && loaders.videotramp) {
          try {
            const gpu = await loaders.videotramp(host, s.ref);
            if (destroyed) gpu?.dispose();
            else s.gpu = gpu;
          } catch { /* Use the ordinary screen below. */ }
        }
        s.runner = await loaders.kidlisp(s.ref, { width: size, height: size });
        s.runnerSize = size;
      }
      else if (s.kind === 'fn') {
        if (!drawn[s.ref]) throw Error(`nothing registered as fn:${s.ref}`);
        const height=Math.min(maxSize,Math.max(1,Math.round(size/(drawn[s.ref].aspect || 1))));
        s.picture = { width: size, height, pixels: new Uint8ClampedArray(size * height * 4) };
      } else throw Error(`no texture source for ${s.name}`);
      s.state = 'ready';
      s.dirty = true;
    } catch (error) {
      s.gpu?.dispose();
      s.gpu = null;
      s.state = 'failed'; s.error = String(error?.message || error);
    }
  }

  return {
    config,
    keyOf,
    destroy() {
      destroyed = true;
      for (const s of sources.values()) {
        s.gpu?.dispose();
        s.gpu = null;
      }
    },
    picture(key) {
      const s = sources.get(key);
      return s?.layer >= 0 ? s.latest : null;
    },
    stillPictures() {
      return new Map([...sources.values()].filter(s => s.layer >= 0 && s.picture && (s.held || s.still))
        .map(s => [s.key, s.picture]));
    },
    register(name, fn) { drawn[name] = fn; },
    // Repaint from the original when a still texture's finish changes.
    finish(name, fn) {
      finishes.set(name, fn);
      for (const s of sources.values()) if (s.kind === 'fn' && s.ref === name) {
        s.held = false;
        s.dueAt = 0;
      }
    },
    // The projector's question: this texture's layer, or -1 (and it is asked for).
    resolve(key) {
      const s = source(key);
      s.usedAt = frame;
      if (s.state === 'new') load(s);
      return s.layer;
    },
    // How far off a texture is seen this frame (the nearest asking wins).
    hint(key, distance) {
      const s = source(key);
      if (s.hinted !== frame || distance < s.distance) { s.distance = distance; s.hinted = frame; }
    },
    // Once a frame, before drawing: step what is due, send what changed.
    tick(t = now()) {
      const started = now();
      let bytes = 0;
      const due = [...sources.values()].filter((s) => s.state === 'ready' && s.usedAt >= frame - 2)
        .sort((a, b) => a.distance - b.distance);
      for (const s of due) {
        if (now() - started > config.budgetMs || bytes > config.budgetBytes) break;
        if (s.kind === 'kidlisp') {
          // 🧊 Held (:still): run STILL_FRAMES frames, keep the last, send only that from then on.
          if (stillOf(s) && s.picture) { if (s.layer < 0) bytes += send(s, s.picture); continue; }
          // A new tier: a new runner at its size (the old picture shows until it is ready).
          if (!stillOf(s) && !(config.size || s.size) && sizeOf(s) !== s.runnerSize) { s.state = 'new'; s.runner = null; continue; }
          if (!stillOf(s) && t < s.dueAt) continue;
          const begun = now();
          if (s.gpu && !stillOf(s)) {
            try {
              if (s.gpu.failure) throw s.gpu.failure;
              // Leave both the previous picture and the interpreter untouched
              // until a slot and a layer are available. Never block the Bowl.
              if (s.gpu.pending >= 2 || (s.layer < 0 && claim(s) < 0)) continue;
              s.gpu.step(s.layer);
              s.latest = null;
              totals.steps++; totals.stepMs += now() - begun;
              s.frames++;
              s.dueAt = t + 1000 / hzOf(s);
              continue;
            } catch {
              s.gpu.dispose();
              s.gpu = null;
            }
          }
          const pixels = worn(s, s.runner.step());
          totals.steps++; totals.stepMs += now() - begun;
          s.frames++;
          s.dueAt = t + 1000 / hzOf(s);
          if (stillOf(s) && s.frames >= STILL_FRAMES) {
            s.picture = { width: s.runner.width, height: s.runner.height, pixels: pixels.slice() };
            if (!s.gpu) s.runner = null;
          }
          // Build a reduced-motion mat offscreen. Showing the first 30
          // frames of $berz would flash before the still is ready.
          if (s.still && !s.picture && s.name === trampTexture(s.ref, true)) continue;
          bytes += send(s, { width: s.runnerSize, height: s.runnerSize, pixels });
        } else if (s.kind === 'fn') {
          // (A function marked `still` draws once: its picture is kept and only sent again when its layer was given up.)
          if (s.held) { if (s.layer < 0) bytes += send(s, s.picture); continue; }
          if (drawn[s.ref].still) s.held = true;
          if (t < s.dueAt) continue;
          const p = s.picture, begun = now();
          const paint = drawn[s.ref];
          const changed = paint(p.pixels, p.width, p.height, t / 1000);
          if (changed !== false) finishes.get(s.ref)?.(p.pixels, p.width, p.height);
          totals.steps++; totals.stepMs += now() - begun;
          s.dueAt = t + 1000 / (config.hz || paint.hz?.(s.distance) || hzOf(s));
          if (changed !== false) s.frames++;
          if (changed !== false || (s.layer < 0 && s.frames)) bytes += send(s, p);
        } else if (s.picture && (s.dirty || s.layer < 0)) {
          bytes += send(s, s.picture);
          s.dirty = false;
        }
      }
      // Long unseen: the layer goes back (the picture is kept, so it comes back cheaply).
      for (const s of sources.values())
        if (s.layer >= 0 && s.usedAt < frame - config.keepFrames) { resident[s.layer] = null; s.layer = -1; s.latest = null; }
      frame++; // (what is asked and hinted from here is the next frame's)
      return bytes;
    },
    stats() {
      const all = [...sources.values()];
      return { ...totals, frame, layers: resident.filter((k) => k !== null).length, of: layers,
        live: all.filter((s) => s.layer >= 0 && s.usedAt >= frame - 2).length,
        failed: all.filter((s) => s.state === 'failed').map((s) => `${s.name}: ${s.error}`) };
    },
    sources: () => [...sources.values()].map(({ name, kind, state, layer, frames, distance, gpu }) =>
      ({ name, kind, state, layer, frames, distance, ...(gpu ? { backend: 'webgpu' } : {}) })),
  };
}
