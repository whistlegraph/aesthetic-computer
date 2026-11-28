// 🔊 Smash, as it happens: one collision, blast or shot of the world's, voiced
// on the page. smash.mjs is the physics (what a struck thing's modes are, how
// long two things touch, how loud a mode is in pascals); this turns one such
// moment into a handful of oscillators and a click, cheaply enough for a frame.
// Nothing here knows the game: the page hands in its AudioContext and a way to
// place a sound (`output(at)` → a node, as sfx.mjs `positionedOutput` gives),
// and calls hit, gib, blast or shot when its own simulation says so.
//
//   strike    one blow as numbers: the modes it sets ringing (frequency, level
//             0…1, seconds to die away) and its click. Pure: runs under node.
//   pulse     a blast's pressure at the ear as samples: the shock, the suction
//             behind it (Friedlander, with Kinney & Graham's peak and length),
//             flattened as a microphone flattens it. Pure.
//   SmashSfx  plays them. No more than `most` voices at once; the quietest of
//             a blow's modes are the first not to be sung.
//
// A body keeps its modes once drawn (they are stored on it), so a gib, a
// crate or a shell case sounds like itself every time it lands: make each
// with `bodyOf` once and keep it.
import { voices, touchOf, kinneyGraham, reflected, MATERIALS, AIR } from './smash.mjs';

const rng = (seed) => () => { seed = (seed + 0x6d2b79f5) | 0; let t = Math.imul(seed ^ (seed >>> 15), 1 | seed); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
// A level for a pressure: 20 Pa (120 dB, a hard clang a metre off) is full, and it falls as the 0.6 power,
// which is roughly how loudness goes, so a tick and a clang can share a mix.
export const FULL = 20;
export const levelOf = (pa) => Math.min(1, (pa / FULL) ** .6);

// A thing that can be struck: its material, its shape (plate, block, shell) and its size in metres.
export function bodyOf({ material = 'steel', shape = 'block', size = [.1, .1, .1], thick = null, seed = 1 }) {
  const [a, b, c] = [...size].sort((p, q) => q - p), M = MATERIALS[material];
  if (!M) throw new Error(`smash-sfx: no material "${material}"`);
  const h = thick ?? c, skin = 2 * (a * b + a * c + b * c);
  const m = shape === 'block' ? M.rho * a * b * c : shape === 'shell' ? M.rho * skin * h : M.rho * a * b * h;
  return { material, shape, long: a, wide: b, h, area: shape === 'shell' ? skin : a * b, m, r: Math.max(h, .45 * Math.cbrt(a * b * c)), whole: shape === 'shell', seed };
}

// One blow: `body` landing on `on` (a material) or on `struck` (another body) at `speed` m/s.
// → { modes: [{ f, level, tau }] loudest first, click: { level, seconds }, touch }, as heard a metre off.
export function strike({ body, struck = null, on = 'concrete', speed = 3, impulse = null }) {
  const other = struck ? struck.material : on, touch = touchOf(body, other, speed), j = impulse ?? body.m * 1.4 * speed;
  const v = voices({ kind: 'hit', body: 0, struck: struck ? 1 : -1, impulse: j, speed, touch }, [body, struck], 1, rng(body.seed ?? 1));
  return { touch, modes: v.modes.map((m) => ({ f: m.f, level: levelOf(m.pa), tau: m.tau })).sort((p, q) => q.level - p.level), click: { level: levelOf(v.click.pa * Math.min(1, (touch * 24000) ** 2)), seconds: 2 * touch } };
}

// A blast of `kg` TNT heard `metres` off, as `sr` samples a second: peak 1 is the microphone's limit
// (128 dB). The wave is Friedlander's, p·(1 − t/T)·e^(−b·t/T), run on to five lengths so the suction is in it.
export function pulse(kg, metres, sr = 48000, mic = 128) {
  const { peak, positive } = kinneyGraham(kg, Math.max(.5, metres)), z = Math.max(.2, metres / Math.cbrt(kg)), b = 5.2777 * z ** -1.1975, top = 2e-5 * 10 ** (mic / 20);
  const n = Math.max(8, Math.ceil(5 * positive * sr)), out = new Float32Array(n);
  for (let i = 0; i < n; i++) { const u = i / sr / positive; out[i] = Math.tanh(peak * (1 - u) * Math.exp(-b * u) * Math.min(1, (n - i) / (.2 * n)) / top); }
  return { samples: out, peakPa: peak, seconds: positive, clipped: peak > top };
}

export class SmashSfx {
  // audio: the page's AudioContext. output(at): the node a sound at { x, y, z } goes to.
  constructor(audio, { output = () => audio.destination, most = 48, master = .5, perBlow = 6 } = {}) {
    Object.assign(this, { audio, output, most, master, perBlow, live: 0, hiss: null });
  }
  // half a second of noise, made once: every click is a short piece of it
  noise() {
    if (this.hiss) return this.hiss;
    const a = this.audio, buf = a.createBuffer(1, a.sampleRate / 2, a.sampleRate), d = buf.getChannelData(0), r = rng(9);
    for (let i = 0; i < d.length; i++) d[i] = r() * 2 - 1;
    return (this.hiss = buf);
  }
  // A blow, placed at `at`. Returns how many voices it used.
  hit(blow, at = null) {
    const a = this.audio, t = a.currentTime, s = strike(blow), out = this.output(at);
    let used = 0;
    for (const m of s.modes.slice(0, this.perBlow)) {
      if (this.live >= this.most || m.level < .004 || m.f > a.sampleRate * .45) break;
      const o = a.createOscillator(), g = a.createGain(), lasts = Math.min(2.5, 6 * m.tau);
      o.frequency.value = m.f; g.gain.setValueAtTime(m.level * this.master, t); g.gain.setTargetAtTime(0, t, m.tau);
      o.connect(g).connect(out); o.start(t); o.stop(t + lasts);
      this.live++; used++; o.onended = () => { this.live--; };
    }
    if (s.click.level > .004 && this.live < this.most) {
      // the click: noise as long as the touch, with nothing under what so short a blow can carry
      const src = a.createBufferSource(), hp = a.createBiquadFilter(), g = a.createGain(), lasts = Math.max(.002, s.click.seconds);
      src.buffer = this.noise(); hp.type = 'highpass'; hp.frequency.value = Math.min(9000, .25 / s.touch);
      g.gain.setValueAtTime(s.click.level * this.master, t); g.gain.exponentialRampToValueAtTime(1e-4, t + lasts);
      src.connect(hp).connect(g).connect(out); src.start(t, Math.random() * .4, lasts + .01);
      this.live++; used++; src.onended = () => { this.live--; };
    }
    return used;
  }
  // A piece of a body landing (gore.mjs): flesh slaps, bone knocks. `size` its width in metres.
  gib({ bone = false, size = .2, speed = 4, on = 'concrete', seed = 1 }, at = null) {
    return this.hit({ body: bodyOf({ material: bone ? 'bone' : 'flesh', shape: 'block', size: [size, size * .6, size * .6], seed }), on, speed }, at);
  }
  // A blast of `kg` at `at`, the listener `metres` from it: the shock itself, as a microphone takes it.
  blast({ kg = .5, metres = 10 }, at = null) {
    const a = this.audio, p = pulse(kg, metres, a.sampleRate), buf = a.createBuffer(1, p.samples.length, a.sampleRate);
    buf.getChannelData(0).set(p.samples);
    const src = a.createBufferSource(), hp = a.createBiquadFilter(), g = a.createGain();
    src.buffer = buf; hp.type = 'highpass'; hp.frequency.value = 65; g.gain.value = this.master;
    src.connect(hp).connect(g).connect(this.output(at)); src.start();
    return p;
  }
  // A gun: its muzzle blast is a small charge, a gram or two of TNT's worth for a rifle.
  shot({ grams = 1.5, metres = 2 } = {}, at = null) { return this.blast({ kg: grams / 1000, metres }, at); }
}
export { MATERIALS, AIR, reflected };
