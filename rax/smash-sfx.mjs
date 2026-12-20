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

// A gun's report, as samples: more than its shock. `pulse` alone is a crack a millisecond long, which a
// speaker gives as a tick. What makes a shot a shot is what follows it:
//   the jet    the gas still leaving the muzzle behind the shock, a roar of low noise that is gone in a
//              few hundredths of a second, longer and lower for a bigger charge;
//   the hollow the blast in the space it is fired in: it comes back off the ground and the walls close
//              by a few milliseconds apart, each return duller and weaker, which is a tube's or a room's
//              own note under the crack (a comb: its period is the way there and back);
//   the slaps  the far walls, tens of milliseconds on, and the last of it dying away.
// `grams` of TNT's worth at the muzzle, heard `metres` off. Pure: runs under node.
export function report(grams = 1.5, metres = 1.5, sr = 48000) {
  const p = pulse(grams / 1000, metres, sr), size = Math.cbrt(grams), seconds = .5 + .16 * size, n = Math.ceil(seconds * sr), d = new Float32Array(n), r = rng(11 + Math.round(grams * 10));
  d.set(p.samples.subarray(0, Math.min(n, p.samples.length)));
  // the jet: noise through two poles, lower for a bigger charge, let go fast
  const k = 1 - Math.exp((-2 * Math.PI * 1100) / size / sr), tau = .028 + .022 * size;
  let a = 0, b = 0;
  for (let i = 0; i < n; i++) { const t = i / sr; a += k * (r() * 2 - 1 - a); b += k * (a - b); d[i] += b * 5 * Math.min(1, .5 * size) * Math.exp(-t / tau) * Math.min(1, t / .0004); }
  // the hollow: three ways there and back, each its own length, each return duller than what it returns
  for (const [ms, back, dull] of [[5.3 + 1.4 * size, .62, .22], [8.9 + 1.1 * size, .5, .16], [13.7, .38, .12]]) {
    const D = Math.round((ms / 1000) * sr); let low = 0;
    for (let i = D; i < n; i++) { low += dull * (d[i - D] - low); d[i] += back * low; }
  }
  // the slaps: far walls, once each, and the tail let down to nothing
  const dry = d.slice();
  for (const [ms, level] of [[41, .34], [73, .22], [127, .15], [211, .09]]) { const D = Math.round((ms / 1000) * sr); for (let i = D; i < n; i++) d[i] += level * dry[i - D]; }
  // The direct crack has upper mids even on a small speaker. Add it after
  // the reflections so their build-up cannot swallow the leading edge.
  let low = 0;
  const cutoff = 1 - Math.exp(-2 * Math.PI * 1900 / sr);
  for (let i = 0; i < n; i++) {
    const white = r() * 2 - 1;
    low += cutoff * (white - low);
    const crack = (white - low) * Math.exp(-i / (sr * .008));
    d[i] = Math.tanh(d[i] * .9 + crack * .95) * Math.min(1, (n - i) / (.25 * n));
  }
  return d;
}

export class SmashSfx {
  // output(at, refDistance, end) borrows a spatial bus through the last sample.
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
    if (this.live >= this.most) return 0;
    const a = this.audio, t = a.currentTime, s = strike(blow);
    const modes = s.modes.slice(0, Math.min(this.perBlow, this.most - this.live));
    const tail = modes.reduce((end, m) => Math.max(end, Math.min(2.5, 6 * m.tau)), Math.max(.002, s.click.seconds) + .01);
    const out = this.output(at, 2, t + tail);
    if (!out) return 0;
    let used = 0;
    for (const m of modes) {
      if (this.live >= this.most || m.level < .004 || m.f > a.sampleRate * .45) break;
      const o = a.createOscillator(), g = a.createGain(), lasts = Math.min(2.5, 6 * m.tau);
      o.frequency.value = m.f; g.gain.setValueAtTime(m.level * this.master, t); g.gain.setTargetAtTime(0, t, m.tau);
      o.connect(g).connect(out); o.start(t); o.stop(t + lasts);
      this.live++; used++; o.onended = () => { this.live--; o.disconnect(); g.disconnect(); };
    }
    if (s.click.level > .004 && this.live < this.most) {
      // the click: noise as long as the touch, with nothing under what so short a blow can carry
      const src = a.createBufferSource(), hp = a.createBiquadFilter(), g = a.createGain(), lasts = Math.max(.002, s.click.seconds);
      src.buffer = this.noise(); hp.type = 'highpass'; hp.frequency.value = Math.min(9000, .25 / s.touch);
      g.gain.setValueAtTime(s.click.level * this.master, t); g.gain.exponentialRampToValueAtTime(1e-4, t + lasts);
      src.connect(hp).connect(g).connect(out); src.start(t, Math.random() * .4, lasts + .01);
      this.live++; used++; src.onended = () => { this.live--; src.disconnect(); hp.disconnect(); g.disconnect(); };
    }
    return used;
  }
  // A piece of a body landing (gore.mjs): flesh slaps, bone knocks. `size` its width in metres.
  gib({ bone = false, size = .2, speed = 4, on = 'concrete', seed = 1 }, at = null) {
    return this.hit({ body: bodyOf({ material: bone ? 'bone' : 'flesh', shape: 'block', size: [size, size * .6, size * .6], seed }), on, speed }, at);
  }
  // 🚁 A shard of something broken landing: a plate of `material`, `size` metres across (a drone's shell, its arms).
  shard({ material = 'steel', size = .12, speed = 6, on = 'concrete', seed = 1 }, at = null) {
    return this.hit({ body: bodyOf({ material, shape: 'plate', size: [size, size * .7, .004], seed }), on, speed }, at);
  }
  // A blast of `kg` at `at`, the listener `metres` from it: the shock itself, as a microphone takes it.
  blast({ kg = .5, metres = 10 }, at = null) {
    const a = this.audio, p = pulse(kg, metres, a.sampleRate), buf = a.createBuffer(1, p.samples.length, a.sampleRate);
    buf.getChannelData(0).set(p.samples);
    const src = a.createBufferSource(), hp = a.createBiquadFilter(), g = a.createGain();
    src.buffer = buf; hp.type = 'highpass'; hp.frequency.value = 65; g.gain.value = this.master;
    const now = a.currentTime, out = this.output(at, 2, now + buf.duration);
    if (!out) return p;
    src.connect(hp).connect(g).connect(out);
    src.onended = () => { src.disconnect(); hp.disconnect(); g.disconnect(); };
    src.start(now);
    return p;
  }
  // A gun: its muzzle blast is a small charge, a gram or two of TNT's worth for a rifle.
  // (Its whole report, made once for each charge and kept: the shock, the jet behind it, the hollow of the space and its slaps.)
  // A squeeze shapes the tone and the tail. The crack starts at full gain.
  shot({ grams = 1.5, metres = 2, level = .6, dyn = null } = {}, at = null) { // (`level`: a gun fired many times a second is turned down, its reports lying over one another)
    const a = this.audio, key = `${grams}:${metres}`, kept = (this.reports ||= new Map());
    let buf = kept.get(key);
    if (!buf) { const d = report(grams, metres, a.sampleRate); buf = a.createBuffer(1, d.length, a.sampleRate); buf.getChannelData(0).set(d); kept.set(key, buf); }
    const src = a.createBufferSource(), hp = a.createBiquadFilter(), g = a.createGain();
    src.buffer = buf; src.playbackRate.value = .97 + Math.random() * .06; // (no two shots quite the same)
    hp.type = 'highpass'; hp.frequency.value = 45;
    const t = a.currentTime, levelAtEar = this.master * level * 1.8;
    let last = hp;
    if (dyn) {
      const speed = Math.max(0, Math.min(1, dyn.speed ?? 1)), press = Math.max(0, Math.min(1, dyn.press ?? 1)), peak = levelAtEar * (.85 + .1 * speed + .15 * press);
      const lp = a.createBiquadFilter(); lp.type = 'lowpass'; lp.frequency.value = Math.min(a.sampleRate * .45, 6200 + 9000 * speed); lp.Q.value = .5;
      hp.connect(lp); last = lp;
      g.gain.setValueAtTime(peak, t);
      this.lastShot = { g, peak, t: t + .035 };
    } else g.gain.value = levelAtEar;
    const out = this.output(at, 4, t + buf.duration / src.playbackRate.value);
    if (!out) return buf;
    src.connect(hp); last.connect(g).connect(out);
    src.onended = () => { src.disconnect(); hp.disconnect(); if (last !== hp) last.disconnect(); g.disconnect(); };
    src.start(t);
    return buf;
  }
  // The trigger's pressure now (0 to 1), a frame after a shot with `dyn`: the tail follows it. Held, it rings on; let back, it is let down.
  hold(pressure, breakAt = .62) {
    const s = this.lastShot, t = this.audio.currentTime;
    if (!s || t < s.t) return;
    if (t - s.t > 1) { this.lastShot = null; return; }
    const k = Math.max(0, Math.min(1, pressure / breakAt));
    s.g.gain.cancelScheduledValues(t); s.g.gain.setTargetAtTime(s.peak * (.18 + .82 * k), t, .045);
  }
}
export { MATERIALS, AIR, reflected };
