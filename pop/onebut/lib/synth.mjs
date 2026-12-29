// synth.mjs — the band the onebut tunes are played by. Additive voices,
// noise drums, a hole kick with its duck, a room and a limiter, all in
// plain JS. A voice renders into a named layer (a stereo pair of
// Float32Arrays) at an exact sample, so bar 1 beat 1 is sample 0.

import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { renderBell } from "../../lib/bell.mjs";

export const SR = 44100, TAU = Math.PI * 2;
const STEPS = { c: 0, d: 2, e: 4, f: 5, g: 7, a: 9, b: 11 };
export function midi(n) {
  if (typeof n === "number") return n;
  const [, l, acc, oct] = n.match(/^([a-g])(#|b)?(-?\d)$/);
  return STEPS[l] + (acc === "#" ? 1 : acc === "b" ? -1 : 0) + (Number(oct) + 1) * 12;
}
export const hz = (n) => 440 * 2 ** ((midi(n) - 69) / 12);
const ease = (x) => (x <= 0 ? 0 : x >= 1 ? 1 : 0.5 - 0.5 * Math.cos(Math.PI * x));
const pans = (pan) => [Math.cos(((pan + 1) * Math.PI) / 4), Math.sin(((pan + 1) * Math.PI) / 4)];

// An RBJ biquad as a closure: "lp", "hp", or "bp" (0 dB at the centre).
function filter(type, f, q = 0.707) {
  const w = (TAU * f) / SR, al = Math.sin(w) / (2 * q), c = Math.cos(w), a0 = 1 + al;
  const [b0, b1, b2] = type === "lp" ? [(1 - c) / 2, 1 - c, (1 - c) / 2]
    : type === "hp" ? [(1 + c) / 2, -(1 + c), (1 + c) / 2] : [al, 0, -al];
  const a1 = -2 * c, a2 = 1 - al;
  let x1 = 0, x2 = 0, y1 = 0, y2 = 0;
  return (x) => {
    const y = (b0 * x + b1 * x1 + b2 * x2 - a1 * y1 - a2 * y2) / a0;
    x2 = x1; x1 = x; y2 = y1; y1 = y;
    return y;
  };
}

// `len` seconds of file, of which `loop` is the loop: no voice may start
// at or after `loop`, and nothing is held past it. Tails only decay.
export function band({ len, loop, seed, bellDir }) {
  const N = Math.round(len * SR), layers = {}, duck = new Float32Array(N).fill(1), bells = new Map();
  let s = seed >>> 0 || 1;
  const rng = () => { s ^= s << 13; s ^= s >>> 17; s ^= s << 5; s >>>= 0; return s / 4294967296; };
  const noise = () => rng() * 2 - 1;
  const layer = (name) => (layers[name] ??= [new Float32Array(N), new Float32Array(N)]);
  const start = (name, t) => {
    if (t < 0 || t >= loop) throw new Error(`${name}: an onset at ${t}s is outside the loop`);
    return Math.round(t * SR);
  };

  // Every simple voice goes through here: `fn(lt)` is one mono sample.
  function put(name, t, dur, pan, fn) {
    const [L, R] = layer(name), i0 = start(name, t), n = Math.min(N - i0, Math.ceil(dur * SR));
    const [gl, gr] = pans(pan), fade = Math.min(n, Math.round(0.01 * SR));
    for (let k = 0; k < n; k++) {
      let v = fn(k / SR);
      if (k >= n - fade) v *= (n - k) / fade; // No click where a tail is cut.
      L[i0 + k] += v * gl; R[i0 + k] += v * gr;
    }
  }

  // 🕳️ The kick is a hole: no click, a 10 ms bloom, a sub that falls in
  // pitch, and a duck the other layers ride. The duck is part of the kick.
  function kick(t, { to = 49, from = 150, sweep = 0.07, tau = 0.2, gain = 1, hole = 1, drive = 1.5 } = {}) {
    let ph = 0;
    const norm = Math.tanh(drive);
    put("kick", t, Math.min(0.9, tau * 4.5), 0, (lt) => {
      ph += (to + (from - to) * Math.exp(-lt / sweep)) / SR;
      return (Math.tanh(Math.sin(TAU * ph) * drive) / norm) * ease(lt / 0.01) * Math.exp(-lt / tau) * gain;
    });
    const i0 = Math.round(t * SR), shut = 0.012 * SR;
    for (let k = 0; k < 0.7 * SR && i0 + k < N; k++) {
      const open = k < shut ? 1 - ease(k / shut) * hole : 1 - hole * Math.exp(-(k - shut) / (0.11 * SR));
      if (open < duck[i0 + k]) duck[i0 + k] = open;
    }
  }

  // An additive note at `f` Hz. A partial is [ratio, amp, tau]: with a tau
  // it rings down like a struck or plucked thing, without one it is held
  // for `gate` seconds. `bend` starts the pitch off by that fraction.
  function tone(name, t, f, o = {}) {
    const { parts, atk = 0.003, gate = Infinity, rel = 0.05, pan = 0, gain = 1, vib = 0, vibHz = 5.2,
      bend = 0, bendTau = 0.03, drive = 0, top = 6000 } = o;
    const P = parts.filter(([r]) => f * r < top), held = Number.isFinite(gate), g = held ? Math.min(gate, loop - t) : Infinity;
    const ph = new Float64Array(P.length), env = new Float64Array(P.length).fill(1);
    const dec = P.map(([, , tau]) => (tau ? Math.exp(-1 / (tau * SR)) : 1));
    const ring = Math.max(...P.map(([, , tau]) => tau || 0)), norm = drive ? Math.tanh(drive) : 1;
    if (!held && !ring) throw new Error(`${name}: a note with no gate and no decay never ends`);
    const dur = held ? g + rel * 7 : Math.min(5, ring * 7);
    put(name, t, dur, pan, (lt) => {
      let fi = f / SR;
      if (bend) fi *= 1 + bend * Math.exp(-lt / bendTau);
      if (vib) fi *= 1 + vib * ease((lt - 0.12) / 0.25) * Math.sin(TAU * vibHz * lt);
      let x = 0;
      for (let j = 0; j < P.length; j++) {
        ph[j] += fi * P[j][0]; env[j] *= dec[j];
        x += P[j][1] * env[j] * Math.sin(TAU * ph[j]);
      }
      if (drive) x = Math.tanh(x * drive) / norm;
      return x * ease(lt / atk) * (lt > g ? Math.exp(-(lt - g) / rel) : 1) * gain;
    });
  }

  // A pad note: three detuned copies across the stereo field, every
  // partial breathing on its own slow LFO. `pulse(t)` can shape it in time.
  function pad(name, t, dur, f, o = {}) {
    const { parts, cents = 7, atk = 0.2, rel = 0.3, gain = 1, top = 4000, shimmer = 0.3, pulse } = o;
    const [L, R] = layer(name), i0 = start(name, t), g = Math.min(dur, loop - t);
    const n = Math.min(N - i0, Math.ceil((g + rel * 7) * SR)), fade = Math.round(0.02 * SR);
    for (const [det, pan] of [[-cents, -0.8], [0, 0], [cents, 0.8]]) {
      const fv = f * 2 ** (det / 1200), P = parts.filter(([r]) => fv * r < top), [gl, gr] = pans(pan);
      const ph = P.map(() => rng()), lfo = P.map(() => [0.08 + rng() * 0.3, rng() * TAU]), amp = new Float64Array(P.length);
      for (let k = 0; k < n; k++) {
        const lt = k / SR;
        if (k % 64 === 0) for (let j = 0; j < P.length; j++)
          amp[j] = P[j][1] * (1 - shimmer * (0.5 + 0.5 * Math.sin(TAU * lfo[j][0] * (t + lt) + lfo[j][1])));
        let x = 0;
        for (let j = 0; j < P.length; j++) { ph[j] += (fv * P[j][0]) / SR; x += amp[j] * Math.sin(TAU * ph[j]); }
        x *= ease(lt / atk) * (lt > g ? Math.exp(-(lt - g) / rel) : 1) * Math.min(1, (n - k) / fade) * gain;
        if (pulse) x *= pulse(t + Math.min(lt, g)); // It stops moving once the note is let go.
        L[i0 + k] += x * gl; R[i0 + k] += x * gr;
      }
    }
  }

  // One voice that slides from note to note, for a whistle, a theremin, a
  // sung line. `notes` is [[start, length, note, glide?], ...] in seconds.
  function line(name, notes, o = {}) {
    const { parts, glide = 0.06, atk = 0.08, rel = 0.14, vib = 0.005, vibHz = 5.4, pan = 0, gain = 1, top = 4500, cents = 0 } = o;
    const det = 2 ** (cents / 1200), t0 = notes[0][0], last = notes.at(-1), end = Math.min(loop, last[0] + last[1]);
    const tune = notes.map(([, , n, g = glide]) => [hz(n) * det, 1 - Math.exp(-1 / (g * SR))]);
    const P = parts.filter(([r]) => Math.max(...tune.map(([f]) => f)) * r < top), ph = new Float64Array(P.length);
    const up = 1 - Math.exp(-3 / (atk * SR)), down = 1 - Math.exp(-1 / (rel * SR));
    let i = 0, f = tune[0][0], amp = 0;
    put(name, t0, end - t0 + rel * 7, pan, (lt) => {
      const t = t0 + lt;
      while (i + 1 < notes.length && t >= notes[i + 1][0]) i++;
      const on = t < Math.min(notes[i][0] + notes[i][1], end);
      f += (tune[i][0] - f) * tune[i][1];
      amp += ((on ? 1 : 0) - amp) * (on ? up : down);
      const fi = (f * (1 + vib * Math.sin(TAU * vibHz * lt))) / SR;
      let x = 0;
      for (let j = 0; j < P.length; j++) { ph[j] += fi * P[j][0]; x += P[j][1] * Math.sin(TAU * ph[j]); }
      return x * amp * gain;
    });
  }

  // A soft electric piano: one sine bending another, less as it rings.
  function keys(name, t, f, { gate = 0.5, gain = 1, pan = 0, index = 1.3, tau = 0.9, rel = 0.12 } = {}) {
    const g = Math.min(gate, loop - t);
    let ph = 0;
    put(name, t, g + rel * 7, pan, (lt) => {
      ph += f / SR;
      const bite = index * (0.2 + 0.8 * Math.exp(-lt / 0.22));
      return Math.sin(TAU * ph + bite * Math.sin(TAU * ph)) * ease(lt / 0.004) * Math.exp(-lt / tau)
        * (lt > g ? Math.exp(-(lt - g) / rel) : 1) * gain;
    });
  }

  // A water bubble, after the SDT model the marimba lanes use: it rises in
  // pitch as it dies, and a smaller one is higher and shorter.
  function bubble(name, t, f, { rise = 0.5, gain = 1, pan = 0 } = {}) {
    const decay = 0.03 * f;
    let ph = 0, step = f / SR;
    const grow = (step * decay * rise) / SR;
    put(name, t, Math.min(0.6, 7 / decay), pan, (lt) => {
      ph += step; step += grow;
      const x = (Math.sin(TAU * ph) + 0.34 * Math.sin(2 * TAU * ph) + 0.17 * Math.sin(3 * TAU * ph)) / 1.51;
      return x * ease(ph) * Math.exp(-decay * lt) * gain;
    });
  }

  // Filtered noise with a shape: hats, shakers, the snare's wires, a crash.
  function hiss(name, t, { f = 8000, q = 1, type = "bp", hp = 0, atk = 0.001, tau = 0.03, gain = 1, pan = 0 } = {}) {
    const f1 = filter(type, f, q), f2 = hp ? filter("hp", hp) : null;
    put(name, t, atk + tau * 7, pan, (lt) => {
      let x = f1(noise());
      if (f2) x = f2(x);
      return x * ease(lt / atk) * Math.exp(-Math.max(0, lt - atk) / tau) * gain;
    });
  }

  function snare(name, t, { gain = 1, body = 185, snap = 5500, tau = 0.09, brush = false, pan = 0 } = {}) {
    tone(name, t, body, { parts: [[1, 1, 0.07], [1.6, 0.4, 0.04]], bend: 0.25, bendTau: 0.02, atk: brush ? 0.006 : 0.002, gain: gain * 0.5, pan });
    hiss(name, t, { f: snap, q: 0.5, hp: 1200, atk: brush ? 0.009 : 0.0015, tau, gain, pan });
  }

  const tom = (name, t, f, { gain = 1, pan = 0, tau = 0.16 } = {}) =>
    tone(name, t, f, { parts: [[1, 1, tau], [1.5, 0.25, tau / 3]], bend: 0.5, bendTau: 0.03, atk: 0.003, drive: 1.2, gain, pan });

  const block = (name, t, f, { gain = 1, pan = 0 } = {}) =>
    tone(name, t, f, { parts: [[1, 1, 0.022], [2.7, 0.45, 0.012]], atk: 0.001, gain, pan });

  // Noise that rises into a bar line and is gone 20 ms before it.
  function swell(name, tEnd, dur, { from = 700, to = 5000, gain = 1, power = 2.5 } = {}) {
    for (const pan of [-0.6, 0.6]) {
      let low = 0, bnd = 0;
      put(name, tEnd - dur, dur - 0.02, pan, (lt) => {
        const u = lt / dur, c = 2 * Math.sin((Math.PI * from * (to / from) ** u) / SR);
        low += c * bnd; bnd += c * (noise() - low - 0.6 * bnd);
        return bnd * u ** power * ease((dur - 0.02 - lt) / 0.04) * gain;
      });
    }
  }

  const crash = (name, t, { gain = 1, f = 5500, tau = 0.7 } = {}) => {
    for (const pan of [-0.5, 0.5]) {
      hiss(name, t, { type: "hp", f, atk: 0.003, tau, gain, pan });
      hiss(name, t, { f: f * 1.7, q: 2, atk: 0.003, tau: tau * 0.6, gain: gain * 0.6, pan });
    }
  };

  // 🔔 The FEM bell (pop/lib/bell.mjs), solved once per note and kept in
  // `bellDir`. Its upper modes sit a minor third and worse off the note,
  // and in the voice's band, so a steep low-pass at `lp` times the note
  // leaves the strike, the hum and the prime: a round bell that stays in
  // key. `ring` shortens it and the cut tail is faded. Never driven.
  function bell(name, t, note, { material = "aluminum", geometry = "handbell", ring = 0.5, gain = 1, pan = 0, lp = 1.7, vel = 0.6 } = {}) {
    const dur = Math.min(4, ring * 6), key = `${geometry}-${material}-${midi(note)}-${dur.toFixed(2)}-${vel}`;
    if (!bells.has(key)) {
      const file = `${bellDir}/${key}.f32`;
      if (!existsSync(file)) {
        mkdirSync(bellDir, { recursive: true });
        const { L, R } = renderBell({ freq: hz(note), material, geometry, dur, vel, sr: SR, maxm: 3 });
        const both = new Float32Array(L.length * 2);
        both.set(L); both.set(R, L.length);
        writeFileSync(file, Buffer.from(both.buffer));
      }
      const raw = readFileSync(file), both = new Float32Array(raw.buffer, raw.byteOffset, raw.byteLength / 4);
      bells.set(key, [both.subarray(0, both.length / 2), both.subarray(both.length / 2)]);
    }
    const src = bells.get(key), out = layer(name), i0 = start(name, t), n = Math.min(src[0].length, N - i0);
    const bal = [Math.min(1, 1 - pan), Math.min(1, 1 + pan)], fade = 0.08 * SR;
    for (let ch = 0; ch < 2; ch++) {
      const lowA = filter("lp", lp * hz(note), 0.54), lowB = filter("lp", lp * hz(note), 1.31);
      for (let k = 0; k < n; k++)
        out[ch][i0 + k] += lowB(lowA(src[ch][k])) * Math.exp(-k / (ring * SR)) * Math.min(1, k / 44, (n - k) / fade) * gain * bal[ch];
    }
  }

  return { N, layers, duck, rng, put, kick, tone, pad, line, keys, bubble, hiss, snare, tom, block, swell, crash, bell };
}

// The partials of a plucked string: where it is plucked sets which are
// loud, and the high ones die first.
export function string(f, { pos = 0.22, roll = 1.4, tau = 0.5, damp = 0.5, top = 5000 } = {}) {
  const parts = [];
  for (let n = 1; f * n < top; n++)
    parts.push([n, Math.abs(Math.sin(n * Math.PI * pos)) / n ** roll, tau / (1 + damp * (n - 1))]);
  return parts;
}

// 🏠 A little room: eight damped combs into four allpasses a side, after
// Freeverb, with the lows and the top kept out of it.
export function room([inL, inR], { rt = 1.2, damp = 0.35, pre = 0.012, lo = 250, hi = 5500 } = {}) {
  const N = inL.length, combs = [1116, 1188, 1277, 1356, 1422, 1491, 1557, 1617], alls = [556, 441, 341, 225];
  return [[inL, inR], [inR, inL]].map(([own, other], ch) => {
    const acc = new Float32Array(N), d0 = Math.round(pre * SR), spread = ch * 23;
    for (const len of combs) {
      const n = len + spread, buf = new Float32Array(n), g = 10 ** ((-3 * n) / (rt * SR));
      let p = 0, z = 0;
      for (let i = d0; i < N; i++) {
        const o = buf[p];
        z = o * (1 - damp) + z * damp;
        buf[p] = 0.7 * own[i - d0] + 0.3 * other[i - d0] + z * g;
        p = (p + 1) % n;
        acc[i] += o;
      }
    }
    for (const len of alls) {
      const n = len + spread, buf = new Float32Array(n);
      let p = 0;
      for (let i = 0; i < N; i++) {
        const b = buf[p];
        buf[p] = acc[i] + b * 0.5;
        acc[i] = b - acc[i];
        p = (p + 1) % n;
      }
    }
    const high = filter("hp", lo), low = filter("lp", hi);
    for (let i = 0; i < N; i++) acc[i] = low(high(acc[i])) * 0.125;
    return acc;
  });
}

// How loud a layer is while it sounds: the 90th percentile of its 100 ms
// RMS windows, in dB. A sparse layer and a held one read on one scale.
export function active([L, R], n) {
  const w = SR / 10, v = [];
  for (let i = 0; i + w <= n; i += w) {
    let e = 0;
    for (let k = i; k < i + w; k++) e += L[k] * L[k] + R[k] * R[k];
    v.push(10 * Math.log10(e / (2 * w) + 1e-20));
  }
  const top = Math.max(...v), on = v.filter((d) => d > top - 40).sort((a, b) => a - b);
  return on[Math.floor(on.length * 0.9)];
}

// A look-ahead peak limiter, in place. Returns its deepest cut in dB.
// With `wrap`, it limits the loop as it is played: the sum of the file
// and a copy of it `wrap` samples on, with one gain for the two of them.
export function limit([L, R], ceil, wrap = 0) {
  const N = L.length, look = Math.round(0.005 * SR), need = new Float32Array(N), g = new Float32Array(N);
  let deepest = 1;
  for (let i = 0; i < N; i++) {
    const k = wrap && i + wrap < N ? i + wrap : -1;
    const p = Math.max(Math.abs(L[i] + (k < 0 ? 0 : L[k])), Math.abs(R[i] + (k < 0 ? 0 : R[k])));
    need[i] = p > ceil ? ceil / p : 1;
    if (need[i] < deepest) deepest = need[i];
  }
  if (deepest === 1) return 0;
  const hold = Math.exp(-1 / (0.08 * SR));
  let r = 1;
  for (let i = 0; i < N; i++) {
    let m = 1;
    for (let k = i; k < i + look && k < N; k++) if (need[k] < m) m = need[k];
    r = Math.min(m, 1 - (1 - r) * hold);
    g[i] = r;
  }
  let sum = 0;
  for (let i = 0; i < N; i++) {
    sum += g[i] - (i >= look ? g[i - look] : 1);
    const a = 1 + sum / look;
    L[i] *= a; R[i] *= a;
    if (wrap && i + wrap < N) { L[i + wrap] *= a; R[i + wrap] *= a; }
  }
  return 20 * Math.log10(deepest);
}

export function writeWav(path, [L, R]) {
  const n = L.length, b = Buffer.alloc(44 + n * 8);
  b.write("RIFF", 0); b.writeUInt32LE(36 + n * 8, 4); b.write("WAVEfmt ", 8);
  b.writeUInt32LE(16, 16); b.writeUInt16LE(3, 20); b.writeUInt16LE(2, 22); b.writeUInt32LE(SR, 24);
  b.writeUInt32LE(SR * 8, 28); b.writeUInt16LE(8, 32); b.writeUInt16LE(32, 34);
  b.write("data", 36); b.writeUInt32LE(n * 8, 40);
  for (let i = 0; i < n; i++) { b.writeFloatLE(L[i], 44 + i * 8); b.writeFloatLE(R[i], 48 + i * 8); }
  writeFileSync(path, b);
}

// Reads the stereo 32-bit float WAVs this lane and acdsp write.
export function readWav(path) {
  const b = readFileSync(path);
  for (let i = 12; i < b.length - 8; ) {
    const size = b.readUInt32LE(i + 4);
    if (b.toString("ascii", i, i + 4) === "data") {
      const n = size / 8, L = new Float32Array(n), R = new Float32Array(n);
      for (let k = 0; k < n; k++) { L[k] = b.readFloatLE(i + 8 + k * 8); R[k] = b.readFloatLE(i + 12 + k * 8); }
      return [L, R];
    }
    i += 8 + size + (size & 1);
  }
  throw new Error(`no data chunk in ${path}`);
}
