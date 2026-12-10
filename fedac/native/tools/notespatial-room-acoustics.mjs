// The room the ring stands in (--room). Without it the render is anechoic:
// each seat's feed reaches the head as one HRIR pair. With it each seat gets
// a binaural room response:
//   direct  the same energy-equalized KEMAR pair, at the seat's true elevation
//   early   image sources to order 3 in a shoebox (Allen & Berkley 1979). Each
//           image arrives with its delay, 1/r, an octave-band absorption per
//           bounce, air loss and the laptop's own directivity, through the
//           nearest measured HRIR for its azimuth AND elevation (floor and
//           ceiling bounces come from below and above)
//   late    one diffuse tail shared by every seat: Kuttruff's energy density
//           (4πc/V per second, per unit source at 1 m), decaying at the
//           Eyring RT60 of each octave band, built from thousands of
//           reflections from random directions through the same head, so its
//           left/right coherence is the head's own
// A performer balances the ring by ear from the middle, so each seat keeps
// the loudness it has in the anechoic print: its response is trimmed until
// the first 80 ms (direct plus what the ear fuses with it) carry the energy
// its direct sound alone did. Distance then shows as the direct-to-
// reverberant ratio: the held laptop an arm's length away stays dry, the
// ring a few metres out sits in the room.
import { readFileSync } from 'node:fs';

const C = 343, TAU = Math.PI * 2;
export const BANDS = [63, 125, 250, 500, 1000, 2000, 4000, 8000, 16000];
const AIR = [.0001, .0004, .001, .0019, .0037, .0097, .0328, .117, .39]; // dB/m at 20 °C, 50 % RH (ISO 9613-1)
// random-incidence absorption, octave bands 63 Hz…16 kHz
const DRAPED = [.17, .2, .23, .26, .3, .32, .32, .32, .32]; // walls: black velour on an air gap over block, partly bare
const STAGE = [.15, .12, .08, .06, .06, .06, .06, .06, .06];  // floor: painted ply on sleepers (it flexes in the lows)
const GRID = [.14, .14, .12, .1, .1, .12, .14, .16, .16];    // ceiling: open deck above a pipe grid
// a laptop beams its highs at whoever it faces: gain (1 − β/2) + (β/2)·cos θ off its axis
const BEAM = [0, 0, .05, .15, .3, .5, .65, .75, .8];

// CultureHub LA's real dimensions were not on hand: a black-box studio of
// plausible size, the ring centred a little left of and behind the middle
// so no wall pair arrives at once. size is [width, length, height] in m.
export const ROOMS = {
  blackbox: { size: [9, 12, 4.5], walls: DRAPED, floor: STAGE, ceiling: GRID, ring: 2.8, ear: 1.2, laptop: .9, held: [.6, 1.05], sub: [3.5, .35], offset: [-.3, -.5] },
};

export function makeRoom(name = 'blackbox', { size, rt60 } = {}) {
  const base = ROOMS[name];
  if (!base) throw Error(`no room "${name}" (have ${Object.keys(ROOMS).join(', ')})`);
  const [W, L, H] = size || base.size, V = W * L * H, Sw = 2 * (W + L) * H, Sf = W * L, S = Sw + 2 * Sf;
  const absorb = (s, b) => ['walls', 'floor', 'ceiling'].map(k => Math.min(.95, base[k][b] * s));
  const eyring = s => BANDS.map((_, b) => { const [w, f, c] = absorb(s, b), mean = (Sw * w + Sf * f + Sf * c) / S; return .161 * V / (-S * Math.log(1 - mean) + 4 * AIR[b] / 4.343 * V); });
  let s = 1;
  if (rt60) { // scale every surface together until the mid (500 Hz, 1 kHz) RT60 is rt60
    let lo = .05, hi = 3.5;
    for (let i = 0; i < 50; i++) { s = (lo + hi) / 2; const t = eyring(s); (t[3] + t[4]) / 2 > rt60 ? lo = s : hi = s; }
  }
  const alpha = BANDS.map((_, b) => absorb(s, b));
  return { ...base, name, size: [W, L, H], V, rt: eyring(s), alpha };
}

// Where each output stands: ring seats on the circle facing the middle, the
// held laptop just ahead and below the ear, the SUB on the floor outside the
// ring. Positions are room coordinates: x right, y front, z up.
export function placeSeats(room, outputs) {
  const [W, L] = room.size, ear = [W / 2 + room.offset[0], L / 2 + room.offset[1], room.ear];
  const at = (azDeg, r, z) => [ear[0] + r * Math.sin(azDeg * Math.PI / 180), ear[1] + r * Math.cos(azDeg * Math.PI / 180), z];
  return {
    ear,
    seats: outputs.map(({ az, kind }) => {
      const pos = kind === 'held' ? at(0, room.held[0], room.held[1]) : kind === 'sub' ? at(az, room.sub[0], room.sub[1]) : at(az, room.ring, room.laptop);
      const to = ear.map((v, i) => i === 2 ? 0 : v - pos[i]), n = Math.hypot(...to);
      return { kind, pos, facing: to.map(v => v / n), beam: kind === 'sub' ? BANDS.map(() => 0) : BEAM };
    }),
  };
}

// MIT KEMAR compact set, as the renderer reads it, at any azimuth and
// elevation: nearest measured pair, the left hemisphere mirrored, each pair
// equalized to the front pair's energy so only direction cues remain.
export function loadHead(binPath, idxPath) {
  const idx = JSON.parse(readFileSync(idxPath, 'utf8')), raw = readFileSync(binPath), taps = idx.taps, cache = new Map();
  return {
    taps,
    at(azDeg, elDeg) {
      let az = ((azDeg % 360) + 360) % 360, swap = false;
      if (az > 180) { az = 360 - az; swap = true; }
      const row = idx.elevations.reduce((b, c) => Math.abs(c.el - elDeg) < Math.abs(b.el - elDeg) ? c : b);
      const a = row.azimuths.reduce((b, c) => Math.abs(c.az - az) < Math.abs(b.az - az) ? c : b), key = `${a.off}${swap}`;
      if (!cache.has(key)) {
        const L = new Float32Array(taps), R = new Float32Array(taps);
        for (let i = 0; i < taps; i++) { L[i] = raw.readInt16LE(a.off + i * 2) / 32768; R[i] = raw.readInt16LE(a.off + taps * 2 + i * 2) / 32768; }
        let e = 0; for (let i = 0; i < taps; i++) e += L[i] * L[i] + R[i] * R[i];
        const g = Math.sqrt(1.84 / e);
        for (let i = 0; i < taps; i++) { L[i] *= g; R[i] *= g; }
        cache.set(key, swap ? [R, L] : [L, R]);
      }
      return cache.get(key);
    },
  };
}

// in-place radix-2 FFT; `inv` scales by 1/n
function fft(re, im, inv = false) {
  const n = re.length;
  for (let i = 1, j = 0; i < n; i++) {
    let bit = n >> 1;
    for (; j & bit; bit >>= 1) j ^= bit;
    j ^= bit;
    if (i < j) { let t = re[i]; re[i] = re[j]; re[j] = t; t = im[i]; im[i] = im[j]; im[j] = t; }
  }
  for (let len = 2; len <= n; len <<= 1) {
    const h = len >> 1, ang = (inv ? TAU : -TAU) / len;
    for (let k = 0; k < h; k++) {
      const wr = Math.cos(ang * k), wi = Math.sin(ang * k);
      for (let i = k; i < n; i += len) {
        const b = i + h, xr = re[b] * wr - im[b] * wi, xi = re[b] * wi + im[b] * wr;
        re[b] = re[i] - xr; im[b] = im[i] - xi; re[i] += xr; im[i] += xi;
      }
    }
  }
  if (inv) for (let i = 0; i < n; i++) { re[i] /= n; im[i] /= n; }
}
// per FFT bin: which two bands it lies between, and how far (log frequency)
function bandMap(n, sr) {
  const lo = new Int8Array(n / 2 + 1), fr = new Float32Array(n / 2 + 1), lb = BANDS.map(Math.log2);
  for (let k = 0; k <= n / 2; k++) {
    const x = Math.log2(Math.max(1, k * sr / n));
    let b = 0; while (b < BANDS.length - 2 && x > lb[b + 1]) b++;
    lo[k] = b; fr[k] = Math.max(0, Math.min(1, (x - lb[b]) / (lb[b + 1] - lb[b])));
  }
  return (g, k) => { const b = lo[k]; return g[b] + (g[b + 1] - g[b]) * fr[k]; };
}
// energy of the first `len` samples of a stereo IR between f0 and f1 Hz,
// each bin weighted 1/f so every octave counts the same (music is not white)
function bandEnergy(L, R, len, f0, f1, sr) {
  len = Math.min(len, L.length);
  const n = 2 ** Math.ceil(Math.log2(Math.max(len + 1, 16384))), re = new Float64Array(n), im = new Float64Array(n);
  for (let i = 0; i < len; i++) { re[i] = L[i]; im[i] = R[i]; }
  fft(re, im);
  let e = 0;
  for (let k = Math.ceil(f0 * n / sr); k <= Math.floor(f1 * n / sr); k++) {
    const k2 = (n - k) % n, lr = (re[k] + re[k2]) / 2, li = (im[k] - im[k2]) / 2, rr = (im[k] + im[k2]) / 2, ri = (re[k2] - re[k]) / 2;
    e += (lr * lr + li * li + rr * rr + ri * ri) / k;
  }
  return e;
}

const EARLY = 8192, N_EARLY = 16384, TAIL = 2.2, N_TAIL = 131072, DENSITY = 3000;

// Images of `src` up to `order` bounces. Per axis, image n sits at
// n·D + (n odd ? D − s : s) and has hit the far wall ceil(n/2) times (n > 0)
// or the near wall ceil(|n|/2) times (n < 0); an odd n mirrors that axis.
function images(src, [W, L, H], order) {
  const out = [], axis = (n, s, D) => n * D + (n % 2 ? D - s : s);
  for (let nx = -order; nx <= order; nx++) for (let ny = -order; ny <= order; ny++) for (let nz = -order; nz <= order; nz++) {
    if (Math.abs(nx) + Math.abs(ny) + Math.abs(nz) > order || !(nx || ny || nz)) continue;
    out.push({ p: [axis(nx, src[0], W), axis(ny, src[1], L), axis(nz, src[2], H)], walls: Math.abs(nx) + Math.abs(ny),
      floor: nz < 0 ? Math.ceil(-nz / 2) : Math.floor(nz / 2), ceiling: nz > 0 ? Math.ceil(nz / 2) : Math.floor(-nz / 2), flip: [nx % 2 ? -1 : 1, ny % 2 ? -1 : 1, nz % 2 ? -1 : 1] });
  }
  return out;
}
const direction = d => [Math.atan2(d[0], d[1]) * 180 / Math.PI, Math.atan2(d[2], Math.hypot(d[0], d[1])) * 180 / Math.PI];
const beamGain = (beam, cos) => beam.map(b => 1 - b / 2 + b / 2 * cos);

// One stereo IR per output (direct + early, trimmed for balance), the shared
// tail per unit source at 1 m, and each output's send into it.
// outputs: [{ az, kind: 'ring' | 'held' | 'sub', gain }]
export function buildRoom(room, outputs, head, { sampleRate: sr = 44100, order = 3, wetDb = 0 } = {}) {
  const { ear, seats } = placeSeats(room, outputs), wet = 10 ** (wetDb / 20), gainAt = bandMap(N_EARLY, sr);
  const tail = diffuseTail(room, head, sr);
  const report = [];
  const irs = seats.map((seat, k) => {
    const rel = seat.pos.map((v, i) => v - ear[i]), rd = Math.hypot(...rel), [az, el] = direction(rel);
    const re = new Float64Array(N_EARLY), im = new Float64Array(N_EARLY), accL = [new Float64Array(N_EARLY), new Float64Array(N_EARLY)], accR = [new Float64Array(N_EARLY), new Float64Array(N_EARLY)];
    for (const img of images(seat.pos, room.size, order)) {
      const d = img.p.map((v, i) => v - ear[i]), r = Math.hypot(...d), delay = (r - rd) / C * sr;
      const emit = d.map((v, i) => -v / r * img.flip[i]), cos = emit.reduce((a, v, i) => a + v * seat.facing[i], 0);
      const beam = beamGain(seat.beam, cos);
      const g = BANDS.map((_, b) => wet * rd / r * beam[b] * 10 ** (-AIR[b] * (r - rd) / 20) *
        Math.sqrt((1 - room.alpha[b][0]) ** img.walls * (1 - room.alpha[b][1]) ** img.floor * (1 - room.alpha[b][2]) ** img.ceiling));
      const [hL, hR] = head.at(...direction(d));
      re.fill(0); im.fill(0);
      for (let i = 0; i < hL.length; i++) { re[i] = hL[i]; im[i] = hR[i]; }
      fft(re, im);
      for (let k2 = 0; k2 < N_EARLY; k2++) {
        const kn = (N_EARLY - k2) % N_EARLY, bin = k2 <= N_EARLY / 2 ? k2 : N_EARLY - k2, signed = k2 <= N_EARLY / 2 ? k2 : k2 - N_EARLY;
        if (bin === N_EARLY / 2) continue;
        const G = gainAt(g, bin), ph = -TAU * signed * delay / N_EARLY, c = Math.cos(ph) * G, s = Math.sin(ph) * G;
        const lr = (re[k2] + re[kn]) / 2, li = (im[k2] - im[kn]) / 2, rr = (im[k2] + im[kn]) / 2, ri = (re[kn] - re[k2]) / 2;
        accL[0][k2] += lr * c - li * s; accL[1][k2] += lr * s + li * c;
        accR[0][k2] += rr * c - ri * s; accR[1][k2] += rr * s + ri * c;
      }
    }
    // pack L + jR, one inverse transform gives both ears
    for (let i = 0; i < N_EARLY; i++) { re[i] = accL[0][i] - accR[1][i]; im[i] = accL[1][i] + accR[0][i]; }
    fft(re, im, true);
    const L = new Float32Array(EARLY), R = new Float32Array(EARLY), [dL, dR] = head.at(az, el), w = outputs[k].gain ?? 1;
    for (let i = 0; i < EARLY; i++) { const f = i < EARLY - 441 ? 1 : (EARLY - i) / 441; L[i] = re[i] * f * w; R[i] = im[i] * f * w; }
    const reflections = bandEnergy(L, R, EARLY, ...seat.kind === 'sub' ? [40, 120] : [250, 5000], sr);
    for (let i = 0; i < dL.length; i++) { L[i] += dL[i] * w; R[i] += dR[i] * w; }
    // the balance: first 80 ms of (this IR + its share of the tail) carry the direct's energy
    const band = seat.kind === 'sub' ? [40, 120] : [250, 5000], n80 = Math.round(.08 * sr);
    const dry = bandEnergy(Float32Array.from(dL, v => v * w), Float32Array.from(dR, v => v * w), dL.length, ...band, sr);
    const share = (rd * w * wet) ** 2, early = bandEnergy(L, R, n80, ...band, sr) + share * bandEnergy(tail.L, tail.R, n80, ...band, sr);
    const trim = Math.sqrt(dry / early);
    for (let i = 0; i < EARLY; i++) { L[i] *= trim; R[i] *= trim; }
    const late = share * bandEnergy(tail.L, tail.R, tail.L.length, ...band, sr);
    const all = bandEnergy(L, R, EARLY, ...band, sr) / trim / trim + late;
    const lateAfter80 = all - early;
    report.push({ kind: seat.kind, az: +az.toFixed(0), el: +el.toFixed(0), dist: +rd.toFixed(2), trimDb: 20 * Math.log10(trim),
      drrDb: 10 * Math.log10(dry / (reflections + late)), c80Db: 10 * Math.log10(early / lateAfter80) });
    return { L, R, send: rd * w * trim * wet };
  });
  return { irs, tail, report, ear, seats };
}

// The diffuse tail per unit source at 1 m: per octave band a velvet train of
// HRIR'd impulses from random directions (el clamped to the set's −40°), its
// envelope sqrt(4πc/(V·Q·ρ))·e^(−6.91 t/T), faded in between 6 and 80 ms
// where order-3 images thin out, then band-split by complementary
// cos/sin crossovers in log frequency and summed.
function diffuseTail(room, head, sr) {
  const n = Math.round(TAIL * sr), re = new Float64Array(N_TAIL), im = new Float64Array(N_TAIL), accRe = new Float64Array(N_TAIL), accIm = new Float64Array(N_TAIL);
  const lb = BANDS.map(Math.log2), weight = (b, f) => {
    const x = Math.log2(Math.max(1, f));
    if (x <= lb[0]) return b === 0 ? 1 : 0;
    if (x >= lb.at(-1)) return b === BANDS.length - 1 ? 1 : 0;
    const j = lb.findIndex((v, i) => x >= v && x < lb[i + 1]), u = (x - lb[j]) / (lb[j + 1] - lb[j]);
    return b === j ? Math.cos(u * Math.PI / 2) : b === j + 1 ? Math.sin(u * Math.PI / 2) : 0;
  };
  let seed = 20261207;
  const rnd = () => (seed = (seed * 1664525 + 1013904223) >>> 0) / 4294967296;
  BANDS.forEach((_, b) => {
    const Q = 1 / ((1 - BEAM[b] / 2) ** 2 + (BEAM[b] / 2) ** 2 / 3), T = room.rt[b];
    const level = Math.sqrt(4 * Math.PI * C / (room.V * Q * DENSITY));
    re.fill(0); im.fill(0);
    for (let t = .004 + rnd() / DENSITY; t < TAIL; t += (.5 + rnd()) / DENSITY) {
      const fade = t < .006 ? 0 : t > .08 ? 1 : .5 - .5 * Math.cos(Math.PI * (t - .006) / .074);
      if (!fade) continue;
      const a = (rnd() < .5 ? -1 : 1) * level * fade * Math.exp(-6.91 * t / T) * Math.min(1, (TAIL - t) / .2);
      const [hL, hR] = head.at(rnd() * 360, Math.max(-40, Math.asin(2 * rnd() - 1) * 180 / Math.PI)), i0 = Math.round(t * sr);
      for (let i = 0; i < hL.length && i0 + i < N_TAIL; i++) { re[i0 + i] += a * hL[i]; im[i0 + i] += a * hR[i]; }
    }
    fft(re, im);
    for (let k = 0; k < N_TAIL; k++) { const w = weight(b, (k <= N_TAIL / 2 ? k : N_TAIL - k) * sr / N_TAIL); accRe[k] += re[k] * w; accIm[k] += im[k] * w; }
  });
  fft(accRe, accIm, true);
  return { L: Float32Array.from(accRe.subarray(0, n)), R: Float32Array.from(accIm.subarray(0, n)) };
}

// Room tone: the air handling of a quiet black box, pink and falling above
// 500 Hz, the same at both ears below 250 Hz and independent above (a
// diffuse field is coherent only where the head is small against the wave).
// Added in place at `rms`, faded in and out with the record.
export function addRoomTone(L, R, sr, rms, [fadeIn, fadeOut] = [.4, 1.2], seed = 7) {
  const a250 = Math.exp(-TAU * 250 / sr), a500 = Math.exp(-TAU * 500 / sr), out = [0, 0];
  const source = () => {
    let s = seed >>> 0, lc = 0, hl = 0, hr = 0, ol = 0, or = 0;
    const rnd = () => (s = (s * 1664525 + 1013904223) >>> 0) / 4294967296 * 2 - 1;
    const pink = () => { // Kellet's economy pink filter
      let b0 = 0, b1 = 0, b2 = 0;
      return w => { b0 = .99765 * b0 + w * .099046; b1 = .963 * b1 + w * .2965164; b2 = .57 * b2 + w * 1.0526913; return b0 + b1 + b2 + w * .1848; };
    };
    const pc = pink(), pl = pink(), pr = pink();
    return () => {
      const c = pc(rnd()), l = pl(rnd()), r = pr(rnd());
      lc = (1 - a250) * c + a250 * lc;                                   // shared lows
      hl = (1 - a250) * l + a250 * hl; hr = (1 - a250) * r + a250 * hr; // each ear's own lows, taken out
      const xl = lc + l - hl, xr = lc + r - hr;
      ol = (1 - a500) * xl + a500 * ol; or = (1 - a500) * xr + a500 * or;
      out[0] = .35 * xl + .65 * ol; out[1] = .35 * xr + .65 * or;    // a shelf: highs 9 dB down
      return out;
    };
  };
  const n = L.length, m = Math.min(n, 10 * sr);
  let next = source(), e = 0;
  for (let i = 0; i < m; i++) { const [l, r] = next(); e += l * l + r * r; } // stationary: ten seconds tell its level
  const g = rms / Math.sqrt(e / (2 * m)), a = fadeIn * sr, b = fadeOut * sr;
  next = source();
  for (let i = 0; i < n; i++) { const [l, r] = next(), f = g * Math.min(1, i / a, (n - 1 - i) / b); L[i] += l * f; R[i] += r * f; }
}
