// The laptops themselves (--speakers laptop). A feed is what audio.c hands
// the DAC; what reaches the room is what a laptop's own small speaker makes
// of it. Each seat gets a lumped driver (a mass on a spring that stiffens as
// it stretches, pushed by a force that weakens as the coil leaves the gap),
// then the chassis around it: a box resonance, a presence bump, cone breakup,
// a top that rolls off. The driver is the honest part. Below its resonance a
// laptop cannot move air, so a low sine grows harmonics instead of loudness
// (the residue the score already writes for, digest 05 R1), and a loud low
// note roughens whatever rides on it. No two salvaged machines match, so no
// two models do: the numbers below are plausible small-laptop drivers, not
// measurements of the six in the room. Each machine also has a fan.
const TAU = Math.PI * 2;

// f0/q: driver resonance. xmax: the feed level (the renderer normalizes the
// loudest feed to peak .5) where the suspension is at its limit; set so a
// loud bass note (.3) grows harmonics about 25 dB under it and a moderate
// one (.1) about 35 dB under, while notes above 400 Hz stay clean. res/pres/dip:
// [Hz, dB, Q]. lp: where the top rolls off. fan: blade-pass Hz.
export const LAPTOPS = [
  { f0: 210, q: 1.15, xmax: .55, res: [1150, 3, 3.5], pres: [3200, 3, 1.3], dip: [6200, -3, 2], lp: 12500, fan: 1650 },
  { f0: 245, q: .95, xmax: .5, res: [880, 2.5, 3], pres: [2700, 4, 1.1], dip: [5400, -4, 2.2], lp: 10500, fan: 2100 },
  { f0: 265, q: 1.05, xmax: .47, res: [960, 2, 2.8], pres: [3000, 3.5, 1.2], dip: [5800, -3.5, 2], lp: 11000, fan: 1900 },
  // seat 4 holds the bass and the oom: the biggest of the five
  { f0: 150, q: 1.3, xmax: .8, res: [1320, 3.5, 4], pres: [3800, 2.5, 1.4], dip: [7100, -2.5, 1.8], lp: 13500, fan: 1400 },
  { f0: 225, q: 1, xmax: .58, res: [1240, 3, 3.2], pres: [4200, 3, 1.5], dip: [6600, -3, 2], lp: 14000, fan: 1750 },
  // the held laptop, on its small speaker: rounder, so the voice keeps its body
  { f0: 165, q: .9, xmax: .77, res: [1600, 2, 3], pres: [3500, 2, 1.2], dip: [7500, -2, 2], lp: 15000, fan: 1550 },
];
const K3 = .35, K2 = .1, BL = .12; // spring hardening, its asymmetry, force-factor droop (all at x = xmax)

// RBJ cookbook biquads, run in place (transposed direct form II)
function biquad(type, f, sr, q = .707, db = 0) {
  const w = TAU * f / sr, c = Math.cos(w), al = Math.sin(w) / (2 * q), A = 10 ** (db / 40);
  const k = type === 'peak' ? [1 + al * A, -2 * c, 1 - al * A, 1 + al / A, -2 * c, 1 - al / A]
    : type === 'lp' ? [(1 - c) / 2, 1 - c, (1 - c) / 2, 1 + al, -2 * c, 1 - al]
    : [(1 + c) / 2, -(1 + c), (1 + c) / 2, 1 + al, -2 * c, 1 - al];
  return k.map(v => v / k[3]);
}
function filter(x, [b0, b1, b2, , a1, a2]) {
  let s1 = 0, s2 = 0;
  for (let i = 0; i < x.length; i++) { const v = x[i], y = b0 * v + s1; s1 = b1 * v - a1 * y + s2; s2 = b2 * v - a2 * y; x[i] = y; }
  return x;
}
function onePoleHP(x, f, sr) {
  const a = Math.exp(-TAU * f / sr);
  let px = 0, py = 0;
  for (let i = 0; i < x.length; i++) { const y = a * (py + x[i] - px); px = x[i]; py = y; x[i] = y; }
  return x;
}

// The driver: x'' = w0²(F·(1 − bl·u²) − φ(x)) − (w0/q)·x', with u = x/xmax and
// φ(x) = x(1 + k3·u² + k2·u). Pressure is acceleration, so the small-signal
// response is a second-order high-pass at f0 with unity gain above it.
function driver(feed, { f0, q, xmax }, sr) {
  const w0 = TAU * f0, dt = 1 / sr, w2 = w0 * w0, damp = w0 / q;
  let x = 0, v = 0;
  for (let i = 0; i < feed.length; i++) {
    const u = x / xmax, force = feed[i] * (1 - BL * u * u) - x * (1 + K3 * u * u + K2 * u);
    const a = w2 * force - damp * v;
    feed[i] = a / w2;
    v += a * dt; x += v * dt;
  }
  return feed;
}

// A fan: broadband air from 300 Hz to 5 kHz, its blade-pass whine and the
// octave, the speed wandering a few percent. RMS at `db` (feed dBFS).
function fan(n, { fan: bpf }, sr, db, seed) {
  let s = seed >>> 0;
  const rnd = () => (s = (s * 1664525 + 1013904223) >>> 0) / 4294967296 * 2 - 1;
  const air = new Float32Array(n);
  for (let i = 0; i < n; i++) air[i] = rnd();
  filter(air, biquad('hp', 300, sr)); filter(air, biquad('lp', 5000, sr)); filter(air, biquad('peak', 1800, sr, .8, 4));
  let e = 0; for (let i = 0; i < n; i += 7) e += air[i] * air[i];
  const g = 10 ** (db / 20) / Math.sqrt(e / Math.ceil(n / 7) + 1e-20);
  let ph = 0, step = 0, am = 1;
  const w1 = TAU * (.07 + (seed % 5) * .013) / sr, w2 = TAU * .31 / sr;
  for (let i = 0; i < n; i++) {
    if (!(i & 31)) { // the speed and the rush move slowly: once every 32 samples is plenty
      step = TAU * bpf * (1 + .025 * Math.sin(w1 * i) + .008 * Math.sin(w2 * i + seed)) / sr;
      am = 1 + .12 * Math.sin(w1 * i * 1.7);
    }
    ph = (ph + step) % TAU;
    const s1 = Math.sin(ph);
    air[i] = g * (air[i] * am + .2 * s1 + .16 * s1 * Math.cos(ph)); // .08·sin 2φ, the octave
  }
  return air;
}

// One seat's speaker, in place. `fanDb` null leaves the fan out (a solo).
export function laptopSpeaker(feed, model, { sampleRate: sr = 44100, fanDb = -80, seed = 1, fade = [.4, 1.2] } = {}) {
  driver(feed, model, sr);
  onePoleHP(feed, model.f0 * .55, sr); // the sealed box steepens the roll-off to 18 dB/oct
  for (const [f, db, q] of [model.res, model.pres, model.dip]) filter(feed, biquad('peak', f, sr, q, db));
  filter(feed, biquad('lp', model.lp, sr));
  if (fanDb !== null) {
    const air = fan(feed.length, model, sr, fanDb, 7919 * seed + 13), a = fade[0] * sr, b = fade[1] * sr, n = feed.length;
    for (let i = 0; i < n; i++) feed[i] += air[i] * Math.min(1, i / a, (n - 1 - i) / b);
  }
  return feed;
}

// Harmonic distortion of the bare driver: one sine at `level`, the ratio of
// everything above the fundamental to the fundamental, as a percentage.
export function driverTHD(model, hz, level, sr = 44100) {
  const n = sr, x = new Float32Array(n);
  for (let i = 0; i < n; i++) x[i] = level * Math.sin(TAU * hz * i / sr);
  driver(x, model, sr);
  const from = n / 2, dft = h => { let re = 0, im = 0; for (let i = from; i < n; i++) { re += x[i] * Math.cos(TAU * hz * h * i / sr); im += x[i] * Math.sin(TAU * hz * h * i / sr); } return Math.hypot(re, im); };
  const f1 = dft(1); let rest = 0;
  for (let h = 2; h <= 7; h++) rest += dft(h) ** 2;
  return 100 * Math.sqrt(rest) / f1;
}
