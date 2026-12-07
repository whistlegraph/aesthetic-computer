import { model, tint } from './paint.mjs';
import { airColor, blend as blendInk, skyAt, stars, STEPS } from './sky.mjs';

// 🌞 The sky over the world (sky.mjs): a dome of bands from the horizon's
// colour up to overhead, the sun and the moon as squares on it, and the
// stars at night. Drawn at the eye and far behind everything, so it never
// comes closer; rebuilt only when the world's clock steps on.
const starField = stars();
const GROUND_FAR = 0x4a5060; // 🌄 the far land's colour under the air (a city floor), before the light and the air are on it
const DOWNTOWN = -Math.PI / 2; // 🌆 the way the downtown towers lie, round the horizon (radians from +x toward +z)
let domeKept = null;

export function skyDome(step) {
  if (domeKept?.step === step) return domeKept.model;
  const s = skyAt(step / STEPS), R = 2350, n = 32;
  // (Each corner of the dome takes the air's colour along its own direction (sky.mjs airColor) and the faces cross between their corners: a gradient, with the sun's glow in it. It was seven rings of one colour each, which showed as stripes. Finer near the horizon, where the colour turns fastest.)
  const bands = model(({ quad }) => {
    // 🌄 Under the horizon the dome is the land, painted (2026-11-30, @jeffrey: an endless landscape, to be seen only): the air's own colour at the line, going over into a city floor's further down, so what lies off a roof is a ground lost in the air and not the sky again under it.
    const edges = [-Math.PI / 2, -0.7, -0.4, -0.22, -0.12, -0.06, -0.025, 0, 0.03, 0.07, 0.12, 0.18, 0.26, 0.36, 0.5, 0.68, 0.9, 1.2, Math.PI / 2];
    const at = (turn, e) => [Math.cos(turn) * R * Math.cos(e), R * Math.sin(e), Math.sin(turn) * R * Math.cos(e)];
    const air = (turn, e) => airColor(s, { x: Math.cos(turn) * Math.cos(Math.max(0, e)), y: Math.sin(Math.max(0, e)), z: Math.sin(turn) * Math.cos(Math.max(0, e)) });
    const ink = (turn, e) => (e >= 0 ? air(turn, e) : blendInk(air(turn, 0), tint(GROUND_FAR, 0.55 + 0.45 * Math.max(0, s.sun.y + 0.2)), 0.72 * Math.min(1, Math.pow(-e / 0.4, 0.7))));
    for (let b = 0; b < edges.length - 1; b++) {
      const lo = edges[b], hi = edges[b + 1];
      for (let k = 0; k < n; k++) {
        const t0 = (k / n) * Math.PI * 2, t1 = ((k + 1) / n) * Math.PI * 2;
        quad(at(t0, lo), at(t1, lo), at(t1, hi), at(t0, hi), [ink(t0, lo), ink(t1, lo), ink(t1, hi), ink(t0, hi)]);
      }
    }
  });
  const square = (quad, d, size, color) => {
    const flat = Math.hypot(d.x, d.z);
    const right = flat ? [d.z / flat, 0, -d.x / flat] : [1, 0, 0];
    const up = [d.y * right[2], d.z * right[0] - d.x * right[2], -d.y * right[0]];
    const corner = (a, b) => [d.x, d.y, d.z].map((v, i) => v * R + (right[i] * a + up[i] * b) * size / 2);
    quad(corner(-1, -1), corner(1, -1), corner(1, 1), corner(-1, 1), color);
  };
  const lights = model(({ quad }) => {
    if (s.stars > 0.3) for (const star of starField)
      square(quad, star, star.size, star.bright ? 0xffffff : 0xa9b8e6);
    if (s.sun.y > -0.12) {
      // (The glow round the sun is in the air itself now: no square of it.)
    }
  });
  const discs = model(({ quad }) => {
    if (s.sun.y > -0.12) square(quad, s.sun, 150, s.sunColor);
    if (s.moon.y > -0.12) square(quad, s.moon, 110, 0xe9edf6);
  });
  // 🌆 A skyline at the horizon, drawn and not photographed (2026-12-06, @jeffrey: "can we consider adding a skybox … not just gray … something more like los angeles city skyline"): a mountain ridge all the way round, a downtown cluster with a crowned tower, a spired one and a stepped city hall, and a second, smaller cluster off to one side. It is the air's own colour gone dark, so it turns with the day, and its windows come on at dusk. No free 360° picture of Los Angeles was found that a public game may use; this needs no licence.
  const skyline = model(({ quad }) => {
    const TALL = 2.2, WIDE = 1.8; // (how much bigger than first drawn: it was a few pixels on a television)
    const at = (turn, e0) => { const e = e0 > 0 ? e0 * TALL : e0; return [Math.cos(turn) * R * Math.cos(e), R * Math.sin(e), Math.sin(turn) * R * Math.cos(e)]; };
    const haze = (turn) => airColor(s, { x: Math.cos(turn), y: 0, z: Math.sin(turn) });
    const rnd = (k) => { const v = Math.sin(k * 127.1 + 311.7) * 43758.5453; return v - Math.floor(v); };
    const light = 0.35 + 0.65 * Math.min(1, Math.max(0, s.sun.y + 0.25)), night = s.stars > 0.3, LOW = -0.03;
    const slab = (t0, t1, lo, hi, ink) => quad(at(t0, lo), at(t1, lo), at(t1, hi), at(t0, hi), ink);
    // ⛰️ The ridge: far, so nearly the air's colour.
    const ridge = (t) => 0.022 + 0.014 * Math.sin(t * 3 + 1.3) + 0.008 * Math.sin(t * 7 + 0.4) + 0.005 * Math.sin(t * 17 + 2.1) + 0.012 * Math.max(0, Math.cos(t - DOWNTOWN));
    const N = 96;
    for (let k = 0; k < N; k++) {
      const t0 = (k / N) * Math.PI * 2, t1 = ((k + 1) / N) * Math.PI * 2;
      const c0 = blendInk(haze(t0), tint(0x4b5568, light), 0.55), c1 = blendInk(haze(t1), tint(0x4b5568, light), 0.55);
      quad(at(t0, LOW), at(t1, LOW), at(t1, ridge(t1)), at(t0, ridge(t0)), [c0, c1, c1, c0]);
    }
    // 🏙️ A tower: its body, any steps or spire on top, and at night a few windows.
    const tower = (t, w, h, k, top = null) => {
      w *= WIDE;
      const ink = blendInk(haze(t), tint(k % 3 ? 0x232833 : 0x2e3442, light), 0.84), t0 = t - w / 2, t1 = t + w / 2;
      slab(t0, t1, LOW, h, ink);
      if (top === 'crown') { slab(t0 + w * 0.12, t1 - w * 0.12, h, h + 0.006, ink); slab(t0 + w * 0.3, t1 - w * 0.3, h + 0.006, h + 0.010, ink); }
      if (top === 'spire') { slab(t0 + w * 0.2, t1 - w * 0.2, h, h + 0.005, ink); slab(t - 0.0012, t + 0.0012, h + 0.005, h + 0.026, ink); }
      if (top === 'steps') { slab(t0 + w * 0.18, t1 - w * 0.18, h, h + 0.007, ink); slab(t0 + w * 0.34, t1 - w * 0.34, h + 0.007, h + 0.014, ink); slab(t - 0.001, t + 0.001, h + 0.014, h + 0.019, ink); }
      if (night) for (let row = 0; row < Math.floor(h / 0.008); row++) for (let col = 0; col < 2; col++)
        if (rnd(k * 31 + row * 7 + col) > 0.45) { const x = t0 + w * (0.2 + col * 0.42), y = 0.004 + row * 0.008; slab(x, x + w * 0.18, y, y + 0.003, rnd(k + row) > 0.5 ? 0xffd98a : 0xbfd4ff); }
    };
    const cluster = (centre, wide, count, tall, seed) => {
      for (let k = 0; k < count; k++) {
        const u = rnd(seed + k) * 2 - 1, mid = 1 - Math.abs(u); // (taller toward the middle)
        tower(centre + u * wide, 0.007 + rnd(seed + k * 3) * 0.008, 0.012 + tall * mid * mid * (0.45 + 0.55 * rnd(seed + k * 5)), seed + k);
      }
    };
    for (let k = 0; k < 70; k++) tower(rnd(900 + k) * Math.PI * 2, 0.008 + rnd(950 + k) * 0.01, 0.008 + rnd(990 + k) * 0.012, 900 + k); // (the low city, all round)
    cluster(DOWNTOWN, 0.3, 26, 0.075, 100);
    tower(DOWNTOWN - 0.02, 0.016, 0.098, 1, 'crown'); // (the round crowned one)
    tower(DOWNTOWN + 0.035, 0.014, 0.092, 2, 'spire'); // (the sail-topped one, and its spire)
    tower(DOWNTOWN + 0.34, 0.02, 0.04, 4, 'steps'); // (the city hall, off to one side)
    cluster(DOWNTOWN - 1.25, 0.11, 9, 0.045, 300); // (the second cluster)
  });
  domeKept = { step, model: [bands, lights, discs, skyline] };
  return domeKept.model;
}
