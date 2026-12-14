import { model, tint } from './paint.mjs';
import { airColor, blend as blendInk, skyAt, STEPS } from './sky.mjs';
import { loadMimeSky, placeholderStars } from './mime-sky.mjs';

// 🌞 The sky over the world (sky.mjs): a dome of bands from the horizon's
// colour up to overhead, the sun and the moon as squares on it, and the
// stars at night. Drawn at the eye and far behind everything, so it never
// comes closer; rebuilt only when the world's clock steps on.
// 🌌 The stars are the MIMEs (mime-sky.mjs): the old seeded stars until the
// catalogue arrives, asked for the first time night falls, then the dome is remade.
let starField = placeholderStars(), starsAsked = false;
export const skyStars = () => starField;
const GROUND_FAR = 0x4a5060; // 🌄 the far land's colour under the air (a city floor), before the light and the air are on it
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
  if (s.stars > 0.3 && !starsAsked) {
    starsAsked = true;
    loadMimeSky().then((mimes) => { if (mimes) { starField = mimes; domeKept = null; } });
  }
  const lights = model(({ quad }) => {
    if (s.stars > 0.3) for (const star of starField) {
      square(quad, star, star.size, star.bright ? blendInk(star.color, 0xffffff, 0.45) : star.color); // (a fresh or talked-about MIME burns whiter)
    }
    if (s.sun.y > -0.12) {
      // (The glow round the sun is in the air itself now: no square of it.)
    }
  });
  const discs = model(({ quad }) => {
    if (s.sun.y > -0.12) square(quad, s.sun, 150, s.sunColor);
    if (s.moon.y > -0.12) square(quad, s.moon, 110, 0xe9edf6);
  });
  domeKept = { step, model: [bands, lights, discs] };
  return domeKept.model;
}
