import { model, tint } from './paint.mjs';
import { airColor, blend as blendInk, overcast, skyAt, skyColor, STEPS } from './sky.mjs';
import { loadMimeSky, placeholderStars } from './mime-sky.mjs';

// 🌞 The sky over the world (sky.mjs): a dome of bands from the horizon's
// colour up to overhead, the sun and moon on it, and the
// stars at night. Drawn at the eye and far behind everything, so it never
// comes closer; rebuilt only when the world's clock steps on.
// 🌌 The stars are the MIMEs (mime-sky.mjs): the old seeded stars until the
// catalogue arrives, asked for the first time night falls, then the dome is remade.
let starField = placeholderStars(), starsAsked = false;
export const skyStars = () => starField;
const GROUND_FAR = 0x4a5060; // 🌄 the far land's colour under the air (a city floor), before the light and the air are on it
// The two sides of a bank window can have different skies at the same time.
const domes = [null, null];

export const ROCKET_SKY = { horizon: 0xd76b39, mid: 0x293453, zenith: 0x05091c };

export function skyDome(step, bowl = false, rocketOpen = 0, snowing = false) {
  const index = bowl ? 1 : 0, domeKept = domes[index];
  // Limit rebuilds during the launch fade.
  const launch = Math.round(Math.max(0, Math.min(1, rocketOpen)) * 24) / 24;
  if (domeKept?.step === step && domeKept.bowl === bowl && domeKept.launch === launch && domeKept.snowing === snowing) return domeKept.model;
  const s = snowing ? overcast(skyAt(step / STEPS)) : skyAt(step / STEPS), R = 2350, n = 32;
  // (Each corner of the dome takes the air's colour along its own direction (sky.mjs airColor) and the faces cross between their corners: a gradient, with the sun's glow in it. It was seven rings of one colour each, which showed as stripes. Finer near the horizon, where the colour turns fastest.)
  const bands = model(({ quad }) => {
    // 🌄 Under the horizon the dome is the land, painted (2026-11-30, @jeffrey: an endless landscape, to be seen only): the air's own colour at the line, going over into a city floor's further down, so what lies off a roof is a ground lost in the air and not the sky again under it.
    const edges = [-Math.PI / 2, -0.7, -0.4, -0.22, -0.12, -0.06, -0.025, 0, 0.03, 0.07, 0.12, 0.18, 0.26, 0.36, 0.5, 0.68, 0.9, 1.2, Math.PI / 2];
    const at = (turn, e) => [Math.cos(turn) * R * Math.cos(e), R * Math.sin(e), Math.sin(turn) * R * Math.cos(e)];
    const air = (turn, e) => airColor(s, { x: Math.cos(turn) * Math.cos(Math.max(0, e)), y: Math.sin(Math.max(0, e)), z: Math.sin(turn) * Math.cos(Math.max(0, e)) });
    const ordinary = (turn, e) => (e >= 0 ? air(turn, e) : blendInk(air(turn, 0), tint(GROUND_FAR, 0.55 + 0.45 * Math.max(0, s.sun.y + 0.2)), 0.72 * Math.min(1, Math.pow(-e / 0.4, 0.7))));
    const ink = !launch ? ordinary : (turn, e) => {
      const color = e < 0 ? blendInk(ROCKET_SKY.horizon, 0x201924, Math.min(1, -e / .22)) : skyColor(ROCKET_SKY, e);
      return launch === 1 ? color : blendInk(ordinary(turn, e), color, launch);
    };
    for (let b = 0; b < edges.length - 1; b++) {
      const lo = edges[b], hi = edges[b + 1];
      for (let k = 0; k < n; k++) {
        const t0 = (k / n) * Math.PI * 2, t1 = ((k + 1) / n) * Math.PI * 2;
        quad(at(t0, lo), at(t1, lo), at(t1, hi), at(t0, hi), [ink(t0, lo), ink(t1, lo), ink(t1, hi), ink(t0, hi)]);
      }
    }
  });
  const frame = (d, size) => {
    const flat = Math.hypot(d.x, d.z);
    const right = flat ? [d.z / flat, 0, -d.x / flat] : [1, 0, 0];
    const up = [d.y * right[2], d.z * right[0] - d.x * right[2], -d.y * right[0]];
    return (a, b, depth = 0) => [d.x, d.y, d.z].map((v, i) => v * (R - depth * size / 2) + (right[i] * a + up[i] * b) * size / 2);
  };
  const square = (quad, d, size, color) => {
    const corner = frame(d, size);
    quad(corner(-1, -1), corner(1, -1), corner(1, 1), corner(-1, 1), color);
  };
  if (!snowing && s.stars > 0.3 && !starsAsked) {
    starsAsked = true;
    loadMimeSky().then((mimes) => { if (mimes) { starField = mimes; domes.fill(null); } });
  }
  const lights = model(({ quad }) => {
    const visibility = snowing ? 0 : s.stars > 0.3 ? 1 : launch;
    if (visibility) for (const star of starField) {
      square(quad, star, star.size * visibility, star.bright ? blendInk(star.color, 0xffffff, 0.45) : star.color); // (a fresh or talked-about MIME burns whiter)
    }
  });
  const discs = model(({ tri, quad }) => {
    if (snowing) return;
    if (bowl && s.sun.y > -0.12) {
      // Only the hemisphere facing the eye is visible. Shade its limb before
      // the sky pass flattens the depth of all the celestial bodies.
      const point = frame(s.sun, 150), center = point(0, 0, 1);
      let inner, innerInk = blendInk(s.sunColor, 0xffffff, .55);
      for (let j = 1; j <= 4; j++) {
        const angle = j * Math.PI / 8, radius = Math.sin(angle), depth = Math.cos(angle);
        const ink = blendInk(s.sunColor, 0xffffff, .55 * depth);
        const ring = Array.from({ length: n }, (_, i) => {
          const a = i * 2 * Math.PI / n;
          return point(radius * Math.cos(a), radius * Math.sin(a), depth);
        });
        for (let i = 0; i < n; i++) {
          const next = (i + 1) % n;
          if (inner) quad(inner[i], ring[i], ring[next], inner[next], [innerInk, ink, ink, innerInk]);
          else tri(center, ring[i], ring[next], [innerInk, ink, ink]);
        }
        inner = ring;
        innerInk = ink;
      }
    } else if (s.sun.y > -0.12) square(quad, s.sun, 150, s.sunColor);
    if (s.moon.y > -0.12) square(quad, s.moon, 110, 0xe9edf6);
  });
  domes[index] = { step, bowl, launch, snowing, model: [bands, lights, discs] };
  return domes[index].model;
}

// The deck rotates the directions, but the horizon belongs to the original sky.
// Keep the ghosts at the source's camera depth along the line through the lens.
export function bowlSkyFlares(camera, sky, sunHeight, scale) {
  const { eye, forward } = camera, flares = [];
  for (const moon of [false, true]) {
    const height = moon ? -sunHeight : sunHeight;
    if (height <= -.12) continue;
    const d = moon ? sky.moon : sky.sun, distance = 2350 * .96 * scale;
    const source = [eye.x + distance * d.x, eye.y + distance * d.y, eye.z + distance * d.z];
    const screen = camera.project(...source);
    if (!screen) continue;
    const edge = Math.max(Math.abs(screen.x), Math.abs(screen.y));
    if (edge >= 1) continue;
    const power = Math.min(1, (1 - edge) * 5) * Math.min(1, (height + .12) / .16) * (moon ? .42 : 1);
    const color = moon ? [.56, .75, 1] : [1, .76, .38];
    flares.push([source, (moon ? 165 : 240) * scale, color, .48 * power]);
    const axis = [eye.x, eye.y, eye.z].map((v, i) => v + forward[i] * screen.depth);
    const ghost = k => axis.map((v, i) => v + (source[i] - v) * k);
    flares.push([ghost(.38), 44 * scale, color, .12 * power]);
    flares.push([ghost(-.52), 95 * scale, moon ? [.55, .64, 1] : [.48, .85, 1], .085 * power]);
  }
  return flares;
}
