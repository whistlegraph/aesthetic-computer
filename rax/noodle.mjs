// 🍝 Pool noodles (2026-12-19, @jeffrey: "can we add pool noodles to bop
// people with in rax for when the pool is up and use nice noodle / foam sim").
// Two come in with every wave that fills the bowl (match.mjs washAshore) and
// float on the pool it leaves. One in the hand is swung with the trigger:
// whoever is in front of it is bopped. A noodle hurts nobody. The bopped body
// is nudged, and the bop is counted with the bopper's others.
//
// This file is the noodle's measurements, the things the wave brings, and the
// foam itself: a chain of knots the page steps each frame (view.mjs), held at
// the hand and free from there to the tip.
import { sourceGeometry } from './object-language.mjs';

export const NOODLE = Object.freeze({
  length: 1.5, // metres, grip to tip
  radius: 0.034,
  knots: 12,
  reach: 2.3, // metres from the body's middle to another's, at most
  cone: 0.45, // the cosine of the half-angle in front that a swing covers
  tall: 1.7, // how far above or below a body may be
  rest: 0.5, // seconds between swings
  swing: 0.36, // seconds the arm takes
  contact: 0.14, // seconds into the swing the foam arrives
  shove: 2.2, // metres a second, to the bopped body
  hop: 1.6,
  floats: 0.05, // how deep a loose one sits in the water
});
export const NOODLE_COLORS = Object.freeze([0xff4fa3, 0x39d98a, 0xffd23f, 0x3fb8ff, 0xff7a3d, 0xb56bff]);
export const isNoodle = (thing) => !!thing?.noodle;

const models = new Map();
// What lies in the store's list: a straight tube with its grip at the origin, reaching +z (builders.mjs `poke`).
// The page draws the foam itself; this form is the thing's outline and its extent.
function noodleObject(noodleColor) {
  if (!models.has(noodleColor)) {
    const rgb = [noodleColor >> 16, (noodleColor >> 8) & 255, noodleColor & 255].join(' ');
    models.set(noodleColor, sourceGeometry({ name: 'Pool noodle', source: `
      (ink ${rgb}) (capsule 0 0 -.12 0 0 ${NOODLE.length - 0.12} ${NOODLE.radius} 6)` }));
  }
  return { id: 'house-noodle', owner: 'house', house: true, item: 'poke', noodle: true, noodleColor, x: 0, z: 0, geometry: models.get(noodleColor), version: 1 };
}
// The two a wave brings: colours nobody is holding, moving through the list with the waves.
export function waveNoodles(cycle, held = [], count = 2) {
  const used = new Set(held.map((o) => o.noodleColor)), start = ((cycle % NOODLE_COLORS.length) + NOODLE_COLORS.length) % NOODLE_COLORS.length;
  return NOODLE_COLORS.slice(start).concat(NOODLE_COLORS.slice(0, start)).filter((c) => !used.has(c)).slice(0, count).map(noodleObject);
}

// Whether `q` is where a swing by `p`, facing `f` (a unit vector), lands.
export function noodleReaches(p, f, q) {
  const dx = q.x - p.x, dz = q.z - p.z, d = Math.hypot(dx, dz);
  if (d > NOODLE.reach || Math.abs(q.y - p.y) > NOODLE.tall) return false;
  const flat = Math.hypot(f.x, f.z) || 1;
  return d < 0.5 || (dx * f.x + dz * f.z) / (d * flat) >= NOODLE.cone;
}

// 🏏 The arm's swing, `age` seconds in: how far the grip is turned from the
// look (degrees: `yaw` to the right, `pitch` up). It winds up to the right and
// above, comes down across, and goes back to rest.
export function swingPose(age) {
  const rest = { yaw: 14, pitch: 38 };
  if (!(age >= 0) || age >= NOODLE.swing) return rest;
  const t = age / NOODLE.swing, ease = (x) => x * x * (3 - 2 * x);
  const wind = { yaw: 62, pitch: 68 }, through = { yaw: -48, pitch: -22 };
  const mix = (a, b, k) => ({ yaw: a.yaw + (b.yaw - a.yaw) * k, pitch: a.pitch + (b.pitch - a.pitch) * k });
  if (t < 0.22) return mix(rest, wind, ease(t / 0.22));
  if (t < 0.55) return mix(wind, through, ease((t - 0.22) / 0.33));
  return mix(through, rest, ease((t - 0.55) / 0.45));
}

// 🧽 Foam. Closed-cell polyethylene is very light for its width, so the air
// holds it nearly as much as its own stiffness does: it sags a little held
// level, lags behind a fast hand, and shivers for a moment after a blow before
// the air takes the motion out of it.
//
// The chain is knots a fixed way apart. The first two are the hand's (the
// grip is a clamp: a place and a direction). Each one after is moved by its
// own momentum, gravity and the air's drag, then pulled part of the way to
// where a straight noodle would put it (the bend's stiffness), set back to its
// distance from the one before, and kept out of the ground. The steps are of a
// fixed length, so it is the same foam at any frame rate.
const STEP = 1 / 240;
export const FOAM = Object.freeze({ gravity: -9.81, weight: 0.22, drag: 4, bend: 0.02, loss: 0.15, kink: Math.cos((6 * Math.PI) / 180), far: 3 });

export function newNoodle(root, dir, knots = NOODLE.knots) {
  const seg = NOODLE.length / (knots - 1);
  const p = Array.from({ length: knots }, (_, i) => [root[0] + dir[0] * seg * i, root[1] + dir[1] * seg * i, root[2] + dir[2] * seg * i]);
  return { p, old: p.map((q) => [...q]), seg, owed: 0 };
}

// Step the foam `dt` seconds with the grip at `root`, pointing along `dir` (a
// unit vector). `floor(x, z)`: the ground's height there, if there is any.
export function stepNoodle(n, root, dir, dt, floor = null) {
  const { p, old, seg } = n, last = p.length - 1;
  // Carried across a seam, or picked up: it comes with the hand, at rest.
  if (Math.hypot(root[0] - p[0][0], root[1] - p[0][1], root[2] - p[0][2]) > FOAM.far) {
    const fresh = newNoodle(root, dir, p.length);
    n.p = fresh.p; n.old = fresh.old; n.owed = 0;
    return n;
  }
  n.owed = Math.min(0.1, n.owed + Math.max(0, dt));
  const from = [p[0].slice(), p[1].slice()], steps = Math.floor(n.owed / STEP);
  const to = [root, [root[0] + dir[0] * seg, root[1] + dir[1] * seg, root[2] + dir[2] * seg]];
  const keep = Math.exp(-FOAM.drag * STEP), fall = FOAM.gravity * FOAM.weight * STEP * STEP;
  for (let s = 1; s <= steps; s++) {
    const k = s / steps;
    for (let i = 0; i < 2; i++) for (let a = 0; a < 3; a++) { old[i][a] = p[i][a]; p[i][a] = from[i][a] + (to[i][a] - from[i][a]) * k; }
    for (let i = 2; i <= last; i++) {
      for (let a = 0; a < 3; a++) {
        // The foam's own loss: a knot gives up part of what it moves by that the one before it does not.
        const before = p[i - 1][a] - old[i - 1][a], own = p[i][a] - old[i][a];
        const v = (own + (before - own) * FOAM.loss) * keep;
        old[i][a] = p[i][a];
        p[i][a] += v + (a === 1 ? fall : 0);
      }
    }
    for (let i = 2; i <= last; i++) {
      const a = p[i - 2], b = p[i - 1], c = p[i];
      const ux = b[0] - a[0], uy = b[1] - a[1], uz = b[2] - a[2], ul = Math.hypot(ux, uy, uz) || 1;
      // Toward straight on from the two before it.
      c[0] += (b[0] + (ux / ul) * seg - c[0]) * FOAM.bend;
      c[1] += (b[1] + (uy / ul) * seg - c[1]) * FOAM.bend;
      c[2] += (b[2] + (uz / ul) * seg - c[2]) * FOAM.bend;
      // It bows; it does not fold. Past the kink a joint gives no further.
      {
        const wx = c[0] - b[0], wy = c[1] - b[1], wz = c[2] - b[2], wl = Math.hypot(wx, wy, wz) || 1;
        const along = (wx * ux + wy * uy + wz * uz) / (wl * ul);
        if (along < FOAM.kink) {
          const fx = ux / ul, fy = uy / ul, fz = uz / ul, d = wl * along;
          let sx = wx - fx * d, sy = wy - fy * d, sz = wz - fz * d;
          const sl = Math.hypot(sx, sy, sz) || 1, out = Math.sqrt(1 - FOAM.kink * FOAM.kink) * seg / sl;
          c[0] = b[0] + fx * FOAM.kink * seg + sx * out;
          c[1] = b[1] + fy * FOAM.kink * seg + sy * out;
          c[2] = b[2] + fz * FOAM.kink * seg + sz * out;
        }
      }
      // Foam does not stretch.
      const dx = c[0] - b[0], dy = c[1] - b[1], dz = c[2] - b[2], d = Math.hypot(dx, dy, dz) || 1, fix = seg / d;
      c[0] = b[0] + dx * fix; c[1] = b[1] + dy * fix; c[2] = b[2] + dz * fix;
      // The ground has the last word: laid along it, a knot gives up a hair of its distance until the next step.
      if (floor) { const ground = floor(c[0], c[2]); if (Number.isFinite(ground) && c[1] < ground + NOODLE.radius) c[1] = ground + NOODLE.radius; }
    }
  }
  n.owed -= steps * STEP;
  return n;
}

// A blow met something `along` the noodle (0 at the grip, 1 at the tip): the
// foam there is thrown back the way `push` points (metres a second).
export function whackNoodle(n, push, along = 0.8) {
  const { p, old } = n, last = p.length - 1;
  for (let i = 2; i <= last; i++) {
    const w = Math.exp(-(((i / last) - along) ** 2) / 0.08) * STEP;
    for (let a = 0; a < 3; a++) old[i][a] -= push[a] * w;
  }
}

// A loose one on the water or the court: straight, bowed a little, lifting with the ripples.
export function looseNoodle(x, y, z, yaw, time, afloat, knots = NOODLE.knots) {
  const seg = NOODLE.length / (knots - 1), s = Math.sin(yaw), c = Math.cos(yaw);
  return Array.from({ length: knots }, (_, i) => {
    const t = i / (knots - 1) - 0.5, along = t * NOODLE.length;
    const bow = afloat ? 0.025 * Math.sin(time * 1.7 + t * 5) : 0;
    return [x + s * along + c * 0.035 * (1 - 4 * t * t), y + NOODLE.radius + bow, z + c * along - s * 0.035 * (1 - 4 * t * t)];
  }, seg);
}

// 🎨 The foam's skin about its knots: six sides, the top lit and the under side in shade, a darker ring at each end, and the hole a noodle has down its middle.
export function paintNoodle({ quad, tri }, pts, color) {
  const sides = 6, last = pts.length - 1, r = NOODLE.radius;
  const shade = (k) => ((Math.min(255, (color >> 16) * k) | 0) << 16) | ((Math.min(255, ((color >> 8) & 255) * k) | 0) << 8) | (Math.min(255, (color & 255) * k) | 0);
  const rings = [];
  let nx = 0, ny = 1, nz = 0; // a normal carried along the tube, so the skin does not twist
  for (let i = 0; i <= last; i++) {
    const a = pts[Math.max(0, i - 1)], b = pts[Math.min(last, i + 1)];
    let tx = b[0] - a[0], ty = b[1] - a[1], tz = b[2] - a[2];
    const tl = Math.hypot(tx, ty, tz) || 1; tx /= tl; ty /= tl; tz /= tl;
    const dot = nx * tx + ny * ty + nz * tz;
    nx -= dot * tx; ny -= dot * ty; nz -= dot * tz;
    let nl = Math.hypot(nx, ny, nz);
    if (nl < 1e-4) { nx = tz; ny = 0; nz = -tx; nl = Math.hypot(nx, ny, nz) || 1; if (nl === 1 && !nx && !nz) nx = 1; }
    nx /= nl; ny /= nl; nz /= nl;
    const bx = ty * nz - tz * ny, by = tz * nx - tx * nz, bz = tx * ny - ty * nx;
    rings.push(Array.from({ length: sides }, (_, k) => {
      const ang = (k / sides) * 2 * Math.PI, cs = Math.cos(ang) * r, sn = Math.sin(ang) * r;
      return [pts[i][0] + nx * cs + bx * sn, pts[i][1] + ny * cs + by * sn, pts[i][2] + nz * cs + bz * sn];
    }));
  }
  for (let i = 0; i < last; i++) {
    const end = i === 0 || i === last - 1;
    for (let k = 0; k < sides; k++) {
      const j = (k + 1) % sides, up = (rings[i][k][1] + rings[i][j][1]) / 2 - pts[i][1];
      quad(rings[i][k], rings[i][j], rings[i + 1][j], rings[i + 1][k], shade((end ? 0.78 : 0.92) + 0.3 * Math.max(-0.6, Math.min(0.6, up / r))));
    }
  }
  for (const i of [0, last]) {
    const hole = rings[i].map((v) => v.map((x, a) => pts[i][a] + (x - pts[i][a]) * 0.45));
    for (let k = 0; k < sides; k++) {
      const j = (k + 1) % sides;
      quad(rings[i][k], rings[i][j], hole[j], hole[k], shade(0.7));
      tri(hole[k], hole[j], pts[i], shade(0.22));
    }
  }
}
