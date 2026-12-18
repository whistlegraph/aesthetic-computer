// 🦋 The butterfly-wing backpack (2026-12-03, @jeffrey: "a butterfly wing backpack that lets you jump and 'flap' after jumping to float / and then holding jump while in air flutters to glide down / but wings can be shot"). Worn on the back, apart from the hand: a body can hold a gun and wear the bag.
// The body carries `wings` (the wings' hits left, 0 when ruined) while it wears one, `flaps` (spent since it left the ground) and `glide` (gliding this step). match.mjs owns the bag; footwork.mjs flies it on both sides; view.mjs draws it.
export const WING_CODE = '5g3';
export const WINGS = Object.freeze({
  hp: 3, // hits the wings take before the bag is ruined
  lifts: [5, 4.5, 4, 3.5, 3], // what each flap of a time in the air adds to the rise, m/s; the ground gives them all back
  rise: 6, over: 0.35, // no flap pushes the rise past this (a jump is 10), but one on a rise already past it still adds `over` of its lift
  floor: -1, // a flap from a fall starts from no worse than this, so it always lifts
  float: 0.5, // seconds after a flap the body hangs: gravity at `floatGravity`, a fall damped
  floatGravity: 0.6,
  gravity: 0.6, // gravity in the air with whole wings on: easier to gain height than to lose it (2026-12-03, @jeffrey: "so it's easier to gain altitude than it is to lose it")
  refill: 1.5, // seconds of gliding that give one flap back
  glideAccel: 14, glideWish: 6, // gliding, any way pushed is had toward 6 m/s (promode air is put aside)
});
// 🎚️ Holding jump in the air flutters, its push shaped as an envelope (2026-12-03, @jeffrey: "more just at the start, then it can have a decay like an ADSR envelope"): up to `push` m/s² of lift over `attack` s, down to none over `decay`, and let go, what is left fades over `release`. The sustain is the glide's held fall (FALL). Each flutter after the first in one time in the air pushes `retrigger` as hard as the one before.
export const FLUTTER = Object.freeze({ attack: 0.1, decay: 0.8, release: 0.15, push: 26, retrigger: 0.7 });
const STRENGTH = [0, 0.5, 0.75, 1], FALL = [Infinity, 4, 2.2, 1]; // (by hits left: a torn wing lifts less and lets the body down faster)

export const flapLift = (p, n = p.flaps || 0) => (WINGS.lifts[n] ?? 0) * (STRENGTH[p.wings] || 0);
export const glideFall = (p) => FALL[p.wings] ?? Infinity;
const AIR = ['flaps', 'glide', 'floating', 'glided', 'flutterT', 'flutters', 'flutterOut', 'flutterFrom'];
// Down, or the bag off: the wings' count for this time in the air starts over.
export function endWings(p) { for (const k of AIR) delete p[k]; }

// Jump pressed in the air: one flap, if there are any left. It adds to the
// rise (a flap from a fall first stops most of it), up to `rise`, and the
// body floats a moment after it.
export function flap(p, cfg) {
  if (!(p.wings > 0) || (p.flaps || 0) >= WINGS.lifts.length) return false;
  const lift = flapLift(p);
  p.vy = Math.min(Math.max(WINGS.rise, p.vy + lift * WINGS.over), Math.max(p.vy, WINGS.floor) + lift);
  p.flaps = (p.flaps || 0) + 1;
  p.floating = Math.round(WINGS.float * (cfg.simHz || 60));
  return true;
}

// In the air with wings on, every step: lighter, and lighter still while a flap's float lasts.
export function wingAir(p, cfg) {
  if (!(p.wings > 0)) return endWings(p);
  const k = STRENGTH[p.wings];
  cfg.gravity *= 1 - (1 - WINGS.gravity) * k;
  if (p.floating > 0) {
    cfg.gravity *= 1 - (1 - WINGS.floatGravity) * k;
    if (p.vy < 0) p.vy *= 1 - 0.06 * k;
    if (!--p.floating) delete p.floating;
  }
}

// Jump held while falling: the wings hold the fall to a walk. Glided long enough, a flap comes back.
export function glide(p, cfg) {
  const fall = glideFall(p), hz = cfg.simHz || 60;
  if (p.vy <= -fall) { p.vy = -fall; cfg.gravity = 0; }
  else cfg.gravity = Math.min(cfg.gravity * 0.45, (p.vy + fall) * hz); // (eased into it, never past it)
  cfg.promode = null;
  cfg.airAccel = WINGS.glideAccel;
  cfg.airCapSpeed = WINGS.glideWish;
  p.glide = true;
  if (p.flaps > 0 && (p.glided = (p.glided || 0) + 1) >= WINGS.refill * hz) { p.flaps--; delete p.glided; }
}

// The flutter's envelope now, 0 to 1 (also how loud it is: client.mjs).
export function flutterLevel(p, hz = 60) {
  const { attack, decay, release } = FLUTTER;
  if (p?.flutterT !== undefined) { const t = p.flutterT / hz; return t < attack ? t / attack : Math.max(0, 1 - (t - attack) / decay); }
  if (p?.flutterOut !== undefined) return (p.flutterFrom || 0) * Math.max(0, 1 - p.flutterOut / hz / release);
  return 0;
}
// Every step in the air: a hold that starts (a press, or a hold from the jump once it falls) sets the envelope off; let go, it is released.
export function flutter(p, cfg, held, pressed) {
  if (!(p.wings > 0)) return;
  const hz = cfg.simHz || 60, { attack, decay, release } = FLUTTER;
  if (held && (pressed || (p.flutterT === undefined && p.vy < 0))) {
    p.flutterT = 0; p.flutters = (p.flutters || 0) + 1;
    delete p.flutterOut; delete p.flutterFrom;
  } else if (held && p.flutterT !== undefined) p.flutterT = Math.min(p.flutterT + 1, Math.round((attack + decay) * hz));
  else if (!held && p.flutterT !== undefined) { p.flutterFrom = flutterLevel(p, hz); delete p.flutterT; p.flutterOut = 1; }
  else if (p.flutterOut !== undefined && ++p.flutterOut >= release * hz) { delete p.flutterOut; delete p.flutterFrom; }
  const level = flutterLevel(p, hz);
  if (level > 0) cfg.gravity -= level * FLUTTER.push * STRENGTH[p.wings] * FLUTTER.retrigger ** ((p.flutters || 1) - 1);
}

// Where along a ray a body's wings are met (Infinity if not): a slab behind
// the back, across the shoulders and out past them, from the hips to the head.
const ACROSS = 0.9, BEHIND = [-0.55, -0.12], LOW = 1.15, HIGH = 0.05;
export function wingHit(p, from, dir, travel) {
  if (!(p?.wings > 0)) return Infinity;
  const yaw = (p.yaw * Math.PI) / 180, fx = Math.sin(yaw), fz = Math.cos(yaw), rx = Math.cos(yaw), rz = -Math.sin(yaw);
  const ox = from.x - p.x, oz = from.z - p.z;
  const o = [ox * rx + oz * rz, from.y - p.y, ox * fx + oz * fz], d = [dir.x * rx + dir.z * rz, dir.y, dir.x * fx + dir.z * fz];
  const lo = [-ACROSS, -LOW, BEHIND[0]], hi = [ACROSS, HIGH, BEHIND[1]];
  let near = 0, far = travel;
  for (let k = 0; k < 3; k++) {
    if (Math.abs(d[k]) < 1e-9) { if (o[k] < lo[k] || o[k] > hi[k]) return Infinity; continue; }
    let a = (lo[k] - o[k]) / d[k], b = (hi[k] - o[k]) / d[k];
    if (a > b) [a, b] = [b, a];
    near = Math.max(near, a); far = Math.min(far, b);
    if (near > far) return Infinity;
  }
  return near;
}

// 🎨 How it is drawn (view.mjs): two wings to a side, the upper broad and rounded, the lower smaller with a tail, each a fan of triangles from its middle out to a curved edge, with a thin dark rim and veins (2026-12-03, @jeffrey: "the butterfly wings could be less pixelated more iridescent"). Built with paint.mjs `model`, handed in, so the server never loads it.
// The outlines, the body's left (+x), out from the hinge at the origin.
const UPPER = [[0.03, 0], [0.1, 0.2], [0.22, 0.42], [0.4, 0.58], [0.6, 0.66], [0.76, 0.63], [0.86, 0.52], [0.86, 0.38], [0.78, 0.26], [0.62, 0.15], [0.42, 0.07], [0.2, 0.01]];
const LOWER = [[0.03, -0.02], [0.2, -0.05], [0.38, -0.12], [0.52, -0.22], [0.57, -0.34], [0.5, -0.44], [0.42, -0.5], [0.4, -0.7], [0.33, -0.52], [0.22, -0.44], [0.1, -0.3], [0.04, -0.14]];
// Morpho blue, by the angle the wing is seen at (`bin`, 0 edge-on to IRID_BINS - 1 face-on): cyan, violet, magenta, gold, round again.
export const IRID_BINS = 8;
const IRID = [0x3fe8ff, 0x4a7dff, 0x8a4dff, 0xe04dff, 0xff4fb0, 0xffb347, 0xfff07a, 0x6fffd0];
const DARK = 0x2a2226, RIM = 0x15101c, ROOT = 0x1d1640;
const mix = (a, b, t) => [16, 8, 0].reduce((c, s) => c | Math.round(((a >> s) & 255) * (1 - t) + ((b >> s) & 255) * t) << s, 0);
const ink = (t) => { const u = ((t % 1) + 1) % 1 * IRID.length, i = Math.floor(u); return mix(IRID[i], IRID[(i + 1) % IRID.length], u - i); };
const kept = new Map();
// `side` 1 is the body's left (a model's +x), -1 its right. `lost`: hits taken (WINGS.hp is ruined): each bites notches out of the edge and dulls the sheen, and ruined it is dark with none. `cheap` (an FF1): half the edge, no veins, one colour whatever the angle.
export function wingModel(model, part, side, lost, bin = 0, cheap = false) {
  const key = `${part}:${side}:${lost}:${cheap ? 0 : bin}:${cheap ? 1 : 0}`;
  if (kept.has(key)) return kept.get(key);
  const ruined = lost >= WINGS.hp, dull = ruined ? 0.8 : lost * 0.25, sheen = ruined ? 0 : 1 - lost * 0.3;
  let edge = (part === 'upper' ? UPPER : LOWER).map(([x, y], i) => {
    const bite = ((i * 37 + (part === 'upper' ? 11 : 3) + (side > 0 ? 7 : 0)) * 53 % 100) / 100 < lost * 0.22 && i > 1;
    return bite ? [x * 0.62, y * 0.62] : [x, y];
  });
  if (cheap) edge = edge.filter((_, i) => i % 2 === 0);
  const mid = edge.reduce((m, [x, y]) => [m[0] + x / edge.length, m[1] + y / edge.length], [0, 0]);
  const at = ([x, y], z = 0) => [side * x, y, z];
  const t0 = bin / IRID_BINS + (part === 'upper' ? 0 : 0.12);
  const made = model(({ tri, quad }) => {
    for (let i = 0; i < edge.length; i++) {
      const a = edge[i], b = edge[(i + 1) % edge.length];
      const shade = (k) => mix(cheap ? ink(part === 'upper' ? 0.1 : 0.3) : mix(ink(t0 + k * 0.025), 0xffffff, 0.08), DARK, dull);
      const core = mix(mix(ROOT, ink(t0 + 0.4), sheen * 0.35), DARK, dull);
      tri(at(mid), at(a), at(b), cheap ? [core, shade(0), shade(0)] : [core, shade(i * sheen), shade((i + 1) * sheen)]);
      // (the rim: a thin dark band just inside the edge)
      if (!cheap) {
        const inA = [a[0] + (mid[0] - a[0]) * 0.06, a[1] + (mid[1] - a[1]) * 0.06], inB = [b[0] + (mid[0] - b[0]) * 0.06, b[1] + (mid[1] - b[1]) * 0.06];
        quad(at(a, 0.004), at(b, 0.004), at(inB, 0.004), at(inA, 0.004), RIM);
      }
    }
    // (veins: from the hinge out to every third point of the edge)
    if (!cheap) for (let i = 2; i < edge.length - 1; i += 3) {
      const [x, y] = edge[i], l = Math.hypot(x, y) || 1, nx = (-y / l) * 0.007, ny = (x / l) * 0.007;
      quad(at([0.03 + nx, ny], 0.005), at([x * 0.9 + nx, y * 0.9 + ny], 0.005), at([x * 0.9 - nx, y * 0.9 - ny], 0.005), at([0.03 - nx, -ny], 0.005), RIM);
    }
  });
  kept.set(key, made);
  return made;
}
// Which bin a wing is in, seen from `eye`: its face-on-ness, from the normal (+z of the model as turned by `pitch` then `yaw`).
export function iridBin(eye, x, y, z, yaw, pitch) {
  const nx = Math.sin(yaw) * Math.cos(pitch), ny = -Math.sin(pitch), nz = Math.cos(yaw) * Math.cos(pitch);
  const vx = eye.x - x, vy = eye.y - y, vz = eye.z - z, l = Math.hypot(vx, vy, vz) || 1;
  return Math.min(IRID_BINS - 1, Math.floor((Math.abs(nx * vx + ny * vy + nz * vz) / l) * IRID_BINS));
}
// The pack, its hinge at the origin: the body's back is ahead of it (+z), the straps over the shoulders.
export function packModel(model) {
  if (!kept.has('pack')) kept.set('pack', model(({ box }) => {
    box(0, -0.04, 0.07, 0.26, 0.34, 0.12, 0x5b3a8c);
    box(0, 0.06, 0.005, 0.07, 0.07, 0.02, 0xffe066);
    for (const x of [-0.11, 0.11]) {
      box(x, 0.2, 0.25, 0.05, 0.04, 0.34, 0xff3296);
      box(x, -0.02, 0.42, 0.05, 0.42, 0.03, 0xff3296);
    }
  }));
  return kept.get('pack');
}
