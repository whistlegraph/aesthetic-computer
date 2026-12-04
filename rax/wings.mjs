// 🦋 The butterfly-wing backpack (2026-12-03, @jeffrey: "a butterfly wing backpack that lets you jump and 'flap' after jumping to float / and then holding jump while in air flutters to glide down / but wings can be shot"). Worn on the back, apart from the hand: a body can hold a gun and wear the bag.
// The body carries `wings` (the wings' hits left, 0 when ruined) while it wears one, `flaps` (spent since it left the ground) and `glide` (gliding this step). match.mjs owns the bag; footwork.mjs flies it on both sides; view.mjs draws it.
export const WINGS = Object.freeze({
  hp: 3, // hits the wings take before the bag is ruined
  flaps: 4, // in one time in the air; the ground gives them back
  flap: 7, // the first flap's upward speed, m/s (a jump is 10)
  fade: 0.8, // each flap after is this much of the one before
  glideAccel: 14, glideWish: 6, // gliding, any way pushed is had toward 6 m/s (promode air is put aside)
});
const STRENGTH = [0, 0.5, 0.75, 1], FALL = [Infinity, 6, 4, 2.4]; // (by hits left: a torn wing lifts less and lets the body down faster)

export const flapLift = (p, n = p.flaps || 0) => WINGS.flap * WINGS.fade ** n * STRENGTH[p.wings] || 0;
export const glideFall = (p) => FALL[p.wings] ?? Infinity;

// Jump pressed in the air: one flap, if there are any left. Its lift is a
// floor under the body's own rise, so a flap at the top of a jump floats it
// on and one pressed on the way up is wasted.
export function flap(p) {
  if (!(p.wings > 0) || (p.flaps || 0) >= WINGS.flaps) return false;
  p.vy = Math.max(p.vy, flapLift(p));
  p.flaps = (p.flaps || 0) + 1;
  return true;
}

// Jump held while falling: the wings flutter and hold the fall to a walk.
export function glide(p, cfg) {
  const fall = glideFall(p);
  if (p.vy <= -fall) { p.vy = -fall; cfg.gravity = 0; }
  else cfg.gravity = Math.min(cfg.gravity * 0.45, (p.vy + fall) * (cfg.simHz || 60)); // (eased into it, never past it)
  cfg.promode = null;
  cfg.airAccel = WINGS.glideAccel;
  cfg.airCapSpeed = WINGS.glideWish;
  p.glide = true;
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

// 🎨 How it is drawn (view.mjs), from pixels of colour: two wings to a side, the upper rising from the pack and the lower hanging, each row a line of cells out from the hinge. Built with paint.mjs `model`, handed in, so the server never loads it.
const INKS = { k: 0x1b1424, o: 0xff7a1a, y: 0xffe066, w: 0xfff6e8, p: 0xff3296, c: 0x3fe0d0 };
const UPPER = ['...kkk', '..kyok', '.kooowk', 'kpooook', 'kpcok..'], LOWER = ['kpok..', 'kocok.', '.kowk.', '..kk..'];
const CELL = 0.12, THIN = 0.02, DARK = 0x2a2226;
const mix = (a, b, t) => [16, 8, 0].reduce((c, s) => c | Math.round(((a >> s) & 255) * (1 - t) + ((b >> s) & 255) * t) << s, 0);
const kept = new Map();
// `side` 1 is the body's left (a model's +x), -1 its right. `lost`: hits taken (WINGS.hp is ruined), each tearing cells out and dulling the rest.
export function wingModel(model, part, side, lost) {
  const key = `${part}:${side}:${lost}`;
  if (!kept.has(key)) kept.set(key, model(({ box }) => {
    const rows = part === 'upper' ? UPPER : LOWER;
    rows.forEach((row, r) => [...row].forEach((ch, c) => {
      if (!INKS[ch]) return;
      const torn = ((r * 7 + c * 13 + (part === 'upper' ? 3 : 11) + (side > 0 ? 5 : 0)) * 37 % 100) / 100;
      if (torn < lost * 0.17 && c > 0) return;
      const y = part === 'upper' ? (rows.length - 1 - r) * CELL + CELL / 2 : -(r * CELL + CELL / 2);
      box(side * (c * CELL + CELL / 2 + 0.02), y, 0, CELL, CELL, THIN, mix(INKS[ch], DARK, lost >= WINGS.hp ? 0.75 : lost * 0.22));
    }));
  }));
  return kept.get(key);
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
