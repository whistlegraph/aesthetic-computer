// 🎧 Cool headphones (2026-12-04, @jeffrey: "can we add cool headphones too / on a gear table / and they would plug into ur wrist / and make it so your volume / radio is much louder more stereo / and you have deeper enemy warnings / signals / and ur head gets a little warped / displaced by ur audio in ur speakers / which makes it harder to spot / get shot u / if ur audio / stereo is loud").
// Worn on the head, apart from the hand, as the wing bag is worn on the back. The body carries `phones` (which pair: 1, 2 or 3) while it wears a pair, and `loud` (0 to 100: how loud the wearer's own radio is in their ears, client.mjs sends it). match.mjs owns the pair; the head it warps is the same in the room's sums (hitboxes.mjs bodyBoxes) as on the screen (view.mjs).
import { HZ } from './world.mjs';

export const PHONES = Object.freeze({
  most: 0.1, // metres the head is thrown each way at full loudness (up and down half that): never past 15 cm in all
  gain: 2.4, // how much louder the wrist radio is in them (sfx.mjs)
  wide: 1.8, // how far the stereo is spread
  reach: 22, // metres the watch warns of a head from in them (14 without: wrist.mjs wristThreats)
  cord: 1.05, // the cable's length from the left cup to the watch
  every: 120, // ms between the loudness the client tells the room, at most
});
// One pair a colour: [shell, cushion, light].
export const PHONE_INKS = Object.freeze([
  [0xff3fa4, 0x1d1a24, 0x7ff6ff],
  [0x37e0ff, 0x18202a, 0xffe14a],
  [0xa6ff4d, 0x1c2418, 0xff5ce1],
]);
export const phoneInk = (n) => PHONE_INKS[((n || 1) - 1) % PHONE_INKS.length];

const STILL = Object.freeze({ x: 0, y: 0, z: 0 });
// 🌀 Where loudness throws the head: a few slow sines a seat, the same for the same (loud, tick, seat) on the server and on every screen. `tick` may be fractional (the screen's smooth clock); the room's is whole. Each way at most `most` × loud/100 (up and down half that).
export function headWarp(loud = 0, tick = 0, seat = 0) {
  const k = Math.max(0, Math.min(100, Number(loud) || 0)) / 100 * PHONES.most;
  if (!k) return STILL;
  const t = tick / HZ, s = (seat || 0) * 2.39996; // (the golden angle: no two seats sway alike)
  return {
    x: k * (0.6 * Math.sin(t * 7.3 + s) + 0.4 * Math.sin(t * 13.7 + 2.1 * s)),
    y: k * 0.5 * Math.sin(t * 9.1 + 1.3 * s),
    z: k * (0.6 * Math.sin(t * 6.1 + 0.7 * s) + 0.4 * Math.sin(t * 12.9 + 2.9 * s)),
  };
}

// 🎚️ The loudness to tell the room: the radio's level (0..1) eased, quick up and slow down, as a whole number 0..100.
export function easeLoud(was, level, dt) {
  const k = 1 - Math.exp(-dt / (level > was ? 0.06 : 0.35));
  return was + (Math.max(0, Math.min(1, level)) - was) * k;
}

// 〰️ The cord from `a` (the cup) to `b` (the watch), sagging as a cord `PHONES.cord` long does: `n` + 1 points. (A parabola under the straight line, as deep as the slack left over, swung a little by `sway`.)
export function cordPoints(a, b, n = 8, sway = 0) {
  const d = Math.hypot(b[0] - a[0], b[1] - a[1], b[2] - a[2]);
  const sag = 0.45 * Math.sqrt(Math.max(0, PHONES.cord * PHONES.cord - d * d)) + 0.03;
  const out = [];
  for (let i = 0; i <= n; i++) {
    const t = i / n, dip = 4 * t * (1 - t);
    out.push([a[0] + (b[0] - a[0]) * t + sway * dip * 0.3, a[1] + (b[1] - a[1]) * t - sag * dip, a[2] + (b[2] - a[2]) * t + sway * dip * 0.2]);
  }
  return out;
}

// 🎧 The pair, in the head's own frame (standing on the ground as view.mjs's head does, its middle 1.59 m up): a band over the top, a yoke and a big cup each side over the ear, a light on each cup.
const kept = new Map();
export function phonesModel(model, n = 1) {
  if (kept.has(n)) return kept.get(n);
  const [shell, pad, light] = phoneInk(n);
  const made = model(({ box, quad }) => {
    const cy = 1.6, rx = 0.27, ry = 0.37, half = 0.03, steps = 10; // (wide and tall enough to clear the head's two lobes on top)
    // The band: a thick ribbon on a half oval over the skull, out of the top of one yoke and into the other.
    const ring = (r, a) => [Math.cos(a) * (rx + r), cy + Math.sin(a) * (ry + r)];
    for (let k = 0; k < steps; k++) {
      const a0 = (k / steps) * Math.PI, a1 = ((k + 1) / steps) * Math.PI;
      const [o0, o1, i0, i1] = [ring(0.014, a0), ring(0.014, a1), ring(-0.014, a0), ring(-0.014, a1)];
      quad([o0[0], o0[1], -half], [o1[0], o1[1], -half], [o1[0], o1[1], half], [o0[0], o0[1], half], shell);
      quad([i0[0], i0[1], half], [i1[0], i1[1], half], [i1[0], i1[1], -half], [i0[0], i0[1], -half], pad);
      quad([o0[0], o0[1], half], [o1[0], o1[1], half], [i1[0], i1[1], half], [i0[0], i0[1], half], shell);
      quad([i0[0], i0[1], -half], [i1[0], i1[1], -half], [o1[0], o1[1], -half], [o0[0], o0[1], -half], shell);
    }
    for (const side of [-1, 1]) {
      box(side * 0.27, 1.64, 0, 0.03, 0.08, 0.05, 0x2a2d36); // the yoke
      box(side * 0.262, 1.56, 0, 0.075, 0.19, 0.17, shell); // the cup
      box(side * 0.222, 1.56, 0, 0.02, 0.17, 0.15, pad); // its cushion, against the head
      box(side * 0.302, 1.56, 0, 0.012, 0.1, 0.09, 0x1a1b22); // the plate…
      box(side * 0.309, 1.56, 0, 0.006, 0.05, 0.05, light); // …and its light
    }
    box(0.262, 1.455, 0.02, 0.03, 0.03, 0.03, 0x15161c); // the jack, under the left cup (+x is the body's left: view.mjs `right` is -x)
  });
  kept.set(n, made);
  return made;
}
// Where the left cup's jack is in the head's frame (the cord leaves from there).
export const JACK = Object.freeze([0.262, 1.44, 0.02]);
