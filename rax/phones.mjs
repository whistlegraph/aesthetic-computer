// 🎧 Cool headphones (2026-12-04, @jeffrey: "can we add cool headphones too / on a gear table / and they would plug into ur wrist / and make it so your volume / radio is much louder more stereo / and you have deeper enemy warnings / signals / and ur head gets a little warped / displaced by ur audio in ur speakers / which makes it harder to spot / get shot u / if ur audio / stereo is loud").
// Worn on the head, apart from the hand, as the wing bag is worn on the back. The body carries `phones` (which pair: 1, 2 or 3) while it wears a pair, and `loud` (0 to 100: how loud the wearer's own radio is in their ears, client.mjs sends it). match.mjs owns the pair; the head it warps is the same in the room's sums (hitboxes.mjs bodyBoxes) as on the screen (view.mjs).
import { HZ } from './world.mjs';

export const PHONES = Object.freeze({
  most: 0.1, // metres the head is thrown each way at full loudness (up and down half that): never past 15 cm in all
  gain: 2.4, // how much louder the wrist radio is in them (sfx.mjs)
  wide: 1.8, // how far the stereo is spread
  reach: 22, // metres the watch warns of a head from in them (14 without: wrist.mjs wristThreats)
  range: 14, // metres the watch's Bluetooth reaches the cups (out as the drone, past this the link drops)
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

// 📶 The pair listen to the watch over Bluetooth, with no cord (2026-12-09, @jeffrey: "headphones tbh should be bluetooth anyway / but if ur drone is shot or something they die until it comes back / or if it goes far away the connection can die"). The watch is the drone (device.mjs), so the link is whole while it is worn, and out in the air it holds as far as `range`; shot down, it is gone until the watch has rebuilt. `watch` and `head` are { x, y, z } (no watch: none to listen to), `down` whether it is shot down.
// → { linked, why: null | 'down' | 'range' | 'none', signal: 0..1 (how much of the range is left) }.
export function phonesLink({ watch = null, head = null, down = false, range = PHONES.range } = {}) {
  if (down) return { linked: false, why: 'down', signal: 0 };
  if (!watch || !head) return { linked: false, why: 'none', signal: 0 };
  const d = Math.hypot(watch.x - head.x, watch.y - head.y, watch.z - head.z);
  if (!(d <= range)) return { linked: false, why: 'range', signal: 0 };
  return { linked: true, why: null, signal: Math.max(0, Math.min(1, 1 - d / range)) };
}

// ᛒ The Bluetooth rune as strokes in a square from -1 to 1 (x across, y up): the stem, and the two crossing arms with their points to the right.
export const RUNE = Object.freeze([[[0, -1], [0, 1]], [[0, 1], [.5, .5]], [[.5, .5], [-.5, -.5]], [[0, -1], [.5, -.5]], [[.5, -.5], [-.5, .5]]]);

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
      // …and on it the Bluetooth rune in the pair's light, read from outside the cup (+x is the body's left: view.mjs `right` is -x).
      const x = side * 0.3095, half = 0.0032, size = 0.026, at = (u, v) => [x, 1.56 + v * size, -side * u * size * 0.9];
      for (const [[u0, v0], [u1, v1]] of RUNE) {
        const du = u1 - u0, dv = v1 - v0, l = Math.hypot(du, dv) || 1, nu = (-dv / l) * half / size, nv = (du / l) * half / size;
        const p = [at(u0 + nu, v0 + nv), at(u1 + nu, v1 + nv), at(u1 - nu, v1 - nv), at(u0 - nu, v0 - nv)];
        quad(p[0], p[1], p[2], p[3], light); quad(p[3], p[2], p[1], p[0], light);
      }
    }
  });
  kept.set(n, made);
  return made;
}
