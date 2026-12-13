// 🪢 The drone's string (2026-12-13, @jeffrey: "when falling off the bowl can
// you detach drone then drone can go over bowl … a button user can press to
// hold to climb drone string … the drop key … with any items … it uses both
// hands to climb … then let go to jump off … space / jump will fasten the
// climb"). A body that has gone over the raft's rail and is below the walkway
// is `fallen`. Its drone then leaves it and keeps over the walkway at the
// bearing the body is on (`rope`: where it hovers), its string let down to the
// body. Holding drop climbs it: straight up outside the rim until the feet are
// clear of the rail, then in under the drone, where the body hangs. Jump held
// climbs twice as fast. Letting go lets the body drop, with a small hop. The
// body carries `rope` while the string is down and `climb` while it climbs;
// world.mjs move flies it on both sides, view.mjs draws it.
import { WALK } from './bowl-walk.mjs';

export const ROPE = Object.freeze({ over: 4.5, hang: 1.1, speed: 3.2, fast: 6.5, hop: 4, clear: 0.4, out: 0.7 });

// Gone over the rail and under the deck: the string comes down. (`feet`: the height of the body's feet.)
export const fallen = (p, feet) => Math.hypot(p.x, p.z) > WALK.outer && feet < WALK.y - 0.5;
// Back: on something, or inside the bowl.
export const landed = (p) => !!p.onGround || Math.hypot(p.x, p.z) < WALK.inner;
// Where the drone hovers for a body at (x, z): over the middle of the deck, on that bearing.
export function ropeAnchor(x, z, wrist = true) {
  const a = Math.atan2(x, z), r = (WALK.inner + WALK.railAt) / 2, mm = (n) => Math.round(n * 1000) / 1000;
  return { x: mm(Math.sin(a) * r), y: mm(WALK.y + (wrist ? ROPE.over : WALK.rail)), z: mm(Math.cos(a) * r) };
}
// Where a climbing body's eye is headed this step (`eye`: its eye's height over its feet).
export function ropeTarget(p, rope, eye) {
  const clear = WALK.y + WALK.rail + ROPE.clear + eye, r = Math.hypot(p.x, p.z);
  if (p.y < clear && r > WALK.railAt) {
    const k = Math.max(r, WALK.outer + ROPE.out) / (r || 1);
    return { x: p.x * k, y: clear + 0.3, z: p.z * k };
  }
  return { x: rope.x, y: Math.max(clear, rope.y - ROPE.hang), z: rope.z };
}
// The velocity that takes the body there, no faster than the climb (`fast`: jump is held) and never past it.
export function climbVelocity(p, rope, eye, fast, dt) {
  const t = ropeTarget(p, rope, eye), dx = t.x - p.x, dy = t.y - p.y, dz = t.z - p.z, d = Math.hypot(dx, dy, dz);
  if (d < 1e-4) return { vx: 0, vy: 0, vz: 0 };
  const v = Math.min(fast ? ROPE.fast : ROPE.speed, d / dt);
  return { vx: dx / d * v, vy: dy / d * v, vz: dz / d * v };
}
// 🎨 The string as it is drawn, from the drone down to the hands: taut on a climb, hanging slack otherwise.
export function ropePoints(rope, hands, taut, n = 10) {
  const sag = taut ? 0 : Math.min(1.6, Math.hypot(rope.x - hands[0], rope.z - hands[2]) * 0.5 + 0.3);
  return Array.from({ length: n + 1 }, (_, i) => { const t = i / n; return [rope.x + (hands[0] - rope.x) * t, rope.y + (hands[1] - rope.y) * t - sag * 4 * t * (1 - t), rope.z + (hands[2] - rope.z) * t]; });
}
