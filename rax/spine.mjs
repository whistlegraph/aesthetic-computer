// 🫁 rax's bodies breathe and bend (view.mjs draws each trunk's skin through `bend`, each frame after `breathe`).

// 🫁 A body's trunk as a spine and a chest wall (2026-12-10, @jeffrey: "they don't breathe, are stiff … a breathable rig with moving internals coming from within … a spinal thing … mathematically best").
//   The spine runs from the pelvis (SPINE.foot) to the top of the neck (SPINE.top), both ends pinned where the stiff trunk had them, so the head, the arms and the legs meet it as before.
//   Between them it is the curve of least bending energy (∫|x''|² ds, a thin elastic rod) with its two end angles free: a cubic, here u(s) = −L·δ·s(1−s) for a bend δ. Each row of the
//   skin is carried along it without spinning about it (a rotation-minimizing frame: its tilt is the curve's slope), and turned about it by a twist that grows evenly up the spine.
//   The breath is a chest wall of two parts, rib cage and belly (Konno & Mead 1967), each moving its own way: the belly out, the ribs out and up at the front (pump handle) and out at the sides
//   (bucket handle), the shoulders lifted. A standing breath is about 60% ribs and 40% belly (Decker et al. 2024); the belly leads the ribs by about a thirtieth of a breath; a breath in is
//   1 to 1.2 of the breath out (Ragnarsdóttir & Kristinsdóttir 2006); how deep it is follows how fast (12 a minute at 0.5 L up to 35 at 3 L, Pleil et al. 2021), on gait.mjs's own breath clock.
//   Under it, two springs (second order, underdamped): the spine's bend chases the trunk's lean (it rounds leaning in and lags and overshoots as the lean changes), and the belly's
//   weight is thrown about by the body going up and down (a landing, each step of a run).
export const SPINE = { foot: 0.82, top: 1.34 }, BREATH_IN = 1 / 2.2;
const SPINE_L = SPINE.top - SPINE.foot;
// How full the chest is at `phase` of a breath, 0 empty to 1 full: in over the first 1/2.2 of it, out over the rest, each half a cosine so it never jerks.
export const breathVolume = (phase) => { const f = ((phase % 1) + 1) % 1; return f < BREATH_IN ? (1 - Math.cos(Math.PI * f / BREATH_IN)) / 2 : (1 + Math.cos(Math.PI * (f - BREATH_IN) / (1 - BREATH_IN))) / 2; };
// Litres a breath moves at so many breaths a minute (Pleil et al. 2021, Table 1).
export const TIDAL = [[12, 0.5], [16, 1], [20, 2], [35, 3]];
export const tidalAt = (perMinute) => { if (perMinute <= TIDAL[0][0]) return TIDAL[0][1]; for (let i = 1; i < TIDAL.length; i++) if (perMinute <= TIDAL[i][0]) { const [a, va] = TIDAL[i - 1], [b, vb] = TIDAL[i]; return va + (vb - va) * (perMinute - a) / (b - a); } return TIDAL[TIDAL.length - 1][1]; };
// A second-order spring, x chasing `target` at `hz` with `damping` (1 critical) under a `force`, stepped at 240 Hz.
export const spring2 = (x, v, target, hz, damping, force, dt) => { const w = 2 * Math.PI * hz; for (let left = dt; left > 1e-6; left -= 1 / 240) { const h = Math.min(left, 1 / 240); v += (w * w * (target - x) - 2 * damping * w * v + force) * h; x += v * h; } return [x, v]; };
// A body's spine and breath, still: what breathe moves and bend reads.
export const newSpine = () => ({ breathing: false, ab: 0, rc: 0, flex: 0, flexV: 0, side: 0, sideV: 0, twist: 0, gut: 0, gutV: 0, lastBase: 0, lastVy: 0, t: NaN });

// This frame's breath and bend for a body (`s`, newSpine), from its gait rig (lean, tilt, phase, amp, bpm, breathPhase: gait.mjs), where it stands (`base`), the time (ms) and how far down it looks (radians).
export function breathe(fl, rig, base, now, look = 0) {
  const dt = Number.isFinite(fl.t) ? Math.max(0, Math.min(0.05, (now - fl.t) / 1000)) : 0;
  fl.t = now;
  const perMinute = 13 + Math.max(0, (rig.bpm ?? 66) - 66) * 0.29, deep = (tidalAt(perMinute) / 0.5) ** 0.6, phase = rig.breathPhase ?? 0;
  fl.ab = deep * breathVolume(phase + 0.03); fl.rc = deep * breathVolume(phase - 0.03);
  const lean = rig.lean || 0, tilt = rig.tilt || 0;
  [fl.flex, fl.flexV] = spring2(fl.flex, fl.flexV, 0.45 * lean + 0.3 * Math.max(0, look - 0.25) - 0.03 * fl.rc, 2.2, 0.38, 0, dt);
  [fl.side, fl.sideV] = spring2(fl.side, fl.sideV, 0.4 * tilt, 2.4, 0.4, 0, dt);
  fl.twist = 0.13 * Math.sin(rig.phase || 0) * (rig.amp || 0); // (the pelvis turns with the stepping leg, the shoulders against it)
  if (dt > 0) {
    const vy = (base - fl.lastBase) / dt, ay = Math.max(-400, Math.min(400, (vy - fl.lastVy) / dt)); // (a hard landing, stopped in a frame, throws the belly about a centimetre)
    [fl.gut, fl.gutV] = spring2(fl.gut, fl.gutV, 0, 3, 0.25, -0.028 * ay, dt);
    fl.gut = Math.max(-0.02, Math.min(0.02, fl.gut));
    fl.lastVy = Math.abs(vy) < 40 ? vy : 0;
  }
  fl.lastBase = base;
  fl.breathing = true;
}
// A point of the trunk, and the way it faces, from where it rests to where the breath and the spine put it, in the trunk's own frame (y up from the feet, z ahead): into out[at…] and faces[fat…].
export const bend = (fl, x, y, z, nx, ny, nz, out, at, faces, fat) => {
  if (!fl.breathing) { out[at] = x; out[at + 1] = y; out[at + 2] = z; if (faces) { faces[fat] = nx; faces[fat + 1] = ny; faces[fat + 2] = nz; } return; }
  const wa = Math.exp(-(((y - 0.9) / 0.075) ** 2)), wr = Math.exp(-(((y - 1.1) / 0.1) ** 2)), g = Math.max(0, Math.min(1, (y - 1.14) / 0.14)), wg = g * g * (3 - 2 * g);
  const front = Math.max(0, nz), belly = fl.ab * wa, ribs = fl.rc * wr;
  x += nx * (0.004 * belly + 0.005 * ribs);
  z += front * (0.008 * belly + 0.007 * ribs + fl.gut * wa);
  y += 0.004 * ribs * front + 0.006 * fl.rc * wg;
  const s = Math.max(0, Math.min(1, (y - SPINE.foot) / SPINE_L)), bow = SPINE_L * s * (1 - s), k = 1 - 2 * s;
  const psi = fl.twist * (1 - s), phi = fl.side * k, theta = -fl.flex * k;
  const cps = Math.cos(psi), sps = Math.sin(psi), cph = Math.cos(phi), sph = Math.sin(phi), cth = Math.cos(theta), sth = Math.sin(theta);
  // (about the spine: the twist, then the side bend, then the bend forward or back; the row stays on its own height's point of the curve, which is then moved off the line by the bow)
  const tx = x * cps - z * sps, tz = x * sps + z * cps, rise = tx * sph, ry = rise * cth - tz * sth, rz = rise * sth + tz * cth;
  out[at] = tx * cph - fl.side * bow; out[at + 1] = y + ry; out[at + 2] = rz - fl.flex * bow;
  if (faces) {
    const ax = nx * cps - nz * sps, az = nx * sps + nz * cps, bx = ax * cph - ny * sph, by = ax * sph + ny * cph;
    faces[fat] = bx; faces[fat + 1] = by * cth - az * sth; faces[fat + 2] = by * sth + az * cth;
  }
};
