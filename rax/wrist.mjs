// ⌚ The screen on the wrist (2026-11-29, @jeffrey: "i dont see the wrist
// watch like within the world it sort of blacks out … i want it to be like a
// screen on the wrist that LODs on closeup"). Every body wears a small screen
// on its left forearm, just above the wrist. It is a grid of pixels drawn as
// a standing screen's is (view.mjs gridModel), and how fine that grid is goes
// by how far the eye is from it (screen-lod.mjs, scaled from a screen four
// metres wide to this one): a few squares across a room, the tape or the time
// read plainly with the wrist brought up to the eye.
//
// What it shows: the time, and for the body that wears it the last tape it
// kept, played over and over as a map from above (who stood where, and the
// heads coming). Gone in to (R, or RB on a pad with nothing to lock), the arm
// comes up, the eye goes down to the wrist in the room as it is, and once it
// is there the tape plays as itself.
//
// This file is what can be worked out without a card: where the screen is on
// the arm and which way it faces, where the eye stands to read it, how fine
// its grid is, and its pixels.
import { SCREEN_SPAN, screenDetail, screenRows } from './screen-lod.mjs';

// (Metres. `back`: how far up the forearm from the wrist its middle is.
// `proud`: how far its face stands off the forearm's own middle line. `eye`:
// how far off the eye stands, gone in to it. `fill`: how much of the picture,
// each way, its face then takes: the same as a tape's, so the tape begins
// where the wrist was.)
export const WRIST = { w: 0.12, h: 0.0675, back: 0.09, proud: 0.066, eye: 0.3, fill: 0.6 };
// How long the eye takes to go in to the wrist before a tape begins, in ms.
export const DECK_IN = 900;

const unit = (v) => { const l = Math.hypot(v[0], v[1], v[2]) || 1; return [v[0] / l, v[1] / l, v[2] / l]; };

// Where the screen is and how it is turned, from the arm as it is drawn:
// `elbow` and `wrist` are the forearm's ends, `head` the wearer's own eye,
// `left` the way out from its left side (level), and `raise` how far the arm
// has come up, 0 to 1. Hanging, the face looks out from the body's side;
// raised, it looks at the wearer's eye. `on` is the point of the forearm it
// sits over, `n` the way its face looks, and `yaw` and `pitch` turn a model
// that faces -z (gridModel's) to look that way (project.mjs draw).
export function wristPose({ elbow, wrist, head, left, raise = 0 }) {
  const along = unit([elbow[0] - wrist[0], elbow[1] - wrist[1], elbow[2] - wrist[2]]);
  const on = [wrist[0] + along[0] * WRIST.back, wrist[1] + along[1] * WRIST.back, wrist[2] + along[2] * WRIST.back];
  const out = unit(left), up = unit([head[0] - on[0], head[1] - on[1], head[2] - on[2]]), k = Math.max(0, Math.min(1, raise));
  let n = unit([out[0] + (up[0] - out[0]) * k, out[1] + (up[1] - out[1]) * k, out[2] + (up[2] - out[2]) * k]);
  // (Never straight up or down: a face that looks along the sky has no level edge to stand on.)
  if (Math.hypot(n[0], n[2]) < 0.2) n = unit([n[0] + out[0] * 0.25, n[1], n[2] + out[2] * 0.25]);
  const level = Math.hypot(n[0], n[2]);
  return { x: on[0] + n[0] * WRIST.proud, y: on[1] + n[1] * WRIST.proud, z: on[2] + n[2] * WRIST.proud, on, n, yaw: Math.atan2(-n[0], -n[2]), pitch: Math.atan2(n[1], level) };
}
// Where the eye stands to read it: straight out from the face.
export const wristEye = (pose, far = WRIST.eye) => ({ x: pose.x + pose.n[0] * far, y: pose.y + pose.n[1] * far, z: pose.z + pose.n[2] * far });
// How many times the lens must close, from WRIST.eye off, for the face to
// take `fill` of the picture each way: `sx` and `sy` are the projector's
// scales (a point one metre to a side at one metre is sx from the middle).
export const wristZoom = (sx, sy, fill = WRIST.fill, far = WRIST.eye) => Math.max(1, (fill * far) / Math.max((WRIST.w / 2) * sx, (WRIST.h / 2) * sy));
// The grid and the step rate for a wrist screen `distance` metres from the
// eye, through a lens closed `zoom` times: a standing screen's tiers, for a
// screen this wide. `cols` is the grid it has now (held a little past a
// tier's edge, as a standing screen's is).
export function wristDetail(distance, zoom = 1, cols = 0) {
  return screenDetail(((distance / Math.max(0.01, zoom)) * SCREEN_SPAN) / WRIST.w, { cols });
}

// Digits three squares wide and five tall, a row a number, the left square its high bit.
const DIGITS = [[7, 5, 5, 5, 7], [2, 6, 2, 2, 7], [7, 1, 7, 4, 7], [7, 1, 7, 1, 7], [5, 5, 7, 1, 1], [7, 4, 7, 1, 7], [7, 4, 7, 5, 7], [7, 1, 1, 1, 1], [7, 5, 7, 5, 7], [7, 5, 7, 1, 7]];
const GROUND = 0x10203a, TRACK = 0x24365a, PALE = 0xdff3ff, RED = 0xff3b3b;
// The face's pixels, RGBA, on a grid `cols` by `rows`. Everything is placed
// by its share of the face and not by a count of pixels, so the same face is
// a smudge on sixteen columns and sharp on two hundred.
//   { kind: 'clock', h, m, s, colon, rec, ink }: the time, a bar for the seconds; `rec`: a red light, top left (its deck is out)
//   { kind: 'tape', dots: [{ x, y, ink, big }], progress, rec }: a map from above, x and y from -1 to 1 (y up), and how far through the tape it is
// Never all dark: its ground is a lit blue, so a face with nothing on it is still seen to be a screen.
export function paintWrist(pixels, cols, rows, face = {}) {
  const put = (i, j, ink) => { const k = (j * cols + i) * 4; pixels[k] = (ink >> 16) & 255; pixels[k + 1] = (ink >> 8) & 255; pixels[k + 2] = ink & 255; pixels[k + 3] = 255; };
  for (let j = 0; j < rows; j++) for (let i = 0; i < cols; i++) put(i, j, GROUND);
  // (A rectangle given as shares of the face, never thinner than one pixel. Both its edges go to the nearest line of the grid, so two that meet on the face meet on the grid.)
  const block = (u0, v0, u1, v1, ink) => {
    const i0 = Math.max(0, Math.min(cols - 1, Math.round(u0 * cols))), j0 = Math.max(0, Math.min(rows - 1, Math.round(v0 * rows)));
    const i1 = Math.max(i0 + 1, Math.min(cols, Math.round(u1 * cols))), j1 = Math.max(j0 + 1, Math.min(rows, Math.round(v1 * rows)));
    for (let j = j0; j < j1; j++) for (let i = i0; i < i1; i++) put(i, j, ink);
  };
  const bar = (share, ink) => { block(0.06, 0.84, 0.94, 0.92, TRACK); if (share > 0) block(0.06, 0.84, 0.06 + 0.88 * Math.min(1, share), 0.92, ink); };
  if (face.kind === 'tape') {
    for (const d of face.dots || []) {
      if (!(Math.abs(d.x) <= 1 && Math.abs(d.y) <= 1)) continue;
      const u = 0.5 + d.x * 0.5 * (rows / cols) * 0.84, v = 0.42 - d.y * 0.36, r = d.big ? 0.05 : 0.032; // (the map is square: as wide as the face is tall)
      block(u - r * (rows / cols), v - r, u + r * (rows / cols), v + r, d.ink ?? PALE);
    }
    bar(face.progress || 0, RED);
  } else {
    const ink = face.ink ?? PALE, h = Math.floor(face.h || 0) % 24, m = Math.floor(face.m || 0) % 60;
    // Four digits and the two dots between: seventeen squares across (3 1 3 1 1 1 3 1 3), five down.
    const cells = [[0, Math.floor(h / 10)], [4, h % 10], [10, Math.floor(m / 10)], [14, m % 10]], U0 = 0.1, UW = 0.8 / 17, V0 = 0.16, VH = 0.56 / 5;
    for (const [at, digit] of cells) for (let r = 0; r < 5; r++) for (let c = 0; c < 3; c++)
      if ((DIGITS[digit][r] >> (2 - c)) & 1) block(U0 + (at + c) * UW, V0 + r * VH, U0 + (at + c + 1) * UW, V0 + (r + 1) * VH, ink);
    if (face.colon !== false) for (const r of [1, 3]) block(U0 + 8 * UW, V0 + r * VH, U0 + 9 * UW, V0 + (r + 1) * VH, ink);
    bar((face.s || 0) / 60, 0x7dff7a);
  }
  if (face.rec) block(0.05, 0.06, 0.05 + 0.07 * (rows / cols) * 1.6, 0.06 + 0.07 * 1.6, RED);
  return pixels;
}
// A fresh face's pixels on the grid `cols` wide.
export function wristPixels(cols, face) {
  const rows = screenRows(cols);
  return { cols, rows, pixels: paintWrist(new Uint8ClampedArray(cols * rows * 4), cols, rows, face) };
}
// One moment of a tape as the map's dots: `snap` is what the room said then
// (its `players`, by seat, and its `heads`: [id, x, y, z, yaw]), `centre`
// where the map's middle is (the wearer, as it fell), `span` how many metres
// from the middle its edge is, and `colorOf` a seat's colour. The wearer's
// own dot is the larger. What is past the edge is left off.
export function tapeDots(snap, centre, { span = 16, colorOf = () => PALE, seat = -1 } = {}) {
  const dots = [];
  if (!snap || !centre) return dots;
  const at = (x, z) => ({ x: (x - centre.x) / span, y: (z - centre.z) / span });
  for (const h of snap.heads || []) { const d = at(h[1], h[3]); if (Math.abs(d.x) <= 1 && Math.abs(d.y) <= 1) dots.push({ ...d, ink: RED }); }
  (snap.players || []).forEach((p, i) => {
    if (!p || p.alive === false || !Number.isFinite(p.x) || !Number.isFinite(p.z)) return;
    const d = at(p.x, p.z);
    if (Math.abs(d.x) <= 1 && Math.abs(d.y) <= 1) dots.push({ ...d, ink: colorOf(i), big: i === seat });
  });
  return dots;
}
