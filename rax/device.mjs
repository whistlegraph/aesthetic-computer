// 🛸 The device: the screen on the wrist and the camera behind the body are one
// thing (2026-12-06, @jeffrey: "what if the drone and the wrist watch are THE
// SAME OBJECT / and going into third person releases the drone and so the
// drone / 3rd person camera are personified / actualized"). It has two places:
// docked on the left forearm (wrist.mjs), and out in the air where the
// third-person camera is. `out` is how far it has gone, 0 docked to 1 out, and
// the camera's own way out of the head goes by the same number (view.mjs), so
// the two are one motion. Step 1 was this page's own picture only. Step 2
// (the same day, "go ahead"): a seated page says where its camera is while the
// device is out (net.mjs devicePose, server.mjs tellDevices), and everyone
// else draws it there: off that body's forearm, hovering, and back. A round
// from anyone else breaks it ("if you shoot another players drone / destroy
// it can it knock you back to 1st person"): its body is back in its own eye,
// its forearm bare, until it has rebuilt (net.mjs DEVICE_REBUILD_MS). Nothing
// else touches it: no body, no lock, no scheme, not its own body's rounds.
import { WRIST } from './wrist.mjs';

// `rate`: how fast `out` closes on where it is going, per second (within a
// hundredth in 0.77 s); `wristRate` when the wrist is asked for, so the arm is
// not kept waiting; `dockFirst`: the arm starts up once `out` is under this;
// `bare`: past this the forearm has no band on it; `lens`: nearer the eye than
// this (metres) it is behind the lens and not drawn.
// Seen by others: `seen` times the watch's size once it is out (the slab is
// 12 cm on the arm: 24 cm, and 64 cm across its rotors, reads from six
// metres; at one and a half times it was a dozen pixels there), `follow` how fast its drawn place closes on the place last told,
// per second, `reform` the last of its rebuilding (ms), when it is seen
// growing back on the forearm.
export const DEVICE = { rate: 6, wristRate: 10, dockFirst: 0.35, bare: 0.05, lens: 0.22, snap: 0.01, seen: 2, follow: 12, reform: 1200 };

// Out when the picture is from behind the body (asked for, or forced: a board,
// the sit after a respawn, down, a scheme's camera). Docked through the body's
// own eye, while the wrist is being raised or read, in a headset and on a bike.
export const deviceTarget = ({ third = false, wrist = false, xr = false, bike = false } = {}) => (third && !wrist && !xr && !bike ? 1 : 0);

// 🎥 Whether the picture is from outside the body (2026-12-06, @jeffrey: "first person on vehicles should be the default / unless ur drones out"; shot down, "yeah on the board"). `chosen`: asked for (V, the wheel, a lock); it is the device let out, on foot and on a board alike, and with the device shot down (`down`) it is not to be had. Three views stay outside with no device: `dead` (a body does not see its own death from in it), `sit` (the moment sat down after a respawn) and `fixed` (a scheme's own camera).
export const outsideView = ({ chosen = false, down = false, dead = false, sit = false, fixed = false } = {}) => (!!chosen && !down) || !!dead || !!sit || !!fixed;

// One frame of the way there, by the time passed and not by the frame. `still`
// (motion reduced): it is there at once.
export function deviceStep(out, target, dt, { rate = DEVICE.rate, still = false } = {}) {
  if (still || !Number.isFinite(out) || !Number.isFinite(dt)) return target;
  const next = target + (out - target) * Math.exp(-Math.max(0, dt) * rate);
  return Math.abs(next - target) < DEVICE.snap ? target : next;
}

// How far along its flight the device is for a given `out`: behind the camera
// on the way out (it is seen leaving the arm and catching the lens up), ahead
// of it on the way in (it lands as the camera arrives).
export const deviceAlong = (out) => { const k = Math.max(0, Math.min(1, out)); return k * k; };
// How far out of the head the camera is for a given `out`. It is in the head by
// `bare`, where the picture becomes the body's own eye again: the last of the
// way, an eye easing to rest inside a head, is not looked at.
export const deviceCamera = (out) => Math.max(0, Math.min(1, (out - DEVICE.bare) / (1 - DEVICE.bare)));
// Its rotors are open by a quarter of the way out and fold over the last quarter in.
export const deviceUnfold = (along) => Math.max(0, Math.min(1, along * 4));

const unit = (v) => { const l = Math.hypot(v[0], v[1], v[2]) || 1; return [v[0] / l, v[1] / l, v[2] / l]; };

// Where the device is and which way its face looks. `docked`: the worn pose
// ({ x, y, z, n }); `eye`, `forward`: the camera's place and the way it looks;
// `left`: the body's left, level. Out, its face looks back at the lens (the
// camera is on its underside, where it lay against the arm). Between, it
// arcs up and out past the body's left side, not through the trunk.
// `face`: the way its face ends up looking, for who sees it from outside
// (deviceHover); its own page has it look back at the lens.
export function deviceFlight(docked, eye, forward, out, left = [0, 0, 0], face = null) {
  const s = deviceAlong(out), from = [docked.x, docked.y, docked.z], to = [eye.x, eye.y, eye.z];
  const far = Math.hypot(to[0] - from[0], to[1] - from[1], to[2] - from[2]);
  const bow = Math.sin(Math.PI * s) * Math.min(1, far / 2), arc = [left[0] * 0.43, 0.34, left[2] * 0.43];
  const at = from.map((v, k) => v + (to[k] - v) * s + arc[k] * bow);
  const n = unit(docked.n.map((v, k) => v + ((face ? face[k] : -forward[k]) - v) * s));
  const near = Math.hypot(to[0] - at[0], to[1] - at[1], to[2] - at[2]);
  return { at, n, along: s, unfold: deviceUnfold(s), hidden: s >= 1 || (s > 0.5 && near < DEVICE.lens) }; // (near the arm it is never hidden: a wrist brought up to be read is as close to the eye as that)
}

// Hovering, seen from outside, it lies nearly flat as a quadcopter does: its
// face up and tipped back a little from the way it looks, its rotors level,
// its underside (the lens) down toward what it films.
export const deviceHover = (forward) => unit([-forward[0] * 0.35, 1, -forward[2] * 0.35]);

// Its rotors, in the wrist slab's own space (the face at z = 0 looking along
// -z): an arm out from each corner, a hub, and a thin cross turned an eighth
// between the two frames, as a looking-on drone's is (spectator-models.mjs).
// `unfold` 0 to 1; a small eye stands up from its top edge.
export function drawDeviceRotors({ box, quad }, unfold, frame = 0) {
  const u = Math.max(0, Math.min(1, unfold));
  if (!u) return;
  const arm = 0x4a4f63, blade = frame & 1 ? 0xcfd6ea : 0x9aa3bd, deep = 0.022;
  const cx = WRIST.w / 2 + 0.007, cy = WRIST.h / 2 + 0.007, reach = 0.05 * u, R = 0.045 * u, w = 0.008;
  box(0, cy + 0.006 * u, deep, 0.024, 0.012 * u, 0.02, 0x65d9ff);
  for (const [sx, sy] of [[-1, -1], [1, -1], [1, 1], [-1, 1]]) {
    const x = sx * (cx + reach), y = sy * (cy + reach);
    box(sx * (cx + reach / 2), sy * (cy + reach / 2), deep, 0.012 + reach, 0.012, 0.012, arm, arm, arm);
    box(x, y, deep, 0.02, 0.02, 0.026, arm, arm, arm);
    const a = frame & 1 ? Math.PI / 4 : 0, z = 0.004;
    for (const t of [a, a + Math.PI / 2]) {
      const c = Math.cos(t), s = Math.sin(t), p = (i, j) => [x + c * i - s * j, y + s * i + c * j, z];
      quad(p(-R, -w), p(R, -w), p(R, w), p(-R, w), blade);
      quad(p(-R, w), p(R, w), p(R, -w), p(-R, -w), blade);
    }
  }
}

// 🪁 The line from the wrist to the device, as a line is and not as a drawn
// curve (2026-12-09, @jeffrey: "better dynamics for the drone string"): a
// chain of `points` beads under gravity, each pulled to its neighbours, the
// first held by the wrist and the last by the device. The watch reels it: out
// quickly (`payOut` metres a second) as the device pulls away, so a sudden
// pull draws it taut, and in slowly (`takeIn`), so a device coming back leaves
// a loop that falls and swings before it is wound. `slack` and `extra` are how
// much longer than the straight span it rests (a light sag); `drag` damps its
// swing per second; `jump` is a move of either end (metres in one frame) that
// starts it afresh, straight, as a respawn does.
export const TETHER = { points: 12, slack: 1.06, extra: 0.08, payOut: 14, takeIn: 2.2, gravity: 9.8, drag: 1.6, iterations: 8, step: 1 / 120, jump: 4 };

// One frame of the line. `line`: the last frame's (or null for a new one);
// `from`, `to`: [x, y, z] of the wrist and the device; `still` (motion
// reduced): it hangs at rest with no swing; `floor`: the ground's height
// under it, which a falling loop lies on. → the line, its `at` the points.
export function tetherStep(line, from, to, dt, { still = false, floor = -Infinity } = {}) {
  const n = TETHER.points, span = Math.hypot(to[0] - from[0], to[1] - from[1], to[2] - from[2]);
  const rest = span * TETHER.slack + TETHER.extra;
  const moved = line && Math.max(...[0, 1, 2].map((k) => Math.abs(line.at[0][k] - from[k])), ...[0, 1, 2].map((k) => Math.abs(line.at[n][k] - to[k])));
  if (!line || !(moved < TETHER.jump) || still) {
    line = { length: rest, at: [], was: [] };
    const sag = 0.5 * Math.sqrt(Math.max(0, rest * rest - span * span));
    for (let i = 0; i <= n; i++) {
      const t = i / n, p = from.map((v, k) => v + (to[k] - v) * t - (k === 1 ? 4 * sag * t * (1 - t) : 0));
      line.at.push(p); line.was.push([...p]);
    }
    return line;
  }
  const time = Math.max(0, Math.min(0.1, dt || 0));
  line.length += Math.max(-TETHER.takeIn * time, Math.min(TETHER.payOut * time, rest - line.length));
  line.length = Math.max(line.length, span); // (never shorter than the span: the reel pays out what is pulled)
  const piece = line.length / n, steps = Math.max(1, Math.ceil(time / TETHER.step)), h = time / steps;
  const keep = Math.exp(-TETHER.drag * h), fall = TETHER.gravity * h * h;
  const startFrom = [...line.at[0]], startTo = [...line.at[n]];
  for (let s = 1; s <= steps; s++) {
    // (The ends move along their way through the frame, not all at once at its start.)
    const k = s / steps;
    line.at[0] = startFrom.map((v, a) => v + (from[a] - v) * k);
    line.at[n] = startTo.map((v, a) => v + (to[a] - v) * k);
    for (let i = 1; i < n; i++) {
      const p = line.at[i], w = line.was[i];
      for (let a = 0; a < 3; a++) {
        const v = (p[a] - w[a]) * keep;
        w[a] = p[a];
        p[a] += v - (a === 1 ? fall : 0);
      }
      if (p[1] < floor + 0.01) { p[1] = floor + 0.01; w[0] = w[0] + (p[0] - w[0]) * 0.5; w[2] = w[2] + (p[2] - w[2]) * 0.5; } // (lying on the ground it drags)
    }
    for (let r = 0; r < TETHER.iterations; r++) {
      for (let i = 0; i < n; i++) {
        const a = line.at[i], b = line.at[i + 1];
        const dx = b[0] - a[0], dy = b[1] - a[1], dz = b[2] - a[2], d = Math.hypot(dx, dy, dz) || 1e-9;
        const off = (d - piece) / d, pinA = i === 0, pinB = i + 1 === n;
        if (pinA && pinB) continue;
        const ka = pinA ? 0 : pinB ? 1 : 0.5, kb = pinB ? 0 : pinA ? 1 : 0.5;
        a[0] += dx * off * ka; a[1] += dy * off * ka; a[2] += dz * off * ka;
        b[0] -= dx * off * kb; b[1] -= dy * off * kb; b[2] -= dz * off * kb;
      }
    }
  }
  line.was[0] = [...line.at[0]]; line.was[n] = [...line.at[n]];
  return line;
}
