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

// 🎬 Its way out is told in beats, as a storyboard is (2026-12-09, @jeffrey:
// "you should map it frame by frame … then we can come up with something more
// realistic / without clipping etc / with visible steps like storyboarded").
// Mapped frame by frame, the old way was one curve for everything: the camera
// went straight back out of the eye through the skull, was at its place before
// the device had left the arm, and the device then flew up from the hip into
// the lens, its rotors filling the picture; coming back, the device landed
// first and the camera came in alone through the back of the head, and the
// hands were gone from the picture until it was in. Now `out` goes at a steady
// pace (the whole way in `time` seconds at `rate`), and each beat has its own
// stretch of it, starting and ending still:
//   raise  the left forearm comes up across the chest, its screen to the eye;
//   lift   the device lifts off the band, its rotors opening over the wrist;
//   rise   it climbs past the left of the head to `over` metres above the eye
//          (and `overAhead` in front of it), leaving the top of the picture,
//          and the picture rises out of the eye to meet it there: the head is
//          straight under the lens, out of the picture, never in front of it;
//          as it rises the arm goes back down;
//   glide  the picture is the device's own: from over the head it glides back
//          to its place behind the shoulder, and the head and the body come up
//          into the picture from under it as it goes.
// The way in is the same beats backwards: it glides in over the head, the
// picture drops into the eye, and the device comes down past the left of it
// onto a forearm brought up to catch it, folds, and the arm goes down.
// `wristRate`: the pace when the wrist is asked for, so the arm is not kept
// waiting; `bare`: past this the forearm has no band on it (the device is
// off); `eye`: up to this the picture is the body's own eye; `lens`: nearer
// the lens than this (metres) it is behind it and not drawn.
// Seen by others: `seen` times the watch's size once it is out (the slab is
// 12 cm on the arm: 24 cm, and 64 cm across its rotors, reads from six
// metres; at one and a half times it was a dozen pixels there), `follow` how fast its drawn place closes on the place last told,
// per second, `reform` the last of its rebuilding (ms), when it is seen
// growing back on the forearm.
export const DEVICE = { rate: 6, wristRate: 18, time: 1.65, bare: 0.16, eye: 0.56, over: 0.55, overAhead: 0.1, lens: 0.22, seen: 2, follow: 12, reform: 1200 };
export const BEATS = {
  raise: [0, DEVICE.bare], lift: [DEVICE.bare, DEVICE.eye],
  brace: [DEVICE.bare, .33], spring: [.33, .48], blades: [.38, DEVICE.eye],
  rise: [DEVICE.eye, .76], climb: [DEVICE.eye, .69], glide: [.76, 1],
};
// Each watch drawing has a matching note. The wrist is up before the clasp lights.
export const takeoffCards = [
  { at: .20, cue: 'clasp', pitch: 523.25, ink: 0xff675f, lines: [
    [[-4,-1],[-4,2],[4,2],[4,-1],[-4,-1]], [[-2,2],[-2,4],[2,4],[2,2]], [[-2,-1],[-2,-3],[2,-3],[2,-1]],
  ] },
  { at: .27, cue: 'brace', pitch: 659.25, ink: 0xffa34c, lines: [
    [[-3,1],[-3,3],[3,3],[3,1],[-3,1]], [[-2,1],[-4,-2],[-6,-2]], [[2,1],[4,-2],[6,-2]], [[-5,-4],[5,-4]],
  ] },
  { at: BEATS.spring[0], cue: 'rotors', pitch: 783.99, ink: 0xffdd60, lines: [
    [[-2,-1],[-2,1],[2,1],[2,-1],[-2,-1]], [[-4,3],[-2,1]], [[2,1],[4,3]], [[-4,-3],[-2,-1]], [[2,-1],[4,-3]],
    [[-6,3],[-3,3]], [[3,3],[6,3]], [[-6,-3],[-3,-3]], [[3,-3],[6,-3]],
  ] },
  { at: BEATS.blades[0], cue: 'lift', pitch: 1046.50, ink: 0x87ff97, lines: [
    [[-3,1],[0,4],[3,1]], [[0,4],[0,-1]], [[-5,-2],[-3,-2],[-2,-3],[2,-3],[3,-2],[5,-2]],
  ] },
];
// The right glove meets the clasp before it pulls away. The same four
// notes as takeoff descend from contact to release.
export function paxPullPose(t) {
  const smooth=(a,b)=>{
    const u=Math.min(1,Math.max(0,(t-a)/(b-a)));
    return u*u*(3-2*u);
  };
  return {raise:smooth(0,.34)*(1-smooth(.72,1)),reach:smooth(.18,.5),
    grasp:t>=.46 && t<.96, pull:smooth(.55,.78), fall:smooth(.78,1)};
}
// Lift the folded tab into view, seat it on the cuff, then open the glove.
export function tabFitPose(t) {
  const pose = paxPullPose(1-t);
  return {...pose, grasp:t<.54};
}
// Schedule on the audio clock so a slow display never bunches notes into a chord.
export function soundTabFit(play,seconds) {
  for (const [i,at] of [.08,.21,.34,.45].entries()) play(takeoffCards[i].cue,at*seconds);
}
export function soundPaxPull(from,to,play) {
  for (const [i,at] of [.35,.50,.62,.77].entries())
    if (from<at && at<=to) play(takeoffCards[3-i].cue);
}

export const takeoffCard = out => out >= DEVICE.eye ? -1 : takeoffCards.findLastIndex(card => out >= card.at);
const launchCues = [
  ...takeoffCards.map(({ at, cue }, i) => [at, cue, takeoffCards[i - 1]?.cue]),
  [BEATS.spring[0], 'letGo'], [BEATS.blades[0], 'spin'], [BEATS.blades[0], 'vent'],
  [DEVICE.eye, 'hello', 'lift'],
  // 🪁 (The line flaps at each turn of its wave, view.mjs drawDeviceLine: four on the way out, and the same four coming back.)
  ...[.395, .465, .535, .605].map(at => [at, 'flap', 'flap']),
].sort(([a], [b]) => a - b);
export function soundDeviceTravel(from, to, play) {
  if (to > from) {
    for (const [at, cue] of launchCues) if (from < at && at <= to) play(cue);
  } else if (to < from) {
    if (from > BEATS.climb[1] && to <= BEATS.climb[1]) play('holdOn');
    if (from > DEVICE.eye && to <= DEVICE.eye) play('brake');
    for (let i = launchCues.length - 1; i >= 0; i--) {
      const [at, , back] = launchCues[i];
      if (back && to < at && at <= from) play(back);
    }
    if (from > DEVICE.bare && to <= DEVICE.bare) {
      play('dock');
      play('goodbye');
    }
  }
}
const span = (out, [from, to]) => Math.max(0, Math.min(1, (out - from) / (to - from)));
// How far through a beat `out` is, 0 to 1, eased: still at both ends.
export const beat = (out, stretch) => { const t = span(out, stretch); return t * t * (3 - 2 * t); };

// Out when the picture is from behind the body (asked for, or forced: a board,
// the sit after a respawn, down, a scheme's camera). Docked through the body's
// own eye, while the wrist is being raised or read, in a headset and on a bike.
export const deviceTarget = ({ third = false, wrist = false, xr = false, bike = false } = {}) => (third && !wrist && !xr && !bike ? 1 : 0);

// 🎥 Whether the picture is from outside the body (2026-12-06, @jeffrey: "first person on vehicles should be the default / unless ur drones out"; shot down, "yeah on the board"). `chosen`: asked for (V, the wheel, a lock); it is the device let out, on foot and on a board alike, and with the device shot down (`down`) it is not to be had. Three views stay outside with no device: `dead` (a body does not see its own death from in it), `sit` (the moment sat down after a respawn) and `fixed` (a scheme's own camera).
export const outsideView = ({ chosen = false, down = false, dead = false, sit = false, fixed = false } = {}) => (!!chosen && !down) || !!dead || !!sit || !!fixed;

// One frame of the way there, by the time passed and not by the frame, at a
// steady pace: the whole way in `time` seconds at the usual `rate` (a higher
// rate is quicker). `still` (motion reduced): it is there at once.
export function deviceStep(out, target, dt, { rate = DEVICE.rate, still = false } = {}) {
  if (still || !Number.isFinite(out) || !Number.isFinite(dt)) return target;
  const step = (Math.max(0, dt) * rate) / DEVICE.rate / DEVICE.time;
  return out < target ? Math.min(target, out + step) : Math.max(target, out - step);
}

// How far the left forearm is up for it, 0 hanging to 1 across the chest:
// up over `raise`, held through `lift`, down again over `rise`. (Linear: the
// arm eases it, view.mjs.)
export const deviceArm = (out) => Math.min(span(out, BEATS.raise), 1 - span(out, BEATS.rise));
// Where the picture is: `rise`, how far up out of the eye toward `over` (0 in
// the eye); `glide`, how far from there to its place behind the body.
export const deviceLens = (out) => ({ rise: beat(out, BEATS.rise), glide: beat(out, BEATS.glide) });
// Where the picture meets it, over the head: `over` up from the eye and
// `overAhead` in front of it, by the level way the body faces (`ahead`, x and z).
export function deviceOver(eye, ahead) {
  const l = Math.hypot(ahead[0], ahead[ahead.length - 1]) || 1, ax = ahead[0] / l, az = ahead[ahead.length - 1] / l;
  return { x: eye.x + ax * DEVICE.overAhead, y: eye.y + DEVICE.over, z: eye.z + az * DEVICE.overAhead };
}
// Where the hand brings the watch up to for it, as one looks at a watch: out
// along the line of sight from the eye (`eye`, `look` a unit vector), under it
// and to the left (`left`, level), its face to the eye; and `pole`, the way the
// elbow goes, out to the left and a little down, so the forearm comes across
// the bottom of the picture with the hand to the right. In the picture from
// the eye, and in reach of a shoulder 20 cm behind it. `low`: how far under
// the line of sight; a body seen from outside holds it lower, at the chest,
// and not over its own face.
export function deviceReach(eye, look, left, low = 0.13) {
  const lift = 1 - look[1] * look[1] || 1e-6, up = [-look[0] * look[1] / Math.sqrt(lift), Math.sqrt(lift), -look[2] * look[1] / Math.sqrt(lift)];
  return { to: [0, 1, 2].map((k) => eye[k] + look[k] * 0.39 - up[k] * low + left[k] * 0.05), pole: [left[0] * 1.4 - look[0] * 0.3, -0.35, left[2] * 1.4 - look[2] * 0.3] };
}
// Its rotors open as it lifts off the band and fold as it comes down onto it.
export const deviceUnfold = (out) => beat(out, BEATS.blades);

const unit = (v) => { const l = Math.hypot(v[0], v[1], v[2]) || 1; return [v[0] / l, v[1] / l, v[2] / l]; };

// Where the device is and which way its face looks. `docked`: the worn pose
// ({ x, y, z, n }); `lens`, `forward`: where it ends up (the camera, for its
// own page; the place told, for anyone else's) and the way the camera looks;
// `left`: the body's left, level; `over`: the place over the head where the
// picture meets it (the eye and `over` metres up). It lifts off the band, up
// and out along its face; climbs to `over`, bowed out past the left of the
// head and not through the face; and from there glides to `lens`. `face`: the
// way its face ends up looking, for who sees it from outside (deviceHover);
// without it the page is its own, and past `over` it is the lens and hidden.
export function deviceFlight(docked, lens, forward, out, left = [0, 0, 0], face = null, over = null) {
  const from = [docked.x, docked.y, docked.z], to = [lens.x, lens.y, lens.z];
  const top = over ? [over.x, over.y, over.z] : [from[0], Math.max(from[1], to[1]) + DEVICE.over, from[2]];
  const lift = beat(out, BEATS.blades), climb = beat(out, BEATS.climb), glide = beat(out, BEATS.glide);
  const brace = beat(out, BEATS.brace), spring = beat(out, BEATS.spring);
  const hop = from.map((v, k) => v + docked.n[k] * (.027 * brace + .025 * spring)
    + (forward[k] * .16 + left[k] * .028 + (k === 1 ? .115 : 0)) * spring);
  const bow = Math.sin(Math.PI * climb) * 0.24;
  const up = hop.map((v, k) => v + (top[k] - v) * climb + left[k] * bow);
  const sway = Math.sin(Math.PI * glide) * Math.min(1, Math.hypot(to[0] - top[0], to[2] - top[2]) / 3) * 0.3; // (gliding out it lifts a little over the straight way, as a thing flown does)
  const at = face ? up.map((v, k) => v + (to[k] - v) * glide + (k === 1 ? sway : 0)) : glide > 0 ? [...to] : up;
  const level = [0, 1, 0], end = face || [-forward[0], -forward[1], -forward[2]];
  const n = unit(docked.n.map((v, k) => v + (level[k] - v) * lift).map((v, k) => v + (end[k] - v) * glide));
  const near = Math.hypot(to[0] - at[0], to[1] - at[1], to[2] - at[2]);
  const legs = brace * (1 - beat(out, BEATS.blades));
  const flutter = span(out, [.36, .64]);
  return { at, n, along: glide, legs, flutter, unfold: deviceUnfold(out), hidden: !face && (out >= BEATS.glide[0] || (out > BEATS.rise[0] && near < DEVICE.lens)) };
}

// 🪢 On the string (rope.mjs; 2026-12-13, @jeffrey: "can it be that the actual camera with the lead is the one the rax guy climbs"): off the raft the device is the drone over the rim, its line the string, and the picture is taken from it. `rope`: where it keeps; `body`: the eye of the body below. The lens looks down at the chest, a little outside it, so it never looks straight down at a body hanging under it. (`turn`: how fast the picture goes there and back, a second.)
export const STRING = { past: 0.35, turn: 3 };
export function stringView(rope, body) {
  const r = Math.hypot(rope.x, rope.z) || 1;
  return { eye: { x: rope.x, y: rope.y, z: rope.z }, aim: { x: body.x + rope.x / r * STRING.past, y: body.y - 0.55, z: body.z + rope.z / r * STRING.past } };
}

// Hovering, seen from outside, it lies nearly flat as a quadcopter does: its
// face up and tipped back a little from the way it looks, its rotors level,
// its underside (the lens) down toward what it films.
// The band's display is head-up: top is forward, right is the wearer's right.
export function droneBearing(wrist, drone, yaw) {
  const dx = drone[0] - wrist.x, dy = drone[1] - wrist.y, dz = drone[2] - wrist.z;
  const flat = Math.hypot(dx, dz), distance = Math.hypot(flat, dy);
  const azimuth = yaw * Math.PI / 180 - Math.atan2(dx, dz);
  return { distance, right: distance ? Math.sin(azimuth) * flat / distance : 0,
    forward: distance ? Math.cos(azimuth) * flat / distance : 0,
    up: distance ? dy / distance : 0 };
}
export function wristDistance(metres) {
  const inches = Math.round(metres / .0254);
  return inches < 12 ? inches + ' in' : Math.floor(inches / 12) + ' ft' + (inches % 12 ? ' ' + inches % 12 + ' in' : '');
}

export const deviceHover = (forward) => unit([-forward[0] * 0.35, 1, -forward[2] * 0.35]);

// Four pairs of jointed feet open under the case, press off the band and tuck away.
export function drawDeviceLegs({ quad, box }, extension) {
  for (const side of [-1, 1]) for (let leg = 0; leg < 4; leg++) {
    const y = (leg - 1.5) * WRIST.h / 4;
    const reach = extension * (.040 + (leg % 2) * .008);
    const hip = [side * WRIST.w * .45, y, .016];
    const knee = [hip[0] + side * reach, y * (1 + .45 * extension), .017];
    const toe = [knee[0] + side * reach * .4, knee[1] * 1.12, .017 + .040 * extension];
    for (const [a, b] of [[hip, knee], [knee, toe]]) {
      const p = [a[0], a[1] - .003, a[2]], q = [a[0], a[1] + .003, a[2]];
      const r = [b[0], b[1] + .003, b[2]], t = [b[0], b[1] - .003, b[2]];
      quad(p, q, r, t, 0x94a9bc);
      quad(t, r, q, p, 0xb4cbdc);
    }
    box(...toe, .009, .008, .006, 0x75dbea);
  }
}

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

// 🎼 The zoom line is scored (2026-12-13, @jeffrey: "can we score that zoom line too / so its on that single axis and its sounds have colors too on that bottom line"): every note the camera's one line sings (the wrist's notches, the cable's plucks, the lens closing) leaves a mark on the bottom line where the cursor was, in the colour of its pitch, and the mark fades. The colours are the prompt's note colours, C to B.
export const NOTE_INK = [0xff6961, 0xff9650, 0xffcd5a, 0xc8e15a, 0x78dc6e, 0x5ad7af, 0x5acddc, 0x5fa5ff, 0x9696ff, 0xc382ff, 0xeb78dc, 0xff78aa];
export const SCORE = { life: 2600, struck: 320, most: 32 };
export const midiOf = (hz) => 69 + 12 * Math.log2(hz / 440);
export const hzOf = (midi) => 440 * 2 ** ((midi - 69) / 12);
export const noteInk = (hz) => NOTE_INK[((Math.round(midiOf(hz)) % 12) + 12) % 12];
// A note sung at `at` (ms). (`off`: where on the line it is, filled in when it is first drawn.)
export function scoreNote(notes, hz, at) {
  if (!(hz > 0)) return notes;
  notes.push({ hz, ink: noteInk(hz), at });
  while (notes.length > SCORE.most) notes.shift();
  return notes;
}
// Its colour as it fades into the line's ground: whole when struck, gone at the end of its life.
export function fadedInk(ink, ground, age) {
  const k = Math.max(0, Math.min(1, 1 - age / SCORE.life)), mix = (shift) => Math.round(((ground >> shift) & 255) + (((ink >> shift) & 255) - ((ground >> shift) & 255)) * k);
  return (mix(16) << 16) | (mix(8) << 8) | mix(0);
}
