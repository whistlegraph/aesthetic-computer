// Pocket POVkite. The glove pulls the folded sail by its spine. Once the
// sail opens, the string stays at the hip and both hands are free again.
import { BEATS, DEVICE, beat } from './device.mjs';

export const POVKITE = {
  near: 2.4,
  rate: DEVICE.rate * DEVICE.time / .95,
  open: [.29, .47],
  release: .43,
  pocket: [.236, .865, -.069], // String guide on the left hip, relative to the trunk.
  thread: .0016,
  ink: 0xe3344a,
};

const mix = (a, b, t) => a.map((x, i) => x + (b[i] - x) * t);

// Each sail catches a different part of the breeze. Use the room's clock
// so the sail, lens and string bank together on screens at any frame rate.
export function kiteWind(seconds, seat) {
  const a = seconds * .93 + seat * 2.4, b = seconds * 1.61 - seat * 1.3;
  return {
    sway: .72*Math.sin(a) + .28*Math.sin(b + .6),
    lift: .64*Math.sin(b - .8) + .36*Math.sin(.57*a + .4),
    bank: .68*Math.cos(a - .4) + .32*Math.cos(b + .7),
    ripple: 4.7*seconds + seat,
  };
}

// More line gives the lens more room to wander. The camera leans into a
// change of direction, then levels as it catches up. Zoom steadies it.
export function kiteDrift(wind, span, zoom, trail) {
  const free = 1 - beat(zoom, [1, 2.25]);
  const swing = free * Math.min(1.8, Math.sqrt(span / POVKITE.near));
  return {
    side: .15 * wind.sway * swing,
    rise: .085 * wind.lift * swing,
    roll: (.031 * wind.bank + .016 * Math.tanh(2 * trail)) * free,
  };
}

// A taut thread bows slightly in the breeze. Both knots stay pinned.
export function kiteString(from, to, wind, floor = -Infinity) {
  const dx = to[0]-from[0], dy = to[1]-from[1], dz = to[2]-from[2];
  const bow = Math.min(.32, .059*Math.hypot(dx, dy, dz));
  const flat = Math.hypot(dx, dz) || 1;
  const points = [from];
  for (let i = 1; i < 12; i++) {
    const t = i/12, sag = bow * 4*t*(1-t);
    const across = wind ? sag * (.44*wind.sway + .065*Math.sin(9*t - wind.ripple)) : 0;
    points.push([from[0]+t*dx + across*dz/flat, Math.max(floor, from[1]+t*dy-sag), from[2]+t*dz - across*dx/flat]);
  }
  points.push(to);
  return points;
}

// The arm solver takes a cuff position, not the centre of the mitten.
export function kiteReach(out, pocket, eye, look, left) {
  const flat = Math.hypot(look[0], look[2]) || 1;
  const up = [-look[0]*look[1]/flat, flat, -look[2]*look[1]/flat];
  const raise = beat(out, [.12, .33]);
  const cuff = eye.map((x, i) => x + .30*look[i] + .17*left[i] - .29*up[i]);
  const hip = pocket.map((x, i) => x + left[i]*.06 + (i === 1 ? .095 : 0));
  return {
    to: mix(hip, cuff, raise),
    weight: beat(out, [0, .14]) * (1 - beat(out, [POVKITE.release, .68])),
    grasp: out >= .12 && out < POVKITE.release,
  };
}

// The camera looks back at the hand, turns over the left shoulder, then
// points along the actual view ray. The lens already includes the drift.
export function kiteFlight({ out, pocket, hand, eye, look, left, over, lens, forward, own, wave }) {
  const open = beat(out, POVKITE.open), launch = beat(out, [.33, .49]);
  const climb = beat(out, BEATS.climb), glide = beat(out, BEATS.glide);
  const raised = eye.map((x, i) => x + .58*look[i] + .21*left[i] - (i === 1 ? .035 : 0));
  const grasp = hand ? [hand.x, hand.y + .11, hand.z] : raised;
  const lift = mix(mix(pocket, grasp, beat(out, [.12, .21])), raised, launch);
  const top = [over.x, over.y, over.z];
  const arc = mix(lift, top, climb).map((x, i) => x + left[i]*.36*Math.sin(Math.PI*climb));
  const at = own && glide > 0 ? lens : mix(arc, lens, glide);
  const turn = beat(out, [.55, .76]);
  const yaw = Math.atan2(forward[0], forward[2]) + Math.PI*turn;
  const pitch = Math.asin(Math.max(-1, Math.min(1, forward[1])));
  return {
    at, yaw, pitch: (.22 - pitch)*(1-turn) + pitch*turn,
    roll: -.24*(1-open) + .13*wave*open,
    scale: beat(out, [.12, .25]) * (.42 + .15*open + .43*climb),
    open,
    hidden: own && (out >= BEATS.glide[0] || (out > DEVICE.eye &&
      Math.hypot(...at.map((x, i) => x - lens[i])) < DEVICE.lens)),
  };
}

// A stitched pocket with a bright lip and a little guide for the string.
export function drawKitePocket({ box, tri }) {
  const cloth = 0x24283c, trim = 0x45496c;
  box(.188, .78, -.014, .086, .148, .164, cloth, trim, trim);
  box(.204, .85, -.014, .062, .02, .172, trim, cloth, cloth);
  box(.236, .852, -.069, .02, .026, .034, 0x42f2d2);
  const a = [.232,.828,-.014], b = [.232,.796,.024], c = [.232,.739,-.014], d = [.232,.796,-.052];
  tri(a,b,d,0xffbd36);
  tri(d,b,c,0xff5278);
}

// A folded diamond with four fabric panels and a small, forward-facing webcam.
// The lens looks down local -Z. The lower spar carries the string.
export const KITE_SOCKET = [0, -.105, -.015];
export function drawPovkite({ tri, quad, box }, open, ink) {
  const dark = 0x192039, rim = 0xfff7dc;
  const top = [0, .12 + .08*open, .015], tail = [0, -.15 - .14*open, .02];
  const hub = [0, 0, -.018];
  const panel = (a, b, c, color) => {
    tri(a, b, c, color);
    tri(c, b, a, color);
  };
  for (const side of [-1, 1]) {
    const wing = [side*(.048 + .23*open), .012, .035 + .085*(1-open)];
    const tip = mix(hub, wing, .84);
    panel(hub, top, tip, side < 0 ? 0xff5278 : 0xffbf37);
    panel(hub, tip, tail, side < 0 ? 0x6734c4 : ink);
    panel(tip, top, wing, rim);
    panel(tip, wing, tail, 0x39f4d5);
    const a = [0, -.006, -.02], b = [0, .006, -.02];
    const c = [wing[0], wing[1] + .004, wing[2] - .002], d = [wing[0], wing[1] - .004, wing[2] - .002];
    quad(a,b,c,d,dark);
    quad(d,c,b,a,dark);
  }
  box(0, (top[1]+tail[1])/2, 0, .012, top[1]-tail[1], .028, rim, dark, rim);
  box(0, -.084, -.015, .032, .042, .028, dark, 0x495571, rim);
  box(0, -.091, -.031, .018, .008, .004, 0x48ffdb);
  box(0, 0, -.022, .139, .086, .045, dark, 0x424568, rim);
  box(.052, .021, -.047, .012, .012, .007, 0x75ff93);
  // Recess the blue glass behind the bright bezel.
  const point = (i, r, z) => [r*Math.cos(i*Math.PI/6), r*Math.sin(i*Math.PI/6), z];
  for (let i=0; i<12; i++) {
    const a = point(i,.040,-.045), b = point(i+1,.040,-.045);
    const c = point(i+1,.031,-.060), d = point(i,.031,-.060);
    quad(a,b,c,d,i<6 ? rim : 0x97adca);
    tri(d,c,[0,0,-.057], i===3 || i===4 ? 0x45dcff : 0x193c7c);
  }
  box(0,0,-.061,.032,.033,.004,0x080d22);
  box(.012,.012,-.064,.012,.012,.003,0xc1ffff);
}
