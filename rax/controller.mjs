// Standard Gamepad mapping covers 8BitDo Pro in XInput/Switch modes.
// 🎮 A pad with no sticks has a layout of its own, in its own buttons (2026-11-28). The world is played with two sticks and a d-pad, so what such a pad has is turned into those (sticklessToStandard):
//   d-pad               walk (up, down) and turn (left, right)
//   L, R                step to the left, to the right; both held, the d-pad looks (up and down too)
//   X held              the other half: the d-pad is a d-pad ($ menu, bike, density, the next target, a floor in the car), L is LB (the build ring, which the d-pad picks in), R is LT (the zoom, and the d-pad looks), and the camera's and the lock's buttons are L3 and R3
//   X alone             X, on letting go (so a held X is never both)
// A pad is known by its name where it has one (the 8BitDo M30, six face buttons as a Saturn pad). One that gives another pad's name (over Bluetooth an M30 says it is Sony's) is known by what it does: its d-pad is pressed and neither stick has ever stirred. The first stir of a stick makes it a stick pad again.
// `at`: where each of its buttons lies in the standard mapping. `roles`: which of them is the lock (RB) and the use (RT).
export const PROFILES = {
  m30: { name: '8BitDo M30', at: { A: 0, B: 1, X: 2, Y: 3, L: 4, Z: 5, R: 6, C: 7, BACK: 8, START: 9 }, lock: 'Z', use: 'C' },
  // (Over Bluetooth, as jeffrey's M30 was read button by button, 2026-11-28: it says "Wireless Controller", its d-pad comes as the left stick, and its buttons lie otherwise.)
  m30bt: { name: '8BitDo M30', at: { A: 0, B: 1, X: 2, Y: 3, Z: 4, C: 5, L: 6, R: 7, BACK: 8, START: 9 }, lock: 'Z', use: 'C' },
  dpad: { name: 'd-pad', at: { A: 0, B: 1, X: 2, Y: 3, L: 4, R: 5, LT: 6, RT: 7, BACK: 8, START: 9 }, lock: 'LT', use: 'RT' },
};
const FOUR_FACED = /054c|057e|wireless controller|pro controller|dualshock|dualsense|joy-con/i;
export const padLayout = (id) => (/8bitdo m30/i.test(id || '') ? 'm30' : 'standard');
// A pad's name as a person would say it: the browser's, without what it adds, and the maker's name for the ones that only give a number.
const MAKES = [[/054c.*0ce6|dualsense/i, 'DualSense'], [/054c.*(05c4|09cc)|dualshock 4/i, 'DualShock 4'], [/057e.*2009|pro controller/i, 'Switch Pro'], [/045e|xbox|xinput/i, 'Xbox']];
export function padName(id = '', layout = padLayout(id)) {
  const said = String(id).replace(/\s*\((STANDARD GAMEPAD)?[^)]*\)\s*$/i, '').replace(/\s+gamepad$/i, '').trim();
  if (padLayout(id) === 'm30') return PROFILES.m30.name;
  if (layout === 'm30bt') return `${PROFILES.m30bt.name} (it says "${said}"): no sticks, the d-pad moves`;
  const make = MAKES.find(([re]) => re.test(id))?.[1];
  // (Known by what it does and not by its name: the name it gives is said, since that is all that is known of it.)
  if (layout !== 'standard') return `${said || make || 'pad'}: no sticks, the d-pad moves`;
  return /8bitdo/i.test(said) ? said : make || said || 'controller';
}
// A hint is written for the standard pad and said in a stickless pad's own buttons; what it has no button for is not said.
export function padHint(line, layout = 'm30') {
  const p = PROFILES[layout];
  if (!p) return line;
  const says = { LS: '[D+]', RS: '[L][R][D+]', LB: '[X][L]', LT: '[X][R]', RB: `[${p.lock}]`, RT: `[${p.use}]`, L3: '[X][Y]' };
  return line.replace(/\[(LS|RS|LB|RB|LT|RT|L3)\]/g, (_, b) => says[b]).replace(/\[D[<>^vHV]\]/g, '[X]$&');
}
export const m30Hint = (line) => padHint(line, 'm30');
const down = (b) => !!(b?.pressed || (b?.value || 0) > 0.5);
export function sticklessToStandard(pad, state = {}, layout = 'm30') {
  const p = PROFILES[layout], at = p.at, b = Array.from(pad.buttons, down), on = (name) => !!b[at[name]];
  // (In some modes the d-pad comes as the left stick: both are read.)
  const dx = Math.sign(Number(b[15] || pad.axes[0] > 0.9) - Number(b[14] || pad.axes[0] < -0.9)),
    dy = Math.sign(Number(b[13] || pad.axes[1] > 0.9) - Number(b[12] || pad.axes[1] < -0.9));
  const shift = on('X'), l = on('L'), r = on('R');
  const out = Array.from({ length: 17 }, () => false);
  out[0] = on('A'); out[1] = on('B'); out[8] = on('BACK'); out[9] = on('START');
  let axes, zoom = 0;
  if (shift) {
    out[4] = l; zoom = Number(r);
    out[10] = on('Y'); out[11] = on(p.lock);
    if (l || r) axes = [0, 0, dx, dy]; // the ring is picked in, the zoom is looked through
    else { axes = [0, 0, 0, 0]; out[12] = dy < 0; out[13] = dy > 0; out[14] = dx < 0; out[15] = dx > 0; }
    if (dx || dy || l || r || out[10] || out[11]) state.used = true;
  } else {
    out[3] = on('Y'); out[5] = on(p.lock); out[7] = on(p.use);
    axes = l && r ? [0, 0, dx, dy] : [Number(r) - Number(l), dy, dx, 0];
    if (state.shift && !state.used) out[2] = true; // X, let go with nothing else pressed
    state.used = false;
  }
  state.shift = shift;
  const names = Object.keys(at);
  return {
    id: pad.id, index: pad.index, connected: true, mapping: 'standard', axes,
    buttons: out.map((pressed, i) => ({ pressed, value: i === 6 ? zoom : Number(pressed) })),
    held: [...names.filter(on), ...(dx || dy ? ['D+'] : []), ...(dx ? ['DH'] : []), ...(dy ? ['DV'] : []), ...(dx < 0 ? ['D<'] : []), ...(dx > 0 ? ['D>'] : []), ...(dy < 0 ? ['D^'] : []), ...(dy > 0 ? ['Dv'] : [])],
  };
}
export const m30ToStandard = (pad, state) => sticklessToStandard(pad, state, 'm30');
export const neutralPad = () => ({
  right: 0,
  fwd: 0,
  lookX: 0,
  lookY: 0,
  roll: 0,
  boost: false,
  jump: false,
  prompt: false,
  hold: false,
  select: false,
  focus: false,
  zoomClick: false,
  zoomHeld: false,
  zoomRelease: false,
  triggerHeld: false,
  use: false,
  dup: false,
  ddown: false,
  dleft: false,
  dright: false,
  debug: false,
  camera: false,
  cancel: false,
  backHeld: false,
  start: false,
  swap: false,
});
// 🎯 The sticks, as console shooters that are played to win have them
// (2026-11-27, from what is published of them: Kevin Ng's first-person
// control design, measurements of Halo's and Call of Duty's turn, and the
// presets players settle on in Apex and Warzone):
//   - a round deadzone, small, with what is left of the travel rescaled to
//     the whole range, so there is no step as the stick leaves it;
//   - an outer threshold short of the rim (OUTER), since a worn stick never
//     quite reaches 1 and full speed must be reachable;
//   - for looking, a curve on the stick's whole reach, not on each axis
//     (LOOK_CURVE, about 1.6: fine near the middle, quick at the edge, and a
//     diagonal is not bent toward an axis);
//   - no smoothing of any of it. What is added for turning far (the boost at
//     full tilt) is the client's, and only at the rim (TURN_*).
export const OUTER = 0.97, LOOK_CURVE = 1.6;
export const TURN_RIM = 0.92, TURN_BOOST = 1, TURN_RAMP = 0.25; // past TURN_RIM across, the turn grows by TURN_BOOST over TURN_RAMP seconds
// 🚶 The walking stick has three reaches, and each is a pace of its own: a walk near the middle, a run through the
// middle of its travel, a sprint at the rim (GAIT: how far out a reach ends, and how much of the full speed it is).
// Within a reach the pace holds, so a thumb need not be exact; between two it passes from one to the other over
// a tenth of the travel, and from rest it comes up to the walk at once.
export const GAIT = { walk: [0.42, 0.32], run: [0.84, 0.65], sprint: [1, 1] }, GAIT_JOIN = 0.1;
export function gait([x, y]) {
  const length = Math.hypot(x, y);
  if (length < 1e-6) return [0, 0];
  const ease = (from, to, t) => from + (to - from) * (t <= 0 ? 0 : t >= 1 ? 1 : t * t * (3 - 2 * t));
  const [[w, walk], [r, run], [, sprint]] = [GAIT.walk, GAIT.run, GAIT.sprint];
  const pace = length < w ? ease(0, walk, length / GAIT_JOIN) : length < r ? ease(walk, run, (length - w) / GAIT_JOIN) : ease(run, sprint, (length - r) / GAIT_JOIN);
  return [(x / length) * pace, (y / length) * pace];
}
export function stick(x = 0, y = 0, deadzone = 0.16, outer = 1) {
  if (!Number.isFinite(x) || !Number.isFinite(y)) return [0, 0];
  const length = Math.hypot(x, y);
  if (length <= deadzone) return [0, 0];
  const strength = Math.min(1, (length - deadzone) / (Math.max(deadzone + 0.01, outer) - deadzone));
  return [(x / length) * strength, (y / length) * strength];
}
// The look stick's reach, curved: the same way it points, its length raised to LOOK_CURVE.
export function lookCurve([x, y], power = LOOK_CURVE) {
  const length = Math.hypot(x, y);
  if (length < 1e-6) return [0, 0];
  const k = Math.min(1, length) ** power / length;
  return [x * k, y * k];
}
// 🎯 The deadzone is learned from the stick itself. A stick left alone sits
// at some small offset (its drift) and shivers a little round it. Once a
// stick has lain still for a second and a half its resting point is taken
// as its middle, and its deadzone shrinks to just cover the shiver — far
// smaller than the fixed one a stick starts with, so it answers a light push.
// (The least deadzone a stick is brought to once its rest is known: three hundredths. Before that, FIRST: enough for a stick that drifts a little, a third of what it was.)
const REST_FRAMES = 90, REST_REACH = 0.3, REST_STEP = 0.015, DEADZONE_MIN = 0.03, FIRST = [0.1, 0.08];
const newRest = () => ({ cx: 0, cy: 0, px: 0, py: 0, still: 0, noise: 0, known: false });
export class Controller {
  constructor() {
    this.rests = new Map(); // by pad index: its two sticks' resting points
    this.deadzones = [...FIRST]; // left, right, as last sampled
    this.previous = [];
    this.id = null;
    this.index = null;
    this.focused = false;
    this.layout = 'standard'; // 'm30' or 'dpad' while the pad last touched has no sticks
    this.name = null; // that pad, as a person would say it
    this.held = []; // a stickless pad's buttons by their own names
    this.shifts = new Map(); // each stickless pad's X, by index
    this.known = new Map(); // by pad index: { rest: its axes as first seen, sticks: one has stirred, dpad: its d-pad was pressed first, said: the layout last told of }
    this.fresh = null; // { name, layout }: a pad just touched for the first time, or just known for what it is (the client says so once)
  }
  // One pad's four axes with each stick's learned resting point taken away.
  settle(p) {
    if (!this.rests.has(p.index)) this.rests.set(p.index, [newRest(), newRest()]);
    const rests = this.rests.get(p.index), out = [0, 0, 0, 0];
    for (let s = 0; s < 2; s++) {
      const r = rests[s], x = p.axes[2 * s] || 0, y = p.axes[2 * s + 1] || 0;
      r.still = Math.hypot(x, y) < REST_REACH && Math.hypot(x - r.px, y - r.py) < REST_STEP ? r.still + 1 : 0;
      r.px = x; r.py = y;
      if (r.still >= REST_FRAMES) {
        if (!r.known) { r.cx = x; r.cy = y; r.known = true; }
        r.cx += (x - r.cx) * 0.05; r.cy += (y - r.cy) * 0.05;
        r.noise = Math.max(r.noise * 0.999, Math.hypot(x - r.cx, y - r.cy));
      }
      out[2 * s] = x - r.cx; out[2 * s + 1] = y - r.cy;
    }
    return out;
  }
  sample(gamepads, focused = true) {
    // Every connected controller at once: buttons from any, each stick from
    // whichever is pushed furthest. A second controller plugged in (or one
    // switched on later) just works, whichever index the browser gives it.
    // (Each pad in its own layout first, so the mix below is of standard pads; the layout shown is that of the pad last touched.)
    this.held = []; this.fresh = null;
    const present = Array.from(gamepads || []).filter((p) => p?.connected && p.axes.length >= 2);
    for (const key of this.known.keys()) if (!present.some((p) => p.index === key)) { this.known.delete(key); this.shifts.delete(key); }
    const layouts = new Map();
    const pads = present.map((p) => {
      if (!this.known.has(p.index)) this.known.set(p.index, { rest: Array.from(p.axes), sticks: false, dpad: false, said: null });
      const k = this.known.get(p.index);
      // A stick stirs through the middle of its travel; a d-pad that comes as an axis only ever jumps to the end of it.
      if (p.axes.slice(0, 4).some((a, i) => { const d = Math.abs(a - (k.rest[i] || 0)); return d > 0.02 && d < 0.9 && Math.abs(a) < 0.9; })) k.sticks = true;
      const dpad = [12, 13, 14, 15].some((i) => down(p.buttons[i])) || p.axes.slice(0, 2).some((a) => Math.abs(a) > 0.9);
      if (dpad && !k.sticks) k.dpad = true;
      const named = padLayout(p.id);
      // (A stickless pad that does not give its name: six face buttons as the M30 has them, unless it says it is Sony's or Nintendo's, which have four. One that says only "Wireless Controller", as Sony's do, and has no sticks is the M30 over Bluetooth.)
      const layout = named !== 'standard' ? named : k.dpad && !k.sticks ? (/^wireless controller/i.test(p.id) ? 'm30bt' : FOUR_FACED.test(p.id) ? 'dpad' : 'm30') : 'standard';
      layouts.set(p.index, layout);
      const touched = p.buttons.some(down) || p.axes.some((a, i) => Math.abs(a - (k.rest[i] || 0)) > 0.5);
      if (touched) { this.layout = layout; this.name = padName(p.id, layout); }
      if ((touched || k.said) && k.said !== layout) { k.said = layout; this.fresh = { name: padName(p.id, layout), layout, id: p.id, buttons: p.buttons.length, axes: p.axes.length, mapping: p.mapping || '' }; }
      if (layout === 'standard') return p;
      if (!this.shifts.has(p.index)) this.shifts.set(p.index, {});
      const turned = sticklessToStandard(p, this.shifts.get(p.index), layout);
      this.held.push(...turned.held);
      return turned;
    });
    if (pads.length && ![...layouts.values()].includes(this.layout)) this.layout = layouts.get(pads[0].index);
    for (const key of this.rests.keys()) if (!pads.some((p) => p.index === key)) this.rests.delete(key);
    const centred = new Map(pads.map((p) => [p, this.settle(p)]));
    const ax = (p, i) => centred.get(p)[i];
    const pad = pads.length
      ? {
          id: pads.map((p) => p.id).join(' + '),
          index: pads.map((p) => p.index).join(','),
          buttons: Array.from({ length: Math.max(...pads.map((p) => p.buttons.length)) }, (_, i) => ({
            pressed: pads.some((p) => p.buttons[i]?.pressed || (p.buttons[i]?.value || 0) > 0.5),
            value: Math.max(...pads.map((p) => p.buttons[i]?.value || 0)),
          })),
          axes: Array.from({ length: 4 }, (_, i) => {
            const pair = i < 2 ? [0, 1] : [2, 3];
            const best = pads.reduce((a, p) => (Math.hypot(ax(p, pair[0]), ax(p, pair[1])) > Math.hypot(ax(a, pair[0]), ax(a, pair[1])) ? p : a), pads[0]);
            return ax(best, i);
          }),
        }
      : null;
    const result = neutralPad();
    this.id = pad?.id || null;
    if (!pad) {
      this.previous = [];
      this.index = null;
      this.focused = false;
      this.layout = 'standard';
      this.name = null;
      return result;
    }
    const buttons = pad.buttons.map((b) => !!(b.pressed || b.value > 0.5));
    const changed = this.index !== pad.index;
    this.index = pad.index;
    const edge = (i) =>
      buttons[i] && !this.previous[i] && !changed && this.focused;
    if (focused) {
      // Each stick's deadzone: the widest any connected pad still needs.
      this.deadzones = FIRST.map((fixed, s) =>
        Math.max(...pads.map((p) => {
          const r = this.rests.get(p.index)?.[s];
          return r?.known ? Math.min(fixed, Math.max(DEADZONE_MIN, r.noise * 2 + 0.03)) : fixed;
        })));
      const left = gait(stick(pad.axes[0], pad.axes[1], this.deadzones[0], OUTER)),
        right = stick(pad.axes[2], pad.axes[3], this.deadzones[1], OUTER);
      result.right = left[0];
      result.fwd = -left[1];
      [result.lookX, result.lookY] = lookCurve(right);
      result.lookRaw = [pad.axes[2] || 0, pad.axes[3] || 0]; result.lookDead = this.deadzones[1]; // (the look stick as it lies, and the deadzone it is in or out of: drawn in the crosshair)
      result.lookRim = Math.abs(right[0]); // (how far across the look stick is, before the curve: the client's turn boost reads it)
      // A jumps and chooses (on a screen it presses, and does not jump); the left trigger is the focus zoom (`lt`, below).
      result.jump = edge(0);
      result.select = edge(0);
      result.zoomClick = edge(10);
      result.zoomHeld = !!buttons[10] && !changed && this.focused;
      result.zoomRelease = !buttons[10] && this.previous[10] && !changed && this.focused;
      result.buildPress = edge(4);
      result.buildHeld = !!buttons[4] && !changed && this.focused;
      result.buildRelease = !buttons[4] && this.previous[4] && !changed && this.focused;
      result.focus = edge(5);
      result.use = edge(7);
      result.triggerHeld = !!buttons[7] && !changed && this.focused;
      result.dup = edge(12);
      result.ddown = edge(13);
      result.floorDirection = Number(!!buttons[12]) - Number(!!buttons[13]);
      result.dleft = edge(14);
      result.dright = edge(15);
      result.hold = !!buttons[0] && !changed && this.focused;
      result.cancel = edge(1);
      result.backHeld = !!buttons[1] && !changed && this.focused; // (B held: the bike sinks)
      result.prompt = edge(2);
      result.paintHeld = !!buttons[2] && !changed && this.focused; // (X held: the brush drags)
      result.camera = edge(3);
      result.cameraHeld = !!buttons[3] && !changed && this.focused; // (Y held: step back to a drone, client.mjs)
      // START and View act when let go, and not if they were down together:
      // that pair is Slab's, which takes the pad for the Mac's pointer.
      if (buttons[8] && buttons[9]) this.both = true;
      const letGo = (i) => !buttons[i] && !!this.previous[i] && !this.both && !changed && this.focused;
      result.start = letGo(9);
      result.debug = edge(11); // the right stick, clicked: the debugging layer
      result.swap = letGo(8);
      if (!buttons[8] && !buttons[9]) this.both = false;
      result.roll = Number(!!buttons[4]) - Number(!!buttons[5]);
      result.boost = !!buttons[7];
      // Analog trigger pressure, including LT focus zoom.
      result.lt = pad.buttons[6]?.value ?? Number(buttons[6]);
      result.rt = pad.buttons[7]?.value ?? Number(buttons[7]);
      // Past the standard seventeen: a pad's own extras (back paddles, L4 and R4), just pressed.
      result.extras = buttons.map((_, i) => i).filter((i) => i > 16 && edge(i));
    }
    this.previous = buttons;
    this.focused = focused;
    return result;
  }
}
