// Standard Gamepad mapping covers 8BitDo Pro in XInput/Switch modes.
// 🎮 A pad with no sticks has a layout of its own, in its own buttons (2026-11-28). The world is played with two sticks and a d-pad, so what such a pad has is turned into those (sticklessToStandard):
//   d-pad               walk (up, down) and turn (left, right)
//   L, R                step to the left, to the right; both held, the d-pad looks (up and down too)
//   X held              the other half: the d-pad is a d-pad ($ menu, bike, density, the next target, a floor in the car), L is LB (the wrist), R is LT (the zoom, and the d-pad looks), and the camera's and the lock's buttons are L3 and R3
//   X alone             X, on letting go (so a held X is never both)
// 📜 What each button does is laid down in INPUT.md (The Rax Input Decree), and test/input-decree.test.mjs holds this file to it: BUTTON below is the standard mapping's indexes by name, and a change of binding changes that table, the decree, the legends (view.mjs) and the tests together (2026-11-29).
// R3 shares A. L3 dashes on foot, jumps off a skateboard and toggles 2× inside a display.
// On foot RB enters an aimed display. Elsewhere it toggles tracking. See INPUT.md for other contexts.
// (Through rax's own address for it, as chunky-font.mjs is: this file then loads with no import map, so a piece outside the rax page reads a pad as rax does. uni does.)
import { BUTTON, ULTIMATE_2, ULTIMATE_2_USB } from './gamepad.mjs';
export { BUTTON, readGamepads } from './gamepad.mjs';
const VIEW_DOUBLE_MS = 300;
// ⏱️ How long each hold is, in milliseconds (the hold meter fills over it: client.mjs holdOn). A press let go sooner is a tap.
export const HOLD_MS = { wrist: 520, remove: 600, leave: 700, drone: 700, debug: 600, full: 600, signOut: 1500 };
// 🔫 A gun's trigger: the shot goes as the pressure passes TRIGGER_BREAK, and none goes again until it has come back under TRIGGER_RESET. One pair for the single shot and for an SMG's repeat (2026-11-29: the repeat went on from 0.5, the browser's own "pressed", below where a shot could begin).
export const TRIGGER_BREAK = 0.62, TRIGGER_RESET = 0.3;
// `state.down` is whether the trigger is past its break and not yet back under its reset; `fired` is the frame it broke.
export function trigger(state, value) {
  const was = !!state.down;
  if (!was && value >= TRIGGER_BREAK) state.down = true;
  else if (was && value < TRIGGER_RESET) state.down = false;
  return { fired: !was && !!state.down, down: !!state.down };
}
// ⏱️ A button that means one thing tapped and another held (B, START): `fired` on the frame the hold is reached, `tap` on the frame it is let go having not reached it, `since` while it is down (for the meter). A hold that fired is not a tap as well.
export function holdTap(state, held, now, ms) {
  let fired = false, tap = false;
  if (held) {
    if (state.since == null) { state.since = now; state.done = false; }
    else if (!state.done && now - state.since >= ms) fired = state.done = true;
  } else if (state.since != null) { tap = !state.done; state.since = null; state.done = false; }
  return { fired, tap, since: held && !state.done ? state.since : null };
}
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
// Some browsers include the transport in the ID. The Series pad also has
// distinct USB and Bluetooth product IDs, including the FF1's BLE model.
export function padTransport(id = '') {
  if (/bluetooth|vendor:\s*045e\s+product:\s*0b13/i.test(id)) return 'Bluetooth';
  if (/\busb\b|vendor:\s*045e\s+product:\s*0b12/i.test(id)) return 'USB';
  return '';
}
export function padName(id = '', layout = padLayout(id)) {
  const said = String(id).replace(/\s*\((STANDARD GAMEPAD)?[^)]*\)\s*$/i, '').replace(/\s+gamepad$/i, '').trim();
  if (padLayout(id) === 'm30') return PROFILES.m30.name;
  if (layout === 'm30bt') return `${PROFILES.m30bt.name} (it says "${said}"): no sticks, the d-pad moves`;
  const make = MAKES.find(([re]) => re.test(id))?.[1];
  // (Known by what it does and not by its name: the name it gives is said, since that is all that is known of it.)
  if (layout !== 'standard') return `${said || make || 'pad'}: no sticks, the d-pad moves`;
  return /8bitdo/i.test(said) ? said : make || said || 'controller';
}
// 🎮 What the FF1's top strip writes beside a pad's small picture (2026-12-06, @jeffrey: "the controller p1 xbox bluetooth p2 xbox bluetooth things are weird / too long / esp on split screen"). With two or more views, whose pad it is: P1, P2. With one, its charge, where known. A charge of a fifth or less is said in every case. The maker and the wire ("Xbox Bluetooth") are for ?debug, which writes the lot as before.
export const PAD_LOW = 20;
export function padLabel(seat, { split = false, level = null, id = '', debug = false } = {}) {
  const who = 'P' + (seat + 1), charge = Number.isFinite(level) ? level + '%' : '';
  if (debug) return [who, padName(id).slice(0, 22), padTransport(id), charge].filter(Boolean).join(' ');
  if (split) return charge && level <= PAD_LOW ? who + ' ' + charge : who;
  return charge;
}
// A hint is written for the standard pad and said in a stickless pad's own buttons; what it has no button for is not said.
export function padHint(line, layout = 'm30') {
  const p = PROFILES[layout];
  if (!p) return line;
  const says = { LS: '[D+]', RS: '[L][R][D+]', LB: '[X][L]', LT: '[X][R]', RB: `[${p.lock}]`, RT: `[${p.use}]`, L3: '[X][Y]' };
  return line.replaceAll('[A] or [R3]', '[A]').replace(/\[(LS|RS|LB|RB|LT|RT|L3)\]/g, (_, b) => says[b]).replace(/\[D[<>^vHV]\]/g, '[X]$&');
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
    id: pad.id, index: pad.index, timestamp:pad.timestamp, connected: true, mapping: 'standard', axes,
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
  analog: null,
  jump: false,
  prompt: false,
  hold: false,
  select: false,
  wrist: false,
  wristHeld: false,
  focus: false, focusHeld: false, densityHeld: false,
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
  debugProgress: null,
  fullProgress: null,
  fullscreen: false,
  signOut: false,
  signOutProgress: null,
  camera: false,
  cameraHeld: false,
  cameraRelease: false,
  cancel: false,
  backHeld: false,
  start: false,
  startHeld: false,
  swap: false,
  worldGlass: false,
  density: 0,
  sprinting: false,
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
// The rates themselves (degrees a second, a mouse's degrees a count) are the client's: INPUT.md lists every one with where it lives.
export const OUTER = 0.97, LOOK_CURVE = 1.6;
// 🎚️ The look rates, one table for every room that turns an eye (the client here, and uni's cockpit outside):
// the stick and the arrows in degrees a second, the mouse in degrees a count, a drag and a finger in degrees a CSS pixel.
export const LOOK = { stickYaw: 150, stickPitch: 100, arrowYaw: 130, arrowPitch: 90, mouse: 0.12, drag: 0.25, tap: 0.09, finger: 0.45 };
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
// The wired Ultimate 2 already filters its centre on the FF1. Keep just
// half a percent for noise. The Bluetooth model retains its previous margin.
const ULTIMATE_2_USB_DEADZONE = 0.005, ULTIMATE_2_BT_DEADZONE = 0.07;
const newRest = () => ({ cx: 0, cy: 0, px: 0, py: 0, still: 0, noise: 0, known: false });
export class Controller {
  constructor({ doubleView = false } = {}) {
    this.doubleView = doubleView;
    this.viewTapAt = null;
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
    this.latchable = false; // 🏃 whether an L3 click holds the sprint: the client says so each frame (a body on foot, through its own eyes)
    this.sprint = false; // 🏃 the sprint held by a click of L3, until the stick comes back to rest
    this.both = false;
    this.debugHoldAt = null;
    this.debugDone = false;
    this.outHoldAt = null;
    this.outDone = false;
    this.r3VoiceMs = 0;
    this.r3At = null;
    this.fullHoldAt = null;
    this.fullDone = false;
    this.viewDownAt = null;
    this.viewUsed = false; // View was held and the d-pad pressed with it: letting View go does not fill the screen
  }
  // One pad's four axes with each stick's learned resting point taken away.
  settle(p) {
    if (!this.rests.has(p.index)) this.rests.set(p.index, [newRest(), newRest()]);
    const rests = this.rests.get(p.index), out = [0, 0, 0, 0];
    const fixed = ULTIMATE_2_USB.test(p.id) ? ULTIMATE_2_USB_DEADZONE : ULTIMATE_2.test(p.id) ? ULTIMATE_2_BT_DEADZONE : null;
    for (let s = 0; s < 2; s++) {
      const r = rests[s], x = p.axes[2 * s] || 0, y = p.axes[2 * s + 1] || 0;
      // The FF1 Ultimate 2 returns to hardware zero. Learning a held partial push
      // as its resting point makes a released stick steer the other way.
      if (fixed !== null) {
        r.deadzone = fixed;
        out[2 * s] = x;
        out[2 * s + 1] = y;
        continue;
      }
      r.still = Math.hypot(x, y) < REST_REACH && Math.hypot(x - r.px, y - r.py) < REST_STEP ? r.still + 1 : 0;
      r.px = x; r.py = y;
      if (r.still >= REST_FRAMES) {
        if (!r.known) { r.cx = x; r.cy = y; r.known = true; }
        r.cx += (x - r.cx) * 0.05; r.cy += (y - r.cy) * 0.05;
        r.noise = Math.max(r.noise * 0.999, Math.hypot(x - r.cx, y - r.cy));
      }
      r.deadzone = r.known ? Math.min(FIRST[s], DEADZONE_MIN + r.noise * 2) : FIRST[s];
      out[2 * s] = x - r.cx; out[2 * s + 1] = y - r.cy;
    }
    return out;
  }
  sample(gamepads, focused = true, now = performance.now()) {
    // Every connected controller at once: buttons from any, each stick from
    // whichever is pushed furthest. A second controller plugged in (or one
    // switched on later) just works, whichever index the browser gives it.
    // (Each pad in its own layout first, so the mix below is of standard pads; the layout shown is that of the pad last touched.)
    this.held = []; this.fresh = null;
    const present = Array.from(gamepads || []).filter((p) => p?.connected && p.axes.length >= 2);
    for (const key of this.known.keys()) if (!present.some((p) => p.index === key)) { this.known.delete(key); this.shifts.delete(key); }
    const layouts = new Map();
    const pads = present.map((p) => {
      if (!this.known.has(p.index) || this.known.get(p.index).id !== p.id) {
        this.known.set(p.index, { id:p.id, rest:Array.from(p.axes), sticks:false, dpad:false, said:null });
        this.rests.delete(p.index);
        this.shifts.delete(p.index);
      }
      const k = this.known.get(p.index);
      // A stick stirs through the middle of its travel; a d-pad that comes as an axis only ever jumps to the end of it.
      if (p.axes.slice(0, 4).some((a, i) => { const d = Math.abs(a - (k.rest[i] || 0)); return d > 0.02 && d < 0.9 && Math.abs(a) < 0.9; })) k.sticks = true;
      const dpad = [12, 13, 14, 15].some((i) => down(p.buttons[i])) || p.axes.slice(0, 2).some((a) => Math.abs(a) > 0.9);
      if (dpad && !k.sticks && !(p.axes.length >= 4 && (/xbox|x-box/i.test(p.id) || ULTIMATE_2.test(p.id) || ULTIMATE_2_USB.test(p.id)))) k.dpad = true;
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
    // Compare each stick after its own calibration. A second pad resting
    // off-centre must neither steer nor widen the other pad's dead zone.
    const sticks = [];
    for (const p of pads) {
      const axes = this.settle(p);
      if (!focused) continue;
      const rests = this.rests.get(p.index);
      for (let s = 0; s < 2; s++) {
        const {deadzone} = rests[s];
        const v = stick(axes[2*s], axes[2*s+1], deadzone, OUTER);
        if (!sticks[s] || Math.hypot(...v) > Math.hypot(...sticks[s])) {
          sticks[s] = v;
          this.deadzones[s] = deadzone;
        }
      }
    }
    const pad = pads.length
      ? {
          id: pads.map((p) => p.id).join(' + '),
          index: pads.map((p) => p.index).join(','),
          buttons: Array.from({ length: Math.max(...pads.map((p) => p.buttons.length)) }, (_, i) => ({
            pressed: pads.some((p) => p.buttons[i]?.pressed || (p.buttons[i]?.value || 0) > 0.5),
            value: Math.max(...pads.map((p) => p.buttons[i]?.value || 0)),
          })),
        }
      : null;
    const result = neutralPad();
    this.id = pad?.id || null;
    if (!pad) {
      this.previous = [];
      this.index = null;
      this.focused = false;
      this.sprint = this.both = this.viewUsed = false;
      this.sticksChord = this.sticksDown = false;
      this.r3At = null;
      this.viewDownAt = this.viewTapAt = null;
      this.debugHoldAt = null;
      this.debugDone = false;
      this.outHoldAt = null;
      this.outDone = false;
      this.fullHoldAt = null;
      this.fullDone = false;
      this.faceChord = false;
      this.layout = 'standard';
      this.name = null;
      return result;
    }
    const buttons = pad.buttons.map((b) => !!(b.pressed || b.value > 0.5));
    const changed = this.index !== pad.index;
    this.index = pad.index;
    const edge = (i) =>
      buttons[i] && !this.previous[i] && !changed && this.focused;
    // 🧰 The debug chord is both sticks pressed in and held (2026-11-30, @jeffrey: START + BACK "interferes with my macos control scheme"): L3 and R3 together, which nothing else asks for and no hand presses by chance. While they are, L3 is not its zoom or its sprint.
    this.sticksChord = (buttons[BUTTON.L3] && buttons[BUTTON.R3]) || (this.sticksChord && (buttons[BUTTON.L3] || buttons[BUTTON.R3]));
    // Only an attached FF1 voice session owns the long press. Its short click
    // fires on release. On every other pad the two A buttons act immediately.
    let r3Tap = false;
    if (!focused || changed || this.sticksChord || !this.r3VoiceMs || buttons[BUTTON.A]) this.r3At = null;
    else if (edge(BUTTON.R3)) this.r3At = now;
    else if (!buttons[BUTTON.R3] && this.r3At !== null) {
      r3Tap = now - this.r3At < this.r3VoiceMs;
      this.r3At = null;
    }
    // 🚪 START and View held together sign this view's player out (2026-12-19, @jeffrey: "so i can log out of rax on tvs / with controller"): a long hold, once, on the same meter as the other chords. Pressed and let go they stay silent, as before. (On a Mac the pair is the system's own shortcut, not rax's, so this is a television's chord.)
    if (buttons[BUTTON.VIEW] && buttons[BUTTON.START]) {
      this.both = true;
      if (!focused || !this.focused || changed) { this.outHoldAt = null; this.outDone = false; }
      else this.outHoldAt ??= now;
      if (this.outHoldAt !== null && !this.outDone) {
        result.signOutProgress = Math.min(1, (now - this.outHoldAt) / HOLD_MS.signOut);
        if (result.signOutProgress === 1) result.signOut = this.outDone = true;
      }
      if (this.outDone) result.signOutProgress = 1;
    } else {
      this.outHoldAt = null;
      this.outDone = false;
    }
    if (buttons[BUTTON.L3] && buttons[BUTTON.R3]) {
      if (!this.sticksDown && focused && this.focused && !changed) this.debugHoldAt = now;
      this.sticksDown = true;
      if (!focused || changed) { this.debugHoldAt = null; this.debugDone = false; }
      if (this.debugHoldAt !== null) result.debugProgress = Math.min(1, (now - this.debugHoldAt) / HOLD_MS.debug);
      if (result.debugProgress === 1) {
        result.debug = this.debugDone = true;
        this.debugHoldAt = null;
      }
      if (this.debugDone) result.debugProgress = 1;
    } else {
      this.sticksDown = false;
      this.debugHoldAt = null;
      this.debugDone = false;
    }
    // 🖥️ A, B, X and Y held together fill the screen, or give it back (2026-12-02, @jeffrey): a chord no hand makes by chance, for the pad that has no reach to View. Once all four are down none of them acts alone (B's remove, X's drop, Y's drone) until they are all let go.
    const face = [0, 1, 2, 3];
    const allFace = face.every((i) => buttons[i]);
    this.faceChord = allFace || (this.faceChord && face.some((i) => buttons[i]));
    if (allFace && focused && this.focused && !changed) {
      this.fullHoldAt ??= now;
      if (!this.fullDone) result.fullProgress = Math.min(1, (now - this.fullHoldAt) / HOLD_MS.full);
      if (result.fullProgress === 1) result.fullscreen = this.fullDone = true;
      if (this.fullDone) result.fullProgress = 1;
    } else {
      this.fullHoldAt = null;
      if (!this.faceChord) this.fullDone = false;
    }
    if (!focused || changed || this.both || this.faceChord) {
      this.viewDownAt = this.viewTapAt = null;
    } else {
      // A second press inside the window reserves both taps until release.
      // It may still become a solo hold or a density change.
      if (this.viewTapAt !== null && this.viewDownAt === null && now - this.viewTapAt > VIEW_DOUBLE_MS) {
        result.swap = true;
        this.viewTapAt = null;
      }
      if (edge(BUTTON.VIEW)) this.viewDownAt = now;
    }
    if (focused) {
      const [reach, right] = sticks, far = Math.hypot(...reach);
      result.zoomClick = edge(10) && !this.sticksChord;
      result.zoomHeld = !!buttons[10] && !this.sticksChord && !changed && this.focused;
      result.zoomRelease = !buttons[10] && this.previous[10] && !this.sticksChord && !changed && this.focused;
      // 🏃 L3 clicked (let go, as the camera's step is) through the body's own eyes holds the sprint (2026-11-29: L3 is sprint in every pad shooter read for INPUT.md, and here it did nothing in first person): wherever the stick points the pace is the full one, until the stick is back at rest. The rim is still the sprint without it.
      if (!this.latchable || far === 0) this.sprint = false;
      else if (result.zoomRelease) this.sprint = true;
      result.sprinting = this.sprint;
      const left = this.sprint ? [reach[0] / far, reach[1] / far] : gait(reach);
      result.right = left[0];
      result.fwd = -left[1];
      [result.lookX, result.lookY] = lookCurve(right);
      result.lookRim = Math.abs(right[0]); // (how far across the look stick is, before the curve: the client's turn boost reads it)
      // A jumps and chooses (on a screen it presses, and does not jump); the left trigger is the focus zoom (`lt`, below).
      const alias = !this.sticksChord && !this.r3VoiceMs;
      const primary = buttons[BUTTON.A] || (alias && buttons[BUTTON.R3]);
      const wasPrimary = this.previous[BUTTON.A] || (alias && this.previous[BUTTON.R3]);
      result.hold = !!(primary || r3Tap) && !changed && this.focused;
      result.jump = result.select = result.hold && !wasPrimary;
      result.wrist = edge(BUTTON.LB);
      result.wristHeld = !!buttons[BUTTON.LB] && !changed && this.focused; // (the wrist comes up on a hold: let go early and it goes back down)
      result.focus = edge(BUTTON.RB);
      result.focusHeld = !!buttons[BUTTON.RB] && !changed && this.focused;
      result.use = edge(7);
      result.triggerHeld = !!buttons[7] && !changed && this.focused;
      // 🔬 View held, the d-pad's up and down are the picture's density (2026-11-29: they were that bare, where a shooter has its ping and its inventory, and a stray press coarsened the picture). Bare, they select a floor in the car. A View that was used so does not fill the screen when let go.
      const viewHeld = !!buttons[8] && !this.both && !buttons[9] && !changed && this.focused;
      result.densityHeld = viewHeld;
      result.density = viewHeld ? Number(edge(12)) - Number(edge(13)) : 0;
      if (viewHeld && (buttons[12] || buttons[13])) {
        this.viewUsed = true;
        this.viewTapAt = null;
      }
      result.dup = !viewHeld && edge(12);
      result.ddown = !viewHeld && edge(13);
      result.floorDirection = viewHeld ? 0 : Number(!!buttons[12]) - Number(!!buttons[13]);
      result.dleft = edge(14);
      result.dright = edge(15);
      result.cancel = edge(1);
      result.backHeld = !!buttons[1] && !changed && this.focused; // (B held: the bike sinks)
      result.prompt = edge(2);
      result.camera = edge(3);
      result.cameraHeld = !!buttons[3] && !changed && this.focused; // (Y held: step back to a drone, client.mjs)
      // Consume both individual releases after the debug chord.
      const letGo = (i) => !buttons[i] && !!this.previous[i] && !this.both && !changed && this.focused;
      result.cameraRelease = letGo(3);
      result.start = letGo(9); // (let go: the client makes a tap of it, or a hold: holdTap)
      result.startHeld = !!buttons[9] && !buttons[8] && !this.both && !changed && this.focused;
      if (letGo(BUTTON.VIEW) && !this.viewUsed && this.viewDownAt !== null) {
        if (now - this.viewDownAt >= HOLD_MS.full) {
          result.fullscreen = true;
          this.viewTapAt = null;
        } else if (!this.doubleView) result.swap = true;
        else if (this.viewTapAt === null) this.viewTapAt = now;
        else {
          result.worldGlass = true;
          this.viewTapAt = null;
        }
      }
      if (this.faceChord) {
        result.hold = result.backHeld = result.cameraHeld = false;
        result.jump = result.select = result.cancel = result.prompt = result.camera = result.cameraRelease = false;
      }
      if (!buttons[8]) this.viewUsed = false;

      // Analog trigger pressure, including LT focus zoom.
      result.lt = pad.buttons[6]?.value ?? Number(buttons[6]);
      result.rt = pad.buttons[7]?.value ?? Number(buttons[7]);
      // Show physical travel after calibration, before gait, look acceleration or wrist remapping.
      result.analog = { LS: reach, RS: right, LT: result.lt, RT: result.rt };
    }
    if (!buttons[BUTTON.VIEW]) this.viewDownAt = null;
    if (!buttons[8] && !buttons[9]) this.both = false;
    this.previous = buttons;
    this.focused = focused;
    return result;
  }
}
