import { LOOK } from './controller.mjs';
// Keep play controls contextual. The rest of the glass stays available for gestures.
const B = (name, code, key, color) => ({ name, code, key, color });
const buttons = {
  typing: [B('send', 'Enter', 'Enter', 0xffe066), B('cancel', 'Escape', 'Escape', 0xff6b6b)],
  // 💬 Saying something (2026-12-20, @jeffrey: "do we need 'cancel' why not just tap anywhere to close message … have on bottom left a 'clear' button … to erase whole message"): send at the right, clear at the left, and the line typed between them. A tap anywhere else puts the line away with its words kept (client.mjs).
  saying: [B('send', 'Enter', 'Enter', 0xffe066), { name: 'clear', color: 0xff6b6b, act: 'clear', left: true }],
  // Chalk in the air: hold draw and look around, then build what you drew.
  chalk: [B('build', 'Enter', 'Enter', 0xffe066), B('cancel', 'Escape', 'Escape', 0xff6b6b), B('draw', 'KeyC', 'c', 0xe8e8e8)],
  play: [],
};
export function playButtons({ body, highBar, barLayout, skate, held, shot, ride, fencing, launcher, face, docked, extended, mirror, guest, remote, build, cat, snow, fuse }) {
  const action = (name, color, act) => ({ name, color, act });
  if (guest) return [action('hop', 0xbda8ff, 'hop')];
  if (mirror) return [{ ...action('play here', 0x90ef9c, 'play-here'), label: 'Play here' }];
  if (docked) return [
    action('back', 0xff9078, 'leave'),
    action(extended ? '1x' : '2x', 0x8be2ff, 'zoom'),
  ];
  const jump=B(skate ? 'jump off' : 'jump', 'Space', ' ', 0xffe066);
  if (body && remote==='driving') return [jump,B('boost','ShiftLeft','Shift',0xff9078),B('back','KeyB','b',0x8be2ff)];
  const caps = [];
  if (body) caps.push(jump,B('duck', 'ShiftLeft', 'Shift', 0xb0e9ab));
  if (body && highBar) caps.push(B('drop','KeyX','x',0xc7b2ff));
  if (body && (highBar || barLayout)) return [...caps,action('talk',0x9be7a0,'talk')];
  if (body && remote==='held') return [...caps,B('drive','KeyF','f',0x8be2ff),B('drop','KeyX','x',0xc7b2ff)];
  if (body && remote==='near') return [...caps,action('take',0x8be2ff,'rc-take'),action('talk',0x9be7a0,'talk')];
  // ❄️ (The holiday bowl: the use key makes a snowball, then draws it back while it is held.)
  if (body && snow && !cat) return [...caps,B(snow,'KeyF','f',0xdff0ff),action('talk',0x9be7a0,'talk')];
  // 🎆 (A fuse within reach, fireworks.mjs.)
  if (body && fuse && !ride && !face) return [...caps,B('light','KeyF','f',0xffb347),action('talk',0x9be7a0,'talk')];
  // 🐻 (Raxbear within reach, raxbear.mjs: the use key under a name of its own.)
  if (body && cat && !ride && !face) return [...caps,B('pet','KeyF','f',0xffb0d0),action('talk',0x9be7a0,'talk')];
  if (body && build && !ride && !face) return [...caps,B('build','KeyY','y',0x8be2ff),action('talk',0x9be7a0,'talk')];
  if (skate) caps.push(action('ollie', 0xffb764, 'ollie'));
  if (fencing === 'fight') caps.push(B('strike', 'KeyF', 'f', 0xff9dcb));
  else if (launcher) {
    caps.push(B('fire', 'KeyF', 'f', 0xff9078));
    if (launcher==='solo') caps.push(B('drop', 'KeyX', 'x', 0xc7b2ff));
  }
  else if (face && !fencing) caps.push(action('focus', 0x8be2ff, 'focus'));
  else {
    if (body && !skate && !fencing) {
      if (ride && !held) caps.push(B('ride', 'KeyB', 'b', 0x8be2ff));
      else caps.push(B(shot ? 'fire' : 'use', 'KeyF', 'f', shot ? 0xff9078 : 0x8be2ff));
    }
    if (held) caps.push(B('drop', 'KeyX', 'x', 0xc7b2ff));
  }
  // 💬 On a phone or a tablet there is no T to press: a cap that opens the line to say something, and the keyboard with it (2026-12-19, @jeffrey: "add a talk / chat button to ios screens/ipads so ouchjake can chat").
  if (body) caps.push(action('talk', 0x9be7a0, 'talk'));
  return caps;
}
// 👆 A tap: a finger down and up again inside TAP_MS that went nowhere (TAP_PX). It still began a stick or a look, which did nothing in that time.
export const TAP_MS = 280, TAP_PX = 12;
// 👆 Walking to a tapped place: the stick that takes a body looking along `yaw` (degrees) straight toward `to`, whichever way it faces. (A step right at yaw 0 goes to -x: world.mjs move.)
export function tapSteer(from, yaw, to) {
  const turn = Math.atan2(to.x - from.x, to.z - from.z) - (yaw * Math.PI) / 180;
  return { fwd: Math.cos(turn), right: -Math.sin(turn) };
}
// Follow the shortest arc. A dead zone lets the action move within the frame.
export function tapTurn(error, elapsed, deadZone = 0, speed = 60) {
  const outside = Math.max(0, Math.abs(error) - deadZone);
  const dt = Math.min(0.1, elapsed);
  return Math.sign(error) * Math.min(speed * dt, outside * -Math.expm1(-3 * dt));
}
export function tapAngles(from, to, yaw, pitch) {
  const dx = to.x - from.x, dz = to.z - from.z;
  return {
    yaw: (Math.atan2(dx, dz) * 180 / Math.PI - yaw + 540) % 360 - 180,
    pitch: Math.atan2(to.y - from.y, Math.hypot(dx, dz)) * 180 / Math.PI - pitch,
  };
}
// The installed app identifies itself as Aesthetic on both devices.
// iPad Safari can report a Mac when requesting desktop sites.
export function appleTouchDevice(iphone, {userAgent, platform, maxTouchPoints}, coarse=true) {
  if (iphone) return 'iphone';
  if (userAgent === 'Aesthetic' || /iPad/.test(userAgent) ||
      (platform === 'MacIntel' && coarse && maxTouchPoints > 1 &&
        !/AestheticMac|Electron|Chrome\/|Firefox\//.test(userAgent))) return 'ipad';
  return null;
}

// A pen display can advertise touch points and even be the primary
// coarse pointer on a desktop. Only a phone or tablet gets the glass HUD.
export function touchProfile(iphone, nav, coarse, fine) {
  const device=appleTouchDevice(iphone,nav,coarse && !fine);
  const handheld=!!device || !!nav.userAgentData?.mobile || nav.userAgentData?.platform==='Android' ||
    /Android|iPhone|iPod|\bMobile\b|Silk\//i.test(nav.userAgent);
  return {device,handheld,touchDefault:!!device || !!(handheld && coarse && !fine)};
}
export function touchButtons(mode, width, height, { context = [], inset = 0, device, rightInset = 0, leftInset = 0 } = {}) {
  if (!buttons[mode]) return [];
  const caps = [...buttons[mode], ...context];
  const play = mode === 'play', large = play && Math.min(width, height) >= 600;
  if (!caps.length) return [];
  const apple = play && device, tablet = device === 'ipad';
  const margin = large ? 20 : 10;
  const bottom = apple ? Math.max(12, (tablet ? 24 : 28) - inset) : margin;
  const edge = apple ? Math.max(12, (tablet ? 28 : 22) - rightInset) : margin;
  // Keep jump and duck in the same places as equipment changes. Stack
  // secondary controls above them so the left thumb stays free in portrait.
  const cluster = play && caps.some(b => b.code === 'Space' || b.name === 'duck');
  const columns = cluster ? 2 : caps.length;
  const gap = apple && width >= 340 ? (tablet ? 16 : 12) : large ? 12 : play ? 9 : 6;
  const wide = caps.length === 1 && caps[0].label;
  const w = Math.min(wide ? (large ? 176 : 148) : large ? 80 : play ? 68 : 62,
    Math.floor((width - 2 * margin + gap) / columns) - gap,
    cluster ? Math.floor((height - inset - bottom - margin - gap) / 2) : Infinity);
  const h = wide ? (large ? 54 : 46) : play ? w : 36;
  const right = Math.min(edge, width - margin - columns*w - (columns-1)*gap);
  return caps.map((b, i) => ({
    ...b, x: b.left ? leftInset + margin : width - right - w - (i % columns) * (w + gap),
    y: height - inset - bottom - h - Math.floor(i / columns) * (h + gap), w, h,
  }));
}
// 👆 How long a finger stays put before it is a hold: the body runs toward it while it is down (tap scheme).
export const HOLD_MS = 320;
export const TOUCH_LOOK_GAIN = LOOK.finger; // degrees per CSS pixel (controller.mjs LOOK)

// Use CSS pixels for both thumb travel and the HUD. Leave the health strip
// and the lower safe area below the resting pad, even on a short screen.
export const stickRadius = (width, height) => Math.max(36, Math.min(64, Math.min(width, height) * .12));
export function stickHome(width, height, left = 0, bottom = 0) {
  const r = stickRadius(width, height);
  return { x: left + Math.min((width-left)*.24, r*2.1),
    y: Math.max(height*.54, height - bottom - r - Math.max(134, Math.min(156, height*.18))), r };
}
// Either thumb may land first. The upper part of a portrait display is
// available for long camera swipes across the center line.
export const moveZone = (x,y,width,height) => x < width/2 && y >= height*.36;

export class TouchPad {
  constructor(scheme = 'sticks') {
    this.scheme = scheme;
    this.reset();
    this.active = false;
    this.taught = { look: false, move: false, tap: false, pinch: false };
  }
  reset() {
    this.stick = null;
    this.look = null;
    this.run = null; // (tap scheme) the held finger the body runs toward
    this.pinch = null; // Two camera fingers and their previous distance.
    this.menu = new Map();
    this.lastButton = null;
    this.pressed = new Map(); // Pointer id to the button under it.
    this.dx = this.dy = 0;
    this.zoom = 0; // Log distance change since the last sample. Spreading is positive.
    this.events = [];
  }
  radius(width, height) {
    return stickRadius(width, height);
  }
  buttonAt(buttons, x, y) {
    return buttons.find(b => x >= b.x - 4 && x <= b.x + b.w + 4 && y >= b.y - 3 && y <= b.y + b.h + 3);
  }
  // Returns the button the touch landed on, if any.
  down({ pointerId: id, clientX: x, clientY: y, pointerType }, width, height, now, menu = false, buttons = [], flight = false, scheme = this.scheme) {
    this.active = true;
    this.fingerInput = pointerType === 'touch';
    this.lastButton = null;
    const hit = this.buttonAt(buttons, x, y);
    if (hit) {
      if ([...this.pressed.values()].some(b => b.name === hit.name)) return;
      // Hold fire or jump with the aiming thumb and keep tracking. The
      // button still owns the press when that finger slides off its cap.
      if (scheme === 'sticks' && !this.look && !this.pinch &&
          (hit.code === 'KeyF' || hit.code === 'Space'))
        this.look = { id, x, y, sx: x, sy: y, at: now, far: 0, button: true };
      this.pressed.set(id, hit.act === 'hop' ? { ...hit, sx: x, sy: y } : hit);
      return hit;
    }
    if (menu) return void this.menu.set(id, { x, y });
    if (scheme === 'sticks' && !flight && moveZone(x,y,width,height)) {
      if (!this.stick) this.stick = { id, ox: x, oy: y, x, y, sx: x, sy: y, at: now, far: 0 };
      return;
    }
    if (!this.look?.button) {
      // A second camera finger pinches. The movement finger stays independent.
      const first = this.look || this.run;
      if (!first && !this.pinch) this.look = { id, x, y, sx: x, sy: y, at: now, far: 0, flight, orders: scheme === 'tap' };
      else if (first && !this.pinch) {
        const a = { id: first.id, x: first.x, y: first.y };
        this.pinch = { a, b: { id, x, y }, d: Math.hypot(x - a.x, y - a.y) || 1 };
        this.look = this.run = null;
      }
      return;
    }
  }
  move({ pointerId: id, clientX: x, clientY: y }, width, height) {
    const held = this.pressed.get(id);
    if (held?.act === 'hop' && Math.hypot(x - held.sx, y - held.sy) > TAP_PX) this.pressed.delete(id);
    if (this.pinch && this.stick?.id !== id) {
      const p = this.pinch, f = p.a.id === id ? p.a : p.b.id === id ? p.b : null;
      if (!f) return;
      const mx = (p.a.x + p.b.x) / 2, my = (p.a.y + p.b.y) / 2;
      f.x = x; f.y = y;
      const d = Math.hypot(p.a.x - p.b.x, p.a.y - p.b.y) || 1;
      this.zoom += Math.log(d / p.d);
      p.d = d;
      // (The two together dragged still turn the eye, by their middle.)
      this.dx += (p.a.x + p.b.x) / 2 - mx;
      this.dy += (p.a.y + p.b.y) / 2 - my;
      this.taught.pinch = true;
      return;
    }
    if (this.run?.id === id) { this.run.x = x; this.run.y = y; return; }
    for (const f of [this.stick, this.look]) if (f?.id === id) f.far = Math.max(f.far, Math.hypot(x - f.sx, y - f.sy));
    if (this.stick?.id === id) {
      const r = this.radius(width, height);
      // The anchor trails a thumb that overshoots, so reversing is immediate.
      const dx = x - this.stick.ox,
        dy = y - this.stick.oy,
        d = Math.hypot(dx, dy);
      if (d > r) {
        this.stick.ox = x - (dx / d) * r;
        this.stick.oy = y - (dy / d) * r;
      }
      if (d > r * .15) this.taught.move = true;
      this.stick.x = x;
      this.stick.y = y;
    } else if (this.look?.id === id) {
      this.dx += x - this.look.x;
      this.dy += y - this.look.y;
      this.look.x = x;
      this.look.y = y;
      if (this.look.far > TAP_PX) this.taught.look = true;
    }
  }
  // Returns the button the touch was holding, if any.
  up({ pointerId: id, clientX: x, clientY: y }, now) {
    const held = this.pressed.get(id);
    if (held) {
      this.pressed.delete(id);
      if (this.look?.id === id) this.look = null;
      if (held.act === 'hop' && Math.hypot(x - held.sx, y - held.sy) > TAP_PX) return;
      this.lastButton = { name: held.name, at: now };
      return held;
    }
    if (this.menu.has(id)) {
      this.menu.delete(id);
      this.events.push({ type: 'tap', x, y, menu: true });
      return;
    }
    if (this.pinch && this.stick?.id !== id) {
      // (One of the two let go: the other goes on looking, from where it is, and is no tap.)
      const p = this.pinch, other = p.a.id === id ? p.b : p.b.id === id ? p.a : null;
      if (!other) return;
      this.pinch = null;
      this.look = { id: other.id, x: other.x, y: other.y, sx: other.x, sy: other.y, at: -Infinity, far: Infinity };
      return;
    }
    if (this.run?.id === id) { this.run = null; this.events.push({ type: 'run-end' }); return; }
    for (const side of ['stick', 'look']) {
      const f = this[side];
      if (f?.id !== id) continue;
      if (f.orders && !f.flight && now - f.at <= TAP_MS && f.far <= TAP_PX) { this.events.push({ type: 'tap', x: f.sx, y: f.sy }); this.taught.tap = true; }
      this[side] = null;
    }
  }
  cancel({ pointerId: id }) {
    const held = this.pressed.get(id);
    this.pressed.delete(id);
    this.menu.delete(id);
    if (this.stick?.id === id) this.stick = null;
    if (this.look?.id === id) this.look = null;
    if (this.run?.id === id) this.run = null;
    if (this.pinch && (this.pinch.a.id === id || this.pinch.b.id === id)) this.pinch = null;
    return held;
  }
  // Once per frame: stick vector, look delta in CSS pixels, pinch, the held finger, ring taps.
  sample(width, height, now, allowRun = true) {
    // (tap scheme) A look finger that has stayed put for HOLD_MS becomes the run finger.
    if (allowRun && this.scheme === 'tap' && this.look?.orders && !this.look.flight && !this.run && this.look.far <= TAP_PX && now - this.look.at >= HOLD_MS) {
      const { id, x, y } = this.look;
      this.run = { id, x, y };
      this.look = null;
      this.taught.tap = true;
    }
    const result = { right: 0, fwd: 0, dx: this.dx, dy: this.dy, zoom: this.zoom, run: this.run && { x: this.run.x, y: this.run.y }, events: this.events };
    this.dx = this.dy = this.zoom = 0;
    this.events = [];
    if (this.stick) {
      const r = this.radius(width, height);
      const x = (this.stick.x - this.stick.ox) / r,
        y = (this.stick.y - this.stick.oy) / r;
      const length = Math.hypot(x, y);
      if (length > 0.15) {
        const strength = Math.min(1, (length - 0.15) / 0.85);
        result.right = (x / length) * strength;
        result.fwd = (-y / length) * strength;
      }
    }
    return result;
  }
  // What the view draws, in CSS pixels.
  state(home = null) {
    return this.active
      ? {
          scheme: this.scheme,
          lastButton: this.lastButton,
          home: this.scheme === 'sticks' ? home : null,
          stick: this.stick && { ox: this.stick.ox, oy: this.stick.oy, x: this.stick.x, y: this.stick.y },
          look: this.look && { x: this.look.x, y: this.look.y },
          run: this.run && { x: this.run.x, y: this.run.y },
          pinch: !!this.pinch,
          taught: this.taught.look && (this.scheme === 'sticks' ? this.taught.move : this.taught.tap && this.taught.pinch),
          untaught: this.scheme === 'sticks' ? (!this.taught.look ? 'drag to look' : null) : !this.taught.tap ? 'tap to go' : !this.taught.look ? 'drag to look' : !this.taught.pinch ? 'pinch to zoom' : null,
        }
      : null;
  }
}
