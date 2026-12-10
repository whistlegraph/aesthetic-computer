// 🖱️ The mouse, heard (2026-12-10, @jeffrey: "can the mouse look, click and drag, cursor, double click etc be sonified", "and hovering it too").
// Quiet UI sounds, under the world: a breath of air while the eye turns (louder and brighter the faster it turns, nothing when still,
// and a little softer the longer it goes on, so minutes of looking do not tire), a finer one while a drag goes, a tick on a press and a
// softer one on its release (lower for the right button, which closes the lens), two rising notes for a double click, and a tiny tick
// when the free cursor comes onto another HUD button or the aim comes onto another thing in the world. Off: window.raxMouseSounds = false.
// Everything goes through the Sfx's output, so its mute (audible) and the AC volume hold. The held sounds are a few long-lived nodes,
// made once; a mouse event only adds to a count, and a 40 ms tick turns the count into levels.
// 🛡️ A NaN or an Infinity at an AudioParam silences the Mac (coreaudiod): every value set here is made finite and held in a range first.

const fin = (v, or = 0) => (typeof v === 'number' && v - v === 0 ? v : or);
const clamp = (v, lo, hi) => Math.max(lo, Math.min(hi, fin(v, lo)));

export const MOUSE_SOUND = {
  look: { gain: 0.016, from: 240, to: 1250, q: 0.7, full: 4200 }, // counts a second at which the look is at its loudest
  drag: { gain: 0.011, from: 900, to: 2600, q: 1.4, full: 2400 }, // css pixels a second
  most: 400, // counts in one event, past which it is a jump (the lock taken or let go), not a move
  tick: 40, // ms between level updates
  tire: 25, // seconds of steady looking that bring the look to half
};

// How loud and how bright a held sound is at a speed (0 to 1, and Hz). Only finite numbers come out, whatever goes in.
export function heldLevel(speed, kind = 'look', tired = 0) {
  const k = MOUSE_SOUND[kind] || MOUSE_SOUND.look;
  const amount = Math.sqrt(clamp(fin(speed) / k.full, 0, 1));
  const ease = 1 - 0.5 * clamp(tired, 0, 1);
  return { gain: clamp(k.gain * amount * ease, 0, k.gain), freq: clamp(k.from + (k.to - k.from) * amount, k.from, k.to), amount };
}

export class MouseSound {
  constructor(sfx, { locked = () => !!document.pointerLockElement, enabled = () => globalThis.raxMouseSounds !== false } = {}) {
    this.sfx = sfx;
    this.locked = locked;
    this.enabled = enabled;
    this.counts = { look: 0, drag: 0 };
    this.dragPan = 0;
    this.tired = 0;
    this.timer = null;
    this.quietAt = 0;
    this.skipNext = false;
    this.hoverKey = null;
    this.aimKey = null;
    this.blipAt = 0;
    this.last = performance.now();
  }
  get on() { return !!this.sfx?.ready && this.enabled(); }
  // 🎚️ (the one way a parameter is set here: finite, in range, and only when it has moved)
  glide(param, value, lo, hi, k) {
    if (!param) return;
    const v = clamp(value, lo, hi), t = this.sfx.audio.currentTime;
    if (Math.abs(param.value - v) < (hi - lo) * 1e-4) return;
    param.cancelScheduledValues(t);
    param.setTargetAtTime(v, t, clamp(k, 0.005, 2));
  }
  build() {
    if (this.nodes || !this.sfx?.audio || !this.sfx.output) return this.nodes;
    const a = this.sfx.audio, seconds = 2, buffer = a.createBuffer(1, a.sampleRate * seconds, a.sampleRate), data = buffer.getChannelData(0);
    // (a softened noise, half white, half its own running sum: air rather than hiss)
    // (the running sum is tilted so its ends meet, and the loop has no step to click on; then all of it is brought to an RMS of a half)
    let brown = 0, sq = 0;
    const N = data.length, white = new Float32Array(N);
    for (let i = 0; i < N; i++) { white[i] = Math.random() * 2 - 1; brown = (brown + 0.02 * white[i]) / 1.02; data[i] = brown; }
    const drift = data[N - 1] - data[0];
    for (let i = 0; i < N; i++) { data[i] = 0.35 * white[i] + 2.2 * (data[i] - drift * i / (N - 1)); sq += data[i] * data[i]; }
    const scale = clamp(0.5 / Math.sqrt(sq / N), 0, 10);
    for (let i = 0; i < N; i++) data[i] *= scale;
    const src = a.createBufferSource();
    src.buffer = buffer; src.loop = true;
    const branch = (kind) => {
      const k = MOUSE_SOUND[kind], f = a.createBiquadFilter(), g = a.createGain();
      f.type = 'bandpass'; f.frequency.value = k.from; f.Q.value = k.q; g.gain.value = 0;
      return { f, g };
    };
    const look = branch('look'), drag = branch('drag');
    const pan = a.createStereoPanner ? a.createStereoPanner() : null;
    src.connect(look.f).connect(look.g).connect(this.sfx.output);
    src.connect(drag.f).connect(drag.g);
    if (pan) drag.g.connect(pan).connect(this.sfx.output); else drag.g.connect(this.sfx.output);
    src.start();
    return (this.nodes = { src, look, drag, pan });
  }
  attach(target = document) {
    const opts = { capture: true, passive: true };
    target.addEventListener('mousemove', e => this.move(e), opts);
    target.addEventListener('mousedown', e => this.press(e.button, true), opts);
    target.addEventListener('mouseup', e => this.press(e.button, false), opts);
    target.addEventListener('dblclick', () => this.double(), opts);
    target.addEventListener('pointerlockchange', () => { this.skipNext = true; }, opts);
    return this;
  }
  // A move adds to the count of what it is: the eye turning (the pointer locked), or a drag (a button down on the free cursor). A free cursor alone is heard only at the buttons it comes onto (frame).
  move(e) {
    const dx = fin(e.movementX), dy = fin(e.movementY);
    if (!dx && !dy) return;
    if (this.skipNext) { this.skipNext = false; if (Math.abs(dx) > 80 || Math.abs(dy) > 80) return; }
    const kind = this.locked() ? 'look' : (e.buttons & 3) ? 'drag' : null;
    if (!kind || !this.on) return;
    const d = Math.hypot(dx, dy);
    if (!(d <= MOUSE_SOUND.most)) return;
    this.counts[kind] += d;
    if (kind === 'drag') this.dragPan = clamp(this.dragPan * 0.8 + 0.2 * clamp(dx / 12, -1, 1), -0.35, 0.35);
    this.run();
  }
  run() {
    if (this.timer || !this.build()) return;
    this.last = performance.now();
    this.timer = setInterval(() => this.step(), MOUSE_SOUND.tick);
  }
  step() {
    const now = performance.now(), dt = clamp((now - this.last) / 1000, 0.005, 0.5);
    this.last = now;
    const on = this.on, n = this.nodes;
    const look = heldLevel(on ? this.counts.look / dt : 0, 'look', this.tired);
    const drag = heldLevel(on ? this.counts.drag / dt : 0, 'drag');
    const moving = look.amount > 0 || drag.amount > 0;
    this.counts.look = this.counts.drag = 0;
    // (steady looking tires the sound toward half over MOUSE_SOUND.tire seconds; a rest of a few seconds brings it back)
    this.tired = clamp(this.tired + (look.amount > 0.05 ? dt / MOUSE_SOUND.tire : -dt / 3), 0, 1);
    this.glide(n.look.g.gain, look.gain, 0, MOUSE_SOUND.look.gain, look.gain > n.look.g.gain.value ? 0.03 : 0.12);
    this.glide(n.look.f.frequency, look.freq, MOUSE_SOUND.look.from, MOUSE_SOUND.look.to, 0.08);
    this.glide(n.drag.g.gain, drag.gain, 0, MOUSE_SOUND.drag.gain, drag.gain > n.drag.g.gain.value ? 0.025 : 0.1);
    this.glide(n.drag.f.frequency, drag.freq, MOUSE_SOUND.drag.from, MOUSE_SOUND.drag.to, 0.06);
    if (n.pan) this.glide(n.pan.pan, this.dragPan, -0.35, 0.35, 0.1);
    if (moving) this.quietAt = now;
    else if (now - this.quietAt > 800 && this.tired === 0) { clearInterval(this.timer); this.timer = null; }
  }
  // A press is a short tick; its release a softer, lower one. The right button (the lens) sits lower, the middle (a ping) between.
  press(button, down) {
    if (!this.on) return;
    const s = this.sfx, base = button === 2 ? 620 : button === 1 ? 880 : 1180;
    if (down) {
      s.voice(base, 0.028, { type: 'sine', slide: 0.82, volume: 0.0045 });
      s.noise(0.012, { volume: 0.007, from: 5200, to: 2400 });
    } else {
      s.voice(base * 0.84, 0.024, { type: 'sine', slide: 0.9, volume: 0.003 });
      s.noise(0.009, { volume: 0.0045, from: 3600, to: 1800 });
    }
  }
  double() {
    if (!this.on) return;
    this.sfx.voice(988, 0.05, { type: 'sine', volume: 0.005 });
    this.sfx.voice(1480, 0.07, { type: 'sine', volume: 0.0045, at: 0.055 });
  }
  // Each frame: what HUD button the free cursor is on, and what in the world is aimed at (ids, or null). A tick when either becomes something new; nothing when it becomes nothing.
  frame(hover, aim) {
    const h = hover ?? null, t = aim ?? null;
    const newHover = h !== null && h !== this.hoverKey, newAim = t !== null && t !== this.aimKey;
    this.hoverKey = h; this.aimKey = t;
    if (!(newHover || newAim) || !this.on) return;
    const now = performance.now();
    if (now - this.blipAt < 70) return; // (a sweep across many is a few ticks, not a buzz)
    this.blipAt = now;
    if (newHover) this.sfx.voice(2200, 0.012, { type: 'sine', volume: 0.0035 });
    else this.sfx.voice(1320, 0.04, { type: 'sine', slide: 1.12, volume: 0.0035 });
  }
}
