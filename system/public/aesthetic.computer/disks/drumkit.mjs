// drumkit — eight pads. touch, multitouch, or keys q w e r / a s d f.

const BPM = 120;
const KEYS = ["q", "w", "e", "r", "a", "s", "d", "f"];
const PADS = [
  { name: "crash", color: [255, 200, 60] },
  { name: "open", color: [255, 140, 60] },
  { name: "hat", color: [255, 235, 120] },
  { name: "clap", color: [255, 90, 140] },
  { name: "tom", color: [90, 200, 255] },
  { name: "floor", color: [90, 130, 255] },
  { name: "snare", color: [190, 120, 255] },
  { name: "kick", color: [80, 255, 170] },
];

let flash = new Array(8).fill(0);
let ripples = [];
let queue = []; // delayed hits: { at, fn }
let resyncAt = 0;
let layout = { cols: 4, rows: 2, x: 0, y: 0, w: 0, h: 0, gap: 4 };

function computeLayout(screen) {
  const portrait = screen.height > screen.width * 1.1;
  const cols = portrait ? 2 : 4;
  const rows = portrait ? 4 : 2;
  const m = Math.max(4, Math.round(Math.min(screen.width, screen.height) * 0.04));
  const gap = Math.max(3, Math.round(m * 0.6));
  layout = {
    cols, rows, gap,
    x: m, y: m,
    w: Math.floor((screen.width - m * 2 - gap * (cols - 1)) / cols),
    h: Math.floor((screen.height - m * 2 - gap * (rows - 1)) / rows),
  };
}

function padRect(i) {
  const c = i % layout.cols;
  const r = Math.floor(i / layout.cols);
  return {
    x: layout.x + c * (layout.w + layout.gap),
    y: layout.y + r * (layout.h + layout.gap),
    w: layout.w,
    h: layout.h,
  };
}

function padAt(px, py) {
  for (let i = 0; i < PADS.length; i++) {
    const r = padRect(i);
    if (px >= r.x && px < r.x + r.w && py >= r.y && py < r.y + r.h) return i;
  }
  return -1;
}

function later(ms, fn) {
  queue.push({ at: Date.now() + ms, fn });
}

function play(i, sound, vel = 1) {
  const v = 0.9 * vel;
  switch (i) {
    case 7: // kick
      sound.synth({ type: "sine", tone: 150, slide: 42, duration: 0.4, attack: 0.001, decay: 0.35, volume: 0.9 * vel });
      sound.synth({ type: "triangle", tone: 90, slide: 45, duration: 0.18, attack: 0.001, decay: 0.15, volume: 0.35 * vel });
      sound.synth({ type: "noise-white", tone: 3000, duration: 0.012, attack: 0.001, decay: 0.01, volume: 0.25 * vel });
      break;
    case 6: // snare
      sound.synth({ type: "triangle", tone: 220, slide: 150, duration: 0.14, attack: 0.001, decay: 0.12, volume: 0.45 * vel });
      sound.synth({ type: "noise-white", tone: 2200, duration: 0.22, attack: 0.001, decay: 0.2, volume: 0.6 * vel, lowpass: { cutoff: 7000 } });
      break;
    case 5: // floor tom
      sound.synth({ type: "sine", tone: 130, slide: 70, duration: 0.5, attack: 0.001, decay: 0.45, volume: 0.8 * vel });
      sound.synth({ type: "noise-white", tone: 900, duration: 0.03, attack: 0.001, decay: 0.025, volume: 0.2 * vel });
      break;
    case 4: // high tom
      sound.synth({ type: "sine", tone: 220, slide: 120, duration: 0.4, attack: 0.001, decay: 0.35, volume: 0.75 * vel });
      sound.synth({ type: "noise-white", tone: 1400, duration: 0.03, attack: 0.001, decay: 0.025, volume: 0.2 * vel });
      break;
    case 3: // clap: three quick bursts and a tail
      sound.synth({ type: "noise-white", tone: 1500, duration: 0.025, attack: 0.001, decay: 0.02, volume: 0.6 * vel });
      later(14, () => sound.synth({ type: "noise-white", tone: 1500, duration: 0.025, attack: 0.001, decay: 0.02, volume: 0.6 * vel }));
      later(30, () => sound.synth({ type: "noise-white", tone: 1500, duration: 0.025, attack: 0.001, decay: 0.02, volume: 0.6 * vel }));
      later(46, () => sound.synth({ type: "noise-white", tone: 1300, duration: 0.2, attack: 0.001, decay: 0.18, volume: 0.55 * vel }));
      break;
    case 2: // closed hat
      sound.synth({ type: "noise-white", tone: 9000, duration: 0.05, attack: 0.001, decay: 0.045, volume: 0.45 * vel });
      sound.synth({ type: "square", tone: 6200, duration: 0.03, attack: 0.001, decay: 0.025, volume: 0.05 * vel });
      break;
    case 1: // open hat
      sound.synth({ type: "noise-white", tone: 8500, duration: 0.4, attack: 0.001, decay: 0.38, volume: 0.4 * vel });
      sound.synth({ type: "square", tone: 5400, duration: 0.2, attack: 0.001, decay: 0.18, volume: 0.04 * vel });
      break;
    case 0: // crash
      sound.synth({ type: "noise-white", tone: 6000, duration: 1.6, attack: 0.002, decay: 1.5, volume: 0.5 * vel, lowpass: { cutoff: 9000, sweep: 3500, sweepDuration: 1.5 } });
      sound.synth({ type: "noise-white", tone: 3200, duration: 0.8, attack: 0.002, decay: 0.7, volume: 0.25 * vel });
      break;
  }
  // choke the open hat with the closed hat
  if (i === 2) flash[1] = Math.min(flash[1], 0.2);
  flash[i] = 1;
  ripples.push({ i, t: 0 });
  if (ripples.length > 40) ripples.shift();
}

function boot({ clock, screen }) {
  clock.resync();
  resyncAt = clock.time().getTime() + 30000;
  computeLayout(screen);
}

function reframed({ screen }) {
  computeLayout(screen);
}

function sim({ clock }) {
  const now = clock.time().getTime();
  if (now >= resyncAt) {
    clock.resync();
    resyncAt = now + 30000;
  }
  for (let i = 0; i < flash.length; i++) flash[i] = Math.max(0, flash[i] - 0.05);
  for (const r of ripples) r.t += 1 / 40;
  ripples = ripples.filter((r) => r.t < 1);
}

function paint({ wipe, ink, box, circle, write, screen, clock, sound }) {
  // delayed hits (clap)
  const nowMs = Date.now();
  if (queue.length) {
    const due = queue.filter((q) => q.at <= nowMs);
    queue = queue.filter((q) => q.at > nowMs);
    due.forEach((q) => q.fn());
  }
  if (layout.w === 0 || layout.w !== computeW(screen)) computeLayout(screen);

  const beat = (clock.time().getTime() * BPM) / 60000;
  const phase = beat - Math.floor(beat);
  const pulse = Math.pow(1 - phase, 3);
  const bar = Math.floor(beat) % 4;

  wipe(10 + 8 * pulse, 10, 16);

  for (let i = 0; i < PADS.length; i++) {
    const p = PADS[i];
    const r = padRect(i);
    const f = flash[i];
    const [cr, cg, cb] = p.color;
    // body
    const base = 0.14 + 0.06 * pulse;
    ink(cr * (base + f * 0.86), cg * (base + f * 0.86), cb * (base + f * 0.86));
    box(r.x, r.y, r.w, r.h);
    // border
    ink(cr, cg, cb, 90 + 165 * f);
    box(r.x, r.y, r.w, r.h, "outline");
    // ripples
    for (const rp of ripples) {
      if (rp.i !== i) continue;
      const rad = rp.t * Math.min(r.w, r.h) * 0.7;
      ink(255, 255, 255, 200 * (1 - rp.t));
      circle(r.x + r.w / 2, r.y + r.h / 2, rad, false);
    }
    // label
    const size = Math.max(1, Math.min(3, Math.floor(r.w / 70)));
    ink(255, 255, 255, 110 + 145 * f);
    write(p.name, { x: r.x + r.w / 2, y: r.y + r.h / 2, size, center: "xy" });
    ink(cr, cg, cb, 120);
    write(KEYS[i], { x: r.x + 6, y: r.y + 6 });
  }

  // beat ticks along the bottom edge
  const tw = Math.max(6, Math.floor(screen.width * 0.03));
  for (let b = 0; b < 4; b++) {
    ink(255, 255, 255, b === bar ? 60 + 160 * pulse : 25);
    box(screen.width / 2 + (b - 2) * (tw + 4) + 2, screen.height - 3, tw, 2);
  }
}

function computeW(screen) {
  const portrait = screen.height > screen.width * 1.1;
  const cols = portrait ? 2 : 4;
  const m = Math.max(4, Math.round(Math.min(screen.width, screen.height) * 0.04));
  const gap = Math.max(3, Math.round(m * 0.6));
  return Math.floor((screen.width - m * 2 - gap * (cols - 1)) / cols);
}

function act({ event: e, sound }) {
  if (e.is("touch")) {
    const i = padAt(e.x, e.y);
    if (i >= 0) play(i, sound);
  }
  for (let k = 0; k < KEYS.length; k++) {
    if (e.is("keyboard:down:" + KEYS[k]) && !e.repeat) play(k, sound);
  }
}

export { boot, paint, act, sim, reframed };
