// orbitbloom — beads orbit a centre; every beat one rings out a ripple and a note.
const BPM = 120;
const SCALE = ["c4", "d4", "e4", "g4", "a4", "c5", "d5", "e5"];
const BEADS = 8;
const COLORS = [
  [255, 120, 150], [255, 170, 90], [255, 225, 100], [140, 230, 140],
  [90, 220, 220], [110, 160, 255], [180, 130, 255], [240, 130, 220],
];

let ripples = [];
let lastStep;
let resyncAt = 0;

function boot({ clock }) {
  clock.resync();
  lastStep = undefined;
  ripples = [];
  resyncAt = clock.time().getTime() + 30000;
}

function beadPos(i, beat, cx, cy, R) {
  const ring = i % 2 ? 0.62 : 1;
  const a = (beat / 8) * Math.PI * 2 * (i % 2 ? -1 : 1) + (i / BEADS) * Math.PI * 2;
  return { x: cx + Math.cos(a) * R * ring, y: cy + Math.sin(a) * R * ring, ring };
}

function sim({ clock, sound, screen }) {
  const now = clock.time().getTime();
  if (now >= resyncAt) {
    clock.resync();
    resyncAt = now + 30000;
  }
  const step = Math.floor((now * BPM) / 60000);
  if (lastStep === undefined) lastStep = step; // join on the next beat
  if (step <= lastStep) return;
  lastStep = step;

  const i = step % BEADS;
  const R = Math.min(screen.width, screen.height) * 0.38;
  const cx = screen.width / 2;
  const cy = screen.height / 2;
  const p = beadPos(i, step, cx, cy, R);
  ripples.push({ x: p.x, y: p.y, born: now, c: COLORS[i] });
  if (ripples.length > 12) ripples.shift();
  const note = SCALE[(step * 3 + (step >> 3)) % SCALE.length];
  sound?.synth?.({
    type: i % 2 ? "triangle" : "sine",
    tone: note,
    duration: 0.9,
    attack: 0.005,
    decay: 0.8,
    volume: 0.22,
    pan: (p.x / screen.width) * 2 - 1,
  });
}

function paint({ wipe, ink, circle, line, screen, clock }) {
  const w = screen.width, h = screen.height;
  const now = clock.time().getTime();
  const beat = (now * BPM) / 60000;
  const frac = beat - Math.floor(beat);
  const cx = w / 2, cy = h / 2;
  const R = Math.min(w, h) * 0.38;

  wipe(10, 8, 24);

  // guide rings
  ink(40, 36, 70).circle(cx, cy, R);
  ink(32, 30, 58).circle(cx, cy, R * 0.62);

  // ripples (bounded, expire after 3 s)
  ripples = ripples.filter((r) => now - r.born < 3000);
  for (const r of ripples) {
    const t = (now - r.born) / 3000;
    const a = Math.round(200 * (1 - t) * (1 - t));
    ink(r.c[0], r.c[1], r.c[2], a).circle(r.x, r.y, 4 + t * R * 1.1);
    ink(r.c[0], r.c[1], r.c[2], a >> 1).circle(r.x, r.y, 2 + t * R * 0.6);
  }

  // beads and links
  const pts = [];
  for (let i = 0; i < BEADS; i++) pts.push(beadPos(i, beat, cx, cy, R));
  for (let i = 0; i < BEADS; i++) {
    const a = pts[i], b = pts[(i + 1) % BEADS];
    const c = COLORS[i];
    ink(c[0], c[1], c[2], 60).line(a.x, a.y, b.x, b.y);
  }
  const active = Math.floor(beat) % BEADS;
  for (let i = 0; i < BEADS; i++) {
    const p = pts[i], c = COLORS[i];
    const hit = i === active ? 1 - frac : 0;
    const r = Math.max(2, R * 0.045) * (1 + hit * 0.9);
    ink(c[0], c[1], c[2], 90).circle(p.x, p.y, r * 1.8, true);
    ink(c[0], c[1], c[2]).circle(p.x, p.y, r, true);
  }

  // centre pulse
  const pr = Math.max(3, R * 0.07) * (1 + (1 - frac) * 0.5);
  ink(255, 245, 230).circle(cx, cy, pr, true);
}

export { boot, sim, paint };
