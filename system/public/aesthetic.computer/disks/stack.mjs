// Stack, 26.12.28
// One button, and a tower. A slab slides across over the tower: press to
// drop it. It has to land on the one below, and the next has to land on
// it, wherever it came down. Each slab slides the other way across, and the
// camera comes round to face it. Three slabs make the tower; one may miss.

import { after, again, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=65bb9b086e09";
import { frame, stage } from "../lib/onebut-art.mjs?v=3d5486f1d20f";
import { arrived, dusk, failed, open, ready, shape, shot, tiles } from "../lib/taprax.mjs?v=e8bc67b2506e";

const { abs, ceil, cos, max, min, sin, PI } = Math;
const wide = 1.5, tall = 0.36; // A slab.
const swing = 1.6; // How far to each side it slides.
const fall = 0.5; // Beats from let go to landing.
const need = 3, colors = [0xf76b15, 0xffc53d, 0x46a758, 0x3e63dd];
let r, tower, slab, misses, bump, made;

function start($) {
  r = round($, 12, { set: "taprax", call: "stack" });
  open();
  tower = [{ x: 0, z: 0 }]; // The base, and each slab that has landed.
  misses = 0;
  bump = -9;
  fresh(0);
}

// A new slab, sliding from beat `born`: across x, then across z, turn about.
function fresh(born) {
  slab = { born, across: (tower.length - 1) % 2 ? "z" : "x", let: null, off: 0 };
}

// How far off the tower's top the sliding slab is at beat `b`. It crosses
// the middle one beat after it comes, and every two beats after.
const slide = (b) => -swing * cos(((b - slab.born) * PI) / 2);
const fits = (off) => abs(off) <= wide * 0.45;

function build() {
  made = {
    slabs: colors.map((color) => shape(({ box }) => box(0, tall / 2, 0, wide, tall, wide, color))),
    base: shape(({ box }) => {
      box(0, -0.3, 0, wide, 0.6, wide, 0x8e8c99, 0x6f6d78, 0xb5b2bc);
      box(0, -0.75, 0, wide * 1.6, 0.3, wide * 1.6, 0x4a3f6b);
    }),
    ground: shape((b) => tiles(b, 7, 1.5, 0x2f2a4a, 0x39335a, -0.9)),
    shade: shape(({ box }) => box(0, 0.006, 0, wide, 0.004, wide, 0x1c1930)),
    sky: shape((b) => dusk(b, 0x1d3a6e, 0x070a1c)),
  };
}

function boot($) {
  start($);
}

function paint($) {
  $.wipe(8, 10, 26);
  if (ready() && !made) build();
  const b = r.beat, won = r.result === "win", lost = r.result === "lose", t = after(r);
  const top = tower.at(-1), level = tower.length - 1, y = level * tall;
  // The slab in hand: sliding, or on its way down from where it was let go.
  const dropped = slab.let !== null, k = dropped ? min(1, (b - slab.let) / fall) : 0;
  const off = dropped ? slab.off : slide(b), good = fits(off);
  const sx = top.x + (slab.across === "x" ? off : 0), sz = top.z + (slab.across === "z" ? off : 0);
  const sy = y + 1.1 - (dropped ? k * k * (good ? 1.1 : 3.4) : 0);
  // The camera stands square to the slide, a little higher for each slab, and nods as one lands.
  const turn = (slab.across === "z" ? PI / 2 : 0) + sin((b * PI) / 4) * 0.1 + (won ? t * 0.5 : 0), far = won ? 7.5 : 6.2;
  const nod = max(0, 1 - (b - bump) * 2) * 0.12;
  const want = {
    eye: [top.x + sin(turn) * far, y + 2.3 - nod, top.z - cos(turn) * far], at: [top.x, y + 0.5 - nod, top.z],
    mm: won ? 28 : 35, stop: 2, blur: 5, focus: far, roll: lost ? 0.08 : 0, rate: 3.5,
  };
  const st = made && shot($, want, (p) => {
    p.draw(made.sky);
    p.draw(made.ground);
    p.draw(made.base);
    tower.slice(1).forEach((s, i) => p.draw(made.slabs[i % colors.length], s.x, i * tall, s.z));
    if (r.result) return;
    if (!dropped) p.draw(made.shade, sx, y, sz); // Its shadow on the top of the tower, or on nothing.
    p.draw(made.slabs[level % colors.length], sx, sy, sz, 0, 0, 1, dropped && !good ? k * 2.4 : 0);
  }, { sky: [0.03, 0.04, 0.1] });
  frame(st || stage($), r, failed() ? "no 3d here" : b < 0 ? "build the tower" : dropped ? (good ? "" : "missed!") : level ? "again!" : "tap to drop");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || slab.let !== null) return;
  const b = since(r);
  if (b < slab.born) return; // It has not come yet.
  slab.let = b;
  slab.off = slide(b);
  sound.synth({ type: "sine", tone: "g5", slide: "c5", duration: 0.2, volume: 0.24 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r) || arrived()) return start($);
  if (r.result) return;
  const b = r.beat;
  // A tick as it comes and a higher one as it crosses the middle.
  cue(r, sound, slab.born, { type: "sine", tone: "e5", duration: 0.07, volume: 0.2 });
  if (slab.let === null) for (let n = 0; n < 5; n++) cue(r, sound, slab.born + 1 + n * 2, { type: "sine", tone: "a5", duration: 0.07, volume: 0.22 });
  if (slab.let !== null && b >= slab.let + fall) {
    const top = tower.at(-1);
    if (fits(slab.off)) {
      tower.push({ x: top.x + (slab.across === "x" ? slab.off : 0), z: top.z + (slab.across === "z" ? slab.off : 0) });
      bump = b;
      sound.synth({ type: "harp", tone: ["c5", "e5", "g5"][min(2, tower.length - 2)], duration: 0.3, volume: 0.45 });
      sound.synth({ type: "noise-white", tone: 300, duration: 0.08, volume: 0.14 });
      if (tower.length > need) return end(r, true, sound);
    } else {
      sound.synth({ type: "sine", tone: "d4", slide: "a3", duration: 0.16, volume: 0.3 });
      if (++misses > 1) return end(r, false, sound);
    }
    fresh(ceil(b + 0.05));
  }
  if (b >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Stack", desc: "One button. Drop each sliding slab onto the one below.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
