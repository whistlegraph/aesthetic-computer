// Focus, 26.12.28
// One button, and a lens. A gold star rides a cart up and down a long table,
// and the lens can only be sharp at one distance. Hold, and the focus goes
// away down the table; let go, and it comes back. Keep the star sharp: every
// beat it is sharp lights a lamp over it, and eight lamps win.

import { after, again, crossed, end, leave as quiet, press, round, tick, up } from "../lib/onebut.mjs?v=186a1c448a58";
import { frame, stage } from "../lib/onebut-art.mjs?v=0c3806a49cd8";
import { arrived, dusk, failed, gem, open, prism, ready, shape, shot, star } from "../lib/taprax.mjs?v=206989f3d835";

const { abs, cos, floor, hypot, max, min, random, sin, PI } = Math;
// The focus is counted in closeness (1 / metres), as a lens's ring turns.
const near = 0.56, far = 0.08; // The ends of the ring.
const pull = 0.12; // What a beat takes off the focus held, and gives back let go.
const middle = 0.3, ride = 0.12; // The star's closeness, and how far it rides each way from it.
const fine = 0.05; // How far off still counts as sharp.
const lamps = 8, need = 4; // The lamps over the star, and the beats of sharpness that light them all.
const rows = [0.5, 0.4, 0.3, 0.2, 0.12]; // The closeness of each toy by the track: something to judge the focus against.
// The camera stands over the near end and looks down the table. A thing is
// put where it is exactly as deep in the picture as its closeness says; a
// far thing is a bigger thing, to be read.
const eye = [0, 1.7, -0.7], aim = [0, 0.2, 3.6];
const fwd = aim.map((v, i) => v - eye[i]).map((v, i, all) => v / hypot(...all));
const deep = (depth, y) => (depth - fwd[1] * (y - eye[1])) / fwd[2]; // Metres along the table to be `depth` deep.
const size = (q) => (1 / q / 2) ** 0.6;
const spots = rows.map((q, i) => ({ x: (i % 2 ? -1 : 1) * (0.8 + i * 0.12) * size(q), z: deep(1 / q, 0.3 * size(q)), k: size(q) }));
const steps = ["e5", "g5", "b5", "d6", "e6", "g6", "b6", "e7"];
let r, close, pulling, sharp, span, phase, hum, made;

function start($) {
  r = round($, 12, { set: "taprax", call: "focus" });
  open();
  close = 0.5;
  sharp = 0; // Beats the star has been sharp.
  span = 8.5 + random() * 2; // Beats the star takes to ride out and back.
  phase = random() * 2 * PI;
  hush();
  console.log(`🥁 star rides: ${span.toFixed(2)} ${phase.toFixed(2)}`); // The layout, for anything that plays along.
}

function hush() {
  pulling = false;
  hum?.kill(0.08);
  hum = null;
}

const where = (b) => middle + ride * sin((max(0, b) * 2 * PI) / span + phase); // The star's closeness at beat `b`.
const off = () => close - where(r.beat); // How far the focus is from the star: over 0 short of it, under 0 past it.

function build() {
  const toys = [
    shape((b) => { b.box(0, 0.16, 0, 0.3, 0.32, 0.3, 0xe5484d); b.box(0, 0.41, 0, 0.19, 0.18, 0.19, 0xffb224); }),
    shape((b) => prism(b, [0, 0.21, 0], 0.22, 0.42, 4, 0x3e63dd, { taper: 0.04, turn: PI / 4, top: 0x8da4ef })),
    shape((b) => prism(b, [0, 0.2, 0], 0.17, 0.4, 10, 0x30a46c, { top: 0x8eceaa })),
    shape((b) => gem(b, [0, 0.26, 0], 0.19, 0.46, 0x8e4ec6)),
    shape((b) => { prism(b, [0, 0.1, 0], 0.2, 0.2, 8, 0x12a594, { top: 0x53b9ab }); b.box(0, 0.29, 0, 0.15, 0.18, 0.15, 0xf76b15); }),
  ];
  const table = shape(({ box }) => {
    for (let z = -1; z <= 15; z++) for (let x = -5; x <= 5; x++) box(x, -0.05, z, 0.97, 0.1, 0.97, (x + z) % 2 ? 0x4a3f6b : 0x3b3258);
    for (const x of [-0.09, 0.09]) box(x, 0.012, 6.5, 0.025, 0.024, 13, 0xb5b2bc); // The cart's track.
  });
  const lights = shape((b) => dusk(b));
  made = {
    toys, table, lights,
    star: shape((b) => star(b, [0, 0, 0], 0.21, 0.05, 0xffc53d)),
    cart: shape(({ box }) => { box(0, 0.05, 0, 0.3, 0.06, 0.2, 0x8e8c99, 0x6f6d78, 0xb5b2bc); box(0, 0.15, 0, 0.03, 0.16, 0.03, 0xffe7b3); }),
    lamp: [0x3b3258, 0xfff7c2].map((color) => shape(({ box }) => box(0, 0, 0, 0.05, 0.05, 0.05, color))),
    line: shape(({ box }) => box(0, 0.006, 0, 11, 0.004, 0.03, 0xfff7c2)),
  };
}

function boot($) {
  start($);
}

function paint($) {
  $.wipe(14, 12, 30);
  if (ready() && !made) build();
  const b = r.beat, won = r.result === "win", lost = r.result === "lose", t = after(r);
  const q = where(won ? r.at : b), k = size(q), high = 0.44 * k, z = deep(1 / q, high), on = abs(close - q) <= fine;
  // It sways a little, so near and far slide by each other; a win brings it in on the star.
  const sway = sin((b * PI) / 4) * 0.14;
  const want = won
    ? { eye: [0.5 * k, high + 0.75 * k, z - 3 * k], at: [0, high + 0.5 * k, z], mm: 60, stop: 1.4, blur: 4, focus: 3 * k, rate: 2.5 }
    : { eye: [eye[0] + sway, eye[1], eye[2]], at: aim, mm: 50, stop: 1.4, blur: 4, focus: 1 / close, roll: lost ? 0.07 : 0, rate: 4 };
  const st = made && shot($, want, (p) => {
    p.draw(made.table);
    p.draw(made.lights);
    spots.forEach(({ x, z, k }, i) => p.draw(made.toys[i], x, 0, z, i * 0.7 + sin((b * PI) / 2 + i) * 0.15, 0, k));
    p.draw(made.cart, 0, 0, z, 0, 0, k);
    p.draw(made.star, 0, high + (won ? abs(sin(t * PI)) * 0.14 * k : 0), z, sin((b * PI) / 2) * 0.5 + (won ? t * 4 : 0), 0, k);
    // The lamps, in an arch over it: as sharp or as soft as the star is.
    for (let i = 0; i < lamps; i++) {
      const a = PI * (0.12 + (0.76 * i) / (lamps - 1)), lit = won || sharp >= ((i + 1) * need) / lamps;
      p.draw(made.lamp[lit ? 1 : 0], -cos(a) * 0.4 * k, high + sin(a) * 0.4 * k, z, 0, 0, k * (lit ? 1.3 : 1));
    }
    if (!r.result) p.draw(made.line, 0, 0, deep(1 / close, 0)); // Where the focus lies, drawn across the table.
  }, { sky: [0.055, 0.045, 0.12] });
  frame(st || stage($), r, failed() ? "no 3d here" : b < 0 ? "keep the star sharp" : on ? "" : off() > 0 ? "hold..." : "let go...");
}

function act($) {
  const { event: e, sound } = $;
  if (press(r, e) && !pulling) {
    pulling = true;
    hum = sound.synth({ type: "sine", tone: 196, duration: "🔁", attack: 0.03, volume: 0.1 });
  } else if (up(e) && pulling) hush();
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r) || arrived()) return start($);
  if (r.result) return;
  const b = r.beat, dt = b < 0 ? 0 : min(0.2, max(0, b - r.was));
  close = max(far, min(near, close + (pulling ? -pull : pull) * dt));
  hum?.update({ tone: 196 * 2 ** ((near - close) * 3), duration: 0.05 });
  const lit = floor((sharp * lamps) / need);
  if (abs(off()) <= fine) sharp += dt;
  if (floor((sharp * lamps) / need) > lit) sound.synth({ type: "harp", tone: steps[min(lamps - 1, lit)], duration: 0.25, volume: 0.3 }); // A lamp, and a step up the scale.
  if (crossed(r, floor(b)) && b >= 0) console.log(`🥁 focus ${close.toFixed(3)} star ${where(b).toFixed(3)} sharp ${sharp.toFixed(2)}`); // A reading a beat.
  if (sharp >= need || b >= r.beats) {
    hush();
    end(r, sharp >= need, sound);
  }
}

function leave() {
  hush();
  quiet();
}

function meta() {
  return { title: "Focus", desc: "One button. Hold and let go to keep the lens's focus on a gold star that rides near and far.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
