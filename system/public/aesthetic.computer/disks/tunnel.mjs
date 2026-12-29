// Tunnel, 26.12.28
// One button, and a guess. A marble rolls down a track at its own speed and
// into a tunnel. A hatch is cut in the tunnel's roof, under a lamp: press as
// the marble passes under it, out of sight, to pop it out. One press.

import { after, again, crossed, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=3771d85a933b";
import { frame, stage } from "../lib/onebut-art.mjs?v=45db1fe3c5e0";
import { arrived, dusk, failed, open, orb, prism, ready, shape, shot } from "../lib/taprax.mjs?v=37fa790bfcc7";

const { abs, floor, max, min, random, sin, PI } = Math;
const from = -9, mouth = -3, hatch = 2, out = 5; // Along the track, in metres: where the marble starts, the tunnel's ends and the hatch between.
const speeds = [2, 2.6, 3.2]; // Metres a beat.
let r, speed, wait, tried, made;

function start($) {
  r = round($, 11, { set: "taprax", call: "tunnel" });
  open();
  speed = speeds[floor(random() * speeds.length)];
  wait = floor(random() * 2); // Beats before it sets off.
  tried = null; // The beat of the one press.
  console.log(`🥁 marble under the hatch on: ${under().toFixed(2)}`); // The layout, for anything that plays along.
}

const where = (b) => from + max(0, b - wait) * speed; // The marble at beat `b`.
const under = () => wait + (hatch - from) / speed; // The beat it is under the hatch.
const slack = () => max(0.3, 0.45 - r.level * 0.03); // Beats off that still catch it.

function build() {
  made = {
    track: shape(({ box }) => {
      box(0, -0.06, 0, 40, 0.12, 1.5, 0x39335a, 0x2f2a4a, 0x4a3f6b);
      for (const z of [-0.36, 0.36]) box(0, 0.04, z, 40, 0.08, 0.08, 0xb5b2bc);
      for (let x = -19; x <= 19; x++) box(x, 0.012, 0, 0.14, 0.024, 1.1, 0x6f6d78); // A tie every metre: the marble ticks over each.
    }),
    tunnel: shape(({ box }) => {
      const length = out - mouth, mid = (out + mouth) / 2;
      for (const z of [-0.62, 0.62]) box(mid, 0.55, z, length, 1.1, 0.16, 0x3e63dd, 0x2f4ba8, 0x5472e4);
      for (let x = mouth + 1; x < out; x++) box(x, 0.55, 0.705, 0.1, 1.1, 0.02, 0x8da4ef); // A stripe a metre down its near wall, where the ties go on inside.
      // The roof, with the hatch's hole in it.
      box((mouth + hatch - 0.5) / 2, 1.14, 0, hatch - 0.5 - mouth, 0.12, 1.4, 0x5472e4, 0x2f4ba8, 0x8da4ef);
      box((out + hatch + 0.5) / 2, 1.14, 0, out - hatch - 0.5, 0.12, 1.4, 0x5472e4, 0x2f4ba8, 0x8da4ef);
      for (const z of [-0.6, 0.6]) box(hatch, 1.14, z, 1, 0.12, 0.2, 0x5472e4, 0x2f4ba8, 0x8da4ef);
      // The lamp's post over it.
      box(hatch, 1.9, -0.78, 0.07, 1.6, 0.07, 0x8e8c99);
      box(hatch, 2.7, -0.4, 0.07, 0.07, 0.8, 0x8e8c99);
    }),
    lid: shape(({ box }) => box(0, 0.05, 0.5, 1, 0.1, 1, 0xffc53d, 0xd99a00, 0xffe7b3)), // Hinged along its near edge.
    lamp: [0xffe7b3, 0xffffff].map((color) => shape((b) => prism(b, [0, 0, 0], 0.2, 0.26, 8, color, { taper: 0.4 }))),
    marble: shape((b) => orb(b, [0, 0, 0], 0.4, 0xe5484d, { other: 0xfff7c2, shade: 0.1 })),
    ground: shape(({ box }) => { for (let x = -7; x <= 7; x++) for (let z = -5; z <= 5; z++) box(x * 2.6, -0.2, z * 2.6, 2.5, 0.1, 2.5, (x + z) % 2 ? 0x241f3d : 0x2b2548); }),
    sky: shape((b) => dusk(b, 0x6e2a4d, 0x0b0a1e)),
  };
}

function boot($) {
  start($);
}

function paint($) {
  $.wipe(12, 10, 24);
  if (ready() && !made) build();
  const b = r.beat, won = r.result === "win", lost = r.result === "lose", t = after(r);
  const x = won ? hatch : where(b), inside = x > mouth + 0.3 && x < out - 0.3;
  const open_ = tried !== null ? min(1, (b - tried) * 5) : 0; // The lid, flung up on the press.
  // The camera runs along beside the marble, then stops to take in the whole tunnel as it goes in; a win brings it close.
  const want = won
    ? { eye: [hatch + 2.2, 3, 5], at: [hatch, 2, 0], mm: 50, stop: 1.4, blur: 4, rate: 3 }
    : x < mouth - 0.5 && !r.result
      ? { eye: [x + 1.6, 1.9, 5.2], at: [x + 0.9, 0.5, 0], mm: 40, stop: 1.6, blur: 5, rate: 6 }
      : { eye: [1 + sin((b * PI) / 4) * 0.5, 3.6, 12.5], at: [1, 1, 0], mm: 35, stop: 2, blur: 6, roll: lost ? 0.07 : 0, rate: 4 };
  const st = made && shot($, want, (p) => {
    p.draw(made.sky);
    p.draw(made.ground);
    p.draw(made.track);
    p.draw(made.tunnel);
    p.draw(made.lid, hatch, 1.08, -0.5, 0, -open_ * 1.9); // Tipped back on its hinge.
    p.draw(made.lamp[!r.result && floor(b * 2) % 2 ? 1 : 0], hatch, 2.55, 0);
    const hop = won ? 1.25 + abs(sin(min(t, 1) * PI)) * 1.3 : 0; // Out through the hatch.
    p.draw(made.marble, x, 0.46 + hop, 0, 0, 0, 1, -x * 2.5);
  }, { sky: [0.05, 0.035, 0.09] });
  frame(st || stage($), r, failed() ? "no 3d here" : b < 0 ? "pop it out" : tried !== null ? "" : inside ? "now?" : b < wait ? "ready..." : "watch its speed");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || tried !== null) return;
  tried = since(r);
  sound.synth({ type: "square", tone: "c5", duration: 0.06, attack: 0.002, decay: 0.6, volume: 0.16 });
  if (abs(tried - under()) <= slack()) {
    sound.synth({ type: "harp", tone: "g6", duration: 0.4, volume: 0.45 });
    return end(r, true, sound);
  }
  sound.synth({ type: "sine", tone: "d4", slide: "a3", duration: 0.2, volume: 0.3 }); // The hatch is open on nothing.
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r) || arrived()) return start($);
  if (r.result) return;
  const b = r.beat, x = where(b), before = where(r.was);
  // A tick over every tie while it is in sight: its speed, to be carried on by ear.
  if (b > wait && x < mouth && floor(x) > floor(before)) sound.synth({ type: "square", tone: speed > 3 ? "a5" : speed > 2.3 ? "f5" : "d5", duration: 0.04, attack: 0.002, decay: 0.5, volume: 0.13 });
  if (crossed(r, wait + (mouth - from) / speed)) sound.synth({ type: "noise-white", tone: 500, duration: 0.25, attack: 0.02, decay: 0.6, volume: 0.1 }); // Into the tunnel.
  // Out of the far end, missed or never tried.
  if (x > out + (tried === null ? 0.5 : 1.5) || b >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Tunnel", desc: "One button. Pop the marble out of the tunnel as it passes under the hatch, unseen.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
