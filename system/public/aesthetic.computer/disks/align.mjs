// Align, 26.12.28
// One button, and a place to stand. Blocks hang in the air, some near and
// some far, in no order: but from one side they make a heart. The camera
// goes round them in steps, a beat at each of four views, round and round.
// Press while it stands where the heart is. One press.

import { after, again, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=91e0b3a3a976";
import { frame, stage } from "../lib/onebut-art.mjs?v=8b628457a053";
import { arrived, blend, dusk, failed, open, ready, shape, shot, tiles } from "../lib/taprax.mjs?v=662b4d9acb7a";

const { abs, cos, floor, max, min, random, sin, PI } = Math;
const picture = [".XX.XX.", "XXXXXXX", "XXXXXXX", ".XXXXX.", "..XXX..", "...X..."];
const unit = 0.42; // A block of the picture, in metres, where the picture stands.
const centre = [0, 2.3, 0], far = 8; // The middle of the picture, and how far off the camera goes round it.
const views = 4, apart = 0.55; // The places the camera stands, and the radians from one to the next.
const notes = ["e4", "g4", "b4", "d5"]; // Each view has its note, to know it by the second time round.
let r, spot, heart, dwell, blocks, taken, pressed, made;

function start($) {
  r = round($, 10, { set: "taprax", call: "align" });
  open();
  spot = (random() - 0.5) * 1.2; // The way round the picture the heart is seen from.
  heart = 1 + floor(random() * (views - 1)); // Which view that is: never the first.
  dwell = max(0.6, 1 - r.level * 0.08); // Beats at each view.
  taken = null; // The view the camera stood at when the button went down.
  // Each block lies on the line from the heart's eye to its place in the picture, nearer or farther, and as much smaller or larger.
  const eye = stand(spot), right = [cos(spot), 0, sin(spot)];
  blocks = picture.flatMap((line, j) => [...line].map((cell, i) => {
    if (cell !== "X") return null;
    const x = (i - 3) * unit, y = (2.5 - j) * unit, k = 0.55 + random() * 1.0;
    const place = [centre[0] + right[0] * x, centre[1] + y, centre[2] + right[2] * x];
    return { at: place.map((v, n) => eye[n] + (v - eye[n]) * k), k, tint: (i + j) % 3, turn: random() * 6 };
  })).filter(Boolean);
  console.log(`🥁 heart on: ${((heart + 0.5) * dwell).toFixed(2)}`); // The layout, for anything that plays along.
}

const stand = (a) => [centre[0] + sin(a) * far, centre[1], centre[2] - cos(a) * far]; // The eye, that way round the picture.
const view = (b) => floor(max(0, b) / dwell) % views; // The view the camera stands at on beat `b`.
const turn = (i) => spot + (i - heart) * apart; // The way round the picture view `i` is.

function build() {
  made = {
    block: [0xe5484d, 0xff8fa3, 0xd6336c].map((color) => shape(({ box }) => box(0, 0, 0, unit, unit, unit * 0.5, color, blend(color, 0, 0.35), blend(color, 0xffffff, 0.3)))),
    ground: shape((b) => tiles(b, 9, 1.6, 0x2a2350, 0x332b60)),
    sky: shape((b) => dusk(b, 0x7a2a5e, 0x0c0a22)),
  };
}

function boot($) {
  start($);
}

function paint($) {
  $.wipe(14, 10, 30);
  if (ready() && !made) build();
  const b = r.beat, won = r.result === "win", lost = r.result === "lose", t = after(r);
  const at = taken ?? view(b), eye = stand(turn(at) + (won ? 0 : sin(b * PI) * 0.03));
  // The camera swings fast from one view to the next and rests there; where the heart is taken the lens stops down, and all of it is sharp.
  const want = won
    ? { eye: stand(spot), at: centre, mm: 40, stop: 16, blur: 1, focus: far, rate: 8 }
    : { eye, at: centre, mm: 35, stop: 4, blur: 3, focus: far, roll: lost ? 0.08 : 0, rate: 13 };
  const st = made && shot($, want, (p) => {
    p.draw(made.sky);
    p.draw(made.ground);
    for (const { at: [x, y, z], k, tint, turn } of blocks) {
      const loose = won ? 0 : sin((b * PI) / 2 + turn) * 0.05; // Each hangs a little loose, till the heart is made.
      p.draw(made.block[tint], x, y + loose + (won ? abs(sin(min(t, 1) * PI)) * 0.15 : 0), z, -spot, 0, k);
    }
  }, { sky: [0.05, 0.035, 0.11] });
  frame(st || stage($), r, failed() ? "no 3d here" : b < 0 ? "find the heart" : taken !== null ? (won ? "" : "not there!") : "tap on the heart");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e) || taken !== null) return;
  pressed = since(r);
  taken = view(pressed);
  if (taken === heart) {
    sound.synth({ type: "harp", tone: "e6", duration: 0.5, volume: 0.45 });
    return end(r, true, sound);
  }
  sound.synth({ type: "sine", tone: "d4", slide: "a3", duration: 0.2, volume: 0.3 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r) || arrived()) return start($);
  if (r.result) return;
  const b = r.beat;
  if (taken !== null) return b - pressed >= 0.8 && end(r, false, sound); // A beat to see what was made there, and it is lost.
  // The view's own note at each move.
  for (let n = 0; n * dwell < r.beats; n++) cue(r, sound, n * dwell, { type: "harp", tone: notes[n % views], duration: 0.25, volume: 0.3 });
  if (b >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Align", desc: "One button. The camera steps round hanging blocks: press at the view where they make a heart.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
