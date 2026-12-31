// Zap, 26.12.30
// One button, and a ray gun. The cart rides down a dark hall, and boards pop
// up beside the rail one at a time: a target, or a heart. The gun turns to
// whatever is up. Press to zap each target while it stands. Leave the hearts.

import { again, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=71d1f3299af4";
import { stage } from "../lib/onebut-art.mjs?v=16c7405c05a4";
import { arrived, dusk, failed, open, ready, shape, shot, star } from "../lib/taprax.mjs?v=b37e5eb50bfc";
import { beam, burst, disc, ease, gun, middle, rails, rock, sight, sights, words } from "../lib/railrax.mjs?v=ef1fae1951f2";

const { floor, max, min, random } = Math;
const speed = 3; // Metres the cart rides in a beat.
const ahead = 8; // Metres off a board is when it pops up.
const pops = [1.5, 3, 4.5, 6, 7.5]; // The beats the boards pop up on.
const aside = 1, tall = 1.35; // How far from the rail a board stands, and how high its middle is.
const grace = 0.08; // Beats either side of a board's standing that a press still finds it.
const picture = [".XX.XX.", "XXXXXXX", "XXXXXXX", ".XXXXX.", "..XXX..", "...X..."];
const rings = ["d5", "f5", "a#5"]; // A target, a note.
let r, boards, zaps, aim, made;

function start($) {
  r = round($, 11, { set: "railrax", call: "zap" });
  open();
  // Three targets and two hearts in any order, but the last is a target: the run is won on it.
  const order = [false, false, true, true].sort(() => random() - 0.5);
  boards = [...order, false].map((heart, i) => ({ on: pops[i], heart, side: random() < 0.5 ? -1 : 1, z: pops[i] * speed + ahead, hit: null }));
  zaps = []; // Each ray fired: the beat, and the board it found.
  aim = null; // Where on the screen the sights are.
  console.log(`🥁 boards: ${boards.map((board) => `${board.on.toFixed(2)}${board.heart ? "h" : "t"}`).join(" ")} up for ${up().toFixed(2)}`); // The layout, for anything that plays along.
}

const up = () => max(0.8, 1.25 - r.level * 0.1); // Beats a board stands.
const targets = () => boards.filter((board) => !board.heart);
const left = () => targets().filter((board) => board.hit === null).length;
// The board a press on beat `b` finds, if one is up.
const found = (b) => boards.find((board) => board.hit === null && b >= board.on - grace && b <= board.on + up() + grace);
// How far up a board is at beat `b`, 0 to 1: it pops up, stands, and drops (at once, when zapped).
const raised = (board, b) => (board.hit !== null ? max(0, 1 - (b - board.hit) * 4) : ease((b - board.on) / 0.12) * (1 - ease((b - board.on - up()) / 0.12)));

function build() {
  const post = ({ box }) => box(0, -1.2, 0.03, 0.1, 1.4, 0.06, 0x8e8c99);
  made = {
    hall: shape((b) => {
      for (let z = -6; z <= 42; z += 3) {
        const odd = (z / 3) % 2 !== 0;
        for (const side of [-1, 1]) {
          b.box(side * 2.4, 1.7, z, 0.2, 3.4, 3, 0x2b2548, odd ? 0x2b2548 : 0x352b5c, 0x2b2548);
          b.box(side * 2.2, 1.7, z + 1.5, 0.3, 3.4, 0.3, 0x4a3f6b, 0x5a4d80, 0x4a3f6b);
          b.box(side * 2.0, 2.85, z + 1.5, 0.14, 0.14, 0.14, odd ? 0xff8fa3 : 0x7ce2fe); // A lamp on each pillar.
        }
        b.box(0, -0.05, z, 4.8, 0.1, 3, 0x1d1933, 0x1d1933, odd ? 0x1d1933 : 0x262042);
        b.box(0, 3.45, z, 4.8, 0.1, 3, 0x161228);
      }
      rails(b, -7, 43);
    }),
    target: shape((b) => {
      b.box(0, 0, 0, 0.95, 1.15, 0.06, 0xfff7c2, 0xd9c98a, 0xfff7c2);
      disc(b, [0, 0.03, -0.04], 0.42, 0xe5484d);
      disc(b, [0, 0.03, -0.05], 0.28, 0xfff7c2);
      disc(b, [0, 0.03, -0.06], 0.14, 0xe5484d);
      post(b);
    }),
    heart: shape((b) => {
      b.box(0, 0, 0, 0.95, 1.15, 0.06, 0xffffff, 0xd8d8e4, 0xffffff);
      picture.forEach((line, j) => [...line].forEach((cell, i) => cell === "X" && b.box((i - 3) * 0.11, 0.3 - j * 0.11, -0.05, 0.11, 0.11, 0.04, 0xff5c8a)));
      post(b);
    }),
    bit: [0xffc53d, 0xfff7c2, 0xe5484d].map((color) => shape((b) => star(b, [0, 0, 0], 0.12, 0.03, color))),
    sky: shape((b) => dusk(b, 0x3b2a6e, 0x07061a)),
  };
}

function boot($) {
  start($);
}

function paint($) {
  $.wipe(10, 8, 22);
  if (ready() && !made) build();
  const b = r.beat, lost = r.result === "lose", z = speed * b, { y, roll } = rock(b);
  // The camera rides the rail and looks down it. It leans to a board that is up, and its focus goes out to it.
  let lean = 0, focus = 9, shown = null;
  for (const board of boards) {
    const k = ease((b - board.on) / 0.3) * (1 - ease((b - board.on - up()) / 0.3));
    lean += board.side * 0.45 * k;
    focus += (board.z - z - 9) * k;
    if (raised(board, b) > 0.5) shown = board;
  }
  let mark = null;
  const st = made && shot($, { eye: [0, 1.5 + y, z], at: [lean, 1.4, z + 8], mm: 28, stop: 1.8, blur: 5, focus, roll: roll + (lost ? 0.07 : 0), cut: true }, (p) => {
    p.draw(made.sky, 0, 0, z);
    p.draw(made.hall, 0, 0, floor(z / 6) * 6);
    for (const board of boards) {
      const k = raised(board, b), zapped = board.hit !== null && !board.heart;
      if (k > 0.01) p.draw(made[board.heart ? "heart" : "target"], board.side * aside, tall - 2.4 * (1 - k), board.z, zapped ? (b - board.hit) * 14 : 0);
      if (zapped) burst(p, made.bit, [board.side * aside, tall, board.z], b - board.hit, 10, 1.1);
    }
    if (shown) mark = sight(p, [shown.side * aside, tall, shown.z], $.screen);
  }, { sky: [0.03, 0.025, 0.08] });
  const on = st || stage($), goal = mark || middle($.screen);
  aim = aim ? aim.map((v, i) => v + (goal[i] - v) * 0.4) : goal; // The sights slide to what is up.
  const last = zaps.at(-1), kick = last ? max(0, 1 - (b - last.at) * 5) : 0;
  sights(on, aim);
  const tip = gun(on, "ray", { aim, kick });
  if (kick > 0.1) beam(on, tip, aim, floor(b * 16) % 2 ? [255, 132, 164] : [255, 255, 255], 2);
  words(on, r, failed() ? "no 3d here" : shown?.heart && b >= 0 ? "not the hearts" : "zap the targets");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  const b = since(r);
  if (zaps.length && b - zaps.at(-1).at < 0.2) return; // The gun is still warming.
  const board = found(b);
  zaps.push({ at: b, board });
  sound.synth({ type: "sawtooth", tone: 1500, slide: 320, duration: 0.12, attack: 0.002, decay: 0.6, volume: 0.14 });
  if (!board) return; // Into the dark.
  board.hit = b;
  if (board.heart) {
    sound.synth({ type: "triangle", tone: "f4", slide: "a#3", duration: 0.3, vibrato: 0.4, volume: 0.34 });
    return end(r, false, sound);
  }
  sound.synth({ type: "harp", tone: rings[min(rings.length, targets().length - left()) - 1], duration: 0.35, volume: 0.42 });
  if (!left()) end(r, true, sound);
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r) || arrived()) return start($);
  if (r.result) return;
  const b = r.beat;
  // Each board pops up with a sound of its own: a target springs, a heart sighs.
  for (const board of boards) cue(r, sound, board.on, board.heart
    ? { type: "sine", tone: "g5", slide: "d5", duration: 0.22, attack: 0.02, decay: 0.5, volume: 0.2 }
    : { type: "triangle", tone: "f4", slide: "f5", duration: 0.1, attack: 0.002, decay: 0.5, volume: 0.26 });
  // A target has dropped with no ray in it, or the time is up.
  if (targets().some((board) => board.hit === null && b > board.on + up() + grace) || b >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Zap", desc: "One button. Zap each target that pops up by the rail, and leave the hearts.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
