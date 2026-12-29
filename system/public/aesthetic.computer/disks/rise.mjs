// Rise, 26.12.29
// The first line of the tale: "I'm a little donkey". One button. Aesel is
// asleep before dawn. Hold to stand it up, and let go between the marks:
// short of them it sinks back for one more try, past them it topples.

import { again, crossed, end, leave, press, round, tick, up } from "../lib/onebut.mjs?v=091055598d0a";
import { amber, cream, gold, plum, stage, white } from "../lib/onebut-art.mjs?v=8e487a83e13c";
import { aesel, backdrop, frame, sing, told } from "../lib/onebut-tale.mjs?v=92e3e92626ed";

const { floor, max, min, round: whole } = Math;
const low = 0.62, high = 0.9; // The marks, as shares of standing.
const scale = ["d4", "e4", "f#4", "a4", "b4", "d5", "e5", "f#5", "a5"];
let r, was, stood, tries, holding;

function start($) {
  r = round($, 11, { set: "tale", call: "rise", hud: ["orchid", "white"] });
  was = told($, 0);
  stood = tries = 0;
  holding = false;
}

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f } = st, b = r.beat, won = r.result === "win";
  backdrop(st, 0, was, b);
  // Asleep, then getting its legs under it, then up.
  const name = won ? (floor(b * 2) % 2 ? "happy" : "idle") : r.result ? "sleepy" : stood < 0.3 ? "sleepy" : stood < low ? "shy" : "wonder";
  aesel(p, cx - 4, f, name);
  // How far up it is: a post beside it, with the two marks.
  const x = cx + 20, tall = 26, top = f - tall - 2;
  p(plum, x - 1, top - 1, 6, tall + 2);
  p(cream, x, top, 4, tall);
  p(stood > high ? [236, 68, 82] : gold, x, top + tall - whole(min(1, stood) * tall), 4, whole(min(1, stood) * tall));
  for (const mark of [low, high]) p(plum, x - 3, top + tall - whole(mark * tall), 10, 1);
  p(amber, x + 6, top + tall - whole(high * tall), 2, whole((high - low) * tall));
  p(white, x + 1, top + 1, 1, 3);
  frame(st, r, 0, b < 0 ? "wake up" : holding ? "let go at the marks" : tries ? "once more" : "hold to stand");
}

function act($) {
  const { event: e, sound } = $;
  if (press(r, e)) holding = true;
  else if (up(e) && holding && !r.result) {
    holding = false;
    if (stood >= low && stood <= high) return end(r, true, sound);
    if (stood > high || ++tries > 1) return end(r, false, sound); // Past the marks, or short twice.
    sound.synth({ type: "sine", tone: 294, slide: 220, duration: 0.14, volume: 0.2 });
  }
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  sing(r, sound, 0);
  if (r.result) return;
  if (holding) {
    stood += (r.dt * 2) / 3.5; // Up in three and a half beats.
    if (crossed(r, floor(r.beat * 2) / 2)) sound.synth({ type: "harp", tone: scale[min(8, floor(stood * 9))], duration: 0.2, volume: 0.28 });
    if (stood > 1) return end(r, false, sound);
  } else stood = max(0, stood - r.dt * 0.8); // It sinks back when let be.
  if (r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Rise", desc: "One button. Hold to stand the donkey up, and let go between the marks.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
