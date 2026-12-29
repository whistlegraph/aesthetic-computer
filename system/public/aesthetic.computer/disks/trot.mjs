// Trot, 26.12.29
// The third line of the tale: "I carry it all morning". One button. Two
// ticks count it in, then a step to every beat: press on each of six beats
// to walk. One stumble is let go; a second, or two beats missed, loses.

import { again, crossed, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=091055598d0a";
import { stage } from "../lib/onebut-art.mjs?v=8e487a83e13c";
import { backdrop, frame, picture, prints, sing, suns, told } from "../lib/onebut-tale.mjs?v=92e3e92626ed";

const { abs, floor, max, min, round: whole, sin, PI } = Math;
const first = 4, steps = 6; // The beat of the first step, and how many there are.
const slack = () => max(0.24, 0.34 - r.level * 0.02);
let r, was, taken, slips, last;

function start($) {
  r = round($, 12, { set: "tale", call: "trot", hud: ["gold", "white"] });
  was = told($, 2);
  taken = []; // For each beat walked: true once its step is in.
  slips = 0;
  last = -9;
}

function boot($) {
  start($);
}

const walked = () => taken.filter(Boolean).length;

function paint($) {
  const st = stage($), { cx, floor: f } = st, b = r.beat, x = cx - 4, done = walked();
  // The sun climbs to its morning place as the steps go in.
  const [sx, sy] = suns(st).morning, k = min(1, done / steps);
  backdrop(st, 2, was, b, { sun: { at: [sx, whole(f - 8 - (f - 8 - sy) * k)] }, shift: done * 9 });
  prints(st, x, done, 0);
  const moving = b - last < 0.5, name = r.result === "win" ? "happy" : moving ? "run" + (done % 4) : undefined;
  picture(st, 2, was, b, x, { name, lean: moving ? sin((b - last) * 2 * PI) * 1.5 : 0 });
  const on = floor(b) - first;
  frame(st, r, 2, b < first - 2 ? "walk on the beat" : b < first ? ["ready", "go"][floor(b) - first + 2] ?? "" : on < steps ? "step" : "");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  const b = since(r), i = whole(b) - first;
  if (b < first - 0.5) return; // The line is still being sung.
  if (i >= 0 && i < steps && !taken[i] && abs(b - whole(b)) <= slack()) {
    taken[i] = true;
    last = b;
    sound.synth({ type: "noise-white", tone: 300, duration: 0.05, attack: 0.001, decay: 0.3, volume: 0.3 });
    sound.synth({ type: "harp", tone: ["d5", "e5", "f#5", "a5", "b5", "d6"][walked() - 1], duration: 0.25, volume: 0.36 });
    return;
  }
  slips++;
  sound.synth({ type: "square", tone: 196, slide: 130, duration: 0.1, volume: 0.18 });
  if (slips > 1) end(r, false, sound);
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  sing(r, sound, 2);
  if (r.result) return;
  for (const b of [first - 2, first - 1]) cue(r, sound, b, { type: "sine", tone: "a5", duration: 0.08, attack: 0.002, decay: 0.5, volume: 0.3 }); // Ready, go.
  for (let i = 0; i < steps; i++) cue(r, sound, first + i, { type: "sine", tone: "d5", duration: 0.06, attack: 0.002, decay: 0.5, volume: 0.16 }); // The beat to step on.
  const missed = () => Array.from({ length: steps }, (_, i) => i).filter((i) => !taken[i] && r.beat > first + i + slack()).length;
  if (missed() > 1) return end(r, false, sound);
  if (crossed(r, first + steps - 1 + slack() + 0.2) || r.beat >= r.beats) end(r, walked() >= steps - 1, sound);
}

function meta() {
  return { title: "Trot", desc: "One button. Press on every beat to walk the donkey through the morning.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
