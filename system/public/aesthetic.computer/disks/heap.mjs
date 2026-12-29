// Heap, 26.12.29
// The second line of the tale: "with a mountain on my back". One button.
// Three stones come down, one after another. Press as each reaches Aesel's
// back to catch it on the heap. Two caught make a mountain.

import { again, crossed, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=091055598d0a";
import { plum, stage } from "../lib/onebut-art.mjs?v=8e487a83e13c";
import { back, backdrop, frame, heights, mountain, picture, sing, sung, told } from "../lib/onebut-tale.mjs?v=92e3e92626ed";

const { abs, floor, max } = Math;
const lands = [4.5, 6.5, 8.5], fall = 2; // The beat each stone lands on, and the beats it takes to come down.
const slack = () => max(0.28, 0.4 - r.level * 0.03);
let r, was, fate; // For each stone: "caught", "lost", or nothing yet.

function start($) {
  r = round($, 11, { set: "tale", call: "heap", hud: ["mediumpurple", "white"] });
  was = told($, 1);
  fate = [];
}

function boot($) {
  start($);
}

const caught = () => fate.filter((f) => f === "caught").length;

function paint($) {
  const st = stage($), { r: p, cx, floor: f } = st, b = r.beat, x = cx - 4, [mx, my] = back(st, x);
  backdrop(st, 1, was, b);
  const high = r.result === "win" ? heights.won : r.result ? heights.lost : 3 + caught() * 6;
  picture(st, 1, was, b, x, { high: caught() || r.result ? high : 0, name: r.result === "win" ? "happy" : undefined });
  lands.forEach((land, i) => {
    const k = (b - (land - fall)) / fall, top = my - high;
    if (fate[i] === "caught" || k < 0) return;
    // A stone missed rolls off behind.
    const off = fate[i] === "lost" ? (b - land) * 14 : 0, y = k < 1 ? -8 + (top + 8) * k * k : top + off * 0.6, sx = mx - off;
    if (y > f + 2) return;
    p(plum, sx - 4, y - 5, 8, 6);
    p([170, 146, 226], sx - 3, y - 4, 6, 4);
    p([214, 200, 244], sx - 2, y - 4, 2, 1);
  });
  frame(st, r, 1, b < sung(1) ? "catch the stones" : "press as it lands");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  const b = since(r), i = lands.findIndex((land, n) => !fate[n] && abs(b - land) <= slack());
  if (i < 0) return sound.synth({ type: "square", tone: 196, slide: 130, duration: 0.1, volume: 0.16 }); // Nothing there.
  fate[i] = "caught";
  sound.synth({ type: "harp", tone: ["d5", "f#5", "a5"][caught() - 1], duration: 0.5, volume: 0.5 });
  sound.synth({ type: "noise-white", tone: 500, duration: 0.06, attack: 0.001, decay: 0.4, volume: 0.2 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  sing(r, sound, 1);
  if (r.result) return;
  lands.forEach((land, i) => {
    cue(r, sound, land - fall, { type: "sine", tone: "a5", slide: "d5", duration: 0.5, volume: 0.14 }); // It whistles down.
    if (!fate[i] && crossed(r, land + slack())) {
      fate[i] = "lost";
      sound.synth({ type: "triangle", tone: 147, slide: 98, duration: 0.2, volume: 0.25 });
    }
  });
  if (crossed(r, lands.at(-1) + slack() + 0.3) || r.beat >= r.beats) end(r, caught() >= 2, sound);
}

function meta() {
  return { title: "Heap", desc: "One button. Press as each stone lands to heap a mountain on the donkey's back.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
