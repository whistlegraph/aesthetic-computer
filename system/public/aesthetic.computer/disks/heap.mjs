// Heap, 26.12.29
// The second line of the tale: "with a mountain on my back". One button.
// Three stones come down, one after another. Press as each reaches Aesel's
// back to catch it on the heap. Two caught make a mountain.

import { again, crossed, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=945d0065b90a";
import { clouds, hills, land, oval, plum, sky, white } from "../lib/onebut-art.mjs?v=1a32be989e43";
import { aesel, back, frame, full, peak, scene, sing, stance, sung, told } from "../lib/onebut-tale.mjs?v=27899e3fa12c";

const { abs, floor, max } = Math;
const kinds = [[[170, 146, 226], [220, 208, 246]], [[240, 244, 255], [255, 255, 255]], [[255, 207, 82], [255, 240, 170]]];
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
  const st = scene($, 1), { r: p, cx, floor: f, k } = st, b = r.beat, x = cx + 5 * k, [mx, my] = back(st, x);
  // ☁️ Early, under a tall sky the stones come down out of.
  sky(st, [[104, 150, 236], [150, 170, 230], [120, 140, 236]][st.lap], [[255, 214, 196], [236, 240, 255], [255, 226, 170]][st.lap]);
  clouds(st, b);
  hills(st, [140, 200, 170], 0, 13 * k);
  land(st, [186, 232, 160], [84, 166, 128]);
  const most = full(st), got = caught(), high = r.result === "win" ? most : r.result ? most * 0.45 : got ? most * (0.16 + got * 0.28) : 0;
  const fresh = fate.some((fated, i) => fated === "caught" && b - lands[i] < 0.4); // It sags under a new stone.
  aesel(p, x, f, r.result === "win" ? "happy" : fresh ? "shy" : stance(was, b), k);
  peak(st, mx, my + (fresh ? k : 0), high);
  lands.forEach((land, i) => {
    const t = (b - (land - fall)) / fall, top = my - high, size = 4 * k;
    if (fate[i] === "caught" || t < 0) return;
    // A stone missed rolls off behind.
    const off = fate[i] === "lost" ? (b - land) * 16 * k : 0, y = t < 1 ? -8 + (top + 8) * t * t : top + off * 0.7, sx = mx - off;
    if (y > f + 2) return;
    oval(p, plum, sx, y - size, size + 1, size + 1);
    oval(p, kinds[st.lap][0], sx, y - size, size, size); // Stones, then snowballs, then gold.
    p(kinds[st.lap][1], sx - size + 2, y - size - 2, size, 1);
    if (t < 1) for (const side of [-1, 1]) p(white, mx + side * (size + 3 + (floor(b * 2) % 2)) - (side < 0 ? 2 : 0), top - 1, 2, 1); // Where it lands.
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
