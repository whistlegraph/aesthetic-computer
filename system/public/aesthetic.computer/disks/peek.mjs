// Peek, 26.12.28
// One button. The bun is down its burrow. Its ears show a beat before it
// pops up: press while it is up. A press too soon sends it back down once.

import { after, again, crossed, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=71d1f3299af4";
import { bark, bun, clouds, frame, hills, land, leaf, moss, oval, plum, shower, sky, stage, sun } from "../lib/onebut-art.mjs?v=16c7405c05a4";

const { floor, max, min, round: whole, random } = Math;
let r, pops, stay, scared, rustle;

function start($) {
  r = round($, 11, { call: "peek", hud: ["lime", "tan"] });
  stay = max(1, 2 - r.level * 0.25); // Beats it stays up.
  const first = 2 + floor(random() * 2);
  pops = [first, first + stay + 2];
  console.log(`🥁 pops on: ${pops.join(" ")}`); // The layout, for anything that plays along.
  scared = false;
  rustle = -9;
}

// Which pop the beat is in: its number and how far the bun is out, 0 to 1.
function showing(b) {
  for (const [i, at] of pops.entries()) {
    if (b >= at - 1 && b < at) return { i, out: 0.25 }; // Ears first.
    if (b >= at && b < at + stay) return { i, out: min(1, (b - at) * 6) };
  }
  return { i: -1, out: 0 };
}

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose";
  sky(st, [255, 150, 186], [255, 232, 160]);
  sun(p, W - 14, 15, b, [255, 226, 140]);
  clouds(st, b, [255, 196, 214]);
  hills(st, [150, 214, 150], 30);
  land(st, [196, 240, 160], moss);
  const out = won ? 1 : lost ? 0 : showing(b).out;
  // The bun rises out of the burrow, and the mound in front hides the rest.
  const rise = whole(out * 22), shake = b - rustle < 0.4 ? floor(b * 16) % 2 : 0;
  if (rise > 0) bun(p, cx + shake, f + 21 - rise - (won ? whole(Math.abs(Math.sin(after(r) * Math.PI)) * 3) : 0), { look: won ? "joy" : out < 1 ? "sleep" : "open" });
  p(moss, 0, f + 2, W, 22);
  oval(p, plum, cx, f + 3, 19, 6);
  oval(p, bark, cx, f + 3, 18, 5);
  oval(p, plum, cx, f + 1, 13, 3);
  p([196, 240, 160], 0, f, cx - 19, 2);
  p([196, 240, 160], cx + 19, f, W, 2);
  for (const d of [-1, 1]) {
    oval(p, plum, cx + d * 26, f - 3, 9, 7);
    oval(p, leaf, cx + d * 26, f - 3, 8, 6);
    oval(p, [170, 236, 160], cx + d * 26 - 2, f - 5, 4, 3);
  }
  shower(st, cx, f - 12, after(r), won);
  frame(st, r, scared && !r.result ? "wait for it..." : "press when it pops up");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  const b = since(r), up = showing(b);
  if (up.i >= 0 && b >= pops[up.i] - 0.12) {
    sound.synth({ type: "harp", tone: "g6", duration: 0.3, volume: 0.5 });
    return end(r, true, sound);
  }
  // Too soon: it hides. The first time it comes back later; the second ends it.
  rustle = b;
  sound.synth({ type: "noise-white", tone: 1400, duration: 0.12, volume: 0.12 });
  if (scared) return end(r, false, sound);
  scared = true;
  pops = [-9, max(pops[1], b + 2.5)];
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  for (const at of pops) {
    cue(r, sound, at - 1, { type: "sine", tone: "e5", duration: 0.1, volume: 0.2 });
    cue(r, sound, at, { type: "sine", tone: "c6", slide: "e6", duration: 0.16, volume: 0.36 });
  }
  if (crossed(r, pops[1] + stay)) end(r, false, sound);
}

function meta() {
  return { title: "Peek", desc: "One button. Press when the bun pops up.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
