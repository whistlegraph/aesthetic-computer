// Ringer, 26.12.28
// One button. A bird hops along three little bells, one to a beat: ring the
// big bell on the fourth.

import { after, again, crossed, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=952222028181";
import { amber, bark, bird, bun, clouds, frame, gold, hills, land, leaf, moss, oval, plum, shower, sky, stage, sun, white } from "../lib/onebut-art.mjs?v=557ecc282c6f";

const { abs, floor, max, sin, PI } = Math;
const tings = ["e6", "g6", "a6"];
let r, misses, rang, clunk;

function start($) {
  r = round($, 9, { call: "ringer", hud: ["gold", "white"] });
  misses = 0;
  rang = clunk = -9;
}

// How far off the fourth beat a press may land, in beats.
const slack = () => max(0.32, 0.46 - r.level * 0.03);

function boot($) {
  start($);
}

function bell(p, x, y, size, lit) {
  oval(p, plum, x, y, size + 1, size + 1);
  oval(p, lit ? [255, 236, 150] : gold, x, y, size, size);
  p(plum, x - size - 2, y + size - 2, size * 2 + 4, 2);
  p(amber, x - size - 1, y + size - 2, size * 2 + 2);
  p(white, x - size + 2, y - size + 2, 2, max(1, size - 2));
  oval(p, plum, x, y + size + 1, 1, 1);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f, W } = st, b = r.beat;
  const wire = f - 44, perch = [cx - 30, cx - 16, cx - 2, cx + 20];
  sky(st, [140, 190, 255], [255, 226, 204]);
  sun(p, W - 14, 14, b);
  clouds(st, b);
  hills(st, leaf, 0);
  land(st, [196, 240, 160], moss);
  for (const x of [cx - 38, cx + 34]) {
    p(plum, x - 2, wire - 3, 5, f - wire + 3);
    p(bark, x - 1, wire - 2, 3, f - wire + 2);
  }
  p(plum, cx - 38, wire - 1, 72, 2);
  const beatIn = r.result ? 9 : ((b % 4) + 4) % 4, on = floor(beatIn), hop = beatIn - on;
  perch.forEach((x, i) => {
    const big = i === 3, lit = big ? b - rang < 0.5 : !r.result && b >= 0 && on === i && hop < 0.3;
    const sway = big && b - rang < 2 ? Math.round(sin((b - rang) * PI * 2) * 2) : 0;
    p(plum, x, wire, 1, big ? 5 : 4);
    bell(p, x + sway, wire + (big ? 13 : 8) + (lit && !big ? 1 : 0), big ? 8 : 4, lit);
  });
  // The bird: one hop to a beat, and a long glide back after the fourth.
  const from = perch[on] ?? perch[3], to = perch[(on + 1) % 4];
  const top = (i) => wire + (i === 3 ? 4 : 3);
  const bx = r.result || b < 0 ? perch[0] : from + (to - from) * hop;
  const by = r.result || b < 0 ? top(0) : top(on) + (top((on + 1) % 4) - top(on)) * hop - sin(hop * PI) * (on === 3 ? 12 : 7);
  bird(p, bx, by - 1, undefined, on === 3 ? -1 : 1);
  const won = r.result === "win", bounce = abs(sin(b * PI)) > 0.92 ? 1 : 0;
  bun(p, cx - 2, f - (won ? Math.round(abs(sin(after(r) * PI)) * 5) : 0), {
    look: won ? "joy" : r.result || b - clunk < 1 ? "dizzy" : "open", squash: won ? 0 : bounce,
  });
  shower(st, perch[3], wire + 12, after(r), won);
  frame(st, r, b < 0 ? "ring on four" : ["one", "two", "three", "ring!"][on] ?? "");
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  const b = since(r);
  if (abs(b - (b < 5 ? 3 : 7)) <= slack()) {
    rang = b;
    sound.synth({ type: "harp", tone: "c5", duration: 1.2, volume: 0.7 });
    sound.synth({ type: "sine", tone: "c6", duration: 0.9, attack: 0.002, decay: 0.8, volume: 0.35 });
    return end(r, true, sound);
  }
  clunk = b;
  sound.synth({ type: "square", tone: 196, slide: 130, duration: 0.12, volume: 0.2 });
  if (++misses > 1) end(r, false, sound);
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  for (const bar of [0, 4]) tings.forEach((tone, i) =>
    cue(r, sound, bar + i, { type: "sine", tone, duration: 0.22, attack: 0.002, decay: 0.7, volume: 0.3 }));
  if (crossed(r, 7 + slack())) end(r, false, sound);
}

function meta() {
  return { title: "Ringer", desc: "One button. Ring the big bell on the fourth beat.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
