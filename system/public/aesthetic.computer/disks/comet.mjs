// Comet, 26.12.28
// One button. A comet swoops over the moon and through Bolt's hoop on the
// fourth beat: press as it goes through. It comes by twice.

import { after, again, crossed, cue, end, leave, press, round, since, tick } from "../lib/onebut.mjs?v=9ea4a8644bab";
import { frame, glint, gold, ice, oval, pink, plum, shower, stage, white } from "../lib/onebut-art.mjs?v=5e90ecefa56d";
import { backdrop, chip, glow, mascot, shell, steel } from "../lib/onebut-space.mjs?v=cf59b65bafee";

const { abs, floor, hypot, max, min, round: whole, sin, sqrt, PI } = Math;
const ticks = ["e5", "g5", "a5"];
let r, passes, tried, swing, caught;

function start($) {
  r = round($, 10, { set: "space", call: "comet" });
  passes = r.beats > 8 ? [4, 8] : [min(4, r.beats - 1)];
  tried = []; // The passes that have had their swing.
  swing = caught = -9;
}

// How far off the beat a press may land, in beats.
const slack = () => max(0.4, 0.5 - r.level * 0.02);

// The pass a press at beat `b` is for.
const facing = (b) => passes.findIndex((at) => b <= at + slack());

function boot($) {
  start($);
}

// One side of the hoop: the far side goes behind the comet, the near in front.
function hoop(p, x, y, d, color) {
  const wide = (j) => whole(6 * sqrt(1 - ((j + 0.5) / 12) ** 2));
  for (let j = -12; j < 12; j++) p(plum, x + d * wide(j) - 2, y + j, 4);
  for (let j = -11; j < 11; j++) p(color, x + d * wide(j) - 1, y + j, 2);
}

// A telescope on its legs at `x, y`, looking up at where the comet comes from.
function scope(p, x, y, lit) {
  for (const d of [-1, 0, 1]) for (let i = 0; i < 9; i++) p(plum, x + whole(d * i * 0.7), y - 9 + i, 2);
  for (let i = 0; i < 9; i++) p(plum, x + 6 - i * 2, y - 14 - i, 6, 6);
  for (let i = 0; i < 9; i++) p(i > 6 ? steel : shell, x + 7 - i * 2, y - 13 - i, 4, 4);
  chip(p, plum, x - 14, y - 25, 8, 8);
  chip(p, lit ? glow : steel, x - 13, y - 24, 6, 6);
  p(white, x - 12, y - 23, 2, 2);
  p(plum, x + 10, y - 13, 4, 3);
}

// The comet, with a tail streaming back along `dx, dy`.
function comet(p, x, y, dx, dy, b, color) {
  const far = hypot(dx, dy) || 1;
  for (let i = 6; i > 0; i--) {
    const size = i < 3 ? 4 : i < 5 ? 3 : 2, wag = i > 2 ? whole(sin(b * PI * 2 + i) * 1) : 0;
    p(i < 3 ? white : i < 5 ? ice : [150, 138, 220], x - (dx / far) * i * 3.4 - size / 2, y - (dy / far) * i * 3.4 - size / 2 + wag, size, size);
  }
  oval(p, plum, x, y, 5, 5);
  oval(p, color, x, y, 4, 4);
  p(white, x - 3, y - 3, 2, 2);
  p(plum, x - 1, y - 1, 1, 2);
  p(plum, x + 2, y - 1, 1, 2);
  p(plum, x, y + 2, 2);
}

function paint($) {
  const st = stage($), { r: p, cx, floor: f } = st, b = r.beat;
  const won = r.result === "win", lost = r.result === "lose";
  const hx = cx + 16, hy = f - 38, speed = (hx - 8) / 3; // The hoop, and the comet's units a beat.
  const spot = (u) => [hx - u * speed, hy - 1.6 * u * u]; // Where it is `u` beats before the hoop.
  backdrop(st, b, { top: [10, 18, 56], bottom: [58, 88, 176], world: [st.W - 11, hy - 14, 6] });
  scope(p, cx - 30, f, won || floor(b) % 2);
  const i = facing(b), u = i < 0 ? 9 : passes[i] - b, lit = b - swing < 0.3 || (u < 0.5 && !tried[i]);
  // A mark for each beat of the count, lit as the comet goes by it.
  if (i >= 0 && !r.result) for (const k of [3, 2, 1]) glint(p, ...spot(k).map(whole), u < k ? 1 : 0, u < k ? gold : [150, 138, 220]);
  const shake = !won && b - swing < 0.4 ? floor(b * 16) % 2 : 0;
  hoop(p, hx + shake, hy, 1, lit ? white : gold);
  passes.forEach((at, n) => {
    const t = n === caught ? 0 : at - b;
    if (n === caught || (!won && t < 3.6 && t > -1.3)) comet(p, ...spot(t), speed, 3.2 * t, b, n ? pink : gold);
  });
  hoop(p, hx + shake, hy, -1, lit ? white : gold);
  p(plum, hx - 2 + shake, hy + 12, 4, f - hy - 12);
  p(steel, hx - 1 + shake, hy + 12, 1, f - hy - 13);
  p(plum, hx - 3, f - 1, 7, 2);
  const miss = !r.result && b - swing < 1;
  mascot(p, hx + 17, f + 1 - (won ? whole(abs(sin(after(r) * PI)) * 5) : 0), {
    look: won ? "joy" : lost ? "dizzy" : miss ? "wow" : u < 1 ? "wow" : "open",
    arms: won || b - swing < 0.3 ? 1 : 0, squash: r.result ? 0 : -(floor(b) % 2), blink: b - floor(b) < 0.25,
  });
  shower(st, hx, hy - 4, after(r), won);
  const count = tried[i] ? "wait for the next" : u > 3 ? (i > 0 ? "here it comes again" : "catch the comet") : u > 2 ? "three" : u > 1 ? "two" : u > slack() ? "one" : "now!";
  frame(st, r, count);
}

function act($) {
  const { event: e, sound } = $;
  if (!press(r, e)) return;
  const b = since(r), i = facing(b);
  if (i < 0 || tried[i] || passes[i] - b > 2) return; // Nothing is near, or this pass has had its swing.
  swing = b;
  if (abs(b - passes[i]) <= slack()) {
    sound.synth({ type: "harp", tone: "a5", duration: 0.5, volume: 0.6 });
    sound.synth({ type: "sine", tone: "e6", duration: 0.5, attack: 0.002, decay: 0.8, volume: 0.3 });
    caught = i;
    return end(r, true, sound);
  }
  tried[i] = true;
  sound.synth({ type: "square", tone: "g3", slide: "c3", duration: 0.12, volume: 0.2 });
  if (i === passes.length - 1) end(r, false, sound);
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  for (const at of passes) ticks.forEach((tone, i) =>
    cue(r, sound, at - 3 + i, { type: "square", tone, duration: 0.09, attack: 0.002, decay: 0.6, volume: 0.14 }));
  if (crossed(r, passes.at(-1) + slack()) || r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Comet", desc: "One button. Press as the comet goes through the hoop.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
