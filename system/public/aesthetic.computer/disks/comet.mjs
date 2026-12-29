// Comet, 26.12.28
// One button, held like a note. A comet swoops over the moon and through
// Bolt's hoop: press as its head goes in, and hold until the last of its
// tail is through. A short one comes first, then a long one; one held whole wins.

import { after, again, crossed, cue, end, leave as quiet, press, round, since, tick, up } from "../lib/onebut.mjs?v=91e0b3a3a976";
import { frame, glint, gold, ice, oval, pink, plum, shower, stage, white } from "../lib/onebut-art.mjs?v=8b628457a053";
import { backdrop, chip, glow, mascot, shell, steel } from "../lib/onebut-space.mjs?v=e1d396a227cf";

const { abs, floor, hypot, max, min, round: whole, sin, sqrt, PI } = Math;
const ticks = ["g5", "a5"];
let r, passes, tried, swing, caught, held, hum;

function start($) {
  r = round($, 10, { set: "space", call: "comet", hud: ["white", "aqua", "skyblue"] });
  // Each comet: the beat its head is in the hoop, and the beats of tail behind it.
  passes = r.beats > 8 ? [{ at: 3, len: 1 }, { at: 6, len: 2 }] : [{ at: 3, len: 1.5 }];
  tried = []; // The passes that have had their swing.
  swing = caught = -9;
  hush();
}

// Let go of the comet in hand, and of the note that rises with it.
function hush() {
  held = -1;
  hum?.kill(0.06);
  hum = null;
}

// How far off the beat a press may land, in beats.
const slack = () => max(0.4, 0.5 - r.level * 0.02);

// The pass a press at beat `b` is for.
const facing = (b) => passes.findIndex(({ at }) => b <= at + slack());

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
  const i = facing(b), u = i < 0 ? 9 : passes[i].at - b, lit = held >= 0 || b - swing < 0.3 || (u < 0.5 && !tried[i]);
  // A mark for each beat of the count, lit as the comet goes by it.
  if (i >= 0 && !r.result) for (const k of [2, 1]) glint(p, ...spot(k).map(whole), u < k ? 1 : 0, u < k ? gold : [150, 138, 220]);
  const shake = !won && b - swing < 0.4 ? floor(b * 16) % 2 : 0;
  hoop(p, hx + shake, hy, 1, lit ? white : gold);
  passes.forEach(({ at, len }, n) => {
    const t = n === caught ? 0 : at - b;
    if (n !== caught && (won || t > 3.6 || t < -len - 1.3)) return;
    // The tail: a string of sparks back along the way it came, bright while it is held.
    if (n !== caught) for (let k = len; k > 0.1; k -= 0.1) {
      const [x, y] = spot(t + k), big = 1 + (floor(k * 10) % 2);
      if (x > -4) p(n === held ? (floor(k * 10 + b * 8) % 2 ? white : gold) : floor(k * 5) % 2 ? ice : [150, 138, 220], x - 1, y - 1 + whole(sin(b * PI * 2 + k * 9)), 2 + big, 2 + big);
    }
    comet(p, ...spot(t), speed, 3.2 * t, b, n ? pink : gold);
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
  const left = held >= 0 ? passes[held].at + passes[held].len - b : 9; // Beats of tail still to come through.
  const count = held >= 0 ? (left > slack() ? "hold..." : "let go!") : tried[i] ? "wait for the next" : u > 2 ? (i > 0 ? "a long one!" : "catch the comet") : u > 1 ? "two" : u > slack() ? "one" : "press and hold!";
  frame(st, r, count);
}

// This pass has had its swing: the last one ends the game.
function miss(i, sound) {
  tried[i] = true;
  hush();
  sound.synth({ type: "square", tone: "g3", slide: "c3", duration: 0.12, volume: 0.2 });
  if (i === passes.length - 1) end(r, false, sound);
}

function act($) {
  const { event: e, sound } = $;
  if (up(e) && held >= 0) {
    // Let go: right if the last of the tail is in the hoop.
    const i = held, { at, len } = passes[i];
    if (abs(since(r) - at - len) > slack()) return miss(i, sound);
    hush();
    sound.synth({ type: "harp", tone: "a5", duration: 0.5, volume: 0.6 });
    sound.synth({ type: "sine", tone: "e6", duration: 0.5, attack: 0.002, decay: 0.8, volume: 0.3 });
    caught = i;
    return end(r, true, sound);
  }
  if (!press(r, e)) return;
  const b = since(r), i = facing(b);
  if (i < 0 || tried[i] || passes[i].at - b > 2) return; // Nothing is near, or this pass has had its swing.
  swing = b;
  if (abs(b - passes[i].at) > slack()) return miss(i, sound);
  // Caught by the head: a note that climbs for as long as the tail is.
  held = i;
  hum = sound.synth({ type: "sine", tone: "a4", slide: "a5", slideDuration: passes[i].len / 2, duration: "🔁", attack: 0.01, volume: 0.22 });
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return hush();
  for (const { at, len } of passes) {
    ticks.forEach((tone, i) => cue(r, sound, at - 2 + i, { type: "square", tone, duration: 0.09, attack: 0.002, decay: 0.6, volume: 0.14 }));
    cue(r, sound, at + len, { type: "square", tone: "e6", duration: 0.06, attack: 0.002, decay: 0.6, volume: 0.12 }); // The tail's end.
  }
  // Held past the tail's end, it slips off; never caught by the head, it is gone.
  if (held >= 0 && r.beat > passes[held].at + passes[held].len + slack()) return miss(held, sound);
  const last = passes.length - 1;
  if (held < 0 && !tried[last] && crossed(r, passes[last].at + slack())) return end(r, false, sound);
  if (r.beat >= r.beats) end(r, false, sound);
}

function leave() {
  hush();
  quiet();
}

function meta() {
  return { title: "Comet", desc: "One button. Press as the comet goes into the hoop and hold until its tail is through.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
