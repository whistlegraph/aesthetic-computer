// Gap, 26.12.28
// A word, read once: then one of its letters hops away. Three letter blocks
// stand on the desk: tap the one that fills the gap. One tap.

import { again, cue, leave, round, since } from "../lib/onebut.mjs?v=b6f5cb604416";
import { stage } from "../lib/onebut-art.mjs?v=45db1fe3c5e0";
import { buzz, consonants, ding, even, finish, hear, hit, letter, over, row, shelf, shuffle, step, tap, vowels, word } from "../lib/onebut-spell.mjs?v=991a6722a29f";
import { block, enter, frame, MILK, page, point, pow, scene } from "../lib/spell-ink.mjs?v=1243bde98d60";

const { floor, min, random, sin, PI } = Math;
const out = 2; // The beat the letter leaves on.
let r, text, hole, options, took;

function start($) {
  r = round($, 10, { set: "spell", call: "gap", hud: ["hotpink", "white"] });
  hear($);
  text = word(4 + min(1, r.level));
  hole = floor(random() * text.length);
  // Two letters of the same kind stand beside the right one: a vowel's rivals are vowels.
  const right = text[hole], rivals = [...(vowels.includes(right) ? vowels : consonants)].filter((c) => c !== right);
  options = shuffle([right, ...shuffle(rivals).slice(0, 2)]);
  took = null; // { i, at }: the block tapped, and the beat.
  console.log(`🥁 gap: ${right}`); // The answer, for anything that plays along.
}

// The word's blocks and the three to pick from are one size.
const size = (st) => even(st, text.length, 3);
const slots = (st) => row(st, text.length, over(st, size(st)), size(st));
const blocks = (st) => shelf(st, 3, size(st)).map((b, i) => ({ ...b, ch: options[i] }));
const between = (a, b, k) => ({ x: a.x + (b.x - a.x) * k, y: a.y + (b.y - a.y) * k, w: a.w + (b.w - a.w) * k, h: a.h + (b.h - a.h) * k });

function boot($) {
  enter($);
  start($);
}

function paint($) {
  const st = page($), b = r.beat, won = r.result === "win", lost = r.result === "lose";
  scene(st, r);
  const places = slots(st), gone = b >= out;
  places.forEach((slot, i) => {
    const sway = sin(b * PI + i) * 0.03;
    if (i !== hole) return block(st, text[i], slot, { face: MILK, turn: sway });
    // Half a beat's warning, and off it goes: up, over and out of sight.
    if (!gone) return block(st, text[i], slot, { face: MILK, turn: b > out - 0.5 ? sin(b * 14 * PI) * 0.16 : sway });
    const away = b - out;
    block(st, lost ? text[i] : won ? "" : "?", slot, { slot: true, glow: !r.result && floor(b * 2) % 2 === 0 });
    if (away < 1) block(st, text[i], { ...slot, x: slot.x + away * 30, y: slot.y - sin(away * PI) * 22 }, { face: MILK, turn: away * 7, fade: 1 - away });
  });
  if (gone) blocks(st).forEach((box, i) => {
    const mine = took?.i === i, since = mine ? b - took.at : -1, to = places[hole];
    if (mine && won) return block(st, box.ch, between(box, to, min(1, since * 3)), { tint: i, pop: since, lift: sin(min(1, since * 3) * PI) * 8 }); // Into the gap.
    const shake = mine && since < 0.5 ? sin(b * 8 * PI) * 2 * (1 - since * 2) : 0;
    block(st, box.ch, { ...box, x: box.x + shake }, { tint: i, hover: !r.result, fade: r.result ? 0.45 : 1, lift: !r.result && floor(b) % 3 === i ? 1.5 : 0, turn: sin(b * PI + i * 2) * 0.05 });
  });
  frame(st, r, b < out ? "read it" : "fill the gap");
}

function act($) {
  point($);
  const { event: e, sound } = $, at = tap(r, e);
  if (!at || took || since(r) < out) return;
  const st = stage($), boxes = blocks(st), i = hit(st, boxes, at);
  if (i < 0) return pow(st, at, null);
  const good = options[i] === text[hole];
  took = { i, at: since(r) };
  pow(st, at, boxes[i], good ? "good" : "bad", options[i]);
  letter(r, sound, options[i]);
  if (good) ding(sound, 4);
  else buzz(sound);
  finish(r, good, sound, text);
}

function sim($) {
  const { sound } = $;
  step(r, sound);
  if (again(r)) return start($);
  if (r.result) return;
  cue(r, sound, out, { type: "sine", tone: "g5", slide: "d6", duration: 0.15, volume: 0.25 }); // Off it hops.
  if (r.beat >= r.beats) finish(r, false, sound, text);
}

function meta() {
  return { title: "Gap", desc: "A letter hops out of a word. Tap the block that fills the gap.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
