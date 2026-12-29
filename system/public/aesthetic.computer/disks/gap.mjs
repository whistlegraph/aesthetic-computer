// Gap, 26.12.28
// A word, read once: then one of its letters hops away. Three letter blocks
// stand on the desk: tap the one that fills the gap. One tap.

import { again, cue, end, leave, round, since, tick } from "../lib/onebut.mjs?v=6b958c1bf03e";
import { frame, stage } from "../lib/onebut-art.mjs?v=0c3806a49cd8";
import { block, buzz, consonants, ding, hit, row, scene, shelf, shuffle, tap, top, vowels, word } from "../lib/onebut-spell.mjs?v=b5fb4857f6f2";

const { floor, min, random, round: whole, sin, PI } = Math;
const out = 2; // The beat the letter leaves on.
let r, text, hole, options, took;

function start($) {
  r = round($, 10, { set: "spell", call: "gap", hud: ["hotpink", "white"] });
  text = word(4 + min(1, r.level));
  hole = floor(random() * text.length);
  // Two letters of the same kind stand beside the right one: a vowel's rivals are vowels.
  const right = text[hole], rivals = [...(vowels.includes(right) ? vowels : consonants)].filter((c) => c !== right);
  options = shuffle([right, ...shuffle(rivals).slice(0, 2)]);
  took = null; // { i, at }: the block tapped, and the beat.
  console.log(`🥁 gap: ${right}`); // The answer, for anything that plays along.
}

const slots = (st) => row(st, text.length, top(st), 13);
const blocks = (st) => shelf(st, 3).map((b, i) => ({ ...b, ch: options[i] }));

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), b = r.beat, won = r.result === "win", lost = r.result === "lose";
  scene(st, r);
  const places = slots(st), gone = b >= out;
  places.forEach((slot, i) => {
    if (i !== hole) return block(st, text[i], slot, { slot: true });
    if (!gone) return block(st, text[i], slot, { slot: b < out - 0.5, tint: 2, lift: b > out - 0.5 ? whole((b - out + 0.5) * 8) : 0 }); // Half a beat's warning, and up it goes.
    block(st, lost ? text[i] : won ? "" : floor(b * 2) % 2 ? "?" : "", slot, { slot: true });
  });
  if (gone) blocks(st).forEach((box, i) => {
    const mine = took?.i === i, k = mine ? min(1, (b - took.at) * 3) : 0, to = places[hole];
    if (mine && won) return block(st, box.ch, { x: box.x + (to.x - box.x) * k, y: box.y + (to.y - box.y) * k, w: box.w + (to.w - box.w) * k, h: box.h + (to.h - box.h) * k }, { tint: i }); // Into the gap.
    block(st, box.ch, { ...box, x: box.x + (mine ? whole(sin(b * 8 * PI) * 2 * (1 - k)) : 0) }, { tint: i, slot: mine && lost, lift: !r.result && floor(b) % 3 === i ? 1 : 0 });
  });
  frame(st, r, b < out ? "read it" : "fill the gap");
}

function act($) {
  const { event: e, sound } = $, at = tap(r, e);
  if (!at || took || since(r) < out) return;
  const i = hit(stage($), blocks(stage($)), at);
  if (i < 0) return;
  took = { i, at: since(r) };
  if (options[i] === text[hole]) ding(sound, 4);
  else buzz(sound);
  end(r, options[i] === text[hole], sound);
}

function sim($) {
  const { sound } = $;
  tick(r);
  if (again(r)) return start($);
  if (r.result) return;
  cue(r, sound, out, { type: "sine", tone: "g5", slide: "d6", duration: 0.15, volume: 0.25 }); // Off it hops.
  if (r.beat >= r.beats) end(r, false, sound);
}

function meta() {
  return { title: "Gap", desc: "A letter hops out of a word. Tap the block that fills the gap.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
