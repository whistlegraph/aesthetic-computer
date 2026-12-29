// Jumble, 26.12.28
// A word's letters, as blocks in the wrong order on the desk. Tap them in
// the right order and each hops up into its place. One wrong tap is let
// go; a second loses.

import { again, leave, round, since } from "../lib/onebut.mjs?v=65bb9b086e09";
import { stage } from "../lib/onebut-art.mjs?v=3d5486f1d20f";
import { buzz, ding, even, finish, hear, hit, letter, over, row, shelf, shuffle, step, tap, word } from "../lib/onebut-spell.mjs?v=74ba05faa05f";
import { block, enter, frame, page, point, pow, scene } from "../lib/spell-ink.mjs?v=71ebe794672d";

const { floor, min, random, sin, PI } = Math;
let r, text, tiles, placed, misses;

function start($) {
  r = round($, 12, { set: "spell", call: "jumble", hud: ["cyan", "white"] });
  hear($);
  text = word(3 + min(2, r.level));
  // Tumbled: each block leans its own way until it is put in its place.
  do tiles = shuffle([...text]).map((ch, i) => ({ ch, tint: i, to: -1, at: 0, shook: -9, lean: (random() - 0.5) * 0.5 }));
  while (tiles.map((t) => t.ch).join("") === text); // Never handed over already spelled.
  placed = misses = 0;
  console.log(`🥁 jumble: ${text}`); // The word, for anything that plays along.
}

// The places and the blocks that go to them are one size.
const size = (st) => even(st, text.length, text.length);
const slots = (st) => row(st, text.length, over(st, size(st)), size(st));
const blocks = (st) => shelf(st, text.length, size(st)).map((b, i) => ({ ...b, ch: tiles[i].ch, gone: tiles[i].to >= 0 }));

function boot($) {
  enter($);
  start($);
}

function paint($) {
  const st = page($), b = r.beat;
  scene(st, r);
  const places = slots(st);
  places.forEach((slot, i) => block(st, text[i], slot, { slot: true, glow: !r.result && i === placed && floor(b * 2) % 2 === 0 })); // The word, pale: what to make.
  blocks(st).forEach((box, i) => {
    const tile = tiles[i], shook = b - tile.shook;
    if (tile.to < 0) {
      const shake = shook < 0.5 ? sin(b * 8 * PI) * 2 * (1 - shook * 2) : 0;
      return block(st, tile.ch, { ...box, x: box.x + shake }, { tint: tile.tint, hover: !r.result, turn: tile.lean + sin(b * PI + i) * 0.04, fade: r.result ? 0.45 : 1, lift: !r.result && floor(b * 2) % text.length === i ? 1.5 : 0 });
    }
    const to = places[tile.to], k = min(1, (b - tile.at) * 3), hop = sin(k * PI) * 9; // Up, over and into its place.
    block(st, tile.ch, { x: box.x + (to.x - box.x) * k, y: box.y + (to.y - box.y) * k - hop, w: box.w + (to.w - box.w) * k, h: box.h + (to.h - box.h) * k },
      { tint: tile.tint, turn: tile.lean * (1 - k), pop: b - tile.at });
  });
  frame(st, r, r.beat < 0 ? "spell it" : misses ? "careful..." : "tap in order");
}

function act($) {
  point($);
  const { event: e, sound } = $, at = tap(r, e);
  if (!at) return;
  const st = stage($), boxes = blocks(st);
  // A key stands for the block that is wanted, when two carry its letter.
  const i = at.key ? tiles.findIndex((t) => t.to < 0 && t.ch === at.key) : hit(st, boxes, at);
  if (i < 0) return pow(st, at, null);
  const good = tiles[i].ch === text[placed];
  pow(st, at, boxes[i], good ? "good" : "bad", tiles[i].ch);
  letter(r, sound, tiles[i].ch);
  if (!good) {
    buzz(sound);
    tiles[i].shook = since(r);
    if (++misses > 1) finish(r, false, sound, text);
    return;
  }
  tiles[i].to = placed;
  tiles[i].at = since(r);
  ding(sound, placed++);
  if (placed === text.length) finish(r, true, sound, text);
}

function sim($) {
  step(r, $.sound);
  if (again(r)) return start($);
  if (!r.result && r.beat >= r.beats) finish(r, false, $.sound, text);
}

function meta() {
  return { title: "Jumble", desc: "A word's letters in the wrong order. Tap them in the right one.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
