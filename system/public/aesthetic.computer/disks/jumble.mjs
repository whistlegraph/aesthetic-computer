// Jumble, 26.12.28
// A word's letters, as blocks in the wrong order on the desk. Tap them in
// the right order and each hops up into its place. One wrong tap is let
// go; a second loses.

import { again, end, leave, round, since, tick } from "../lib/onebut.mjs?v=91e0b3a3a976";
import { frame, stage } from "../lib/onebut-art.mjs?v=8b628457a053";
import { block, buzz, ding, hit, row, scene, shelf, shuffle, tap, top, word } from "../lib/onebut-spell.mjs?v=06ebbd156b7b";

const { floor, min, round: whole, sin, PI } = Math;
let r, text, tiles, placed, misses;

function start($) {
  r = round($, 12, { set: "spell", call: "jumble", hud: ["cyan", "white"] });
  text = word(3 + min(2, r.level));
  do tiles = shuffle([...text]).map((ch, i) => ({ ch, tint: i, to: -1, at: 0, shook: -9 }));
  while (tiles.map((t) => t.ch).join("") === text); // Never handed over already spelled.
  placed = misses = 0;
  console.log(`🥁 jumble: ${text}`); // The word, for anything that plays along.
}

const slots = (st) => row(st, text.length, top(st), 13);
const blocks = (st) => shelf(st, text.length).map((b, i) => ({ ...b, ch: tiles[i].ch, gone: tiles[i].to >= 0 }));

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), b = r.beat;
  scene(st, r);
  const places = slots(st);
  places.forEach((slot, i) => block(st, text[i], slot, { slot: true })); // The word, pale: what to make.
  blocks(st).forEach((box, i) => {
    const tile = tiles[i];
    if (tile.to < 0) return block(st, tile.ch, { ...box, x: box.x + whole(sin((b - tile.shook) * 8 * PI) * (b - tile.shook < 0.5 ? 2 : 0)) }, { tint: tile.tint, lift: !r.result && floor(b * 2) % text.length === i ? 1 : 0 });
    const to = places[tile.to], k = min(1, (b - tile.at) * 3), hop = whole(sin(k * PI) * 6); // Up into its place.
    block(st, tile.ch, { x: box.x + (to.x - box.x) * k, y: box.y + (to.y - box.y) * k - hop, w: box.w + (to.w - box.w) * k, h: box.h + (to.h - box.h) * k }, { tint: tile.tint });
  });
  frame(st, r, r.beat < 0 ? "spell it" : misses ? "careful..." : "tap in order");
}

function act($) {
  const { event: e, sound } = $, at = tap(r, e);
  if (!at) return;
  const st = stage($), boxes = blocks(st);
  // A key stands for the block that is wanted, when two carry its letter.
  const i = at.key ? tiles.findIndex((t) => t.to < 0 && t.ch === at.key) : hit(st, boxes, at);
  if (i < 0) return;
  if (tiles[i].ch !== text[placed]) {
    buzz(sound);
    tiles[i].shook = since(r);
    if (++misses > 1) end(r, false, sound);
    return;
  }
  tiles[i].to = placed;
  tiles[i].at = since(r);
  ding(sound, placed++);
  if (placed === text.length) end(r, true, sound);
}

function sim($) {
  tick(r);
  if (again(r)) return start($);
  if (!r.result && r.beat >= r.beats) end(r, false, $.sound);
}

function meta() {
  return { title: "Jumble", desc: "A word's letters in the wrong order. Tap them in the right one.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
