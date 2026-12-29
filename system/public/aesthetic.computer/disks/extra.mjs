// Extra, 26.12.28
// A word with a letter too many squeezed into it. Tap the letter that does
// not belong and the rest close up. One tap.

import { after, again, end, leave, round, since } from "../lib/onebut.mjs?v=5d0a3825d9dd";
import { stage } from "../lib/onebut-art.mjs?v=0c3806a49cd8";
import { beside, buzz, ding, hear, hit, known, letter, name, odd, pick, row, step, tap, top, word } from "../lib/onebut-spell.mjs?v=bc83df108164";
import { block, enter, frame, page, point, pow, scene } from "../lib/spell-ink.mjs?v=97d7e5be921e";

const { floor, min, random, sin, PI } = Math;
let r, text, mixed, where, took;

function start($) {
  r = round($, 10, { set: "spell", call: "extra", hud: ["lime", "white"] });
  hear($);
  // An odd letter the word does not have, put in where no other letter could come out and leave a word.
  for (let tries = 0; tries < 40; tries++) {
    text = word(4 + min(1, r.level));
    const more = pick([...odd].filter((c) => !text.includes(c)));
    where = 1 + floor(random() * (text.length - 1));
    mixed = text.slice(0, where) + more + text.slice(where);
    if (![...mixed].some((_, i) => i !== where && known(mixed.slice(0, i) + mixed.slice(i + 1)))) break;
  }
  took = null; // { i, at }
  console.log(`🥁 extra: ${mixed[where]}`); // The answer, for anything that plays along.
}

const blocks = (st) => row(st, mixed.length, top(st) + 3, 18, beside(st)).map((b, i) => ({ ...b, ch: mixed[i] }));

function boot($) {
  enter($);
  start($);
}

function paint($) {
  const st = page($), b = r.beat, won = r.result === "win", lost = r.result === "lose", t = after(r);
  scene(st, r);
  const boxes = blocks(st), k = won ? min(1, t * 3) : 0, shut = (boxes[0].w + 2) / 2;
  boxes.forEach((box, i) => {
    const mine = took?.i === i, bob = r.result ? 0 : sin((b + i * 0.4) * PI) + 1;
    if (i === where && won) return; // Drawn last, over the others, on its way out.
    const shake = mine && lost && t < 0.5 ? sin(b * 8 * PI) * 2 * (1 - t * 2) : 0;
    block(st, box.ch, { ...box, x: box.x + (i < where ? shut : -shut) * k + shake }, // The rest close up.
      { tint: i, hover: !r.result, glow: lost && i === where && floor(b * 2) % 2 === 0, lift: bob, turn: sin(b * PI + i * 1.7) * 0.04, pop: mine ? b - took.at : -1 });
  });
  if (won && t < 1.2) block(st, mixed[where], { ...boxes[where], x: boxes[where].x + t * 16, y: boxes[where].y - sin(min(1, t) * PI) * 20 - t * 8 }, { tint: where, turn: t * 9, fade: 1 - t / 1.2 });
  frame(st, r, r.beat < 0 ? "one too many" : "pop the extra letter");
}

function act($) {
  point($);
  const { event: e, sound } = $, at = tap(r, e);
  if (!at || took) return;
  const st = stage($), boxes = blocks(st), i = hit(st, boxes, at);
  if (i < 0) return pow(st, at, null);
  took = { i, at: since(r) };
  pow(st, at, boxes[i], i === where ? "good" : "bad", mixed[i]);
  letter(sound, mixed[i]);
  if (i === where) ding(sound, 5);
  else buzz(sound);
  end(r, i === where, sound);
  name(r, text);
}

function sim($) {
  step(r, $.sound);
  if (again(r)) return start($);
  if (!r.result && r.beat >= r.beats) end(r, false, $.sound), name(r, text);
}

function meta() {
  return { title: "Extra", desc: "A word with one letter too many. Tap the letter that does not belong.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
