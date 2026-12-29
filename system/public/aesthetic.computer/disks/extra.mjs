// Extra, 26.12.28
// A word with a letter too many squeezed into it. Tap the letter that does
// not belong and the rest close up. One tap.

import { after, again, end, leave, round, since, tick } from "../lib/onebut.mjs?v=91e0b3a3a976";
import { frame, stage } from "../lib/onebut-art.mjs?v=8b628457a053";
import { beside, block, buzz, ding, hit, known, odd, pick, row, scene, tap, top, word } from "../lib/onebut-spell.mjs?v=06ebbd156b7b";

const { floor, min, random, round: whole, sin, PI } = Math;
let r, text, mixed, where, took;

function start($) {
  r = round($, 10, { set: "spell", call: "extra", hud: ["lime", "white"] });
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
  start($);
}

function paint($) {
  const st = stage($), b = r.beat, won = r.result === "win", lost = r.result === "lose", t = after(r);
  scene(st, r);
  const boxes = blocks(st), k = won ? min(1, t * 3) : 0, shut = (boxes[0].w + 2) / 2;
  boxes.forEach((box, i) => {
    const mine = took?.i === i;
    if (i === where && won) return k < 1 && block(st, box.ch, { ...box, y: box.y - whole(k * 14) }, { tint: i, glow: true }); // Up and away.
    const x = box.x + (i < where ? shut : -shut) * k; // The rest close up.
    block(st, box.ch, { ...box, x: x + (mine && lost ? whole(sin(b * 8 * PI) * (t < 0.5 ? 2 : 0)) : 0) }, { tint: i, glow: lost && i === where && floor(b * 2) % 2 === 0, lift: r.result ? 0 : whole(sin((b + i * 0.4) * PI) + 1) });
  });
  frame(st, r, r.beat < 0 ? "one too many" : "pop the extra letter");
}

function act($) {
  const { event: e, sound } = $, at = tap(r, e);
  if (!at || took) return;
  const st = stage($), i = hit(st, blocks(st), at);
  if (i < 0) return;
  took = { i, at: since(r) };
  if (i === where) ding(sound, 5);
  else buzz(sound);
  end(r, i === where, sound);
}

function sim($) {
  tick(r);
  if (again(r)) return start($);
  if (!r.result && r.beat >= r.beats) end(r, false, $.sound);
}

function meta() {
  return { title: "Extra", desc: "A word with one letter too many. Tap the letter that does not belong.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
