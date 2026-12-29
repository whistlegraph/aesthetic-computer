// Spelt, 26.12.28
// One word on three cards, spelled right on one of them. Tap that one, or
// press 1, 2 or 3. One tap.

import { again, end, leave, round, since, tick } from "../lib/onebut.mjs?v=6b958c1bf03e";
import { frame, stage } from "../lib/onebut-art.mjs?v=0c3806a49cd8";
import { beside, buzz, card, ding, hit, pick, scene, shuffle, tap, top, tricky } from "../lib/onebut-spell.mjs?v=b5fb4857f6f2";

const { floor, max, min, round: whole, sin, PI } = Math;
let r, right, cards, took;

function start($) {
  r = round($, 10, { set: "spell", call: "spelt", hud: ["gold", "white"] });
  const [good, ...wrong] = pick(tricky);
  right = good;
  cards = shuffle([good, ...wrong]);
  took = null; // { i, at }
  console.log(`🥁 spelt: ${cards.indexOf(right) + 1} ${right}`); // The answer, for anything that plays along.
}

// Three cards down the page, left of Dot.
function boxes(st) {
  const h = 11, w = min(88, beside(st) - 6), x = max(3, min(whole((st.W - w) / 2), beside(st) - 3 - w));
  return cards.map((text, i) => ({ x, y: top(st) + i * (h + 4), w, h, ch: String(i + 1) }));
}

function boot($) {
  start($);
}

function paint($) {
  const st = stage($), b = r.beat, lost = r.result === "lose";
  scene(st, r);
  boxes(st).forEach((box, i) => {
    const mine = took?.i === i, good = cards[i] === right, shake = mine && lost && b - took.at < 0.5 ? whole(sin(b * 8 * PI) * 2) : 0;
    const bob = r.result ? 0 : floor(b) % 3 === i ? -1 : 0;
    card(st, cards[i], box.x + shake, box.y + bob, box.w, box.h, { paper: r.result && good ? [214, 255, 214] : mine && lost ? [255, 214, 220] : [255, 255, 255], color: r.result && !good ? [170, 150, 170] : undefined });
  });
  frame(st, r, r.beat < 0 ? "spelled right?" : "tap the right one");
}

function act($) {
  const { event: e, sound } = $, at = tap(r, e);
  if (!at || took) return;
  const st = stage($), i = hit(st, boxes(st), at);
  if (i < 0) return;
  took = { i, at: since(r) };
  if (cards[i] === right) ding(sound, 6);
  else buzz(sound);
  end(r, cards[i] === right, sound);
}

function sim($) {
  tick(r);
  if (again(r)) return start($);
  if (!r.result && r.beat >= r.beats) end(r, false, $.sound);
}

function meta() {
  return { title: "Spelt", desc: "One word spelled three ways. Tap the one spelled right.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
