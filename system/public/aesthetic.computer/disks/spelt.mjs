// Spelt, 26.12.28
// One word on three cards, spelled right on one of them. Tap that one, or
// press 1, 2 or 3. One tap.

import { again, end, leave, round, since } from "../lib/onebut.mjs?v=5d0a3825d9dd";
import { stage } from "../lib/onebut-art.mjs?v=0c3806a49cd8";
import { beside, buzz, ding, hear, hit, name, pick, shuffle, step, tap, top, tricky } from "../lib/onebut-spell.mjs?v=bc83df108164";
import { card, enter, frame, page, point, pow, scene } from "../lib/spell-ink.mjs?v=97d7e5be921e";

const { floor, max, min, round: whole, sin, PI } = Math;
let r, right, cards, took;

function start($) {
  r = round($, 10, { set: "spell", call: "spelt", hud: ["gold", "white"] });
  hear($);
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
  enter($);
  start($);
}

function paint($) {
  const st = page($), b = r.beat, lost = r.result === "lose";
  scene(st, r);
  boxes(st).forEach((box, i) => {
    const mine = took?.i === i, good = cards[i] === right, since = mine ? b - took.at : -1;
    const shake = mine && lost && since < 0.5 ? sin(b * 8 * PI) * 2 * (1 - since * 2) : 0, bob = r.result ? 0 : floor(b) % 3 === i ? -1 : 0;
    card(st, cards[i], box.x + shake, box.y + bob, box.w, box.h, {
      paper: r.result && good ? "#d5ffd9" : mine && lost ? "#ffd9de" : undefined, faint: !!r.result && !good && !mine,
      mark: r.result && (good || mine) ? good : undefined, pop: since, hover: !r.result, turn: r.result ? 0 : sin(b * PI + i * 2) * 0.012,
    });
  });
  frame(st, r, r.beat < 0 ? "spelled right?" : "tap the right one");
}

function act($) {
  point($);
  const { event: e, sound } = $, at = tap(r, e);
  if (!at || took) return;
  const st = stage($), all = boxes(st), i = hit(st, all, at);
  if (i < 0) return pow(st, at, null);
  const good = cards[i] === right;
  took = { i, at: since(r) };
  pow(st, at, all[i], good ? "good" : "bad");
  if (good) ding(sound, 6);
  else buzz(sound);
  end(r, good, sound);
  name(r, right, 1.2);
}

function sim($) {
  step(r, $.sound);
  if (again(r)) return start($);
  if (!r.result && r.beat >= r.beats) end(r, false, $.sound), name(r, right);
}

function meta() {
  return { title: "Spelt", desc: "One word spelled three ways. Tap the one spelled right.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
