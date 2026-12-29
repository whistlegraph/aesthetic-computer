// Drizzle, 26.12.28
// Letters come down the page like rain. A word waits at the top: tap its
// letters out of the rain in order, and each flies up to its place. Three
// wrong letters lose.

import { after, again, crossed, end, leave, round, since } from "../lib/onebut.mjs?v=5d0a3825d9dd";
import { stage } from "../lib/onebut-art.mjs?v=0c3806a49cd8";
import { buzz, consonants, ding, hear, hit, letter, name, pick, row, step, tap, top, vowels, word } from "../lib/onebut-spell.mjs?v=bc83df108164";
import { block, enter, frame, hearts, page, point, pow, scene } from "../lib/spell-ink.mjs?v=97d7e5be921e";

const { floor, max, min, random, round: whole, sin } = Math;
const every = 1, fall = 6; // Beats from one letter to the next, and beats a letter takes to come down.
const columns = 4, lives = 3;
let r, text, drops, placed, misses, sent;

function start($) {
  r = round($, 12, { set: "spell", call: "drizzle", hud: ["skyblue", "white"] });
  hear($);
  text = word(3 + (r.level > 1 ? 1 : 0));
  drops = []; // { ch, col, born, to, at }: `to` is the place in the word it was caught for.
  placed = misses = sent = 0;
  console.log(`🥁 drizzle: ${text}`); // The word, for anything that plays along.
}

// Every other letter is the one that is wanted; between them, one that is not.
function send(born) {
  const want = text[placed], others = [...vowels, ...consonants].filter((c) => c !== want);
  const col = (drops.at(-1)?.col ?? floor(random() * columns)) + 1 + floor(random() * (columns - 1));
  drops.push({ ch: sent % 2 ? pick(others) : want, col: col % columns, born, to: -1, at: 0, tint: sent });
  sent++;
}

const high = 7, rain = 21; // Units down the page: the word's row, and where the rain starts.
// The word waits up top; a result brings it down the page, out from under what is said of it.
const slots = (st) => row(st, text.length, whole(high + (r.result ? min(1, after(r) * 3) * (top(st) + 3 - high) : 0)), 11);
// A letter in the rain: where it is on beat `b`.
function place(st, drop, b) {
  const size = max(11, min(18, floor((st.W - 6) / columns) - 6)), lane = (st.W - 4) / columns;
  return { x: 2 + lane * drop.col + (lane - size) / 2, y: rain + ((b - drop.born) / fall) * (st.floor - rain), w: size, h: size, ch: drop.ch, gone: drop.to >= 0 || drop.missed };
}

function boot($) {
  enter($);
  start($);
}

function paint($) {
  const st = page($), b = r.beat, places = slots(st);
  scene(st, r);
  places.forEach((slot, i) => {
    if (i >= placed) block(st, text[i], slot, { slot: true, glow: !r.result && i === placed && floor(b * 2) % 2 === 0 });
  });
  drops.forEach((drop, i) => {
    const box = place(st, drop, b);
    if (drop.missed || (drop.to < 0 && r.result)) return; // The rain stops with the round.
    if (drop.to < 0) {
      if (box.y + box.h < st.floor + 2) block(st, drop.ch, box, { tint: drop.tint, hover: true, turn: sin(b * 2 + i * 1.3) * 0.12 });
      return;
    }
    const to = places[drop.to], from = place(st, drop, drop.at), k = min(1, (b - drop.at) * 3); // Up to its place.
    block(st, drop.ch, { x: from.x + (to.x - from.x) * k, y: from.y + (to.y - from.y) * k, w: from.w + (to.w - from.w) * k, h: from.h + (to.h - from.h) * k }, { tint: drop.tint, pop: b - drop.at });
  });
  hearts(st, lives - misses, lives); // What is left to lose.
  frame(st, r, r.beat < 0 ? "catch the word" : "tap its letters");
}

function act($) {
  point($);
  const { event: e, sound } = $, at = tap(r, e);
  if (!at) return;
  const st = stage($), b = since(r), live = drops.map((drop) => place(st, drop, b));
  // A key takes the wanted letter lowest in the rain.
  const order = live.map((_, i) => i).sort((p, q) => live[q].y - live[p].y);
  const i = order.find((n) => !live[n].gone && live[n].y + live[n].h < st.floor + 2 && hit(st, [live[n]], at) === 0);
  if (i === undefined) return pow(st, at, null);
  const good = drops[i].ch === text[placed];
  pow(st, at, live[i], good ? "good" : "bad", drops[i].ch);
  letter(sound, drops[i].ch);
  if (!good) {
    buzz(sound);
    drops[i].missed = true;
    if (++misses >= lives) end(r, false, sound), name(r, text);
    return;
  }
  drops[i].to = placed;
  drops[i].at = b;
  ding(sound, placed++);
  if (placed === text.length) end(r, true, sound), name(r, text);
}

function sim($) {
  const { sound } = $;
  step(r, sound);
  if (again(r)) return start($);
  if (r.result) return;
  if (r.beat >= 0 && crossed(r, floor(r.beat / every) * every)) send(floor(r.beat / every) * every);
  drops = drops.filter((drop) => drop.to >= 0 || r.beat - drop.born < fall);
  if (r.beat >= r.beats) end(r, false, sound), name(r, text);
}

function meta() {
  return { title: "Drizzle", desc: "Letters come down like rain. Tap a word's letters out of it, in order.", genre: "game" };
}

export { boot, paint, act, sim, leave, meta };
