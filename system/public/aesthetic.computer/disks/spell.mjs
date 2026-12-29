// Spell, 26.12.28
// Word games, tapped. A letter hops out of a word and has to be put back;
// a word's blocks are in the wrong order; a letter too many has to go; one
// spelling in three is right; a word is picked out of a rain of letters.
// One after another on one tune, as the sets of `1buts` go, and a tally
// closes each lap. The words are new every time.
//
// This is the title: five blocks drop in and spell it. A tap starts the run
// (and lets the sound through, where a browser waits for a touch); it
// starts by itself after a while. The voice is fetched meanwhile.

import { ding, hear, hit, letter, row } from "../lib/onebut-spell.mjs?v=02bb9185a5c9";
import { aesel, block, caption, close, enter, GOLD, MILK, page, paper, point, pow } from "../lib/spell-ink.mjs?v=26c2d294feaa";
import { stage } from "../lib/onebut-art.mjs?v=0c3806a49cd8";

const { floor, max, sin, PI } = Math;
const games = "8-gap 8-jumble 8-extra 8-spelt 8-drizzle";
const name = "spell", drop = 0.5, wait = 24; // Beats: from one block landing to the next, and until the run starts by itself.
let born, going, rang;

const beat = () => (performance.now() - born) / 500;
const blocks = (st) => row(st, name.length, st.floor - 58, 22).map((b, i) => ({ ...b, ch: name[i] }));

export function boot($) {
  enter($);
  hear($);
  born = performance.now();
  going = null;
  rang = -1;
}

export function paint($) {
  const st = page($), b = beat(), pop = b - floor(b) < 0.25;
  paper(st, b);
  aesel(st, st.W - 13, st.floor, { look: going ? "joy" : "open", wave: b });
  blocks(st).forEach((box, i) => {
    const landed = b - 1 - i * drop;
    if (landed < -1) return; // Still up out of sight.
    const high = max(0, -landed) ** 2 * 70; // It falls the last beat of the way.
    block(st, box.ch, { ...box, y: box.y - high }, { tint: i, pop: landed, hover: !going && landed > 0, turn: sin(b * PI * 0.5 + i * 1.3) * 0.06, lift: landed > 1 && floor(b) % name.length === i && pop ? 2 : 0 });
  });
  caption(st, going ? "here we go" : "tap to play", { color: going ? GOLD : MILK, hop: (n, w) => (pop && floor(b) % 3 === w ? 0.18 : 0) });
  close(st);
}

export function act($) {
  point($);
  const { event: e, sound } = $, key = e.is("keyboard:down:space") || e.is("keyboard:down:enter");
  if (going || beat() < 0.5 || (!e.is("touch") && !key)) return;
  const st = stage($), all = blocks(st), i = e.is("touch") ? hit(st, all, { x: e.x, y: e.y }) : 2;
  pow(st, key ? {} : { x: e.x, y: e.y }, all[max(0, i)], "good", i < 0 ? "" : name[i]);
  ding(sound, 5);
  if (i >= 0) letter({}, sound, name[i]); // A block tapped says its name on the way in.
  going = performance.now();
}

export function sim({ sound, jump }) {
  const b = beat(), landed = floor((b - 1) / drop);
  if (landed > rang && landed < name.length) ding(sound, (rang = landed)); // A note as each block lands.
  if ((going && performance.now() - going > 700) || b > wait) {
    born = Infinity; // Once.
    jump(`prompt~merryo:wins:tune-spell ${games} 10-tally~!autorun`);
  }
}

export function meta() {
  return { title: "Spell", desc: "Word games, tapped: one after another, on one tune.", genre: "game" };
}
