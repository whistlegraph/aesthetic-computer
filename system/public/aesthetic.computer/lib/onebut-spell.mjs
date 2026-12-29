// onebut-spell, 26.12.28
// The spelling set: its words, the taps its games are played with, where
// their blocks stand, and what is heard: a note and the letter's name for
// each block tapped, and the word when the round is over. These games are
// tapped, not timed: a finger on the block, or the letter's key. They are
// drawn by spell-ink.

import { end, since, tick } from "./onebut.mjs?v=ff91a91c3fb8";
import { beatMs, hush } from "./merry-tune.mjs?v=b89bda250ad3";
import { said } from "./onebut-said.mjs?v=02f995533413";
import { all, tricky, words } from "./spell-words.mjs?v=eb4d0a6d6b0d";

export { tricky };

const { floor, max, min, random, round } = Math;

export const vowels = "aeiou", consonants = "bcdfghklmnprstw", odd = "jqvxz";
export const pick = (list) => list[floor(random() * list.length)];
export const word = (letters) => pick(words[max(3, min(5, letters))]);
export const known = (text) => all.has(text);
export function shuffle(list) {
  const out = [...list];
  for (let i = out.length - 1; i > 0; i--) {
    const j = floor(random() * (i + 1));
    [out[i], out[j]] = [out[j], out[i]];
  }
  return out;
}

// 👆 A tap that counts: where the finger fell, or the letter key struck.
const keys = "abcdefghijklmnopqrstuvwxyz123";
export function tap(r, e) {
  if (r.result || since(r) < -0.3 || e.repeat) return null;
  if (e.is("touch")) return { x: e.x, y: e.y };
  const key = [...keys].find((k) => e.is(`keyboard:down:${k}`));
  return key ? { key } : null;
}
// Which of `blocks` ({ x, y, w, h } in units) a tap is on: by place, or by
// the letter each carries (`ch`). -1 for none.
export const hit = ({ s }, blocks, at) => blocks.findIndex((b) => !b.gone && (at.key
  ? b.ch === at.key
  : at.x >= (b.x - 1) * s && at.x < (b.x + b.w + 1) * s && at.y >= (b.y - 1) * s && at.y < (b.y + b.h + 2) * s));

// 🎵 A step up G's scale for each letter that lands, and a low blurt for one that does not.
const scale = ["g4", "a4", "b4", "d5", "e5", "g5", "a5", "b5", "d6"];
export const ding = (sound, i = 0) => sound.synth({ type: "harp", tone: scale[min(i, scale.length - 1)], duration: 0.3, volume: 0.3 });
export const buzz = (sound) => sound.synth({ type: "square", tone: 98, slide: 82, duration: 0.14, attack: 0.002, decay: 0.5, volume: 0.13 });
// 🔴 A loss: "uh uh", two low notes, the second lower.
const nope = (sound) => [[147, 0.14], [110, 0.34]].forEach(([tone, wait]) => sound.synth({ type: "square", tone, slide: tone * 0.9, duration: 0.15, attack: 0.002, decay: 0.5, volume: 0.14, at: Date.now() + wait * 1000 }));

// 🗣️ The voice (lib/onebut-said.mjs): a reel of the letters' names and a
// reel of the words. `hear` fetches them as a game opens; a game still plays
// if they never come.
const reels = {};
export function hear({ net }) {
  // Asked for by every piece as it opens: a reel one piece loaded is silent in the next.
  for (const [name, reel] of Object.entries(said)) net?.preload?.(reel.file).then((id) => (reels[name] = { id })).catch(() => {});
}
function voice(sound, name, key, volume) {
  const reel = said[name], line = reel?.lines[key], id = reels[name]?.id;
  if (!line || !id) return;
  console.log(`🗣️ ${key}`);
  hush(line[1] - line[0] + 0.1); // The band is soft under the voice.
  return sound.play?.(id, { from: line[0] / reel.length, to: line[1] / reel.length, volume });
}
// A block tapped says its letter's name. It has the floor: whatever the
// announcer or the ad-lib voice was still singing stops for it, and the
// round's word waits until it is out (`r.busy`).
export function letter(r, sound, ch) {
  const line = said.letters.lines[ch];
  r.line?.kill?.(0.06), r.shout?.kill?.(0.06);
  if (r.said) r.said.till = 0;
  r.tapped = true; // And the ad-lib voice has no more to tell this round (spell-ink's `frame`).
  if (line) r.busy = Date.now() + (line[1] - line[0]) * 1000;
  return voice(sound, "letters", ch, 1);
}
// 🏁 The round is over, and its word is said. A win is cheered with the word
// itself; a loss gets two low notes, Aesel shakes its head (spell-ink), and
// then the word. The announcer sings neither. A run waits for the word. `step` is the round's `tick`, and
// says the word when it is due.
export function finish(r, won, sound, word) {
  const line = said.words.lines[word], long = line ? line[1] - line[0] : 0;
  const wait = won ? max(0.15, ((r.busy || 0) - Date.now()) / 1000 + 0.05) : (1.4 * beatMs) / 1000; // Seconds until the word.
  end(r, won, sound, { sung: false, hold: (wait + long + 0.15) * 1000 }); // The run stays until it is out.
  if (!won) nope(sound);
  r.naming = { word, at: since(r) + (wait * 1000) / beatMs };
}
export function step(r, sound) {
  tick(r);
  if (!r.naming || r.beat < r.naming.at) return;
  voice(sound, "words", r.naming.word, 1);
  r.naming = null;
}

// 🔤 A row of `n` squares across the middle with its top at `y`: how big
// each is, and where each starts, in units. One that would pass `right` is
// made smaller and set to the left of it.
export function row({ W }, n, y, most = 18, right = W) {
  const wide = (size) => n * (size + 2) - 2, fit = (room) => max(7, min(most, floor((room - 4) / n) - 2));
  let size = fit(W), left = round((W - wide(size)) / 2);
  if (left + wide(size) > right) {
    size = fit(right);
    left = max(2, round((right - wide(size)) / 2));
  }
  return Array.from({ length: n }, (_, i) => ({ x: left + i * (size + 2), y, w: size, h: size }));
}
// The page between the word a result is told in and the desk: where a game
// is played. Its top, where Aesel begins on the right of it, and where a row
// of places `size` tall goes: clear of Aesel's ears.
export const top = ({ floor: f }) => f - 45;
export const over = ({ floor: f }, size) => f - 32 - size;
export const beside = ({ W }) => W - 24;
// The blocks to tap, `n` of them: laid on the desk where it is deep (a
// phone held upright), and stood on its edge, left of Aesel, where it is not.
export function shelf(st, n, most = 18) {
  const { H, floor: f } = st;
  if (H - f >= 58) return row(st, n, f + 5, most);
  return row(st, n, 0, most, beside(st)).map((b) => ({ ...b, y: f - b.h }));
}
// One size for the blocks to tap and the places they go to: the largest
// that a row of `places`, a shelf of `taps` and the page over Aesel's ears
// have room for.
export const even = (st, places, taps) => min(row(st, places, 0)[0].w, shelf(st, taps)[0].w, max(9, st.floor - 50));
