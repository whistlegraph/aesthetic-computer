// onebut-spell, 26.12.28
// The spelling set: its words, the taps its games are played with, where
// their blocks stand, and what is heard: a note and the letter's name for
// each block tapped, and the word when the round is over. These games are
// tapped, not timed: a finger on the block, or the letter's key. They are
// drawn by spell-ink.

import { since, tick } from "./onebut.mjs?v=5d0a3825d9dd";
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

// 🗣️ The voice (lib/onebut-said.mjs): a reel of the letters' names and a
// reel of the words. `hear` fetches them as a game opens; a game still plays
// if they never come.
const reels = {};
export function hear({ net }) {
  for (const [name, reel] of Object.entries(said)) reels[name] ??= net?.preload?.(reel.file).then((id) => (reels[name] = { id })).catch(() => (reels[name] = undefined));
}
function voice(sound, name, key, volume) {
  const reel = said[name], line = reel?.lines[key], id = reels[name]?.id;
  if (!line || !id) return;
  console.log(`🗣️ ${key}`);
  return sound.play?.(id, { from: line[0] / reel.length, to: line[1] / reel.length, volume });
}
// The name of a letter, as its block is tapped.
export const letter = (sound, ch) => voice(sound, "letters", ch, 1);
// The word the round was about, said `beats` after its result. `step` is the round's `tick`, and says it when it is due.
export const name = (r, word, beats = 1.4) => (r.naming = { word, at: since(r) + beats });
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
// is played. Its top, and where Dot begins on the right of it.
export const top = ({ floor: f }) => f - 45;
export const beside = ({ W }) => W - 24;
// The blocks to tap, `n` of them: laid on the desk where it is deep (a
// phone held upright), and stood on its edge, left of Dot, where it is not.
export function shelf(st, n, most = 18) {
  const { H, floor: f } = st;
  if (H - f >= most + 40) return row(st, n, f + 5, most);
  return row(st, n, 0, most, beside(st)).map((b) => ({ ...b, y: f - b.h }));
}
