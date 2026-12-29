// onebut-spell, 26.12.28
// The spelling set: a sheet of ruled paper for a sky, a desk for a floor, and
// Dot the bookworm, who lives in the apple. Here too are its words, and the
// letter blocks its games are played with. These games are tapped, not
// timed: a finger on the block, or the letter's key.

import { since } from "./onebut.mjs?v=6b958c1bf03e";
import { bark, cream, hash, leaf, moss, oval, plum, rose, white } from "./onebut-art.mjs?v=0c3806a49cd8";
import { set, type } from "./onebut-type.mjs?v=27888a5863ed";

const { floor, max, min, random, round, sin, PI } = Math;

// 📖 The words: plain things, each spelled the one way.
const words = {
  3: "cat dog sun hat bug cup pig bed fox jam bus pen map net owl key toy egg ant bee cow hen jar leg mud nut pan rug web zip",
  4: "frog fish cake bird tree ship bell drum kite leaf snow bear duck milk book hand lamp nose ring sock wave moon star boat coin door fork goat king lion nest pond rope seed tent worm",
  5: "apple cloud grape heart house lemon mouse piano robot smile tiger train water zebra bread chair clock horse juice plant queen snake spoon truck whale",
};
for (const n in words) words[n] = words[n].split(" ");
const all = new Set(Object.values(words).flat());
// Words that are often spelled wrong, each with two ways it is.
export const tricky = [
  ["friend", "freind", "frend"], ["because", "becuase", "becaus"], ["people", "peple", "poeple"], ["little", "littel", "litle"],
  ["school", "scool", "shcool"], ["again", "agian", "agen"], ["said", "sed", "siad"], ["which", "wich", "whitch"],
  ["would", "woud", "wuold"], ["every", "evry", "evrey"], ["many", "meny", "mnay"], ["water", "wator", "watre"],
  ["beautiful", "beutiful", "beautifull"], ["different", "diffrent", "diferent"], ["together", "togehter", "togather"],
  ["tomorrow", "tommorow", "tomorow"], ["animal", "animul", "aminal"], ["enough", "enuff", "enoguh"], ["thought", "thot", "thougt"],
  ["laugh", "laff", "luagh"], ["answer", "anser", "awnser"], ["island", "iland", "ilsand"], ["believe", "beleive", "belive"],
  ["weird", "wierd", "weerd"], ["really", "realy", "raelly"], ["pretty", "prety", "pritty"], ["orange", "ornge", "oragne"],
  ["purple", "purpel", "pruple"], ["yellow", "yelow", "yello"], ["minute", "minit", "minut"],
];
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
export const ding = (sound, i = 0) => sound.synth({ type: "harp", tone: scale[min(i, scale.length - 1)], duration: 0.3, volume: 0.42 });
export const buzz = (sound) => sound.synth({ type: "square", tone: 98, slide: 82, duration: 0.14, attack: 0.002, decay: 0.5, volume: 0.13 });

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

// One letter, or a word, in the announcer's alphabet: its middle at `cx, cy`
// in screen pixels, `k` pixels to a pixel of it.
export function letters({ ink }, text, cx, cy, k, color) {
  const box = (c, x, y, w, h) => ink(c).box(x, y, w, h);
  type(box, set(String(text), 1e5, 1e5, k, k), round(cx), round(cy - 3.5 * k), { edge: color, plain: color, rim: 0 });
}

const faces = [[255, 132, 164], [135, 207, 242], [255, 207, 82], [126, 218, 140], [196, 172, 240]];
const shade = (c, k) => c.map((v) => max(0, min(255, round(v * k))));
// A letter block on `b` ({ x, y, w, h } in units). `tint` picks its color;
// `slot` draws the pale place a block goes; `lift` raises it.
export function block(st, ch, b, { tint = 0, slot = false, lift = 0, glow = false } = {}) {
  const { r, s } = st, x = round(b.x), y = round(b.y - lift), c = slot ? [238, 230, 214] : faces[tint % faces.length];
  r(slot ? [196, 184, 170] : plum, x - 1, y - 1, b.w + 2, b.h + (slot ? 2 : 3));
  r(c, x, y, b.w, b.h);
  if (!slot) {
    r(shade(c, 1.25), x, y, b.w, 2);
    r(shade(c, 0.8), x, y + b.h - 2, b.w, 2);
    r(white, x + 1, y + 1, 2, 1);
  }
  if (glow) r([255, 255, 255, 110], x, y, b.w, b.h);
  if (ch) letters(st, ch, (x + b.w / 2) * s, (y + b.h / 2) * s, max(1, floor((b.h - 4) / 7)) * s, slot ? [150, 138, 150] : plum);
}

// A card with a word on it, `w` by `h` units, its top left at `x, y`.
export function card(st, text, x, y, w, h, { paper = white, color = plum } = {}) {
  const { r, s } = st, fit = set(String(text), (w - 4) * s, (h - 4) * s, 4 * s, s);
  r(plum, x - 1, y - 1, w + 2, h + 3);
  r(paper, x, y, w, h);
  r(shade(paper, 0.9), x, y + h - 1, w, 1);
  const box = (c, bx, by, bw, bh) => st.ink(c).box(bx, by, bw, bh);
  type(box, fit, round((x + w / 2) * s), round((y + h / 2) * s - fit.h / 2), { edge: color, plain: color, rim: 0 });
}

// 📄 The page and the desk.
export function backdrop({ r, W, H, floor: f }) {
  r([255, 250, 232], 0, 0, W, f);
  for (let y = 9; y < f; y += 7) r([186, 220, 242], 0, y, W);
  r([246, 160, 170], 9, 0, 1, f);
  for (let y = 16; y < f - 6; y += 24) oval(r, [226, 216, 200], 4, y, 2, 2); // The holes punched down its edge.
  r([206, 150, 108], 0, f, W, H - f);
  r([236, 190, 146], 0, f, W, 2);
  for (let i = 0; i < 9; i++) r([180, 124, 90], round(hash(i) * W), f + 5 + round(hash(i + 30) * max(1, H - f - 10)), 6 + (i % 3) * 3, 1);
}

// The page, the desk, and Dot at the right of it, glad or sorry with the round.
export function scene(st, r) {
  backdrop(st);
  mascot(st.r, st.W - 13, st.floor, { look: r.result === "win" ? "joy" : r.result === "lose" ? "dizzy" : "open", wave: r.beat });
}
// 🐛 Dot, up out of the top of the apple. `x, y` is where the apple sits.
export function mascot(r, x, y, { look = "open", wave = 0 } = {}) {
  x = round(x);
  y = round(y);
  const up = round(sin(wave * PI) * (look === "joy" ? 2 : 1)) + (look === "dizzy" ? -2 : 0);
  oval(r, plum, x, y - 8, 10, 9);
  oval(r, rose, x, y - 8, 9, 8);
  oval(r, [244, 124, 140], x - 2, y - 9, 6, 5);
  r(white, x - 6, y - 13, 2, 3);
  r(bark, x - 5, y - 19, 2, 3);
  oval(r, moss, x - 8, y - 19, 3, 2);
  const hx = x + 3, hy = y - 24 - up;
  r(plum, hx - 4, hy + 4, 8, 6 + up);
  r(leaf, hx - 3, hy + 4, 6, 6 + up);
  r(moss, hx - 3, hy + 8, 6, 1);
  oval(r, plum, hx, hy, 7, 6);
  oval(r, leaf, hx, hy, 6, 5);
  r(white, hx - 4, hy - 4, 2, 1);
  for (const d of [-1, 1]) { // Round glasses.
    const ex = hx + d * 3;
    r(plum, ex - 2, hy - 2, 4, 4);
    r(look === "dizzy" ? cream : white, ex - 1, hy - 1, 2, 2);
    if (look === "joy") r(plum, ex - 1, hy, 2, 1);
    else if (look !== "dizzy") r(plum, ex - (d < 0 ? 0 : 1), hy - (look === "wow" ? 1 : 0), 1, 1);
  }
  r(plum, hx - 1, hy - 1, 2, 1);
  if (look === "joy") r(plum, hx - 2, hy + 3, 4, 1), r(rose, hx - 1, hy + 4, 2, 1);
  else if (look === "wow" || look === "dizzy") r(plum, hx - 1, hy + 3, 2, 2);
  else r(plum, hx - 1, hy + 3, 2, 1);
}
