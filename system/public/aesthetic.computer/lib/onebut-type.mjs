// onebut-type, 26.12.28
// The announcer's letters: a fat pixel alphabet for the one-button games,
// set as large as the screen allows, each syllable lit as it is sung.
// Sizes here are in whatever `box` draws in; onebut-art gives screen pixels.

const { round } = Math;

// Seven rows a letter, a `#` a pixel. A letter is as wide as its rows;
// `thin` is one a single pixel wide, written top to bottom.
const thin = (column) => [...column].join("/");
const letters = {
  a: ".###./#...#/#...#/#####/#...#/#...#/#...#",
  b: "####./#...#/#...#/####./#...#/#...#/####.",
  c: ".###./#...#/#..../#..../#..../#...#/.###.",
  d: "####./#...#/#...#/#...#/#...#/#...#/####.",
  e: "#####/#..../#..../####./#..../#..../#####",
  f: "#####/#..../#..../####./#..../#..../#....",
  g: ".###./#...#/#..../#.###/#...#/#...#/.###.",
  h: "#...#/#...#/#...#/#####/#...#/#...#/#...#",
  i: "###/.#./.#./.#./.#./.#./###",
  j: "..###/...#./...#./...#./...#./#..#./.##..",
  k: "#...#/#..#./#.#../##.../#.#../#..#./#...#",
  l: "#..../#..../#..../#..../#..../#..../#####",
  m: "#...#/##.##/#.#.#/#.#.#/#...#/#...#/#...#",
  n: "#...#/##..#/##..#/#.#.#/#..##/#..##/#...#",
  o: ".###./#...#/#...#/#...#/#...#/#...#/.###.",
  p: "####./#...#/#...#/####./#..../#..../#....",
  q: ".###./#...#/#...#/#...#/#.#.#/#..#./.##.#",
  r: "####./#...#/#...#/####./#.#../#..#./#...#",
  s: ".####/#..../#..../.###./....#/....#/####.",
  t: "#####/..#../..#../..#../..#../..#../..#..",
  u: "#...#/#...#/#...#/#...#/#...#/#...#/.###.",
  v: "#...#/#...#/#...#/#...#/#...#/.#.#./..#..",
  w: "#...#/#...#/#...#/#.#.#/#.#.#/##.##/#...#",
  x: "#...#/#...#/.#.#./..#../.#.#./#...#/#...#",
  y: "#...#/#...#/.#.#./..#../..#../..#../..#..",
  z: "#####/....#/...#./..#../.#.../#..../#####",
  0: ".###./#...#/#..##/#.#.#/##..#/#...#/.###.",
  1: ".#./##./.#./.#./.#./.#./###",
  2: ".###./#...#/....#/...#./..#../.#.../#####",
  3: "####./....#/....#/.###./....#/....#/####.",
  4: "#...#/#...#/#...#/#####/....#/....#/....#",
  5: "#####/#..../####./....#/....#/#...#/.###.",
  6: ".###./#..../#..../####./#...#/#...#/.###.",
  7: "#####/....#/...#./..#../..#../..#../..#..",
  8: ".###./#...#/#...#/.###./#...#/#...#/.###.",
  9: ".###./#...#/#...#/.####/....#/....#/.###.",
  "!": thin("#####.#"),
  "?": ".###./#...#/....#/...#./..#../...../..#..",
  ".": thin("......#"),
  ",": "../../../../../.#/#.",
  "'": thin("##....."),
  ":": thin(".#...#."),
  "-": ".../.../.../###/.../.../...",
};
const glyph = Object.fromEntries(Object.entries(letters).map(([c, rows]) => [c, rows.split("/")]));
const tall = 7, gap = 1, between = 4, lead = 3; // In pixels of a letter: its height, the room after it, between words, between lines.

const wide = (text, k) => [...text].reduce((w, c) => w + ((glyph[c]?.[0].length ?? 2) + gap) * k, -gap * k);

// What is said, as the reels hold it (onebut-calls): [syllable, seconds]
// pairs, a syllable that opens a word carrying the space before it. Plain
// text is one part a word, with no time.
const parted = (say) => (typeof say === "string" ? say.trim().split(/\s+/).map((word, i) => [(i ? " " : "") + word]) : say);

// Words `k` units a pixel, wrapped into lines no wider than `W`, or null
// when a word alone is too wide. A word keeps its syllables together.
function wrap(parts, k, W) {
  const words = [], lines = [];
  for (const [text, at] of parts) {
    if (text[0] === " " || !words.length) words.push({ w: 0, syllables: [] });
    const word = words.at(-1), t = text.trim().toLowerCase(), x = word.w + (word.syllables.length ? gap * k : 0);
    word.syllables.push({ text: t, at, x });
    word.w = x + wide(t, k);
  }
  for (const word of words) {
    if (word.w > W) return null;
    const line = lines.at(-1), x = line && line.w + between * k;
    if (line && x + word.w <= W) line.words.push({ ...word, x }), (line.w = x + word.w);
    else lines.push({ w: word.w, words: [{ ...word, x: 0 }] });
  }
  return lines;
}

// The largest setting of `say` that fits `W` by `H`: { k, lines, h, words },
// with `k` the size of a letter's pixel, from `most` down to `least`. What
// is too much for the room even then is set at `least`, and runs over.
export function set(say, W, H, most = 3, least = 1) {
  const parts = parted(say), high = (lines, k) => (lines.length * (tall + lead) - lead) * k;
  const made = (lines, k) => ({ k, lines, h: high(lines, k), words: lines.reduce((n, line) => n + line.words.length, 0) });
  for (let k = most; k >= least; k--) {
    const lines = wrap(parts, k, W);
    if (lines && (k === least || high(lines, k) <= H)) return made(lines, k);
  }
  return made(wrap(parts, least, Infinity), least);
}

// Draw a setting with its middle at `cx` and its top at `y`, through
// `box(color, x, y, w, h)`. `t` is the seconds since the take began: a
// syllable hops and turns `lit` as it starts, and is `sung` after. A part
// with no time is `plain`, lifted by `lift(word, part)`. Every letter has an
// `edge` a `rim` thick around it, and as much again below: its shadow.
export function type(box, { k, lines }, cx, y, { t, edge, plain, lit = plain, sung = lit, lift = () => 0, rim = 1 }) {
  const boxes = [];
  let n = 0;
  lines.forEach((line, row) => {
    for (const word of line.words) {
      word.syllables.forEach((syl, part) => {
        const age = syl.at === undefined || t === undefined ? null : t - syl.at;
        const up = age === null ? lift(n, part) : age >= 0 && age < 0.16 ? round(2 * k * (1 - age / 0.16)) : 0;
        const c = age === null || age < 0 ? plain : age < 0.28 ? lit : sung;
        let x = round(cx - line.w / 2) + word.x + syl.x;
        for (const ch of syl.text) {
          const rows = glyph[ch];
          rows?.forEach((bits, j) => {
            for (let i = 0; i < bits.length; i++) {
              if (bits[i] !== "#") continue;
              let run = 1;
              while (bits[i + run] === "#") run++;
              boxes.push([c, x + i * k, y + (row * (tall + lead) + j) * k - up, run * k]);
              i += run;
            }
          });
          x += ((rows?.[0].length ?? 2) + gap) * k;
        }
      });
      n++;
    }
  });
  for (const [, x, top, w] of boxes) box(edge, x - rim, top - rim, w + 2 * rim, k + 3 * rim);
  for (const [c, x, top, w] of boxes) box(c, x, top, w, k);
}
