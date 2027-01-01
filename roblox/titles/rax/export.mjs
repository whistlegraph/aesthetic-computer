// What the room takes from rax: its three faces, as pixels. font_1 is AC's own
// 6 by 10 face, with the arrows of rax's legend and a PlayStation pad's four
// shapes. MatrixChunky8 is the small face of every reading. YWFT Processing
// Bold, 32 tall, is the face of a handle.
// `topic` and `map` are the names the wire goes by, shared with say.mjs.
import { glyphRows } from '../../../rax/handle-font.mjs';
import { glyphs as bold } from '../../../rax/ywft-bold.mjs';
import { glyphs as chunky, ascent } from '../../../system/public/aesthetic.computer/lib/chunky-font.mjs';
import { readFileSync } from 'node:fs';
import { legend } from './legend.mjs'; // (the bottom right's controls, asked of rax: client/Legend.luau)

// The ids of rax's sounds on Roblox (sounds.mjs renders them, ../sound.mjs uploads them).
const heard = JSON.parse(readFileSync(new URL('./sounds.json', import.meta.url), 'utf8'));

const shapes = {
  '△': [0, 4, 4, 10, 10, 17, 31, 0, 0, 0],
  '○': [0, 14, 17, 17, 17, 17, 14, 0, 0, 0],
  '✕': [0, 0, 17, 10, 4, 10, 17, 0, 0, 0],
  '□': [0, 31, 17, 17, 17, 17, 31, 0, 0, 0],
};

// A row of pixels → its runs, [x, y, wide]. `on(x)` says whether a pixel is lit.
function runs(rows, wide, on) {
  const out = [];
  rows.forEach((row, y) => {
    for (let x = 0; x < wide; x++) {
      if (!on(row, x)) continue;
      const from = x;
      while (x + 1 < wide && on(row, x + 1)) x++;
      out.push([from, y, x - from + 1]);
    }
  });
  return out;
}
const each = (glyphs, make) => Object.fromEntries(Object.entries(glyphs).map(([char, glyph]) => [char, make(glyph)]));

export const baked = () => ({
  topic: 'rax', map: 'rax',
  legend: legend(),
  sounds: Object.fromEntries(Object.entries(heard).map(([name, { id }]) => [name, `rbxassetid://${id}`])),
  // Bit 1 is the left column.
  font: each({ ...glyphRows, ...shapes }, rows => runs(rows, 8, (row, x) => (row >> x) & 1)),
  // [advance, runs]. Rows are bytes with the left column highest, and stand on the face's baseline.
  small: each(chunky, ([wide, high, left, up, advance, rows]) =>
    [advance, runs(rows, wide, (row, x) => row & (0x80 >> x)).map(([x, y, w]) => [x + left, y + ascent - up - high, w])]),
  // [advance, left, runs]
  bold: each(bold, ([advance, left, rows]) => [advance, left, runs(rows, rows[0].length, (row, x) => row[x] === '#')]),
});
