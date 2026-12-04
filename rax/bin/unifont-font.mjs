// 🔤 Writes rax/unifont.mjs: GNU Unifont's printable ASCII as pixel rows, for
// the $labels on things that come near (view.mjs codeTags). Read from the
// Unifont 17.0.05 hex kept in roblox/shared/Unifont.luau (built by
// roblox/shared/build-unifont.mjs); no download.
//   node rax/bin/unifont-font.mjs
import { readFile, writeFile } from 'node:fs/promises';

const source = await readFile(new URL('../../roblox/shared/Unifont.luau', import.meta.url), 'utf8');
const glyphs = {};
for (let code = 0x20; code <= 0x7e; code++) {
  const hex = source.match(new RegExp(`^${code.toString(16).toUpperCase().padStart(4, '0')}:([0-9A-F]+)$`, 'm'))?.[1];
  if (!hex || hex.length !== 32) throw Error(`no 8x16 glyph for ${code}`);
  glyphs[String.fromCharCode(code)] = Array.from({ length: 16 }, (_, r) => parseInt(hex.slice(r * 2, r * 2 + 2), 16));
}
const body = Object.entries(glyphs).map(([ch, rows]) => `  ${JSON.stringify(ch)}: [${rows.join(',')}],`).join('\n');
await writeFile(new URL('../unifont.mjs', import.meta.url), `// 🔤 GNU Unifont 17.0.05, printable ASCII, 8 by 16: sixteen rows top to bottom, MSB leftmost.
// Copyright Unifont contributors, SIL OFL 1.1 (system/public/aesel/UNIFONT-OFL-1.1.txt).
// Made by rax/bin/unifont-font.mjs: run it again rather than editing these.
export const HEIGHT = 16, BASELINE = 14; // (the baseline's row from the top)
export const glyphs = {
${body}
};
// One line: each letter's pixels as [x, y] (y down from the line's top) and the line's width.
export function unifontLine(text) {
  let pen = 0;
  const letters = Array.from(String(text), (ch) => {
    const rows = glyphs[ch] || glyphs['?'], pixels = [];
    let right = 0;
    rows.forEach((bits, r) => { for (let c = 0; c < 8; c++) if (bits & (128 >> c)) { pixels.push([pen + c, r]); right = Math.max(right, c + 1); } });
    pixels.left = pen;
    pen += ch === ' ' ? 5 : right + 1; // (set close, by each letter's own ink)
    return pixels;
  });
  return { letters, width: Math.max(0, pen - 1) };
}
`);
console.log(Object.keys(glyphs).length, 'glyphs');
