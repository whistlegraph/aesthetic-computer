// 🔤 Writes the GNU Unifont pixels for Rax labels and the mirror hint.
// The ASCII rows come from roblox/shared/build-unifont.mjs.
//   node rax/bin/unifont-font.mjs
import { readFile, writeFile } from 'node:fs/promises';

const source = await readFile(new URL('../../roblox/shared/Unifont.luau', import.meta.url), 'utf8');
const glyphs = {};
const rowsOf = (hex, stride) => Array.from({ length: 16 }, (_, r) =>
  parseInt(hex.slice(r * stride, (r + 1) * stride), 16));
for (let code = 0x20; code <= 0x7e; code++) {
  const hex = source.match(new RegExp(`^${code.toString(16).toUpperCase().padStart(4, '0')}:([0-9A-F]+)$`, 'm'))?.[1];
  if (!hex || hex.length !== 32) throw Error(`no 8x16 glyph for ${code}`);
  glyphs[String.fromCharCode(code)] = rowsOf(hex, 2);
}
// U+1FA9E is outside the shared BMP font. Keep its one 16×16 row set here
// so rebuilding stays offline. GNU Unifont 17.0.05, SIL OFL 1.1
// https://unifoundry.com/pub/unifont/unifont-17.0.05/font-builds/unifont_upper-17.0.05.hex.gz
glyphs['🪞'] = rowsOf('000003C006600CB009101A18308C310C320C300C181818180C30066003C00000', 4);
const body = Object.entries(glyphs).map(([ch, rows]) => `  ${JSON.stringify(ch)}: [${rows.join(',')}],`).join('\n');
await writeFile(new URL('../unifont.mjs', import.meta.url), `// 🔤 GNU Unifont 17.0.05, printable ASCII (8×16) and 🪞 (16×16), MSB leftmost.
// Copyright Unifont contributors, SIL OFL 1.1 (system/public/aesel/UNIFONT-OFL-1.1.txt).
// Made by rax/bin/unifont-font.mjs: run it again rather than editing these.
export const HEIGHT = 16, BASELINE = 14; // (the baseline's row from the top)
export const glyphs = {
${body}
};
// One line: each letter's pixels as [x, y] (y down from the line's top) and the line's width.
// \`cells\` gives every letter its whole cell, as a code is set on the page that types it.
export function unifontLine(text, cells = false) {
  let pen = 0;
  const letters = Array.from(String(text).replaceAll('🪞\\uFE0F', '🪞'), (ch) => {
    const rows = glyphs[ch] || glyphs['?'], pixels = [];
    const width = ch === '🪞' ? 16 : 8;
    let right = 0;
    rows.forEach((bits, r) => { for (let c = 0; c < width; c++) if (bits & (1 << (width - 1 - c))) { pixels.push([pen + c, r]); right = Math.max(right, c + 1); } });
    pixels.left = pen;
    pen += cells ? width : ch === ' ' ? 5 : right + 1; // (set close, by each letter's own ink)
    return pixels;
  });
  return { letters, width: cells ? pen : Math.max(0, pen - 1) };
}
`);
console.log(Object.keys(glyphs).length, 'glyphs');
