// 🔤 Writes rax/ywft-bold.mjs: YWFT Processing Bold, AC's own typeface, as
// pixels at one size, for the big words in rax (a handle arriving, a
// countdown). Drawn once in Chrome from system/public/type/webfonts and kept
// as data, as chunky-font.mjs keeps MatrixChunky8.
//   node rax/bin/ywft-font.mjs [px]
import { chromium } from 'playwright';
import { readFile, writeFile } from 'node:fs/promises';

const PX = Number(process.argv[2] || 16);
const CHARS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789@._-!?:,\'+#$%&()/ ';
const font = (await readFile(new URL('../../system/public/type/webfonts/ywft-processing-bold.ttf', import.meta.url))).toString('base64');
const browser = await chromium.launch({ channel: 'chrome', headless: true });
try {
  const page = await browser.newPage();
  await page.setContent(`<style>@font-face{font-family:Y;src:url(data:font/ttf;base64,${font})}</style><span style="font-family:Y">x</span>`);
  await page.evaluate(() => document.fonts.ready);
  const glyphs = await page.evaluate(({ PX, CHARS }) => {
    const S = PX * 3, cv = document.createElement('canvas');
    cv.width = cv.height = S;
    const g = cv.getContext('2d', { willReadFrequently: true });
    g.font = `${PX}px Y`;
    g.textBaseline = 'alphabetic';
    const base = PX * 2; // (the baseline's row in the scratch canvas)
    const out = {};
    let top = S, bottom = 0;
    const raw = {};
    for (const ch of CHARS) {
      g.clearRect(0, 0, S, S);
      g.fillStyle = '#000';
      g.fillText(ch, PX / 2, base);
      const { data } = g.getImageData(0, 0, S, S);
      const on = [];
      for (let y = 0; y < S; y++) for (let x = 0; x < S; x++) if (data[(y * S + x) * 4 + 3] >= 128) { on.push([x - PX / 2, y]); top = Math.min(top, y); bottom = Math.max(bottom, y); }
      raw[ch] = { on, advance: Math.round(g.measureText(ch).width) };
    }
    for (const ch of CHARS) {
      const { on, advance } = raw[ch];
      const left = on.length ? Math.min(...on.map(p => p[0])) : 0, right = on.length ? Math.max(...on.map(p => p[0])) : -1;
      const rows = [];
      for (let y = top; y <= bottom; y++) {
        let row = '';
        for (let x = left; x <= right; x++) row += on.some(p => p[0] === x && p[1] === y) ? '#' : '.';
        rows.push(row);
      }
      out[ch] = [advance, left, rows];
    }
    return { glyphs: out, height: bottom - top + 1, baseline: base - top };
  }, { PX, CHARS });
  const body = Object.entries(glyphs.glyphs).map(([ch, [advance, left, rows]]) => `  ${JSON.stringify(ch)}: [${advance}, ${left}, ${JSON.stringify(rows.map(r => r || ''))}],`).join('\n');
  await writeFile(new URL('../ywft-bold.mjs', import.meta.url), `// 🔤 YWFT Processing Bold at ${PX} px, as pixels: [advance, left, rows top to bottom ('#' on)].
// Made by rax/bin/ywft-font.mjs from system/public/type/webfonts: run it again rather than editing these.
export const HEIGHT = ${glyphs.height}, BASELINE = ${glyphs.baseline}; // (rows from the top of the tallest letter; the baseline's row)
export const glyphs = {
${body}
};
// One line: each letter's pixels as [x, y] (y up from the line's foot) and the line's width, as view.mjs chunkyLine gives them.
export function ywftLine(text) {
  let pen = 0;
  const letters = Array.from(String(text), (ch) => {
    const [advance, left, rows] = glyphs[ch] || glyphs['?'];
    const pixels = [];
    rows.forEach((row, r) => { for (let c = 0; c < row.length; c++) if (row[c] === '#') pixels.push([pen + left + c, HEIGHT - 1 - r]); });
    pen += advance + 1;
    return pixels;
  });
  return { letters, width: Math.max(0, pen - 1) };
}
`);
  console.log(Object.keys(glyphs.glyphs).length, 'glyphs,', glyphs.height, 'rows');
} finally { await browser.close(); }
