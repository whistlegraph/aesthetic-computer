// 🏳️ Writes rax/flags.mjs: every country's flag as pixels, ten by seven, for
// the name tags (view.mjs). Drawn once from the system's flag emoji in a
// Mac's Chrome (Apple Color Emoji) and kept as data, because a page cannot
// count on drawing them itself: Windows has no flag emoji and an FF1's
// Chromium has no colour emoji at all.
//   node rax/bin/flags.mjs
import { chromium } from 'playwright';
import { writeFile } from 'node:fs/promises';

const W = 10, H = 7;
const browser = await chromium.launch({ channel: 'chrome', headless: true });
try {
  const page = await browser.newPage();
  const flags = await page.evaluate(({ W, H }) => {
    const names = new Intl.DisplayNames(['en'], { type: 'region' });
    const big = document.createElement('canvas');
    big.width = big.height = 200;
    const g = big.getContext('2d', { willReadFrequently: true });
    const out = {};
    for (let a = 65; a <= 90; a++) for (let b = 65; b <= 90; b++) {
      const code = String.fromCharCode(a, b);
      if (names.of(code) === code || ['XX', 'ZZ', 'EU', 'UN', 'EZ', 'QO', 'XA', 'XB'].includes(code)) continue; // (a region the browser knows by name)
      g.clearRect(0, 0, 200, 200);
      g.font = '160px "Apple Color Emoji"';
      g.textBaseline = 'middle';
      g.fillText(String.fromCodePoint(0x1f1a5 + a, 0x1f1a5 + b), 10, 100);
      const { data } = g.getImageData(0, 0, 200, 200);
      // The flag's own box (opaque pixels), less a little at each edge: Apple's flags have rounded corners and a fold.
      let x0 = 200, y0 = 200, x1 = -1, y1 = -1;
      for (let y = 0; y < 200; y++) for (let x = 0; x < 200; x++) if (data[(y * 200 + x) * 4 + 3] > 200) { x0 = Math.min(x0, x); y0 = Math.min(y0, y); x1 = Math.max(x1, x); y1 = Math.max(y1, y); }
      if (x1 < 0) continue;
      const iw = x1 - x0 + 1, ih = y1 - y0 + 1;
      if (ih > iw * 0.95 && !['CH', 'VA', 'NP'].includes(code)) continue; // (two boxed letters, not a flag)
      const ix = x0 + iw * 0.06, iy = y0 + ih * 0.08, sw = iw * 0.88, sh = ih * 0.84;
      let pixels = '';
      for (let r = 0; r < H; r++) for (let c = 0; c < W; c++) {
        // Each pixel the middle of its cell, a few samples averaged: crisp colour fields, not mud at every edge.
        let R = 0, G = 0, B = 0, n = 0;
        for (const fy of [0.35, 0.5, 0.65]) for (const fx of [0.35, 0.5, 0.65]) {
          const x = Math.floor(ix + (c + fx) * sw / W), y = Math.floor(iy + (r + fy) * sh / H), i = (y * 200 + x) * 4;
          if (data[i + 3] < 128) continue;
          R += data[i]; G += data[i + 1]; B += data[i + 2]; n++;
        }
        const hex = (v) => Math.round(v / n / 17).toString(16);
        pixels += n ? hex(R) + hex(G) + hex(B) : 'fff';
      }
      out[code] = pixels;
    }
    return out;
  }, { W, H });
  const lines = Object.entries(flags).map(([code, px]) => `  ${code}: '${px}',`).join('\n');
  await writeFile(new URL('../flags.mjs', import.meta.url), `// 🏳️ Every country's flag, ten by seven pixels, row by row, three hex digits a pixel (#rgb).
// Made by rax/bin/flags.mjs from Apple Color Emoji: run it again rather than editing these.
export const FLAG_W = ${W}, FLAG_H = ${H};
export const FLAGS = {
${lines}
};
// Each pixel of a country's flag (ISO 3166 two letters): f(column, row, 0xrrggbb).
export function flagSquares(code, f) {
  const px = FLAGS[String(code || '').toUpperCase()];
  if (!px) return false;
  for (let i = 0; i < FLAG_W * FLAG_H; i++) f(i % FLAG_W, Math.floor(i / FLAG_W), parseInt(px.slice(i * 3, i * 3 + 3).replace(/./g, (d) => d + d), 16));
  return true;
}
`);
  console.log(Object.keys(flags).length, 'flags');
} finally { await browser.close(); }
