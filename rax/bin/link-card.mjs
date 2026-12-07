#!/usr/bin/env node
// 🔗 The link card for rax.ac (og:image, 1200×630): the mark, and under it what
// it is short for, each word in the colours of its letter in the mark: Random
// in the r's pink runs (memory read in rows), Access a confetti colour a letter
// (the a's, a pixel there), and
// X, Y, Z each its axis. The three axes run out from the mark's X across the
// card. (2026-12-06, @jeffrey: "it should be more based on expansion of the
// acronym".)
//   node rax/bin/link-card.mjs out.png
// A card is cached by its address: put new art on the assets CDN under a new
// name (rax/og/rax-og-<date>.png) and point rax/index.html at it.
import { writeFileSync } from 'node:fs';
import { deflateSync } from 'node:zlib';
import { raxMark } from '../rax-mark.mjs';
import { glyphs } from '../chunky-font.mjs';

const W = 1200, H = 630;
const BG = [0x14, 0x17, 0x20];
const AXES = { x: '#e5322d', y: '#2fbf3a', z: '#3a5bff' };
const PINK = ['#e7bedf', '#d9a6cf', '#f3d9ee', '#ff5ff0'];
const CONFETTI = ['#ff2bd6', '#39ff14', '#00e5ff', '#ffe600', '#1fa83a', '#ff6a00', '#a45bff'];

const px = new Uint8Array(W * H * 3);
for (let i = 0; i < W * H; i++) px.set(BG, i * 3);
const rgb = hex => [1, 3, 5].map(i => parseInt(hex.slice(i, i + 2), 16));
function fill(x, y, w, h, hex, alpha = 1) {
  const c = rgb(hex);
  for (let j = Math.max(0, y); j < Math.min(H, y + h); j++)
    for (let i = Math.max(0, x); i < Math.min(W, x + w); i++) {
      const o = (j * W + i) * 3;
      for (let k = 0; k < 3; k++) px[o + k] = Math.round(px[o + k] + (c[k] - px[o + k]) * alpha);
    }
}
let seed = 7;
const rnd = () => (seed = (seed * 1103515245 + 12345) & 0x7fffffff) / 0x7fffffff;

// The mark, U card pixels to a mark pixel, on the grid of U.
const U = 24, mark = raxMark();
const mx = Math.round((W - mark.w * U) / 2 / U) * U, my = 96;

// The axes, out from the middle of the X: X red down its "\", Z blue up its
// "/", Y green along its bar; a step a mark pixel, faint, under the mark.
const xs = mark.pixels.filter(p => 'xyz'.includes(p.role));
const x0 = Math.min(...xs.map(p => p.x)), x1 = Math.max(...xs.map(p => p.x));
const bar = mark.pixels.find(p => p.role === 'y').y, mid = (x0 + x1 - 1) / 2;
const axis = (col, row, hex) => { // not in the mark's own box, nor a pixel round it
  if (col >= -1 && col <= mark.w && row >= -1 && row <= mark.h) return;
  fill(mx + col * U, my + row * U, U, U, hex, 0.3);
};
for (let k = -50; k <= 50; k++) {
  const col = Math.round(mid + k);
  axis(col, bar + k, AXES.x);
  axis(col + 1, bar - k, AXES.z);
  axis(col, bar, AXES.y);
}
for (const p of mark.pixels) fill(mx + (p.x + 1) * U, my + (p.y + 1) * U, U, U, '#000000');
for (const p of mark.pixels) fill(mx + p.x * U, my + p.y * U, U, U, p.color);

// The words, in MatrixChunky8 (the HUD's small face), T card pixels to a pixel.
const T = 14, words = [['Random', 'r'], ['Access', 'a'], ['XYZ', 'xyz']];
let last;
const advance = s => [...s].reduce((n, ch) => n + glyphs[ch][4], 0);
const total = words.reduce((n, [s]) => n + advance(s), 0) - 1 + (words.length - 1) * 3;
let pen = Math.round((W - total * T) / 2), ty = 446;
fill(0, ty - T, W, 10 * T, '#141720');
for (const [word, role] of words) {
  [...word].forEach((ch, i) => {
    const [w, h, xo, yo, adv, rows] = glyphs[ch];
    let held, run = 0, own;
    if (role === 'a') { do own = CONFETTI[Math.floor(rnd() * CONFETTI.length)]; while (own === last); last = own; }
    rows.forEach((bits, r) => {
      if (role === 'r' && run-- <= 0) { held = PINK[Math.floor(rnd() * 3)]; run = 1; }
      for (let c = 0; c < w; c++) {
        if (!(bits & (0x80 >> c))) continue;
        const ink = role === 'r' ? (rnd() < 0.08 ? PINK[3] : held)
          : role === 'a' ? own
          : AXES['xyz'[i]];
        const gx = pen + (xo + c) * T, gy = ty + (8 - yo - h + r) * T;
        fill(gx + T / 2, gy + T / 2, T, T, '#000000');
        fill(gx, gy, T, T, ink);
      }
    });
    pen += adv * T;
  });
  pen += 3 * T;
}

// PNG: 8-bit RGB, one filter byte (none) a row.
const crcTable = Array.from({ length: 256 }, (_, n) => { for (let k = 0; k < 8; k++) n = n & 1 ? 0xedb88320 ^ (n >>> 1) : n >>> 1; return n >>> 0; });
const crc = buf => { let c = ~0; for (const b of buf) c = crcTable[(c ^ b) & 255] ^ (c >>> 8); return ~c >>> 0; };
const chunk = (type, data) => {
  const body = Buffer.concat([Buffer.from(type), data]), out = Buffer.alloc(body.length + 8);
  out.writeUInt32BE(data.length); body.copy(out, 4); out.writeUInt32BE(crc(body), body.length + 4);
  return out;
};
const head = Buffer.alloc(13); head.writeUInt32BE(W); head.writeUInt32BE(H, 4); head.set([8, 2, 0, 0, 0], 8);
const raw = Buffer.alloc(H * (W * 3 + 1));
for (let y = 0; y < H; y++) raw.set(px.subarray(y * W * 3, (y + 1) * W * 3), y * (W * 3 + 1) + 1);
const out = process.argv[2] || 'rax-og.png';
writeFileSync(out, Buffer.concat([Buffer.from([137, 80, 78, 71, 13, 10, 26, 10]), chunk('IHDR', head), chunk('IDAT', deflateSync(raw, { level: 9 })), chunk('IEND', Buffer.alloc(0))]));
console.log(out, W + '×' + H);
