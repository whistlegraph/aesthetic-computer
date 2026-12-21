// The parts of uni's HUD that are rax's own: the top right's line (the build, the frame meter, the time), the
// bottom left's card (a portrait and the name under it) and the controls at the foot, in rax's small type with its
// key caps and pad badges. Where they stand is rax/hud-strips.mjs's; how they are drawn is rax's highlight.mjs and
// lib/release-badge.mjs, here painted into this GpuFrame. Rax's calls work upward from the screen's foot with a
// depth for each layer: a box here is laid at -y, and the calls are painted farthest first.
import { drawSpans, hintSpans, smallSpanWidth, THEME } from "../../../../rax/highlight.mjs";
import { smallWidth } from "../../../../rax/paint.mjs";
import { SYMBOLS, SYMBOL_INKS } from "../../../../rax/symbols.mjs";
import { clockSpans, fitTopRight, colourRow, legendSpanRows, footRows, cornerCard } from "../../../../rax/hud-strips.mjs";
import { glyphs as chunky } from "../lib/chunky-font.mjs";
import { badgeHeight, badgeWidth, createVersionBadge } from "../lib/release-badge.mjs";
import { label } from "./atlas.mjs";

export const INK = 0x181818;
// The build rax serves, as its top line says it: seven of the hash, and the commit for the badge's marquee.
export async function readRelease(fetcher = fetch) {
  try {
    const health = await (await fetcher("/rax/health", { cache: "no-store", signal: AbortSignal.timeout(4000) })).json();
    return health?.version ? { version: String(health.version).slice(0, 7), commit: health.commit || null } : null;
  } catch { return null; }
}
const rgb = (c) => [c >> 16 & 255, c >> 8 & 255, c & 255];

// Rax's drawing calls, kept and then painted back to front.
export function painter(f) {
  const calls = [];
  const rect = (x, y, z, w, h, color) => { if (w > 0 && h > 0) calls.push([z, x, -(y + h), w, h, color]); };
  // MatrixChunky8 as rax's paint.mjs sets it: centred on x, row r of a glyph `top - r` up from y.
  const small = (value, x, y, z, unit, color) => {
    const text = String(value);
    let left = Math.round(x - smallWidth(text) * unit / 2);
    for (const ch of text) {
      const [w, h, xoff, yoff, advance, rows] = chunky[ch] || chunky["?"], top = yoff + h - 8;
      for (let r = 0; r < h; r++) for (let c = 0; c < w;) {
        if (!(rows[r] & (0x80 >> c))) { c++; continue; }
        const start = c++;
        while (c < w && (rows[r] & (0x80 >> c))) c++;
        rect(left + (xoff + start) * unit, Math.round(y) + (top - r) * unit, z, (c - start) * unit, unit, color);
      }
      left += advance * unit;
    }
  };
  const text = (value, x, y, z, unit, color) => small(value, x, y, z, unit, color); // (a full-size run, which the foot never asks for)
  return {
    rect, small, text,
    paint() {
      calls.sort((a, b) => b[0] - a[0]);
      for (const [, x, y, w, h, color] of calls) { f.ink(...rgb(color)); f.box(Math.round(x), Math.round(y), w, h); }
      calls.length = 0;
    },
  };
}

// 🕰️ The top right: the build served, the frame meter and the time, fitted as rax fits its line.
// release: { version, commit } (rax's /health), or null. Returns the box it took, for the top left to stand clear of.
const drawBadge = createVersionBadge();
const partWidth = (parts) => parts.reduce((w, p, n) => w + (p.t ? smallWidth(p.t) : p.w) + (n < parts.length - 1 ? p.gap : 0), 0);
export function drawTopRight(f, { width, safeX, safeY, release, frameChart, now }) {
  const clock = clockSpans(new Date(Math.floor(Date.now() / 1000) * 1000));
  const line = [
    ...(release?.version ? [{ badge: release.version, hash: release.version, commit: release.commit, w: badgeWidth(release.version), gap: 6 }] : []),
    ...(frameChart ? [
      { miniChart: true, w: 16, gap: 2 },
      { t: frameChart.fps ? frameChart.fps + "fps" : "--fps", c: frameChart.ink, gap: 5 },
    ] : []),
    ...clock,
  ];
  const { line: shown, wide } = fitTopRight(line, clock, width - 2 * safeX, partWidth);
  const p = painter(f), rowTop = -safeY, centred = (h) => rowTop - Math.round((badgeHeight - h) / 2);
  let pen = width - safeX - wide;
  const box = { x: pen, y: safeY, w: wide, h: badgeHeight + 1 };
  for (const part of shown) {
    if (part.t) {
      const cx = pen + smallWidth(part.t) / 2, top = centred(7) - 1;
      p.small(part.t, cx + 1, top - 1, 2, 1, INK); p.small(part.t, cx, top, 0, 1, part.c);
      pen += smallWidth(part.t) + part.gap;
    } else if (part.miniChart) {
      const foot = centred(7) - 7;
      p.rect(pen + 1, foot - 1, 4, part.w, 7, INK); p.rect(pen, foot, 3, part.w, 7, 0x1c222b);
      frameChart.spark(part.w - 2, (i, ms, ink) => p.rect(pen + i, foot, 0, 1, Math.min(7, Math.max(1, Math.round(ms / (1000 / 60) * 3))), ink));
      p.rect(pen + part.w - 2, foot + 2, 0, 2, 1, 0xffffff);
      pen += part.w + part.gap;
    } else if (part.badge) {
      p.rect(pen + 1, rowTop - (badgeHeight + 1), 4, part.w, badgeHeight, INK);
      const at = pen;
      drawBadge({ text: part.badge, hash: part.hash, commit: part.commit, time: now }, (x, y, w, h, ink, layer) => p.rect(at + x, rowTop - (y + h), layer, w, h, ink));
      pen += part.w + part.gap;
    }
  }
  p.paint();
  return box;
}

// 🪪 The bottom left: the portrait's frame with a head in it, and the name under it in its letters' colours
// (rax's own fallback hues, paint.mjs handleText). Signed out there is the frame and no name.
export function handleInk(index) {
  const hue = ((330 + index * 47) % 360) / 60, c = 0.476, m = 0.482, x = c * (1 - Math.abs((hue % 2) - 1));
  const ch = hue < 1 ? [c, x, 0] : hue < 2 ? [x, c, 0] : hue < 3 ? [0, c, x] : hue < 4 ? [0, x, c] : hue < 5 ? [x, 0, c] : [c, 0, x];
  return ch.map((v) => Math.round((v + m) * 255));
}
// A handle's own colours, a letter each with its @ first, as the prompt and rax read them; null when none are saved.
const colourCache = new Map();
export async function readHandleColors(handle, fetcher = fetch) {
  const name = String(handle || "").replace(/^@/, "");
  if (!name) return null;
  if (colourCache.has(name)) return colourCache.get(name);
  try {
    const data = await (await fetcher("/.netlify/functions/handle-colors?handle=" + encodeURIComponent(name), { signal: AbortSignal.timeout(4000) })).json();
    const colors = Array.isArray(data?.colors) && data.colors.length ? data.colors : null;
    colourCache.set(name, colors);
    return colors;
  } catch { return null; }
}
const letterInk = (colors, i) => { const c = colors?.[i]; return c ? [c.r, c.g, c.b] : handleInk(i); };
export function drawCard(f, { height, safeX, safeY, handle, colors = null, shade }) {
  const card = cornerCard({ height, safeX, safeY }), { portrait: at, frame } = card;
  f.ink(...rgb(INK)); f.box(frame.x + 1, frame.y + 1, frame.w, frame.h);
  f.ink(...rgb(THEME.dim)); f.box(frame.x, frame.y, frame.w, frame.h);
  f.ink(13, 22, 39); f.box(at.x, at.y, at.w, at.h);
  const tint = handle ? letterInk(colors, 1) : [166, 214, 198], rows = SYMBOLS.head; // (the head in the name's first letter's colour)
  const s = 2, left = at.x + (at.w - rows[0].length * s) / 2, top = at.y + (at.h - rows.length * s) / 2;
  rows.forEach((row, r) => [...row].forEach((ch, col) => {
    if (ch === ".") return;
    f.ink(...(ch === "#" ? tint : rgb(SYMBOL_INKS[ch] ?? 0xffffff))); f.box(left + col * s, top + r * s, s, s);
  }));
  if (handle) [...handle].forEach((ch, i) => {
    label(f, ch, card.name.x + i * 6 + 1, card.name.y + 1, shade);
    label(f, ch, card.name.x + i * 6, card.name.y, letterInk(colors, i));
  });
  return { ...frame, h: card.name.y + 10 - frame.y };
}

// 🧭 The foot: rax's rows of key caps and badges in the bottom right, the last lowest. A row may be tapped: `rows`
// carry an `id`, and the hits come back as { id, x, y, w, h }.
export const UNI_COLORS = { chart: 0xffd28a, home: 0x5ef2c8, cancel: 0xff6b6b, "lift off": 0x3fb950, "land on rax": 0x3fb950, "enter rax": 0x2ec4b6 };
export const UNI_LEGEND = {
  keys: [
    [["w", "w"], ["a", "a"], ["s", "s"], ["d", "d"], " move / ", ["←", "arrowleft"], ["→", "arrowright"], " look"],
    [["e", "e"], " boost / ", ["v", "v"], " camera / ", ["-", "-"], ["=", "="], " zoom"],
    [["f11", "f11"], " full screen"], // (the chart is the top left's hint)
  ],
  pad: ["[LS] move / [RS] look", "[RT] boost / [Y] camera / [D] zoom", "hold [BACK] full screen"],
};
export const legendRows = (input, held) => legendSpanRows(input, held, UNI_LEGEND[input] || [], hintSpans, THEME.dim, false, UNI_COLORS);
export const actionRow = (line, color = THEME.text) => colourRow(hintSpans(line, color), UNI_COLORS);
export function drawFoot(f, { width, height, safeX, safeY, rows }) {
  if (!rows.length) return [];
  const wide = Math.ceil(Math.max(...rows.map((row) => smallSpanWidth(row, 1))));
  const foot = footRows({ width, height, safeX, safeY, wide, count: rows.length }), { box } = foot;
  const p = painter(f), hits = [];
  rows.forEach((row, i) => {
    const y = -(box.y + box.h) + 4 + foot.up(i);
    drawSpans(p, row, box.x + box.w / 2, y, 1, { shadow: INK, tiny: true });
    if (row.id) hits.push({ id: row.id, x: box.x - 4, y: -y - (foot.step - 9) / 2, w: width - box.x + 4, h: foot.step });
  });
  p.paint();
  return hits;
}
