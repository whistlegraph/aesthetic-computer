import { qrcode, ErrorCorrectLevel } from './qr.mjs';

const codes = new Map();
export function joinCode(url, correction = ErrorCorrectLevel.M) {
  if (!url) return null;
  try {
    const parsed = new URL(url);
    if (!['http:', 'https:'].includes(parsed.protocol) || parsed.username || parsed.password) return null;
    const key = correction + ":" + url;
    if (!codes.has(key)) {
      if (codes.size >= 8) codes.clear();
      codes.set(key, qrcode(url, { errorCorrectLevel: correction }).modules);
    }
    return codes.get(key);
  } catch {
    return null;
  }
}

const QR_MARGIN = 2; // modules, included in drawing and hit testing
export function compactQr(cells, cssPerUnit, deviceScale = 1) {
  const pitch = Math.max(1, Math.ceil(Math.max(1, 3 / deviceScale) / cssPerUnit));
  return { module: pitch, size: (cells.length + 2 * QR_MARGIN) * pitch };
}

export function drawQr(rect, cells, left, top, { module, size }) {
  rect(left, top - size, 0.000002, size, size, 0xffffff);
  cells.forEach((row, y) => {
    for (let col = 0; col < row.length;) {
      if (!row[col]) { col++; continue; }
      const start = col++;
      while (col < row.length && row[col]) col++;
      rect(left + (start + QR_MARGIN) * module, top - (y + QR_MARGIN + 1) * module,
        0, (col - start) * module, module, 0x000000);
    }
  });
}

// 📐 The safe zone: how far in from the screen's edges anything on the HUD stands, on every side alike. A share of the picture's width and of its height, and never less than `least` pixels. Change it here and every corner moves.
export const SAFE_ZONE = { x: 0.02, y: 0.03, least: 6 };
export function hudLayout(width, height, cells, scale = 1, fixedUnit = 0) {
  const safeX = Math.max(SAFE_ZONE.least, Math.ceil(width * SAFE_ZONE.x));
  const safeY = Math.max(SAFE_ZONE.least, Math.ceil(height * SAFE_ZONE.y));
  // 📐 A HUD unit is one of the world's own pixels (2026-11-29, @jeffrey: "go back to not having dynamic ui scaling … just have it sit with the resolution of the world"). The letters, marks and codes are drawn on the same grid as the picture, at its density: a coarser world has a larger HUD, a finer one a smaller. (Until then the unit grew with the window, to keep the HUD the same size to the eye, and stood two and three world pixels to a square.)
  // A host that lays us on its own pixel grid fixes the unit (1 under the
  // prompt: its font_1 and ours are then the same letters, pixel for pixel).
  const unit = fixedUnit > 0 ? fixedUnit : 1;
  const across = cells ? cells.length + 2 * QR_MARGIN : 0;
  const module = cells ? Math.min(compactQr(cells, scale).module, Math.max(1, Math.floor(Math.min(width, height) / (2 * across)))) : 0;
  const qrSize = across * module;
  return { safeX, safeY, unit, module, qrSize };
}

// 📦 A place for everything on the screen, and nothing on anything else.
// Each frame the view makes one of these and every part of the interface
// that stands at an edge asks it for room before it draws: `reserve` gives
// a rectangle of the size asked for, in the corner asked for, that touches
// nothing given out before it (a `gap` apart at the least); `claim` writes
// down a rectangle a part has already taken for itself. What is asked for
// first sits nearest its corner; the next stands clear of it, away from the
// edge (up from the bottom, down from the top), and in the next column
// inward when a corner's column is full. Rectangles are in the picture's own
// pixels, x from the left and y from the top.
// (`reach`: how far from its own edge a part may stand before the next column is tried: 0.65 of the screen, or all of a small region of its own.)
export function createPack(width, height, { safeX = 4, safeY = 4, gap = 2, reach = 0.65 } = {}) {
  const taken = [];
  const hits = (r) => taken.find((t) => r.x < t.x + t.w + gap && t.x < r.x + r.w + gap && r.y < t.y + t.h + gap && t.y < r.y + r.h + gap);
  const pack = {
    taken,
    claim(id, rect) { if (rect) taken.push({ id, x: rect.x, y: rect.y, w: rect.w, h: rect.h }); return rect; },
    // corner: 'tl' 'tr' 'bl' 'br', or 'tc' 'bc' for the middle of the top or bottom edge.
    reserve(id, corner, w, h) {
      const bottom = corner[0] === 'b', side = corner[1];
      const xAt = (column) => side === 'l' ? safeX + column : side === 'r' ? width - safeX - w - column : Math.round((width - w) / 2) + column;
      let column = 0, rect = null;
      for (let tries = 0; tries < 12; tries++) {
        let y = bottom ? height - safeY - h : safeY;
        rect = { id, x: xAt(column), y, w, h };
        for (let other = hits(rect), n = 0; other && n < 64; other = hits(rect), n++)
          rect.y = y = bottom ? other.y - gap - h : other.y + other.h + gap;
        // Within the half of the screen its edge is on, it stands; past that, the next column inward.
        if (!hits(rect) && (bottom ? rect.y >= height * (1 - reach) : rect.y + h <= height * reach)) break;
        const blocker = hits({ ...rect, y: bottom ? height - safeY - h : safeY }) || rect;
        column += (blocker.w || w) + gap;
      }
      taken.push(rect);
      return rect;
    },
    // Any two parts that share pixels: [idA, idB]. Empty when the screen is in order.
    overlaps() {
      const out = [];
      for (let i = 0; i < taken.length; i++)
        for (let j = i + 1; j < taken.length; j++) {
          const a = taken[i], b = taken[j];
          if (a.x < b.x + b.w && b.x < a.x + a.w && a.y < b.y + b.h && b.y < a.y + a.h) out.push([a.id, b.id]);
        }
      return out;
    },
  };
  return pack;
}

// Nearest free top-left position for the entire marker, including its label.
export function placeMarker(width, height, rect, regions, gap = 2) {
  const maxX = width - rect.w - gap, maxY = height - rect.h - gap;
  if (maxX < gap || maxY < gap) return null;
  const x0 = Math.max(gap, Math.min(maxX, rect.x)), y0 = Math.max(gap, Math.min(maxY, rect.y));
  const fits = (x, y) => !regions.some(r => x < r.x + r.w + gap && r.x < x + rect.w + gap &&
    y < r.y + r.h + gap && r.y < y + rect.h + gap);
  if (fits(x0, y0)) return { ...rect, x: x0, y: y0 };
  const xs = new Set([gap, x0, maxX]), ys = new Set([gap, y0, maxY]);
  for (const r of regions) {
    xs.add(Math.floor(r.x - gap - rect.w)); xs.add(Math.ceil(r.x + r.w + gap));
    ys.add(Math.floor(r.y - gap - rect.h)); ys.add(Math.ceil(r.y + r.h + gap));
  }
  let best = null, distance = Infinity;
  for (const x of xs) for (const y of ys) {
    if (x < gap || y < gap || x > maxX || y > maxY) continue;
    const d = (x - x0) ** 2 + (y - y0) ** 2;
    if (d < distance && fits(x, y)) { distance = d; best = { ...rect, x, y }; }
  }
  return best;
}

// Fade billboard ink through a fixed four-by-four pattern at the edge of HUD
// blocks. Whole glyph runs away from the HUD keep their usual geometry.
const DITHER = [0, 8, 2, 10, 12, 4, 14, 6, 3, 11, 1, 9, 15, 7, 13, 5];
export function billboardInk(width, height, blocks, unit, light) {
  const feather = 7 * unit;
  return draw => (x, y, z, w, h, color) => {
    const left = width / 2 - x - w, top = height / 2 - y - h;
    const shade = (Math.round(((color >> 16) & 255) * light) << 16) |
      (Math.round(((color >> 8) & 255) * light) << 8) | Math.round((color & 255) * light);
    let near = false;
    for (const b of blocks) {
      if (left + w > b.x - feather && left < b.x + b.w + feather &&
          top + h > b.y - feather && top < b.y + b.h + feather) { near = true; break; }
    }
    if (!near) { draw(x, y, z, w, h, shade); return; }
    for (let col = 0; col < w; col += unit) {
      const cell = Math.min(unit, w - col), px = left + col + cell / 2, py = top + h / 2;
      let distance = feather;
      for (const b of blocks) distance = Math.min(distance, Math.max(b.x - px, px - b.x - b.w, b.y - py, py - b.y - b.h, 0));
      const threshold = DITHER[(Math.floor(py / unit) & 3) * 4 + (Math.floor(px / unit) & 3)];
      if (distance * 16 > threshold * feather) draw(x + w - col - cell, y, z, cell, h, shade);
    }
  };
}

export function drawJoinCode(rect, text, cells, width, height, layout) {
  if (!cells) return;
  const { safeX, safeY, module, qrSize, unit } = layout;
  const x = width / 2 - safeX - qrSize;
  const top = height / 2 - safeY;
  drawQr(rect, cells, x, top, { module, size: qrSize });
  rect(x, top - qrSize - 12 * unit, 0.000002, qrSize, 12 * unit, 0xffffff);
  text('JOIN', x + qrSize / 2, top - qrSize - 3 * unit, 0, unit, 0x181818);
}

// Fit the screen between the occupied HUD rectangles. Try each possible pair
// of vertical edges, then fit the picture into the open spans between them.
export function fitHudScreen(width, height, aspect, regions, gap = 2) {
  const left = gap, right = width - gap, bottom = height - gap;
  const edges = new Set([left, right]);
  const obstacles = regions.map(r => ({
    l: Math.max(left, r.x - gap), r: Math.min(right, r.x + r.w + gap),
    t: Math.max(gap, r.y - gap), b: Math.min(bottom, r.y + r.h + gap),
  })).filter(r => r.l < r.r && r.t < r.b).sort((a,b) => a.t - b.t);
  for (const o of obstacles) { edges.add(o.l); edges.add(o.r); }
  let best = null, distance = Infinity;
  for (const l of edges) for (const r of edges) {
    if (r <= l) continue;
    let y = gap;
    const fit = end => {
      const w = Math.min(r - l, (end - y) * aspect), h = w / aspect;
      if (w < 1 || h < 1 || (best && w < best.w)) return;
      const x0 = Math.max(l, Math.min(r - w, (width - w) / 2));
      const y0 = Math.max(y, Math.min(end - h, (height - h) / 2));
      const d = Math.hypot(x0 + w / 2 - width / 2, y0 + h / 2 - height / 2);
      if (!best || w > best.w || d < distance) {
        best = { x: x0, y: y0, w, h }; distance = d;
      }
    };
    for (const o of obstacles) if (o.l < r && o.r > l) {
      fit(o.t);
      y = Math.max(o.b, y);
    }
    fit(bottom);
  }
  return best;
}
