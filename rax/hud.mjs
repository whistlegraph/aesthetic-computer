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

export { createPack, placeMarker } from './hud-pack.mjs';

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

// A single north-up map uses the room snapshot, including both local seats.
export function paintTowerMap(canvas, snapshot, half, seatColor) {
  const ctx = canvas.getContext('2d'), size = 80, mid = size / 2;
  ctx.setTransform(canvas.width / size, 0, 0, canvas.height / size, 0, 0);
  const span = half + 10, scale = (mid - 4) / span;
  const point = (x, z) => {
    const keep = Math.min(1, span / (Math.hypot(x, z) || 1));
    return [mid + x * scale * keep, mid - z * scale * keep];
  };
  ctx.clearRect(0, 0, size, size);
  ctx.beginPath();
  ctx.arc(mid, mid, mid - 1, 0, 2 * Math.PI);
  ctx.fillStyle = 'rgba(13,19,27,.78)';
  ctx.fill();
  ctx.beginPath();
  ctx.arc(mid, mid, half * scale, 0, 2 * Math.PI);
  ctx.strokeStyle = '#83919d';
  ctx.stroke();
  const guns = (snapshot.items || []).filter(i => i.kind === 'shoot' && !i.away);
  ctx.fillStyle = '#ffd275';
  for (const gun of guns) {
    const held = gun.holder >= 0 ? snapshot.players[gun.holder] : null;
    const [x, y] = point(held?.x ?? gun.x, held?.z ?? gun.z);
    const dx = Math.round(x) + (held ? 4 : -2), dy = Math.round(y) - 2;
    ctx.fillRect(dx, dy, 5, 2);
    ctx.fillRect(dx, dy + 2, 2, 2);
  }
  ctx.fillStyle = '#ff6769';
  for (const [, x,, z] of snapshot.heads || []) {
    const [px, py] = point(x, z);
    ctx.beginPath();
    ctx.moveTo(px, py - 2.5); ctx.lineTo(px + 2, py);
    ctx.lineTo(px, py + 2.5); ctx.lineTo(px - 2, py);
    ctx.fill();
  }
  const players = snapshot.players.filter(p => p?.alive);
  for (const p of players) {
    const [x, y] = point(p.x, p.z);
    ctx.save(); ctx.translate(x, y); ctx.rotate((p.yaw || 0) * Math.PI / 180);
    ctx.fillStyle = '#' + seatColor(p.seat).toString(16).padStart(6, '0');
    ctx.strokeStyle = '#fafafa'; ctx.lineWidth = 1;
    ctx.beginPath(); ctx.moveTo(0, -3.7); ctx.lineTo(2.6, 2.5);
    ctx.lineTo(-2.6, 2.5); ctx.closePath(); ctx.fill(); ctx.stroke(); ctx.restore();
  }
  const label = `Tower map, ${players.length} players, ${snapshot.heads?.length || 0} enemies, ${guns.length} guns`;
  if (canvas.getAttribute('aria-label') !== label) canvas.setAttribute('aria-label', label);
}
