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

const QR_MARGIN = 1; // modules, included in drawing and hit testing (one, not two: a tighter white border, 2026-12-03, @jeffrey; on the dark HUD one module of white is quiet zone enough for a phone)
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

// The map is positioned once in display CSS pixels. Each camera gets the
// intersecting rectangle in its own HUD units, including a short third pane.
export function towerMapRaster(screenW, screenH, pane, cssPerHudPixel, dpr, seats) {
  const pitch = Math.max(1, Math.round(cssPerHudPixel * dpr));
  const edge = v => Math.ceil(v * dpr - 0.5);
  const sw = Math.round(screenW * dpr), sh = Math.round(screenH * dpr);
  // A presentation texel must divide one icon pixel and the display. On the
  // FF1 at 1080p this is normally 3, keeping its two 320×360 camera targets.
  let divisor = pitch;
  while (divisor > 1 && (pitch % divisor || sw % (divisor * (seats > 1 ? 2 : 1)) ||
    sh % (divisor * (seats > 2 ? 2 : 1)))) divisor--;
  const left = edge(pane.left), top = edge(pane.top);
  const width = edge(pane.left + pane.width) - left, height = edge(pane.top + pane.height) - top;
  return { left, top, width, height, pitch, dpr, targetW: Math.max(1, Math.round(width / divisor)),
    targetH: Math.max(1, Math.round(height / divisor)), displayW: sw / divisor, displayH: sh / divisor };
}

// `corner` (one player alone, 2026-12-03, @jeffrey: "perhaps it can be bottom left"): { margin, foot } in CSS pixels puts a smaller map in the pane's bottom left, `foot` over the bottom edge (clear of the name there), instead of across the top between the panes.
export function towerMapSlice(screenW, screenH, pane, width, height, top, raster = towerMapRaster(screenW, screenH, pane, 1, 1, 1), corner = null) {
  const { pitch, dpr } = raster;
  const side = Math.floor((corner ? Math.min(pane.width * 0.19, pane.height * 0.22) : Math.min(screenW * 0.52, screenH * 0.34)) * dpr / pitch);
  const cell = pitch / dpr, size = side * cell;
  const left = corner ? Math.round((pane.left + corner.margin) * dpr) / dpr : Math.round((screenW * dpr - side * pitch) / 2) / dpr;
  top = Math.round((corner ? pane.top + pane.height - corner.foot - size : top) * dpr) / dpr;
  if (side < 12 || !pane.width || !pane.height || left >= pane.left + pane.width ||
      left + size <= pane.left || top >= pane.top + pane.height || top + size <= pane.top) return null;
  const sx = width / raster.width, sy = height / raster.height;
  const x = (Math.round(left * dpr) - raster.left) * sx, y = (Math.round(top * dpr) - raster.top) * sy;
  const dx = pitch * sx, dy = pitch * sy;
  const l = Math.max(0, x), t = Math.max(0, y);
  return { x, y, dx, dy, side, width, height, bounds: { x: l, y: t,
    w: Math.min(width, x + side * dx) - l, h: Math.min(height, y + side * dy) - t } };
}

// Raw map coordinates run east to the right and north (+z) to the top.
// Pixel rectangles share the game's overlay mesh and its depth layers.
export function drawTowerMap(slice, snapshot, half, seatColor, face, rect) {
  const { x, y, dx, dy, width, height } = slice;
  const paint = (col, row, w, h, ink, z = 0) => {
    const l = Math.max(0, x + col * dx), r = Math.min(width, x + (col + w) * dx);
    const t = Math.max(0, y + row * dy), b = Math.min(height, y + (row + h) * dy);
    if (r > l && b > t) rect(l, t, r - l, b - t, ink, z);
  };
  const mid = Math.floor(slice.side / 2), radius = Math.max(1, Math.floor(slice.side * 0.4));
  const approach = Math.max(0, mid - radius - 3); // (🔹 tighter, 2026-12-03, @jeffrey: "smaller / tighter … cuter tinier symbols")
  const point = (x, z) => {
    const distance = Math.hypot(x, z);
    // The playable roof gets most of the map. Incoming heads approach through the outer band.
    const k = distance > half ? (radius + approach * Math.min(1, (distance - half) / 10)) / distance : radius / half;
    return [Math.round(mid + x * k), Math.round(mid - z * k)];
  };
  // ⭕ The roof as a pixel-perfect circle (2026-12-03, @jeffrey: "cuter perfect pixel circle … better dithered on edges"): each square is judged from its middle, so all eight octants are the same shape. A light rim one square wide, a darker ring inside it, the roof tinted in a checker so the game shows through, and a shadow that thins out over the squares past the rim in an ordered (Bayer) dither. Painted in runs along each row.
  const BAYER = [0, 8, 2, 10, 12, 4, 14, 6, 3, 11, 1, 9, 15, 7, 13, 5];
  const RIM = 0xd5eef0, RING = 0x3d5560, SHADE = 0x0d1119, FADE = 3;
  const inkAt = (c, r) => {
    const d = Math.hypot(c + 0.5 - (mid + 0.5), r + 0.5 - (mid + 0.5));
    if (Math.abs(d - radius) < 0.5) return RIM;
    if (d < radius - 0.5 && d >= radius - 1.5) return RING;
    if (d < radius) return (c + r) % 2 ? -1 : SHADE;
    const k = (d - radius - 0.5) / FADE; // 0 at the rim, 1 where the shadow ends
    return k < 1 && BAYER[(r & 3) * 4 + (c & 3)] / 16 >= k * 0.85 + 0.15 ? SHADE : -1;
  };
  for (let r = mid - radius - FADE - 1; r <= mid + radius + FADE + 1; r++) {
    for (let c = mid - radius - FADE - 1; c <= mid + radius + FADE + 1;) {
      const start = c, ink = inkAt(c++, r);
      while (c <= mid + radius + FADE + 1 && inkAt(c, r) === ink) c++;
      if (ink >= 0) paint(start, r, c - start, 1, ink, ink === SHADE ? 0.000005 : 0.000004);
    }
  }
  paint(mid - 1, mid - radius - 2, 3, 2, 0xf3f8de, 0.000003);
  for (const it of snapshot.items || []) {
    if (it.kind !== 'shoot' || it.away) continue;
    const held = it.holder >= 0 ? snapshot.players[it.holder] : null;
    const [px, py] = point(held?.x ?? it.x, held?.z ?? it.z);
    const symbol = it.rail ? 'railgun' : it.scatter ? 'shotgun' : it.auto ? 'smg' : 'pistol';
    // 🔹 A gun is a little gold pip (a railgun's cyan), beside whoever holds it.
    paint(px + (held ? 3 : -1), py - (held ? 2 : 1), 2, symbol === 'railgun' ? 1 : 2, symbol === 'railgun' ? 0x41f8f9 : 0xffcc63, 0.000002);
  }
  for (const [, x,, z,, kind = 'head', stage = 0] of snapshot.heads || []) {
    const [px, py] = point(x, z), pixels = face(kind, stage);
    if (!pixels) { paint(px - 1, py - 1, 3, 3, 0xff6769, 0.000001); continue; }
    // 🔹 Each head its own face at half size: every other pixel of it, five by five.
    for (let r = 0; r < 5; r++) for (let c = 0; c < 5; c++) {
      const color = pixels[(r * 2 + 1) * 10 + c * 2 + 1] ?? -1;
      if (color >= 0) paint(px - 2 + c, py - 2 + r, 1, 1, color, 0.000001);
    }
  }
  for (const p of snapshot.players || []) {
    if (!p?.alive) continue;
    const [px, py] = point(p.x, p.z), yaw = (p.yaw || 0) * Math.PI / 180;
    const ink = seatColor(p.seat);
    // 🔹 A body: a dot of its colour in a dark ring, and one white pixel ahead of it the way it faces.
    paint(px - 2, py - 2, 5, 5, 0x141926);
    paint(px - 1, py - 1, 3, 3, ink, -0.000001);
    paint(px, py, 1, 1, 0xfff0cf, -0.000002);
    paint(px + Math.round(3 * Math.sin(yaw)), py - Math.round(3 * Math.cos(yaw)), 1, 1, 0xffffff, -0.000003);
  }
}

// 📡 The wrist radar (2026-12-03, @jeffrey: "what if minimap is located on wrist … turned up while moving / running in first person … coded symbols / blips … beeps faster when enemy is super close … blinks red and can glow with awesome bloom phosphor effects"; and of the map before it: "soft … not dithered … blended into our scene not very obtrusive"). A round phosphor screen, heading up: what is ahead of the wearer is up on it, near things near the middle and far ones pressed toward the rim (an exponential reach). Each thing is a coded mark, not a picture: an enemy by its tier (fodder a diamond, tough a square, elite a triangle, boss a cross), a body a hollow square in its seat's colour, a gun a pip. A sweep goes round; what it passes lights full and fades through the turn, as a phosphor does. An enemy within NEAR metres is red and blinks, faster the nearer it is, and the rim blinks with it. Half-clear parts are said in eighths in the red (`eighths`, view.mjs adds them: lens-host.mjs; `soft` false where nothing blends), so the face's halo and its sweep lie soft over the arm and the room. In metres, facing -z as the wrist's face does, its right at -x. `ahead` and `right`: the wearer's level ways ({ x, z }). → { made (from `model`), eighths (one a triangle, 0 solid), nearest (metres, or null) }.
export const RADAR = { r: 0.032, reach: 14, near: 7, turn: 2.2 };
export function wristRadar(model, snapshot, { at, ahead, right, seat = -1, time = 0, seatColor = () => 0xffffff, tierOf = () => 'fodder', cheap = false, soft = true }) {
  const R = RADAR.r, TAU = Math.PI * 2, sides = cheap ? 20 : 32, eighths = [];
  const place = (x, z) => {
    const dx = x - at.x, dz = z - at.z, d = Math.hypot(dx, dz);
    if (d < 1e-4) return [0, 0, 0];
    const f = dx * ahead.x + dz * ahead.z, r = dx * right.x + dz * right.z, k = (R * 0.9 * (1 - Math.exp(-d / RADAR.reach))) / d;
    return [-r * k, f * k, d];
  };
  const sweep = ((time / RADAR.turn) % 1) * TAU; // (round clockwise as seen: the angle falls)
  const lit = (x, y) => { // 0 just swept, toward 1 as the sweep comes round again (angles as seen: right is -x)
    const lead = Math.PI / 2 - sweep;
    return ((((Math.atan2(y, -x) - lead) % TAU) + TAU) % TAU) / TAU;
  };
  let nearest = null;
  for (const [, x,, z] of snapshot.heads || []) { const d = Math.hypot(x - at.x, z - at.z); if (nearest === null || d < nearest) nearest = d; }
  const alarm = nearest !== null && nearest < RADAR.near;
  const blink = alarm ? Math.floor(time * (3 + 9 * (1 - nearest / RADAR.near))) % 2 === 0 : false;
  const made = model(({ tri, quad }) => {
    const put = (e, a, b, c, ink) => { if (!soft && e > 0 && e < 4) return; tri(a, b, c, ink); eighths.push(soft ? e : 0); }; // (`soft` false: nothing is half-clear, and the faintest parts are left out)
    const ring = (r0, r1, z, ink, e, n = sides) => {
      for (let i = 0; i < n; i++) {
        const a0 = (i / n) * TAU, a1 = ((i + 1) / n) * TAU, c0 = Math.cos(a0), s0 = Math.sin(a0), c1 = Math.cos(a1), s1 = Math.sin(a1);
        const p = [r0 * c0, r0 * s0, z], q = [r1 * c0, r1 * s0, z], u = [r1 * c1, r1 * s1, z], v = [r0 * c1, r0 * s1, z];
        put(e, p, q, u, ink); put(e, p, u, v, ink);
      }
    };
    const square = (x, y, h, z, ink, e, turn = 0) => {
      const c = Math.cos(turn) * h, s = Math.sin(turn) * h;
      const a = [x - c + s, y - s - c, z], b = [x + c + s, y + s - c, z], d = [x + c - s, y + s + c, z], f = [x - c - s, y - s + c, z];
      put(e, a, b, d, ink); put(e, a, d, f, ink);
    };
    // The halo past the rim: three soft bands, thinning outward.
    const glow = alarm && blink ? 0x8a1a1a : 0x135c3c;
    ring(R * 1.02, R * 1.14, 0.0004, glow, 3);
    ring(R * 1.14, R * 1.28, 0.0004, glow, 2);
    if (!cheap) ring(R * 1.28, R * 1.44, 0.0004, glow, 1);
    // The glass: dark, a little lighter toward its rim, nearly solid.
    for (let i = 0; i < sides; i++) {
      const a0 = (i / sides) * TAU, a1 = ((i + 1) / sides) * TAU;
      put(7, [0, 0, 0], [R * Math.cos(a0), R * Math.sin(a0), 0], [R * Math.cos(a1), R * Math.sin(a1), 0], [0x03100a, 0x0a2a1b, 0x0a2a1b]);
    }
    // The rim, and a ring and a cross at half the reach.
    ring(R * 0.97, R * 1.02, -0.0003, alarm && blink ? 0xff4a3a : 0x46e8a0, 6);
    ring(R * 0.49, R * 0.51, -0.0003, 0x1f8a58, 3);
    for (const [w, h] of [[R * 0.9, R * 0.008], [R * 0.008, R * 0.9]]) {
      put(2, [-w, -h, -0.0003], [w, -h, -0.0003], [w, h, -0.0003], 0x1a7a4e);
      put(2, [-w, -h, -0.0003], [w, h, -0.0003], [-w, h, -0.0003], 0x1a7a4e);
    }
    // The sweep: a bright leading edge and a fan fading behind it.
    const steps = cheap ? 4 : 7, back = 1.1;
    for (let k = 0; k < steps; k++) {
      const a0 = Math.PI / 2 - sweep + (k / steps) * back, a1 = Math.PI / 2 - sweep + ((k + 1) / steps) * back;
      put(Math.max(1, 5 - Math.round((k * 5) / steps)), [0, 0, -0.0005], [R * 0.97 * -Math.cos(a0), R * 0.97 * Math.sin(a0), -0.0005], [R * 0.97 * -Math.cos(a1), R * 0.97 * Math.sin(a1), -0.0005], 0x2cff98);
    }
    const lead = Math.PI / 2 - sweep, lx = -Math.cos(lead) * R * 0.97, ly = Math.sin(lead) * R * 0.97, nx = -ly / R * 0.0007, ny = lx / R * 0.0007;
    put(7, [nx, ny, -0.0006], [lx + nx, ly + ny, -0.0006], [lx - nx, ly - ny, -0.0006], 0x9dffd0);
    put(7, [nx, ny, -0.0006], [lx - nx, ly - ny, -0.0006], [-nx, -ny, -0.0006], 0x9dffd0);
    // A mark's strength: full as the sweep passes it, fading over the turn.
    const glowOf = (x, y) => Math.max(2, 8 - Math.round(lit(x, y) * 6));
    for (const it of snapshot.items || []) {
      if (it.kind !== 'shoot' || it.away || it.holder >= 0) continue;
      const [x, y] = place(it.x, it.z), e = glowOf(x, y);
      square(x, y, R * 0.05, -0.0008, e > 5 ? 0x7a6020 : 0x4a3a14, Math.max(1, e - 5));
      square(x, y, R * 0.03, -0.0010, it.rail ? 0x41f8f9 : 0xffcc63, e);
    }
    for (const p of snapshot.players || []) {
      if (!p?.alive || p.seat === seat) continue;
      const [x, y] = place(p.x, p.z), e = glowOf(x, y), ink = seatColor(p.seat), h = R * 0.075, t = R * 0.022;
      square(x, y, h * 1.6, -0.0008, ink, Math.max(1, e - 6));
      for (const [ox, oy, w2, h2] of [[0, h - t, h, t], [0, -h + t, h, t], [h - t, 0, t, h], [-h + t, 0, t, h]]) {
        put(e, [x + ox - w2, y + oy - h2, -0.001], [x + ox + w2, y + oy - h2, -0.001], [x + ox + w2, y + oy + h2, -0.001], ink);
        put(e, [x + ox - w2, y + oy - h2, -0.001], [x + ox + w2, y + oy + h2, -0.001], [x + ox - w2, y + oy + h2, -0.001], ink);
      }
    }
    for (const [, hx,, hz,, kind = 'head'] of snapshot.heads || []) {
      const [x, y, d] = place(hx, hz), near = d < RADAR.near;
      if (near && !blink) continue;
      const e = near ? 8 : glowOf(x, y), ink = near ? 0xff3030 : 0xffa040, tier = tierOf(kind), s = R * (tier === 'boss' ? 0.11 : tier === 'fodder' ? 0.065 : 0.075);
      square(x, y, s * (near ? 2.6 : 2), -0.0008, near ? 0xa01818 : 0x804010, near ? 3 : Math.max(1, e - 5));
      if (tier === 'tough') square(x, y, s, -0.001, ink, e);
      else if (tier === 'elite') put(e, [x, y + s * 1.3, -0.001], [x + s * 1.2, y - s, -0.001], [x - s * 1.2, y - s, -0.001], ink);
      else if (tier === 'boss') { square(x, y, s, -0.001, ink, e, Math.PI / 4); square(x, y, s * 0.45, -0.0011, 0x200808, e); }
      else square(x, y, s, -0.001, ink, e, Math.PI / 4);
    }
    // The wearer: a chevron in the middle, pointing ahead.
    const c = R * 0.07;
    put(8, [0, c * 1.3, -0.0012], [-c, -c, -0.0012], [0, -c * 0.4, -0.0012], 0xe8fff4);
    put(8, [0, c * 1.3, -0.0012], [0, -c * 0.4, -0.0012], [c, -c, -0.0012], 0xe8fff4);
  });
  return { made, eighths, nearest };
}
