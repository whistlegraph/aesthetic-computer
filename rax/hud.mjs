import { qrcode, ErrorCorrectLevel } from './qr.mjs';
import { HOLD_MS } from './controller.mjs';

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

// 📡 The wrist radar (2026-12-03, @jeffrey: "what if minimap is located on wrist … turned up while moving / running in first person … coded symbols / blips … beeps faster when enemy is super close … blinks red and can glow with awesome bloom phosphor effects"; then: "maybe the blip map can be a bit more ambient directional rather than radar like … and blink faster", "high rez the blip map on wrist", "have more ethereal glow into the scene"). A round phosphor face, heading up: what is ahead of the wearer is up on it. It has no sweep and no scope. Each enemy lights the rim the way it lies, wider and brighter the nearer it is, and its light leaks out past the rim into the room. One within INNER metres comes in off the rim as a blip, toward the middle as it closes. Fodder and tough are amber, an elite magenta and a boss violet, and an elite or a boss far off still has its notch on the rim. A blip within NEAR metres turns red (an elite or a boss keeps its colour) and blinks, faster the nearer it is (radarBlinkHz). Other bodies and loose guns are small and quiet, in their colours. With nothing near, the face only breathes.
// It comes in two parts, both in metres, facing -z as the wrist's face does, its right at -x. `under` is the glass and its glow, soft and coarse, for the world: a screen, so the lens glazes it and spills its light (view.mjs). Its half-clear parts are said in eighths in the red (`eighths`, view.mjs adds them; `soft` false where nothing blends). `marks` are the sharp lines and blips, which view.mjs lays over the picture at the screen's own pixels. `detail` (radarDetail) says how many sides and bins the face is cut into. `ahead` and `right`: the wearer's level ways ({ x, z }). → { under, eighths, marks, nearest (metres, or null) }.
export const RADAR = { r: 0.032, inner: 10, near: 7 };
// How fast a blip blinks, a whole on and off a second, for an enemy `d` metres off: 6 at NEAR, rising faster as it closes, to 16 at the wearer. Beyond NEAR it does not blink (0).
export const radarBlinkHz = (d) => (d === null || d >= RADAR.near ? 0 : 6 + 10 * Math.min(1, Math.max(0, 1 - d / RADAR.near)) ** 0.7);
// The face's cuts, by how wide it is on the screen in the screen's own pixels: a small face has fewer sides to its rings, fewer bins round its rim and plain blips.
export const RADAR_TIERS = [{ below: 44, sides: 20, bins: 16, shapes: false }, { below: 112, sides: 36, bins: 32, shapes: true }, { below: Infinity, sides: 56, bins: 48, shapes: true }];
// The tier for a face `wide` pixels across. `held` is the tier it has now: it is kept until the face is an eighth past that tier's edge, so the face does not flicker between two.
export function radarDetail(wide, held = -1) {
  let i = RADAR_TIERS.findIndex((t) => wide < t.below);
  if (held >= 0 && held < RADAR_TIERS.length && held !== i) {
    const top = RADAR_TIERS[held].below, bottom = held ? RADAR_TIERS[held - 1].below : 0;
    if (wide < top * 1.125 && wide > bottom / 1.125) i = held;
  }
  return i;
}
const TIER_INK = { fodder: 0xffa040, tough: 0xffc860, elite: 0xff4fd8, boss: 0xb070ff };
// Colours are held to steps of eight, so the few the glow mixes are remembered once each (paint.mjs keeps every colour it is given).
const mixInk = (a, b, t) => {
  t = Math.max(0, Math.min(1, t));
  let out = 0;
  for (const s of [16, 8, 0]) out |= Math.min(255, Math.round((((a >> s) & 255) * (1 - t) + ((b >> s) & 255) * t) / 8) * 8) << s;
  return out;
};
const inkOf = ([r, g, b]) => mixInk(0, (Math.min(255, r) << 16) | (Math.min(255, g) << 8) | Math.min(255, b), 1);
export function wristRadar(model, snapshot, { at, ahead, right, seat = -1, time = 0, seatColor = () => 0xffffff, tierOf = () => 'fodder', detail = 1, cheap = false, soft = true, blinkMost = Infinity }) {
  const R = RADAR.r, TAU = Math.PI * 2, cut = RADAR_TIERS[Math.max(0, Math.min(RADAR_TIERS.length - 1, detail))], sides = cut.sides, bins = cut.bins, eighths = [];
  // Where a thing lies from the wearer: its way on the face (an angle, up ahead, right at -x) and how far.
  const lie = (x, z) => {
    const dx = x - at.x, dz = z - at.z, d = Math.hypot(dx, dz);
    if (d < 1e-4) return { a: Math.PI / 2, d: 0 };
    return { a: Math.atan2((dx * ahead.x + dz * ahead.z) / d, -(dx * right.x + dz * right.z) / d), d };
  };
  // In off the rim: at INNER metres it is at the rim, nearer it is nearer the middle.
  const inside = (a, d) => { const k = R * 0.84 * Math.min(1, d / RADAR.inner) ** 0.85; return [Math.cos(a) * k, Math.sin(a) * k]; };
  const blinkOn = (d) => { const hz = Math.min(blinkMost, radarBlinkHz(d)); return !hz || (time * hz) % 1 < 0.5; };
  // Each enemy, and the light it throws round the rim: a bell of it about its way, wider the nearer it is.
  const glow = new Float32Array(bins), tint = new Float32Array(bins * 3), heads = [];
  let nearest = null;
  for (const [, hx,, hz,, kind = 'head'] of snapshot.heads || []) {
    const { a, d } = lie(hx, hz), tier = tierOf(kind), ink = TIER_INK[tier] || TIER_INK.fodder;
    heads.push({ a, d, tier, ink });
    if (nearest === null || d < nearest) nearest = d;
    const weight = Math.exp(-d / 20) * (tier === 'boss' ? 1.6 : tier === 'elite' ? 1.25 : 1), spread = 0.16 + 0.55 * Math.exp(-d / 6);
    for (let i = 0; i < bins; i++) {
      let off = Math.abs((i / bins) * TAU - a) % TAU;
      if (off > Math.PI) off = TAU - off;
      const g = weight * Math.exp(-(off * off) / (2 * spread * spread));
      glow[i] += g;
      tint[i * 3] += g * ((ink >> 16) & 255); tint[i * 3 + 1] += g * ((ink >> 8) & 255); tint[i * 3 + 2] += g * (ink & 255);
    }
  }
  const near = nearest !== null && nearest < RADAR.near, close = near ? 1 - nearest / RADAR.near : 0;
  // The face breathes when all is calm; near an enemy its halo reddens as it closes and swells, smoothly, slower than the blips blink.
  const breath = 0.5 + 0.5 * Math.sin((time * TAU) / 4), pulse = near ? (0.5 + 0.5 * Math.sin(time * TAU * (1.2 + 2.3 * close))) * close : 0;
  const calm = mixInk(0x1f8a58, 0x3cc888, breath), alarm = mixInk(calm, 0xff3a2a, close * 0.5 + pulse * 0.35);
  const binInk = (i, base, lift = 1) => {
    const g = Math.min(1, glow[i] * lift);
    if (g < 0.01) return base;
    return mixInk(base, inkOf([tint[i * 3] / glow[i], tint[i * 3 + 1] / glow[i], tint[i * 3 + 2] / glow[i]]), g);
  };
  const angleOf = (i) => (i / bins) * TAU;
  // A band round the face from r0 to r1, cut by the bins, each corner its bin's colour (inkIn and inkOut: by bin), so the colour runs smoothly round and across it.
  const band = (put, r0, r1, z, inkIn, inkOut, e) => {
    for (let i = 0; i < bins; i++) {
      const j = (i + 1) % bins, a0 = angleOf(i), a1 = angleOf(i + 1), c0 = Math.cos(a0), s0 = Math.sin(a0), c1 = Math.cos(a1), s1 = Math.sin(a1);
      const p = [r0 * c0, r0 * s0, z], q = [r1 * c0, r1 * s0, z], u = [r1 * c1, r1 * s1, z], v = [r0 * c1, r0 * s1, z];
      put(e, p, q, u, [inkIn(i), inkOut(i), inkOut(j)]); put(e, p, u, v, [inkIn(i), inkOut(j), inkIn(j)]);
    }
  };
  const square = (tri, x, y, h, z, ink, turn = 0) => {
    const c = Math.cos(turn) * h, s = Math.sin(turn) * h;
    const a = [x - c + s, y - s - c, z], b = [x + c + s, y + s - c, z], d = [x + c - s, y + s + c, z], f = [x - c - s, y - s + c, z];
    tri(a, b, d, ink); tri(a, d, f, ink);
  };
  // 🌫️ The glass and its glow (the world's): dark glass whose rim takes the colour of what lies that way, and a halo past the rim that carries it out into the room, fading in eighths.
  const under = model(({ tri }) => {
    const put = (e, a, b, c, ink) => { if (!soft && e > 0 && e < 4) return; tri(a, b, c, ink); eighths.push(soft ? e : 0); };
    for (let i = 0; i < sides; i++) {
      const a0 = (i / sides) * TAU, a1 = ((i + 1) / sides) * TAU;
      put(7, [0, 0, 0], [R * 0.6 * Math.cos(a0), R * 0.6 * Math.sin(a0), 0], [R * 0.6 * Math.cos(a1), R * 0.6 * Math.sin(a1), 0], 0x03100a);
    }
    band(put, R * 0.6, R, 0, () => 0x03100a, (i) => binInk(i, mixInk(0x0a2a1b, alarm, 0.25), 0.8), 7);
    const halo = [[1, 1.15, 3], [1.15, 1.35, 2], [1.35, 1.65, 1]].slice(0, cheap ? 2 : 3);
    // (Each band's colour falls toward the room's dusk as it goes out, so the last eighth has no edge to speak of.)
    const out = (i, r) => mixInk(binInk(i, alarm, 0.9 / r), 0x26283a, Math.min(0.5, (r - 1) / 1.3));
    for (const [r0, r1, e] of halo) band(put, R * r0, R * r1, 0.0004, (i) => out(i, r0), (i) => out(i, r1), e);
    // (A soft spot under each blip, so its light is glazed round it.)
    for (const h of heads) {
      if (h.d >= RADAR.inner) continue;
      const [x, y] = inside(h.a, h.d);
      square(put.bind(null, 3), x, y, R * 0.11, -0.0002, h.d < RADAR.near && h.tier !== 'elite' && h.tier !== 'boss' ? 0x801818 : mixInk(0, h.ink, 0.5), Math.PI / 4);
    }
  });
  // ✨ The sharp marks, over the glass.
  const marks = model(({ tri }) => {
    const ring = (r0, r1, z, ink) => band((e, a, b, c) => tri(a, b, c, ink), r0, r1, z, () => ink, () => ink, 0);
    ring(R * 0.975, R, -0.0001, near && blinkOn(nearest) ? 0xff4a3a : mixInk(0x2a9a66, 0x46e8a0, breath * 0.5));
    // The rim's lit arcs, thicker and brighter where the glow is strong.
    const tintOf = (i) => (glow[i] < 1e-3 ? 0 : inkOf([tint[i * 3] / glow[i], tint[i * 3 + 1] / glow[i], tint[i * 3 + 2] / glow[i]]));
    const edge = (i) => { const g = Math.min(1, glow[i]); return mixInk(mixInk(0x0a2a1b, tintOf(i), Math.min(1, g * 1.4)), 0xffffff, 0.3 * g); };
    const foot = (i) => mixInk(0x03100a, tintOf(i), 0.35 * Math.min(1, glow[i]));
    for (let i = 0; i < bins; i++) {
      const j = (i + 1) % bins, gi = Math.min(1, glow[i]), gj = Math.min(1, glow[j]);
      if (Math.max(gi, gj) < 0.08) continue;
      const a0 = angleOf(i), a1 = angleOf(i + 1), o = R * 0.975, r0 = R * (0.975 - 0.12 * gi), r1 = R * (0.975 - 0.12 * gj), z = -0.0002;
      tri([o * Math.cos(a0), o * Math.sin(a0), z], [r0 * Math.cos(a0), r0 * Math.sin(a0), z], [r1 * Math.cos(a1), r1 * Math.sin(a1), z], [edge(i), foot(i), foot(j)]);
      tri([o * Math.cos(a0), o * Math.sin(a0), z], [r1 * Math.cos(a1), r1 * Math.sin(a1), z], [o * Math.cos(a1), o * Math.sin(a1), z], [edge(i), foot(j), edge(j)]);
    }
    // Guns lying loose, and the other bodies: small and quiet. A body too far to come in is a tick on the rim.
    for (const it of snapshot.items || []) {
      if (it.kind !== 'shoot' || it.away || it.holder >= 0) continue;
      const { a, d } = lie(it.x, it.z);
      if (d >= RADAR.inner) continue;
      const [x, y] = inside(a, d);
      square(tri, x, y, R * 0.022, -0.0003, it.rail ? 0x2aa8a8 : 0xa88a40, Math.PI / 4);
    }
    for (const p of snapshot.players || []) {
      if (!p?.alive || p.seat === seat) continue;
      const { a, d } = lie(p.x, p.z), ink = seatColor(p.seat);
      if (d >= RADAR.inner * 1.5) {
        const c = Math.cos(a), s = Math.sin(a), w = R * 0.02;
        tri([c * R * 0.9 - s * w, s * R * 0.9 + c * w, -0.0003], [c * R * 0.9 + s * w, s * R * 0.9 - c * w, -0.0003], [c * R * 0.97, s * R * 0.97, -0.0003], ink);
        continue;
      }
      const [x, y] = inside(a, Math.min(d, RADAR.inner)), h = R * 0.05, t = R * 0.016;
      for (const [ox, oy, w2, h2] of [[0, h - t, h, t], [0, -h + t, h, t], [h - t, 0, t, h], [-h + t, 0, t, h]]) {
        tri([x + ox - w2, y + oy - h2, -0.0004], [x + ox + w2, y + oy - h2, -0.0004], [x + ox + w2, y + oy + h2, -0.0004], ink);
        tri([x + ox - w2, y + oy - h2, -0.0004], [x + ox + w2, y + oy + h2, -0.0004], [x + ox - w2, y + oy + h2, -0.0004], ink);
      }
    }
    // The enemies: an elite or a boss far off is a notch on the rim, pointing in; one within INNER is a blip by its tier.
    for (const h of heads) {
      const c = Math.cos(h.a), s = Math.sin(h.a);
      if (h.d >= RADAR.inner) {
        if (h.tier !== 'elite' && h.tier !== 'boss') continue;
        const w = R * (h.tier === 'boss' ? 0.07 : 0.05), o = R * 0.995, n = R * (h.tier === 'boss' ? 0.8 : 0.85);
        tri([c * o - s * w, s * o + c * w, -0.0005], [c * o + s * w, s * o - c * w, -0.0005], [c * n, s * n, -0.0005], h.ink);
        continue;
      }
      const [x, y] = inside(h.a, h.d), close = h.d < RADAR.near, on = blinkOn(h.d), special = h.tier === 'elite' || h.tier === 'boss';
      const ink = close && !special ? 0xff3030 : h.ink, z = -0.0006, size = R * (h.tier === 'boss' ? 0.1 : h.tier === 'fodder' ? 0.07 : 0.078) * (on ? 1 : 0.8);
      // (Blinking, its off beat is a smaller, dimmer mark, not nothing: it is never lost.)
      const shown = on ? ink : mixInk(0, ink, 0.6);
      if (!cut.shapes || h.tier === 'fodder') square(tri, x, y, size, z, shown, Math.PI / 4);
      else if (h.tier === 'tough') square(tri, x, y, size, z, shown);
      else if (h.tier === 'elite') tri([x, y + size * 1.3, z], [x - size * 1.2, y - size, z], [x + size * 1.2, y - size, z], shown);
      else {
        square(tri, x, y, size, z, shown, Math.PI / 4);
        square(tri, x, y, size * 0.45, z - 0.0001, on ? 0xffffff : 0x200808, Math.PI / 4);
      }
    }
    // The wearer: a chevron in the middle, pointing ahead.
    const k = R * 0.06;
    tri([0, k * 1.3, -0.0008], [k, -k, -0.0008], [0, -k * 0.4, -0.0008], 0xe8fff4);
    tri([0, k * 1.3, -0.0008], [0, -k * 0.4, -0.0008], [-k, -k, -0.0008], 0xe8fff4);
  });
  return { under, eighths, marks, nearest };
}

// Short captions for the controls actually in use. Keys that do the same thing
// share a row (e.g. W+D), while moving, looking and boosting can each stay lit.
const KEY_CONTROLS = {
  KeyW: 'w', KeyA: 'a', KeyS: 's', KeyD: 'd', ArrowLeft: 'left', ArrowRight: 'right', ArrowUp: 'up', ArrowDown: 'down',
  Space: 'space', ShiftLeft: 'shift', ShiftRight: 'shift', ControlLeft: 'ctrl', AltLeft: 'alt', AltRight: 'alt', KeyC: 'c', CapsLock: 'caps',
  KeyE: 'e', KeyF: 'f', KeyQ: 'q', KeyX: 'x', KeyZ: 'z', KeyV: 'v',
  KeyB: 'b', KeyO: 'o', KeyP: 'p', KeyR: 'r', Tab: 'tab', Enter: 'enter',
  Escape: 'esc', BracketLeft: '[', BracketRight: ']',
};

function controlAction(key, c) {
  switch (key) {
    case 'LS': case 'w': case 'a': case 's': case 'd':
      return c.docked ? 'look' : c.rope ? 'climb / steer' : c.crown ? 'steer' : c.bike || c.drone ? 'fly' : 'move';
    case 'left': case 'right': return c.docked ? 'cursor' : c.locked ? 'switch target' : 'look';
    case 'RS': case 'up': case 'down': return c.docked || c.locked ? 'cursor' : 'look';
    case 'RT': return c.docked || c.panel ? 'push' : c.drone ? 'boost' : c.gun ? 'fire' : c.nade ? 'hold to aim' : c.throwable ? 'throw' : c.item ? 'use' : c.stage ? 'grab' : null;
    case 'LT': case 'z': return 'zoom';
    case 'RB': return c.docked ? 'leave screen' : 'auto-lock';
    case 'caps': return 'auto-lock';
    case 'A': return c.docked || c.panel ? 'push' : c.drone ? (c.locked ? 'orbit' : null) : c.bike ? 'up' : c.rope ? 'vault / release' : 'jump';
    case 'space': return c.drone ? null : c.bike ? 'up' : c.rope ? 'vault / release' : 'jump';
    case 'B': return c.docked ? 'leave screen' : c.drone ? (c.peer ? 'warp to drone' : c.locked ? 'release' : 'warp home') :
      c.locked ? 'release' : c.bike ? 'down' : c.crown ? 'squat' : 'crouch';
    case 'X': return c.docked ? 'leave screen' : c.drone ? (c.screen ? 'enter screen' : null) : c.item ? 'hold to drop' : !c.stage ? 'paint' : null;
    case 'Y': case 'v': return 'camera';
    case 'L3': return c.docked ? 'zoom' : c.drone ? (c.canTake ? 'take body' : null) : c.third ? 'camera distance' : 'sprint';
    case 'BACK': return 'full screen';
    case 'START': return 'wrist history';
    case 'LB': case 'r': case 'tab': return !c.drone ? 'wrist' : null;
    case 'D<': return c.docked || c.locked ? 'previous target' : c.bike || c.nearBike ? 'bike' : null;
    case 'D>': return c.docked || c.locked ? 'next target' : 'wrist history';
    case 'D^': case 'Dv': return c.car ? 'floor' : null;
    case 'alt': return !c.drone && !c.bike && !c.docked ? 'walk' : null;
    case 'c': return !c.drone && !c.bike && !c.docked ? (c.crown ? 'squat' : 'crouch') : null;
    case 'shift': case 'ctrl': return c.drone ? null : c.bike ? 'down' : c.crown ? 'squat' : 'crouch';
    case 'b': return c.drone ? (c.peer ? 'warp to drone' : 'warp home') : c.bike || c.nearBike ? 'bike' : null;
    case 'o': return c.drone && c.locked ? 'orbit' : null;
    case 'p': return c.drone ? (c.canTake ? 'take body' : null) : 'drone';
    case 'q': return !c.drone && c.item ? 'drop' : null;
    case 'x': return !c.drone && !c.stage ? 'paint' : null;
    case 'e': case 'f':
      if (c.drone && key === 'e') return 'boost';
      return c.docked ? 'leave screen' : c.screen ? 'enter screen' : c.drone ? 'full screen' :
        c.gun ? 'fire' : c.nade ? 'hold to aim' : c.throwable ? 'throw' : c.item ? 'use' : c.stage ? 'grab' : null;
    case 'enter': return c.docked || c.panel ? 'push' : !c.drone && c.gun ? 'fire' : null;
    case '[': case ']': return c.locked || c.docked ? 'switch target' : null;
    case 'esc': return c.docked ? 'leave screen' : c.locked ? 'release' : null;
    default: return null;
  }
}

export function heldControlHints(memory, now, input, controls, context) {
  const scope = context && `${input}:${context.drone ? 'drone' : 'body'}:${context.layout || ''}`;
  if (memory.scope !== scope) { memory.scope = scope; memory.controls = new Map(); }
  if (!scope) return [];
  const keys = new Set(input === 'keys' ? controls.map(code => KEY_CONTROLS[code]).filter(Boolean) : controls);
  for (const key of keys) {
    const old = memory.controls.get(key);
    if (old?.held) {
      old.last = now;
      if (old.long && now - old.since >= old.long[0]) old.action = old.long[1];
      continue;
    }
    const action = controlAction(key, context);
    if (!action) continue;
    let long = null;
    if (key === 'RB' && !context.docked) long = [180, 'target nearest'];
    if (key === 'START') long = [HOLD_MS.leave, 'to prompt'];
    if (key === 'Y' && (!context.drone || context.canTake)) long = [HOLD_MS.drone, context.drone ? 'take body' : 'become drone'];
    memory.controls.set(key, { action, held: true, since: now, last: now, long });
  }
  const rows = new Map();
  for (const [key, entry] of memory.controls) {
    if (!keys.has(key)) {
      if (entry.held) entry.last = now;
      entry.held = false;
      if (now - entry.last >= 850) { memory.controls.delete(key); continue; }
    }
    let row = rows.get(entry.action);
    if (!row) { row = { action: entry.action, keys: [], held: false, last: entry.last }; rows.set(entry.action, row); }
    row.keys.push({ key, held: entry.held });
    row.held ||= entry.held;
    row.last = Math.max(row.last, entry.last);
  }
  // Put sustained actions last: small displays trim older released taps first.
  return [...rows.values()].sort((a, b) => Number(a.held) - Number(b.held) || a.last - b.last);
}
