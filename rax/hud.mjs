import { eyeRows, eyeInks } from './guest-eye.mjs';
import { exitTarget } from './prompt-layer.mjs';
import { qrcode, ErrorCorrectLevel } from './qr.mjs';
import { HOLD_MS } from './controller.mjs';
import { tint } from './paint.mjs';

// Repair joined Aesel request openers only when a request follows.
export function typedChatText(text) {
  return text.replace(/^(aesel)(maybe|can|please)(?=\s+\S)/i, '$1 $2');
}

// Keep the timed label and use regular message glyphs when they fit
// beside it without increasing the number of scrollback rows.
export function scrollbackLayout(chatLayout) {
  return (line, columns) => {
    const label = chatLayout(line, columns);
    if (label.pitch !== 1 || !label.stamp) return label;
    const full = chatLayout({ ...line, receivedAt: undefined }, columns);
    const pitch = full.pitch ?? 6;
    if (pitch !== 6 || full.rows.length > label.rows.length) return label;
    for (const row of full.rows) {
      if (row.some(word => label.indent + (word.offset + word.width) * pitch > columns * 6)) return label;
    }
    return { ...label, label, rows: full.rows, indent: label.indent / pitch, pitch };
  };
}

export const SPEECH_HOLD = .95;
// Lower subtitles still follow only audible words.
export function activeSpeechWord(vox) {
  const word = vox?.line?.vox?.words?.[vox.word];
  if (vox?.loading || typeof word?.w !== 'string' || !word.w.trim()) return null;
  return vox.seconds >= word.s && vox.seconds < word.e ? word.w : null;
}

// Playback owns the caption, even when an older chat line is replayed.
export function overheadChat(chat, room, member) {
  const vox = chat?.vox ?? chat?.captionTail, line = vox?.line;
  if (!room || !(member?.seat >= 0) || !line || line.room !== room ||
      line.seat !== member.seat || (!vox.local && !chat.lines?.includes(line)) ||
      (line.handle || null) !== (member.handle || null) ||
      (!line.handle && line.name !== member.name)) return null;
  const words = line.vox?.words, word = words?.[vox.word], t = vox.seconds;
  if (vox.loading || typeof word?.w !== 'string' || !word.w.trim() || !(t >= word.s && t < word.e + SPEECH_HOLD)) return null;

  const text = word.w, count = Array.from(text).length;
  const letter = t >= word.e ? -1 : word.starts?.length === count
    ? Math.max(0, word.starts.findLastIndex(start => start <= t))
    : Math.min(count - 1, Math.floor(count * (t - word.s) / (word.e - word.s)));
  const colors = line.colors?.length ? line.colors : member.colors;
  const palette = colors?.length ? colors.map(c => typeof c === 'number' ? c : (c.r << 16) | (c.g << 8) | c.b) : [0x80d9ff];
  const light = c => .3 * (c >> 16 & 255) + .59 * (c >> 8 & 255) + .11 * (c & 255);
  const deep = palette.reduce((a, c) => light(c) < light(a) ? c : a);
  // Cap bright backgrounds and lift dark handle inks toward white.
  const back = tint(deep, Math.min(.5, 55 / Math.max(1, light(deep))));
  const inks = palette.map(c => 0xffffff ^ tint(c ^ 0xffffff, .42));
  return { text, words, index: vox.word, letter, inks, back, shade: tint(back, .3) };
}

// Hold a short phrase still as the highlight moves. Page at two rows, keeping
// even the current letter of an unbroken word inside the available width.
export function speechRows(speech, width) {
  const start = speech.index - speech.index % 3;
  const rows = [[]];
  let used = 0, focus = 0, color = 0;
  for (let i = start; i < Math.min(start + 3, speech.words.length); i++) {
    const word = speech.words[i].w;
    if (typeof word !== 'string' || !word.trim()) continue;
    const gap = 6;
    if (used && used + gap + 6 * Array.from(word).length - 1 > width) { rows.push([]); used = 0; }
    if (used) used += gap;
    let j = 0;
    for (const ch of word) {
      const w = 5; // font_1 advances six pixels including the space after the ink
      if (used && used + w > width) { rows.push([]); used = 0; }
      const current = i === speech.index;
      const lit = current && j === speech.letter;
      if (lit || (current && speech.letter < 0)) focus = rows.length - 1;
      rows.at(-1).push({ ch, x: used, w, current, lit, ink: speech.inks[color++ % speech.inks.length] });
      used += w + 1;
      j++;
    }
  }
  const first = focus - focus % 2;
  return rows.slice(first, first + 2);
}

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

const QR_MARGIN = 1; // Compact codes carried by world tags.
export function compactQr(cells, cssPerUnit, deviceScale = 1) {
  const pitch = Math.max(1, Math.ceil(Math.max(1, 3 / deviceScale) / cssPerUnit));
  return { module: pitch, size: (cells.length + 2 * QR_MARGIN) * pitch };
}

// The room's corner patch is read from across the room. Its quiet zone is two modules over and under the code inside its frame: it was the full four, and the card stood wider and taller than it needed (2026-12-05, @jeffrey: "lose a few pixels in width / height of margin of qr code to make the whole thing a little tighter"). Left and right it is three, so the label under it, as wide as the code's frame, has room beside the rax.ac mark (2026-12-10, @jeffrey: "extra thickness so the label left and right can have more margin … in the white of the qr code").
export function joinPatchQr(cells, unit = 1) {
  const margin = 2, marginX = 3;
  return { module: unit, margin, marginX, size: (cells.length + 2 * margin) * unit, width: (cells.length + 2 * marginX) * unit };
}

// `size` is the white's height; `width` and `marginX` default to it and `margin` for a square code.
export function drawQr(rect, cells, left, top, { module, size, width = size, margin = QR_MARGIN, marginX = margin }) {
  rect(left, top - size, 0.000002, width, size, 0xffffff);
  cells.forEach((row, y) => {
    for (let col = 0; col < row.length;) {
      if (!row[col]) { col++; continue; }
      const start = col++;
      while (col < row.length && row[col]) col++;
      rect(left + (start + marginX) * module, top - (y + margin + 1) * module,
        0, (col - start) * module, module, 0x000000);
    }
  });
}

// The shirt carries the night version of the corner invite.
export const joinPatchNight = { plate: 0x200c32, sides: [0x4df0c0, 0xff5fb4, 0x8f6bff, 0xffd866] };

// 📺 The join card's label is glitch fuzz on a flat plate, not a plate fading to black (2026-12-10, @jeffrey: "i dont like the black fade or edge having black … it should be more like glitch fuzz / raxfuzz"). Its static is dashes, as a wrist's face skizzes (wrist.mjs wristSkizz), with now and then a row torn across. Away from the letters a dash is one of the frame's four colours turned down, or a fleck of snow; in `quiet`, the boxes round the letters, only the plate's own near tones, so the letters keep their contrast.
// `cols` by `rows`: the label inside its frame. `quiet`: [x0, y0, x1, y1] in its cells, rows counted down from the top, ends exclusive. `frame`: which static. → [[x, y, w, colour]], one row each.
const mixInk = (a, b, k) => { // (view.mjs has its own, the same)
  const at = shift => Math.round((a >> shift & 255) * (1 - k) + (b >> shift & 255) * k);
  return (at(16) << 16) | (at(8) << 8) | at(0);
};
export function labelFuzz(cols, rows, { frame = 0, day = false, plate, sides, quiet = [] }) {
  const hash = (n, m) => {
    let h = (Math.imul(n | 0, 374761393) + Math.imul(m | 0, 668265263) + Math.imul(frame + 1, 2246822519)) | 0;
    h = Math.imul(h ^ (h >>> 13), 1274126177);
    return ((h ^ (h >>> 16)) >>> 0) / 4294967296;
  };
  // (By night the near tones stay as dark as the plate, a little bluer or redder; by day a little deeper. A loud dash is a side's colour near half way.)
  const soft = day ? sides.map(c => mixInk(plate, c, .12)) : [mixInk(plate, 0x000000, .25), mixInk(plate, sides[2], .04), mixInk(plate, sides[1], .03)];
  const loud = sides.map(c => mixInk(plate, c, day ? .35 : .5));
  const snow = mixInk(plate, 0xffffff, day ? 1 : .5);
  const near = (x, y, w) => quiet.some(([x0, y0, x1, y1]) => x < x1 && x + w > x0 && y >= y0 && y < y1);
  const tone = (x, y, w, r1, r2) => near(x, y, w) ? soft[Math.floor(r1 * soft.length)] : r2 < .08 ? snow : loud[Math.floor(r1 * loud.length)];
  const dashes = [];
  for (let n = 0, count = Math.round(cols * rows * .09); n < count; n++) {
    const x = Math.floor(hash(n, 1) * cols), y = Math.floor(hash(n, 2) * rows);
    const w = Math.min(cols - x, 1 + Math.floor(hash(n, 3) ** 2 * 4));
    dashes.push([x, y, w, tone(x, y, w, hash(n, 4), hash(n, 5))]);
  }
  if (hash(0, 6) < .6) { // (a row torn across)
    const y = Math.floor(hash(0, 7) * rows), w = Math.max(2, Math.round(cols * (.3 + .5 * hash(0, 8)))), x = Math.floor(hash(0, 9) * (cols - w + 1));
    dashes.push([x, y, w, tone(x, y, w, hash(0, 10), 1)]);
  }
  return dashes;
}

// Keep the HUD on the world pixel grid, including the curved-corner inset.
const EDGE_INSET = 4;
export function hudLayout(width, height, cells, scale = 1, fixedUnit = 0, fullscreenInsets = null) {
  const unit = fixedUnit > 0 ? fixedUnit : 1;
  const edge = EDGE_INSET * unit;
  const curve = fullscreenInsets ? Math.max(4 * unit, Math.ceil(Math.min(width,height) * .025)) : 0;
  const safeX = edge + Math.max(curve, Math.ceil((fullscreenInsets?.x || 0) / scale));
  const safeY = edge + Math.max(curve, Math.ceil((fullscreenInsets?.y || 0) / scale));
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
    const symbol = it.rocket ? 'rocket' : it.rail ? 'railgun' : it.scatter ? 'shotgun' : it.auto ? 'smg' : 'pistol';
    // 🔹 A gun is a little gold pip (a railgun's cyan), beside whoever holds it.
    paint(px + (held ? 3 : -1), py - (held ? 2 : 1), 2, symbol === 'railgun' ? 1 : 2, symbol === 'railgun' ? 0x41f8f9 : symbol === 'rocket' ? 0xff7a1a : 0xffcc63, 0.000002);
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

// Short captions for the controls actually in use. Keys that do the same thing
// share a row (e.g. W+D), while moving, looking and boosting can each stay lit.
const KEY_CONTROLS = {
  KeyW: 'w', KeyA: 'a', KeyS: 's', KeyD: 'd', ArrowLeft: 'left', ArrowRight: 'right', ArrowUp: 'up', ArrowDown: 'down',
  Space: 'space', ShiftLeft: 'shift', ShiftRight: 'shift', ControlLeft: 'ctrl', AltLeft: 'alt', AltRight: 'alt', KeyC: 'c', CapsLock: 'caps',
  KeyE: 'e', KeyF: 'f', KeyQ: 'q', KeyX: 'x', KeyZ: 'z',
  KeyB: 'b', KeyO: 'o', Slash: '/', KeyR: 'r', Tab: 'tab', Enter: 'enter',
  Escape: 'esc', BracketLeft: '[', BracketRight: ']',
};

// Show the action before the first press. hintSpans maps RT to a stickless pad's use button.
export function obbyHint(input,action,song) {
  if (action==='torch')
    return input==='pad' ? '[RT] take torch' : input==='keys' ? 'Click or {F} to take torch' : 'Tap to take torch';
  if (action==='wings')
    return input==='pad' ? '[RT] take wings' : input==='keys' ? 'Click or {F} to take wings' : 'Tap to take wings';
  const title=song==='fire' ? 'Sad Campfire' : 'OBBY';
  if (input === 'pad') return '[RT] raise '+title;
  if (input === 'keys') return 'Click or {F} raise '+title;
  return 'Tap to raise '+title;
}

const stoneControl = input => input === 'pad' ? '[RT]' : input === 'keys' ? 'Click or {F}' : 'Tap';

export function headsHint(input) {
  return stoneControl(input) + ' to start Flying Heads';
}

export const jungleEntry = (seconds, swimming) => (swimming ? 'Swim' : 'Walk') + ' into the Jungle (' + seconds + 's)';

export function doorHint(input, door) {
  if (door?.label) {
    if (door.action==='handle') return 'Get a handle for '+door.label;
    if (door.action==='drop') return door.label+' - '+(input==='pad' ? '[X] drop item' : input==='keys' ? '{X} drop item' : 'Tap Drop');
    return stoneControl(input)+' for '+door.label;
  }
  switch (door?.action) {
    case 'open': return stoneControl(input) + ' to open the Jungle door';
    case 'walk': return jungleEntry(door.seconds, door.swimming);
    case 'enter': return stoneControl(input) + " to enter Fungushead's room";
    case 'drop': return "Fungushead's room - " + (input === 'pad' ? '[X] drop item' : input === 'keys' ? '{X} drop item' : 'Tap Drop');
    case 'handle': return 'Get a handle to enter ' + (door.stone === 'jungle' ? 'the Jungle' : "Fungushead's room");
    default: return null;
  }
}

export function flowerHint(input, action) {
  return stoneControl(input) + (action === 'join' ? ' to join fight' : ' for a random flower');
}

export function serveHint(input) {
  if (input === 'pad') return '[RT] serve RAX BALL';
  if (input === 'keys') return 'Click or {F} serve RAX BALL';
  return null;
}

export function saberHint(input,action,rockets=false) {
  const use = stoneControl(input);
  if (rockets) {
    if (action==='take') return use+' for Rocket Fight';
    if (action==='join') return use+' to join Rocket Fight';
    if (action==='solo') return input==='pad' ? '[X] return launcher' : input==='keys' ? '{X} return launcher' : 'Drop to return launcher';
    return null;
  }
  if (action==='take') return use+' to take a saber';
  if (action==='join') return use+' to duel';
  if (action==='wait') return input==='pad' ? '[X] return saber' : input==='keys' ? '{X} return saber' : 'Drop to return saber';
  return null;
}

export function guestViewHint(source, watchingPaint = false) {
  if (watchingPaint) {
    if (source === 'touch') return 'Tap QR to paint';
    if (source === 'pad') return 'Scan QR to paint  [Y] view';
    return 'Click QR to paint  {V} view';
  }
  if (source === 'pad') return '[Y] change view';
  if (source === 'touch') return null;
  return 'Click or {V} to change view';
}

// 🪞 A second screen on the same account follows the player. On glass the
// action already has its own button. Y commits on release after the hold.
const mirrorHint = (action, instruction, reserve = action) => {
  const status = 'Just watching';
  return { status, action, reserve, label: status + '. Another screen controls your player. ' + instruction };
};
const mirrorKeys = mirrorHint('{Q} Play here', 'Press Q to play here.');
const mirrorTouch = mirrorHint('', 'Tap Play here to take control.');
const mirrorReady = mirrorHint('Release [Y] to play here', 'Release Y to play here.');
const mirrorPad = mirrorHint('Hold [Y] to play here', 'Hold Y, then release to play here.', mirrorReady.action);
export function mirrorViewHint(source, ready = false) {
  if (source === 'touch') return mirrorTouch;
  if (source === 'pad') return ready ? mirrorReady : mirrorPad;
  return mirrorKeys;
}

function controlAction(key, c) {
  if (key === 'R3') key = 'A';
  if (c.disabled) return null;
  if (c.rocketFight && !c.docked && !c.panel) {
    if (key==='X' || key==='x') return c.rocketFight==='solo' ? 'return launcher' : null;
    if (['f','RT','e','o','/'].includes(key)) {
      if (c.rocketFight==='take') return 'Rocket Fight';
      if (c.rocketFight==='join') return 'join fight';
    }
  }
  if (c.saber && !c.docked && !c.panel) {
    const use = key==='f' || key==='RT' || key==='e';
    if ((key==='X' || key==='x') && (c.saber==='fight' || c.saber==='wait')) return c.saber==='wait' ? 'return saber' : null;
    if (c.saber==='fight' && key==='B') return 'duck';
    if (use && c.saber==='fight') return c.air ? 'air cut' : 'strike';
    if (use && c.saber==='wait') return null;
    if ((key==='f' || key==='RT' || key==='o' || key==='/') && (c.saber==='take' || c.saber==='join'))
      return c.saber==='join' ? 'duel' : 'take saber';
  }
  if (!c.docked && !c.panel && (key === 'f' || key === 'o' || key === '/' || key === 'RT')) {
    if (c.door?.action === 'open' || c.door?.action === 'enter') return c.door.action;
    if (c.door?.action === 'handle') return 'get a handle';
    if (c.soccer || c.obby || c.flower || c.flyingHeads)
      return c.flyingHeads ? 'spin' : typeof c.flower === 'number' ? 'fight' : c.flower || (c.obby==='wings' ? 'take' : c.obby ? 'raise' : 'serve');
  }
  if (c.campfire && !c.docked && !c.panel) {
    if (['LS','w','a','s','d'].includes(key)) return null; // The steering hint includes the destination.
    if (key==='A' || key==='space') return c.campfire==='pilot' ? 'brake' : null;
    if (key==='shift' || key==='ctrl' || key==='c' || (key==='B' && !c.locked)) return c.campfire==='ferry' ? null : 'step off';
  }
  if (c.swimming && !c.docked) {
    if (['LS','w','a','s','d'].includes(key)) return 'swim';
    if (['shift','ctrl','c'].includes(key) || (key === 'B' && !c.locked)) return 'dive';
    if (key === 'L3' || key === 'space' || (key === 'A' && !c.panel)) return null;
  }
  if (!c.drone && !c.docked && c.board) {
    const skate = c.board === 'skateboard';
    switch (key) {
      case 'LS': return skate ? 'push / carve' : 'drive / steer';
      case 'w': return skate ? 'push' : 'drive';
      case 's': return skate ? 'brake / reverse' : 'reverse';
      case 'a': case 'd': return skate ? 'carve' : 'steer';
      case 'space': case 'L3': return skate ? 'jump off' : 'jump';
      case 'A':
        return c.panel ? 'push' : skate ? 'ollie' : 'jump';
      case 'B': case 'shift':
        if (key === 'B' && c.locked) return 'release';
        return skate ? 'duck' : c.pipeAir ? 'break out' : 'pump';
      case 'ctrl': return null;
      case 'c': return skate && c.air ? 'kickflip' : null;
    }
  }
  switch (key) {
    case 'LS': case 'w': case 'a': case 's': case 'd':
      return c.docked ? 'look' : c.rope ? 'climb / steer' : c.crown ? 'steer' : c.boat ? 'row' : c.drone ? 'fly' : 'move';
    case 'left': case 'right': return c.docked ? 'cursor' : c.locked ? 'switch target' : 'look';
    case 'RS': if (c.cameraStick) return c.third ? 'zoom / orbit' : c.gun ? 'zoom / aim' : 'camera zoom';
      return c.docked || c.locked ? 'cursor' : 'look';
    case 'up': case 'down': return c.docked || c.locked ? 'cursor' : 'look';
    case 'RT': return c.docked || c.panel ? 'push' : c.drone ? 'boost' : c.spray ? 'spray' : c.gun ? 'fire' : c.nade ? 'hold to aim' : c.throwable ? 'throw' : c.noodle ? 'bop' : c.item ? 'use' : c.fists ? (c.stage ? 'grab / punch' : 'punch') : c.stage ? 'grab' : null;
    case 'LT': return 'zoom';
    case 'z': return 'zoom';
    case 'RB': return c.docked ? 'leave screen' : !c.drone && c.screen ? 'enter screen' : c.gun ? 'hunt' : 'watch'; // (the lock is a watch with empty hands and a hunt over a gun, 2026-12-12)
    case 'caps': return c.gun ? 'hunt' : 'watch';
    case 'A': return c.docked || c.panel ? 'push' : c.drone ? (c.locked ? 'orbit' : null) : c.boat ? 'swim' : c.rope ? 'vault / release' : 'jump';
    case 'space': return c.drone ? null : c.boat ? 'swim' : c.rope ? 'vault / release' : 'jump';
    case 'B': return c.docked ? 'leave screen' : c.drone ? (c.peer ? 'warp to drone' : c.locked ? 'release' : 'warp home') :
      c.locked ? 'release' : 'duck';
    case 'X': case 'x': return c.docked ? (c.drone ? 'leave screen' : null) : c.drone ? (c.screen ? 'enter screen' : null) : c.item || c.carryingGear || c.board ? 'drop' : null;
    case 'Y': return c.vehicle || (c.drone ? (c.canTake ? 'hold to take body' : null) : c.wrist === false ? null : 'camera');
    case 'L3': return c.docked ? 'zoom' : c.drone || c.bike ? null : 'dash';
    case 'BACK': return c.third && !c.drone && !c.docked ? 'camera distance' : 'full screen';
    case 'START': return c.wrist === false ? 'hold for ' + exitTarget : 'wrist history';
    case 'tab': return c.locked ? 'release' : c.gun ? 'hunt' : !c.drone && c.wrist !== false ? 'wrist' : null;
    case 'LB': case 'r': return !c.drone && !c.bike && !c.docked && c.wrist !== false ? 'wrist' : null;
    case 'D<': return c.docked || c.locked ? 'previous target' : c.vehicle || null;
    case 'D>': return c.docked || c.locked ? 'next target' : c.wrist === false ? null : 'wrist history';
    case 'D^': case 'Dv': return c.car ? 'floor' : null;
    case 'alt': return !c.drone && !c.bike && !c.docked && !c.swimming && !c.boat ? 'walk' : null;
    case 'c': return !c.drone && !c.bike && !c.docked ? 'duck' : null;
    case 'shift': case 'ctrl': return c.drone ? null : 'duck';
    case 'b': return c.drone ? (c.peer ? 'warp to drone' : 'warp home') : c.vehicle || null;
    case 'o': return c.drone && c.locked ? 'orbit' : null;
    case 'q': return c.drone ? (c.canTake ? 'take body' : null) : (c.canChooseDrone ? 'drone' : null);
    case 'e': case 'f':
      if (c.drone && key === 'e') return 'boost';
      return c.docked ? 'leave screen' : c.screen ? 'enter screen' : c.drone ? 'full screen' :
        c.spray ? 'spray' : c.gun ? 'fire' : c.nade ? 'hold to aim' : c.throwable ? 'throw' : c.noodle ? 'bop' : c.item ? 'use' : c.stage ? 'grab' : null;
    case 'enter': return c.panel ? 'push' : null;
    case '[': case ']': return c.locked || c.docked ? 'switch target' : null;
    case 'esc': return c.docked ? 'leave screen' : exitTarget;
    default: return null;
  }
}

export function heldControlHints(memory, now, input, controls, context) {
  const scope = context && !context.disabled && `${input}:${context.drone ? 'drone' : context.board || (context.bike ? 'bike' : context.boat ? 'boat' : context.rope ? 'rope' : context.crown ? 'crown' : 'body')}:${context.layout || ''}:${context.wrist !== false}:${!!context.swimming}:${!!context.soccer}:${context.obby || ''}:${context.campfire || ''}:${context.flower || ''}:${!!context.flyingHeads}:${context.door?.action || ''}`;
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
    if (key === 'START') long = [HOLD_MS.leave, 'to ' + exitTarget];
    if (key === 'Y' && (context.drone ? context.canTake : context.canChooseDrone)) long = [HOLD_MS.drone, context.drone ? 'take body' : 'become drone'];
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

export { eyeRows, eyeInks };
export const eyeAvatarWidth = eyeRows[0].length;
export function drawEyeAvatar(rect, left, baseline, unit) {
  for (let y = 0; y < eyeRows.length; y++) {
    const row = eyeRows[y];
    for (let x = 0; x < row.length;) {
      const start = x, ch = row[x++];
      while (row[x] === ch) x++;
      if (ch !== '.') rect(left + start * unit, baseline + (3-y) * unit, 0, (x-start) * unit, unit, eyeInks[ch]);
    }
  }
}
