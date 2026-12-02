// Share only the reticle's painted squares. World pixels, text and HUD panels never enter the stamp.
const side = 18;
export function validReticle(value) {
  return value === '' || (typeof value === 'string' && value.length === 432 && /^[A-Za-z0-9+/]+$/.test(value));
}

export function packReticle(rects, unit) {
  if (!rects.length) return '';
  let left = Infinity, right = -Infinity, bottom = Infinity, top = -Infinity;
  for (const [x, y, w, h] of rects) {
    left = Math.min(left, x); right = Math.max(right, x + w);
    bottom = Math.min(bottom, y); top = Math.max(top, y + h);
  }
  const scale = Math.min(1 / unit, side / Math.max(right - left, top - bottom));
  const dx = (side - (right - left) * scale) / 2, dy = (side - (top - bottom) * scale) / 2;
  const pixels = new Uint8Array(side * side);
  const level = c => Math.round((c & 255) / 51);
  for (const [x, y, w, h, color] of rects) {
    const col = Math.min(side - 1, Math.round(dx + (x - left) * scale));
    const row = Math.min(side - 1, Math.round(dy + (top - y - h) * scale));
    const stop = Math.min(side, Math.max(col + 1, Math.round(dx + (x + w - left) * scale)));
    const foot = Math.min(side, Math.max(row + 1, Math.round(dy + (top - y) * scale)));
    const index = 1 + 36 * level(color >> 16) + 6 * level(color >> 8) + level(color);
    for (let r = row; r < foot; r++) pixels.fill(index, r * side + col, r * side + stop);
  }
  return btoa(String.fromCharCode(...pixels));
}

export function reticleRuns(stamp) {
  const pixels = atob(stamp), runs = [];
  for (let row = 0; row < side; row++) for (let col = 0; col < side;) {
    const value = pixels.charCodeAt(row * side + col);
    const start = col++;
    if (!value || value > 216) continue;
    while (col < side && pixels.charCodeAt(row * side + col) === value) col++;
    const i = value - 1;
    runs.push([start - side / 2, side / 2 - row - 1, col - start,
      (Math.floor(i / 36) * 51 << 16) | (Math.floor(i / 6) % 6 * 51 << 8) | (i % 6 * 51)]);
  }
  return runs;
}
