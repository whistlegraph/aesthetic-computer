// A virtual eye below the court sees real geometry, including things outside
// the player's view. Its left-handed basis preserves the mirror reversal.
export function mirrorCamera(target, source, floor = 0) { mirrorAbout(target, source, [0, 1, 0], floor); }
// 🕳️ The eye itself, as the card's second drawing (the world straight through a hole: mirrors.mjs, view.mjs).
export function sameCamera(target, source) {
  target.eye = { ...source.eye };
  for (const axis of ['forward', 'right', 'up']) target[axis] = [...source[axis]];
  const wide = source.card ? source.stretch || 1 : 1;
  target.sx = source.sx * wide; target.sy = source.sy * wide;
  target.shiftX = source.shiftX || 0; target.shiftY = source.shiftY || 0;
  target.card = true; target.stretch = 1; target.halvings = 0; target.lens = 0;
  target.frame();
}
// 🪞 The same through any plane, n · p = offset in the room's metres (n of
// length one): the glass stands up (glass.mjs).
export function mirrorAbout(target, source, n, offset) {
  const flip = (a) => { const k = 2 * (a[0] * n[0] + a[1] * n[1] + a[2] * n[2]); return [a[0] - k * n[0], a[1] - k * n[1], a[2] - k * n[2]]; };
  const e = source.eye, k = 2 * (e.x * n[0] + e.y * n[1] + e.z * n[2] - offset);
  target.eye = { ...e, x: e.x - k * n[0], y: e.y - k * n[1], z: e.z - k * n[2] };
  for (const axis of ['forward', 'right', 'up']) target[axis] = flip(source[axis]);
  const wide = source.card ? source.stretch || 1 : 1;
  target.sx = source.sx * wide;
  target.sy = source.sy * wide;
  target.shiftX = source.shiftX || 0;
  target.shiftY = source.shiftY || 0;
  target.card = true;
  target.stretch = 1;
  target.halvings = 0;
  target.lens = 0;
  target.frame();
}


// Keep the reflected scene sharp at low display density without expanding the
// atlas used by individual paintings. Quantize sizes so small resizes reuse it.
export function reflectionSize(width, height) {
  const longest = Math.max(1, width, height);
  const size = Math.max(512, Math.min(1024, Math.ceil(longest / 256) * 256));
  const dimension = value => Math.max(512, Math.round(value * size / longest / 64) * 64);
  return [dimension(width), dimension(height)];
}
