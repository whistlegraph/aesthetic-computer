// A virtual eye below the court sees real geometry, including things outside
// the player's view. Its left-handed basis preserves the mirror reversal.
export function mirrorCamera(target, source, floor = 0) { mirrorAbout(target, source, [0, 1, 0], floor); }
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
export function reflectionSize(width, height, tiles=false) {
  // All bank panels share one cropped target at the same pixel budget.
  if (tiles) return Math.max(width,height)>1280 ? [512,512] : [320,320];
  const longest = Math.max(1, width, height);
  const size = Math.max(512, Math.min(1024, Math.ceil(longest / 256) * 256));
  const dimension = value => Math.max(512, Math.round(value * size / longest / 64) * 64);
  return [dimension(width), dimension(height)];
}

// The opening's span asks for two samples per visible pixel on each axis.
// Keep the full room target on approach. Step down only after the eye has
// backed well away from a threshold, so small turns reuse the texture.
export function portalSize(width, height, span, previous) {
  const full = reflectionSize(width, height);
  if (!span) return full;
  const share = Math.max(width * span[0] / full[0], height * span[1] / full[1]);
  let scale = 1;
  for (const step of [.5, .25]) {
    const limit = previous?.width > full[0] * step ? .75 * step : step;
    if (share > limit) break;
    scale = step;
  }
  return [full[0] * scale, full[1] * scale];
}
