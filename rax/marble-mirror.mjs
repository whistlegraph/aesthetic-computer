// A virtual eye below the court sees real geometry, including things outside
// the player's view. Its left-handed basis preserves the mirror reversal.
export function mirrorCamera(target, source, floor = 0) {
  const flip = a => [a[0], -a[1], a[2]];
  target.eye = { ...source.eye, y: 2 * floor - source.eye.y };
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
