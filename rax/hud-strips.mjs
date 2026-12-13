// 🧭 The top and the foot of the screen, for every world that has them: rax's view and uni's cockpit outside.
// What stands where, in which order and how far apart is decided here; each world measures its own type and
// paints with its own renderer. Everything is in HUD pixels from the screen's top left, `unit` to a type pixel.
export const ROW = 10; // a row of type, in units

// Where you are, as the corner says it: x,y,z, each in its axis' colour, the commas dim and nothing between.
// `whole` rounds them (a tall screen has no room for the tenths).
export function placeSpans(at, inks, dim, whole = false) {
  const spans = [];
  for (const axis of ['x', 'y', 'z']) {
    if (spans.length) spans.push({ text: ',', color: dim, gap: 0 });
    spans.push({ text: whole ? String(Math.round(at[axis])) : at[axis].toFixed(1), color: inks[axis], gap: 0 });
  }
  return spans;
}

// The top left: the place, then a short hint after it on the same row when there is room, under it when there is
// not; the whole of it is one thing to press.
//   label   how wide the place is in the world's own type, { wide, small }: the small is taken when `compact` asks,
//           or on a wide screen when the full one does not fit
//   hint    how wide the hint is (0: none)
//   clock   a thing standing in the top right, { x, h }: the place goes under it when it cannot go beside it
//   press   the least a finger needs, measured from the screen's corner (0: a mouse)
export function topLeft({ unit = 1, width, height, safeX, safeY, label, hint = 0, clock = null, compact = false, press = 0 }) {
  const available = (clock?.x ?? width - safeX) - safeX - 2 * unit;
  compact = compact || (height <= width && label.wide > available);
  const labelW = compact ? label.small : label.wide;
  const belowClock = labelW > available && clock ? clock.h + 2 * unit : 0;
  const hintOffset = labelW ? labelW + 4 * unit : 0;
  const sameLine = hintOffset + hint <= (belowClock ? width - 2 * safeX : available);
  const wrapGap = hint && !sameLine ? 3 * unit : 0; // (the hint on a row of its own stands clear of the place's numbers)
  const h = (hint && !sameLine ? 2 : 1) * ROW * unit + wrapGap;
  const buttonW = sameLine && hint ? hintOffset + hint : Math.max(labelW, hint);
  const y = safeY + belowClock;
  return {
    compact, labelW, sameLine, rows: (h + belowClock) / (ROW * unit),
    rect: { x: safeX, y, w: press ? Math.max(buttonW, press - safeX) : buttonW, h: press ? Math.max(h, press - safeY) : h },
    label: { x: safeX, y },
    hint: hint ? { x: safeX + (sameLine ? hintOffset : 0), y: sameLine ? y : y + ROW * unit + wrapGap } : null,
  };
}

// The foot: rows of keys and what they do, in the bottom right, the last row lowest. `wide` is the widest row.
// The box is where the rows ask to stand (a world with other things down there may move it); a row's type is
// centred across it, `up(i)` over the last row, and hangs `lift` under the box's foot, so that the foot of the
// type stands the screen's own margin from the edge, as the top's head does from the top.
export function footRows({ unit = 1, width, height, safeX, safeY, wide, count }) {
  const step = (height < 240 * unit ? 11 : 14) * unit, h = step * count, lift = 6 * unit, w = wide + 2 * unit;
  return { step, lift, box: { x: width - safeX - w, y: height - safeY - h - lift, w, h }, up: (i) => (count - 1 - i) * step };
}
