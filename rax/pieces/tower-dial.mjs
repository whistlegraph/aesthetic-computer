// The tabletop radio on the stage shares its station selection across listeners.
const TOP = 16, KEY_H = 13, GAP = 2;

function keys(radio) {
  return [...radio.stations().map((s) => ({ id: s.id, label: s.label })), { id: 'off', label: 'off' }]
    .map((k, i) => ({ ...k, x: 3, y: TOP + i * (KEY_H + GAP), w: 58, h: KEY_H }));
}
export function stepCursor(y, step, stations) {
  const stride = KEY_H + GAP;
  const row = Math.max(0, Math.min(stations, Math.round((y - TOP - KEY_H / 2) / stride) + step));
  return { x: 32, y: TOP + row * stride + KEY_H / 2 };
}
const keyAt = (list, x, y) => list.find((k) => x >= k.x && x < k.x + k.w && y >= k.y && y < k.y + k.h) || null;

let over = null, down = null;
function boot() { over = down = null; }

// The analyzer supplies peak/trough pairs. Combine every source column covered
// by a screen pixel, including brief peaks that would disappear when sampled once.
function drawWave(ink, samples, x, y, width, color) {
  const bins = samples.length >> 1;
  let lastTop = y, lastBottom = y;
  const pen = ink(color);
  for (let col = 0; col < width; col++) {
    const first = Math.floor(col * bins / width);
    const end = Math.min(bins, Math.max(first + 1, Math.floor((col + 1) * bins / width)));
    let high = samples[first * 2], low = samples[first * 2 + 1];
    for (let b = first + 1; b < end; b++) {
      high = Math.max(high, samples[b * 2]);
      low = Math.min(low, samples[b * 2 + 1]);
    }
    const top = y - Math.round(high * 5), bottom = y - Math.round(low * 5);
    // Join disjoint neighbours so low notes still read as one line.
    const from = col ? Math.min(top, lastBottom) : top;
    const to = col ? Math.max(bottom, lastTop) : bottom;
    pen.box(x + col, from, 1, to - from + 1);
    lastTop = top;
    lastBottom = bottom;
  }
}
const stationInk = { ac: '#ff7dc2', kpbj: '#5cede5', r8dio: '#ffbb65', off: '#b4a5c8' };
function paint({ wipe, ink, text, screen, radio }) {
  wipe('#170e2a');
  radio.wallpaper?.(screen);
  const on = radio.current(), status = radio.status(), samples = radio.waveform?.();
  const scopeWidth = screen.width - 8, center = 8;
  ink('#130c21', 226).box(2, 1, screen.width - 4, 14);
  if (on && samples?.length >= 2) {
    ink('#4c385d').box(4, center, scopeWidth, 1);
    drawWave(ink, samples, 4, center, scopeWidth, stationInk[on.id] || '#5cede5');
  } else {
    ink(on ? '#ffcf7b' : '#c2aeca').write(status, { x: 5, y: 4 });
  }
  for (const k of keys(radio)) {
    const selected = k.id === (on?.id || 'off'), hover = over?.id === k.id, pressed = hover && down?.id === k.id;
    const color = stationInk[k.id] || '#5cede5';
    const top = k.y + Number(pressed);
    ink(pressed ? '#fff4cc' : selected ? color : hover ? '#654770' : '#362541', selected || hover ? 255 : 178)
      .box(k.x, top, k.w, k.h - 1);
    ink(color).box(k.x, top, 2, k.h - 1);
    if (selected) {
      ink('#281630').box(k.x + 4, top + 4, 1, 5).box(k.x + 5, top + 5, 1, 3).box(k.x + 6, top + 6, 1, 1);
    }
    ink(pressed || selected ? '#201224' : '#fff1ff')
      .write(k.label, { x: k.x + Math.floor((k.w - text.width(k.label)) / 2), y: top + 3 });
  }
}

function act({ event: e, radio }) {
  over = keyAt(keys(radio), e.x, e.y);
  if (e.is('touch')) down = over;
  else if (e.is('lift')) {
    if (down && over?.id === down.id) radio.tune(down.id === 'off' ? null : down.id);
    down = null;
  }
}
const leave = boot;

export { boot, paint, act, leave };
