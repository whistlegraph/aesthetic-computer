// Tower dial, 2026.12.03
// 📻 The radio tower's screen (panel.mjs), at the foot of the tower on the
// stage: the wrist's stations (sfx.mjs wristStations), one key each, and
// `off`. Point at a key and press it; the tower plays what is lit. The
// choice is kept per browser (localStorage rax:tower-radio, client.mjs).
// (2026-12-03, @jeffrey: "a little ac piece / screen there and a user can swap
// stations … to r8dio etc. / the same station list on the wrist")
const TOP = 16, KEY_H = 13, GAP = 2;

function keys(radio) {
  return [...radio.stations().map((s) => ({ id: s.id, label: s.label })), { id: 'off', label: 'off' }]
    .map((k, i) => ({ ...k, x: 3, y: TOP + i * (KEY_H + GAP), w: 58, h: KEY_H }));
}
const keyAt = (list, x, y) => list.find((k) => x >= k.x && x < k.x + k.w && y >= k.y && y < k.y + k.h) || null;

let over = null, down = null;
function boot() { over = down = null; }

function paint({ wipe, ink, write, text, screen, radio }) {
  wipe(16, 20, 30);
  const on = radio.current();
  // The readout: what the tower is playing, or that it is finding it.
  ink(8, 10, 16).box(3, 3, screen.width - 6, 11);
  const status = radio.status();
  ink(status === 'off' ? [120, 130, 150] : status === 'tuning' || status === 'retrying' ? [255, 159, 67] : [129, 217, 228])
    .write(status, { x: 6, y: 5 });
  for (const k of keys(radio)) {
    const lit = k.id === 'off' ? !on : on?.id === k.id, pressed = down?.id === k.id && over?.id === k.id;
    ink(pressed ? [255, 224, 102] : lit ? [255, 212, 133] : over?.id === k.id ? [70, 84, 116] : [44, 52, 74])
      .box(k.x, k.y + (pressed ? 1 : 0), k.w, k.h - 1);
    if (!pressed) ink(8, 10, 16).box(k.x, k.y + k.h - 1, k.w, 1);
    ink(pressed || lit ? [16, 20, 30] : [220, 226, 240])
      .write(k.label, { x: k.x + Math.floor((k.w - text.width(k.label)) / 2), y: k.y + 3 + (pressed ? 1 : 0) });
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
