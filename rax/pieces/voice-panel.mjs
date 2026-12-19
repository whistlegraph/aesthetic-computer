// 🎛️ The piano's voice, chosen for the room: a small panel on the rail by the
// bells. One key to a voice; the one the room has is lit.
const TOP = 13, KEY_H = 9, GAP = 1;
const INK = { piano: '#fff1c9', organ: '#ff913d', marimba: '#92ed69', strings: '#9ea0ff', square: '#26e4d2', bells: '#ff6c88' };
const keys = (host) => host.voices.map((id, i) => ({ id, x: 3, y: TOP + i * (KEY_H + GAP), w: 58, h: KEY_H }));
const keyAt = (list, x, y) => list.find((k) => x >= k.x && x < k.x + k.w && y >= k.y && y < k.y + k.h) || null;

let over = null, down = null;
function boot() { over = down = null; }
function paint({ wipe, ink, text, screen, piano }) {
  wipe('#170e2a');
  ink('#130c21').box(2, 1, screen.width - 4, 10);
  ink('#ffcf7b').write('voice', { x: Math.floor((screen.width - text.width('voice')) / 2), y: 2 });
  for (const k of keys(piano)) {
    const selected = k.id === piano.current(), hover = over?.id === k.id, pressed = hover && down?.id === k.id;
    const color = INK[k.id] || '#5cede5', top = k.y + Number(pressed);
    ink(pressed ? '#fff4cc' : selected ? color : hover ? '#654770' : '#362541').box(k.x, top, k.w, k.h - 1);
    ink(color).box(k.x, top, 2, k.h - 1);
    ink(pressed || selected ? '#201224' : '#fff1ff').write(k.id, { x: k.x + Math.floor((k.w - text.width(k.id)) / 2), y: top + 1 });
  }
}
function act({ event: e, piano }) {
  over = keyAt(keys(piano), e.x, e.y);
  if (e.is('touch')) down = over;
  else if (e.is('lift')) {
    if (down && over?.id === down.id) piano.pick(down.id);
    down = null;
  }
}
const leave = boot;
export { boot, paint, act, leave };
