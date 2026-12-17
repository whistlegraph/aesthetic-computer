// 🎮 Pad art
// A small drawing of the pad in the hand, for the controls' corner
// (view.mjs): its shape and its colours, from what the pad says of itself.
//
// A browser says little: a name, and on some a maker's and a model's number
// (`Vendor: 2dc8 Product: 6012`, or `2dc8-6012-…`); how many buttons and axes;
// whether the mapping is the standard one. Nothing of its colour. So a pad
// known by name or number is drawn in the colours it is sold in (MODELS), and
// one that is not is drawn plain, in a tint of its own made from its name, so
// two unknown pads do not look alike. Each kind met is written down once a
// visit (walks.mjs, `e: "pad"`), and a new row here is how one gets its
// drawing.
//
// The letters of a drawing: o the body, + the d-pad, s a stick, h the middle
// button, and A B X Y (Z C on a six-button pad) the face buttons where they
// lie in the standard mapping: A low, B right, X left, Y high.

const SHAPES = {
  // Two grips and two sticks: most pads made since 1997.
  grips: [
    '..ooo.....ooo..',
    '.ooooooooooooo.',
    'ooo+ooooooYoooo',
    'oo+++oohoXoBooo',
    'ooo+ooooooAoooo',
    'oooosooooosoooo',
    '.ooo.......ooo.',
    '.oo.........oo.',
  ],
  // A flat bar with four face buttons and no sticks.
  slab: [
    '...............',
    '.ooooooooooooo.',
    'ooo+ooooooYoooo',
    'oo+++oohoXoBooo',
    'ooo+ooooooAoooo',
    '.ooooooooooooo.',
    '...............',
    '...............',
  ],
  // The same bar with six: X Y Z over A B C.
  six: [
    '...............',
    '.ooooooooooooo.',
    'ooo+ooooXoYoZoo',
    'oo+++ohoooooooo',
    'ooo+ooooAoBoCoo',
    '.ooooooooooooo.',
    '...............',
    '...............',
  ],
};

const DARK = 0x26272e, LIGHT = 0xe9e9ee;
export const ultimate2Ink = { o: 0x2bb4cc, '+': 0xe6eef0, s: 0xd5d8de, h: 0x5fd0e2, A: 0x1faa55, B: 0xf33321, X: 0x366cf8, Y: 0xfbc522 };
export const xboxInk = { o: DARK, '+': 0x6c7086, s: 0x6c7086, h: LIGHT, A: 0x6bc04b, B: 0xe0483e, X: 0x3f8fe0, Y: 0xf2c230 };

// [what its name or numbers match, shape, colours]
const MODELS = [
  [/8bitdo m30|m30/i, 'six', { o: DARK, '+': 0x8d8f99, h: 0xe0483e, A: 0x9a9ca6, B: 0x9a9ca6, C: 0x9a9ca6, X: 0x9a9ca6, Y: 0x9a9ca6, Z: 0x9a9ca6 }],
  // (The Ultimate 2 in clear blue, @jeffrey's own, as Slab's deck draws it: a pad says nothing of its colour, so its kind wears this one. 2026-11-29.)
  [/2dc8.*6012|ultimate 2/i, 'grips', ultimate2Ink],
  [/ultimate/i, 'grips', { o: LIGHT, '+': 0x3a3b44, s: 0x3a3b44, h: 0xff9a3c, A: 0x4a4b55, B: 0x4a4b55, X: 0x4a4b55, Y: 0x4a4b55 }],
  // (The Super Famicom's four: A red, B yellow, X blue, Y green.)
  [/pro ?2|sn30|sf30|snes|super famicom/i, 'grips', { o: 0xbfc0c8, '+': 0x4a4b55, s: 0x4a4b55, h: 0x7a7c88, A: 0xe0483e, B: 0xf2c230, X: 0x3f8fe0, Y: 0x4fb06a }],
  [/8bitdo/i, 'grips', { o: 0xbfc0c8, '+': 0x4a4b55, s: 0x4a4b55, h: 0xe0483e, A: 0x4a4b55, B: 0x4a4b55, X: 0x4a4b55, Y: 0x4a4b55 }],
  [/054c.*(0ce6|0df2)|dualsense/i, 'grips', { o: LIGHT, '+': 0x3a3b44, s: 0x3a3b44, h: 0x3f8fe0, A: 0x7aa7e8, B: 0xe86a6a, X: 0xd88ad0, Y: 0x5fc9a0 }],
  [/054c|dualshock|playstation/i, 'grips', { o: 0x2e3140, '+': 0x6c7086, s: 0x6c7086, h: 0x3f8fe0, A: 0x7aa7e8, B: 0xe86a6a, X: 0xd88ad0, Y: 0x5fc9a0 }],
  [/057e.*2009|pro controller/i, 'grips', { o: 0x3a3b42, '+': 0x8d8f99, s: 0x8d8f99, h: 0x2ac8ff, A: 0x8d8f99, B: 0x8d8f99, X: 0x8d8f99, Y: 0x8d8f99 }],
  [/057e|joy-con|nintendo/i, 'slab', { o: 0x2ab8e8, '+': 0x26272e, h: 0xff5a4d, A: 0x26272e, B: 0x26272e, X: 0x26272e, Y: 0x26272e }],
  [/045e|xbox|xinput/i, 'grips', xboxInk],
];

// What a pad says of itself, for the record: the name without what a browser adds, and the numbers where it gives them.
export function padSaid(id = '') {
  const s = String(id);
  const n = s.match(/vendor:\s*([0-9a-f]{4}).*product:\s*([0-9a-f]{4})/i) || s.match(/^([0-9a-f]{4})-([0-9a-f]{4})-/i);
  const name = s.replace(/\s*\((STANDARD GAMEPAD)?[^)]*\)\s*$/i, '').replace(/^[0-9a-f]{4}-[0-9a-f]{4}-/i, '').trim();
  return { name, ...(n ? { vendor: n[1].toLowerCase(), product: n[2].toLowerCase() } : {}) };
}

// A tint from a name: the same pad is always the same colour, and a muted one.
function tint(id) {
  let h = 2166136261;
  for (const ch of String(id)) h = Math.imul(h ^ ch.charCodeAt(0), 16777619) >>> 0;
  const hue = (h % 360) / 60, c = 0.34, x = c * (1 - Math.abs((hue % 2) - 1)), m = 0.36;
  const [r, g, b] = [[c, x, 0], [x, c, 0], [0, c, x], [0, x, c], [x, 0, c], [c, 0, x]][Math.floor(hue)];
  return (Math.round((r + m) * 255) << 16) | (Math.round((g + m) * 255) << 8) | Math.round((b + m) * 255);
}

// { rows, ink }: the drawing's rows and the colour of each letter. `layout` is
// what controller.mjs took the pad for; `down` the badges held, which light.
export function padArt(id = '', layout = 'standard', down = []) {
  const known = MODELS.find(([re]) => re.test(id));
  const stickless = layout !== 'standard';
  const shape = /^m30/.test(layout) ? 'six' : stickless ? 'slab' : known?.[1] || 'grips';
  const body = known?.[2] || { o: tint(id), '+': DARK, s: DARK, h: LIGHT, A: DARK, B: DARK, X: DARK, Y: DARK, Z: DARK, C: DARK };
  const ink = { ...body, Z: body.Z ?? body.Y, C: body.C ?? body.B };
  for (const b of down) if (ink[b] !== undefined && b.length === 1) ink[b] = 0xffffff;
  return { rows: SHAPES[shape], ink };
}
