// onebut-spooky, 26.12.28
// The spooky set's own look: Wisp the little ghost, the crooked house under
// the moon, the rooms inside it, and the things that live there. All of it
// is cozy. It is drawn with the brushes of onebut-art.

import { amber, cream, glint, gold, hash, hills, land, leaf, moon, moss, oval, pink, pixel, plum, rose, sky, stars, white } from "./onebut-art.mjs?v=66909d8aa8de";

const { max, round, floor, sin, sqrt, PI } = Math;

export const night = [30, 24, 78], mauve = [178, 104, 172], grape = [96, 70, 160], lilac = [196, 172, 240];
export const shade = [48, 34, 94], stone = [178, 172, 214], glow = [255, 230, 140], slime = [156, 232, 124];
export const squash = [255, 160, 70], rind = [226, 110, 60];

function face(r, x, y, look, gap = 4) {
  for (const d of [-1, 1]) {
    const ex = x + d * gap;
    if (look === "sleep") {
      r(plum, ex - 1, y, 3);
      r(plum, ex - 2, y - 1);
      r(plum, ex + 2, y - 1);
    } else if (look === "joy") {
      r(plum, ex - 1, y - 2, 3);
      r(plum, ex - 2, y - 1);
      r(plum, ex + 2, y - 1);
    } else if (look === "dizzy") {
      for (const [i, j] of [[-1, -2], [1, -2], [0, -1], [-1, 0], [1, 0]]) r(plum, ex + i, y + j);
    } else {
      const wow = look === "wow" ? 1 : 0;
      r(plum, ex - 1, y - 2 - wow, 3, 4 + wow);
      r(white, ex - 1, y - 2 - wow);
      r(lilac, ex + 1, y + 1);
    }
    r(pink, x + d * (gap + 2) - (d < 0 ? 1 : 0), y + 2, 2);
  }
  if (look === "wow" || look === "dizzy") r(plum, x - 1, y + 3, 2, 2);
  else if (look === "joy") {
    r(plum, x - 2, y + 2, 4);
    r(rose, x - 1, y + 3, 2);
    r(plum, x - 1, y + 4, 2);
  } else if (look === "sleep") r(plum, x - 1, y + 3, 2);
  else {
    r(plum, x - 2, y + 2);
    r(plum, x + 1, y + 2);
    r(plum, x - 1, y + 3, 2);
  }
}

const curl = ["..##.", ".#cc#", ".#c##", "#cc#."];

// Wisp, the ghost. `x, y` is the point it floats above, `lift` units up.
// `squash` flattens it by that many units and a negative one stretches it;
// `wave` is a beat that sways its hem, and `arms` 1 throws its arms up.
export function mascot(r, x, y, { look = "open", squash: flat = 0, wave = 0, lift = 3, arms = 0, sheet = cream, shadow = [226, 214, 246], halo = true, cast = true } = {}) {
  x = round(x);
  y = round(y);
  const a = 8 + flat, b = 9 - flat, hem = y - lift - 3, cy = hem - 5, sway = round(sin(wave * PI));
  if (cast) oval(r, [30, 16, 60, 80], x, y + 1, 7, 1);
  if (halo) oval(r, [255, 255, 255, 26], x, cy + 1, a + 5, b + 7);
  for (const d of [-1, 1]) {
    const ax = x + d * (a + 1), ay = cy + 2 - arms * 5;
    oval(r, plum, ax, ay, 3, 2 + arms);
    oval(r, sheet, ax - d, ay, 2, 1 + arms);
  }
  // The sheet: a dome, a skirt, and three round tails that sway.
  const body = (c, g, up) => {
    for (let j = -(b + g); j < 0; j++) {
      const dx = round((a + g) * sqrt(1 - ((j + 0.5) / (b + g)) ** 2));
      r(c, x - dx, cy + j - up, dx * 2);
    }
    r(c, x - a - g, cy - up, 2 * (a + g), 5 + up);
    for (const d of [-1, 0, 1]) oval(r, c, x + d * (a - 3), hem + (d ? sway : -sway), 3 + g, 3 + g);
  };
  body(plum, 1, 0);
  body(shadow, 0, 0);
  body(sheet, -1, 1);
  r(white, x - a + 3, cy - b + 2, 2);
  r(white, x - a + 2, cy - b + 3, 1, 2);
  pixel(r, curl, { "#": plum, c: sheet }, x - 2, cy - b - 4);
  face(r, x, cy - 2, look);
}

// A pointed roof `half` wide at `y` and `rise` tall. Its tip leans `lean` units.
export function gable(r, c, x, y, half, rise, lean = 0) {
  for (let j = 0; j < rise; j++) {
    const w = max(1, round(half * (1 - j / rise)));
    r(c, x - w + round((lean * j) / rise), y - j - 1, w * 2);
  }
}

// The house far off, on the ground at `x, y`. Its windows take turns to go out.
export function house(r, x, y, beat, c = shade) {
  x = round(x);
  const lit = (i) => ((floor(beat / 2) + i) % 5 ? glow : [140, 104, 170]);
  const win = (i, wx, wy) => {
    r(lit(i), wx, wy, 5, 5);
    r(c, wx + 2, wy, 1, 5);
    r(c, wx, wy + 2, 5, 1);
  };
  for (let i = 0; i < 3; i++) { // Smoke from the chimney.
    const t = (beat * 0.25 + i / 3) % 1;
    oval(r, [220, 200, 240, round(110 * (1 - t))], x - 11 + round(t * 6), y - 36 - round(t * 12), 2 + i, 2);
  }
  r(c, x - 17, y - 20, 30, 20);
  gable(r, c, x - 2, y - 20, 18, 11, -1);
  r(c, x - 13, y - 34, 4, 9);
  r(c, x + 9, y - 35, 11, 35);
  gable(r, c, x + 14, y - 35, 8, 12, 2);
  r(c, x - 9, y - 9, 14, 2);
  win(0, x - 14, y - 17);
  win(1, x - 4, y - 17);
  win(2, x + 12, y - 30);
  win(3, x + 12, y - 16);
  r(lit(4), x - 3, y - 26, 3, 3);
  r([120, 80, 140], x - 4, y - 7, 5, 7);
  r(glow, x - 1, y - 4);
}

// A row of pickets along the horizon.
export function fence({ r, W, floor: f }, c = shade) {
  for (let x = 1; x < W; x += 5) {
    r(c, x, f - 5 - (hash(x) > 0.7 ? 1 : 0), 2, 6);
  }
  r(c, 0, f - 3, W, 1);
}

// The set's own place from outside: night, the moon, the house, a lawn.
// `home` false leaves the house out and `hx` moves it.
export function backdrop(st, beat, { home = true, hx = st.cx - 16, pickets = true, top = night, bottom = mauve, grass = [112, 190, 164], soil = [58, 106, 124] } = {}) {
  const { r, W, floor: f } = st;
  sky(st, top, bottom);
  stars(st, beat, 12);
  moon(r, W - 16, 15);
  const fly = (beat * 3) % (W + 60); // A bat goes by the moon.
  bat(r, W + 10 - fly, 12 + round(sin(beat) * 3), floor(beat * 4) % 2, [70, 52, 130]);
  hills(st, [74, 54, 136], 6);
  if (home) house(r, hx, f, beat);
  if (pickets) fence(st);
  r([214, 184, 240, 44], 0, f - 4, W, 4); // Mist on the lawn.
  land(st, grass, soil, 0, false);
}

// The boards of a floor, from the floor down.
export function boards({ r, W, H, floor: f }, light = [168, 118, 138], dark = [124, 82, 110]) {
  r(dark, 0, f, W, H - f);
  for (let y = f, i = 0; y < H; y += 6, i++) {
    r(light, 0, y, W, 5);
    for (let k = 0; k < 4; k++) r(dark, round(hash(i * 9 + k) * W), y, 1, 5);
  }
  r([200, 150, 164], 0, f, W, 1);
}

// The inside of the house: striped paper down to a paneled rail, then the
// boards. Above `ceil` the wall is in the dark.
export function room(st, beat, { wall = [132, 104, 190], stripe = [144, 116, 200], panel = [104, 78, 158], ceil = 0, light, dark } = {}) {
  const { r, W, floor: f, cx } = st;
  r(wall, 0, 0, W, f);
  for (let x = (cx % 10) - 12; x < W; x += 10) r(stripe, x, 0, 4, f);
  if (ceil > 0) r([62, 44, 104], 0, 0, W, ceil);
  r(panel, 0, f - 11, W, 11);
  r(plum, 0, f - 12, W, 1);
  r(stripe, 0, f - 11, W, 1);
  for (let x = (cx % 12) - 12; x < W; x += 12) r(wall, x + 2, f - 8, 8, 6);
  boards(st, light, dark);
}

// A tall window on the night, its top at `x, y`.
export function pane(r, x, y, beat, w = 14, h = 18) {
  r(plum, x - 1, y - 1, w + 2, h + 3);
  r(night, x, y, w, h);
  r([70, 52, 130], x, y + h - 5, w, 5);
  oval(r, cream, x + w - 3, y + 4, 3, 3);
  glint(r, x + 3, y + 4, floor(beat) % 2 ? 0 : 1);
  r(white, x + 5, y + 10);
  r(plum, x + (w >> 1), y, 1, h);
  r(plum, x, y + (h >> 1), w, 1);
  r(lilac, x - 2, y + h, w + 4, 1);
}

// A cobweb in a corner at `x, y`, opening `dx` across and down.
export function cobweb(r, x, y, dx = 1, size = 14, c = [255, 255, 255, 120]) {
  for (let i = 0; i < size; i++) {
    r(c, x + dx * i, y + i);
    if (i % 2) r(c, x + dx * i, y), r(c, x, y + i);
  }
  for (const k of [size * 0.45, size * 0.9]) for (let i = 0; i <= k; i++)
    r(c, x + dx * i, y + round(((k - i) * (k - i)) / k));
}

// A pumpkin on the ground at `x, y`. A lit one has a candle inside.
export function pumpkin(r, x, y, { size = 5, lit = false, carved = true } = {}) {
  x = round(x);
  y = round(y);
  const b = size - 1, cy = y - b;
  if (lit) oval(r, [255, 226, 130, 50], x, cy, size + 4, b + 4);
  r(plum, x - 1, cy - b - 3, 3, 3);
  r(moss, x, cy - b - 2, 1, 2);
  oval(r, plum, x, cy, size + 1, b + 1);
  oval(r, rind, x, cy, size, b);
  oval(r, squash, x - 1, cy, size - 1, b);
  oval(r, [255, 190, 100], x - 1, cy, max(1, size - 3), b - 1);
  r(white, x - size + 2, cy - b + 2, 1, 2);
  if (!carved) return;
  const c = lit ? [255, 250, 200] : plum;
  r(c, x - 3, cy - 2, 2, 2);
  r(c, x + 1, cy - 2, 2, 2);
  r(c, x - 2, cy + 1, 4);
  r(c, x - 1, cy + 2, 2);
}

// A bat in the air at `x, y`: `flap` 0 is wings up and 1 is wings down.
export function bat(r, x, y, flap = 0, c = grape) {
  x = round(x);
  y = round(y);
  for (const d of [-1, 1]) for (let i = 1; i <= 3; i++)
    r(c, x + d * (i * 2 + 1) - (d < 0 ? 1 : 0), y - 1 + (flap ? i - 1 : 1 - i), 2, 4 - i);
  oval(r, c, x, y, 3, 3);
  r(c, x - 3, y - 4);
  r(c, x + 2, y - 4);
  r(white, x - 2, y - 1);
  r(white, x + 1, y - 1);
}

// A candle standing at `x, y`, its flame on the beat.
export function candle(r, x, y, beat, tall = 6) {
  x = round(x);
  y = round(y);
  const flick = floor(beat * 4) % 2;
  oval(r, [255, 226, 130, 46], x, y - tall - 3, 7, 7);
  r(plum, x - 2, y - tall - 1, 4, tall + 1);
  r(cream, x - 1, y - tall, 2, tall);
  r(amber, x - 1, y - tall - 4 + flick, 2, 3 - flick);
  r(gold, x - 1 + flick, y - tall - 5, 1, 3);
  r(white, x - 1, y - tall - 2);
}

// A lantern hanging from `x, y`: `lit` 0 is out, 1 is on and 2 is flaring.
export function lantern(r, x, y, lit = 0, tint = glow) {
  x = round(x);
  y = round(y);
  if (lit) oval(r, [tint[0], tint[1], tint[2], lit > 1 ? 96 : 50], x, y + 7, lit > 1 ? 9 : 7, lit > 1 ? 9 : 7);
  r(plum, x, y, 1, 3);
  r(plum, x - 2, y + 2, 5, 1);
  r(plum, x - 3, y + 3, 7, 9);
  r(lit ? tint : [112, 90, 164], x - 2, y + 4, 5, 6);
  if (lit) r(white, x - 1, y + 5 + (lit > 1 ? 0 : 1), 3, lit > 1 ? 4 : 2);
  r(plum, x, y + 4, 1, 6 * (lit ? 0 : 1));
  r(gold, x - 2, y + 10, 5, 1);
}

// A round spider in the air at `x, y`, its legs out on the beat.
export function spider(r, x, y, { look = "open", step = 0, fur = [156, 130, 236] } = {}) {
  x = round(x);
  y = round(y);
  for (const d of [-1, 1]) for (let i = 0; i < 3; i++) {
    const ly = y - 3 + i * 3 + ((i + step) % 2 ? 1 : 0), lx = x + d * 6 - (d < 0 ? 3 : 0);
    r(plum, lx, ly, 4);
    r(plum, x + d * 9 - (d < 0 ? 1 : 0), ly, 1, 3);
  }
  oval(r, plum, x, y, 7, 6);
  oval(r, [124, 98, 206], x, y, 6, 5);
  oval(r, fur, x, y - 1, 5, 4);
  r(white, x - 4, y - 4, 2);
  face(r, x, y, look, 3);
}

// A headstone on the ground at `x, y`.
export function tombstone(r, x, y, { w = 8, h = 18, carved = true } = {}) {
  x = round(x);
  y = round(y);
  const top = y - h + w;
  oval(r, plum, x, top, w + 1, w + 1);
  r(plum, x - w - 1, top, 2 * w + 2, h - w);
  oval(r, [146, 138, 192], x, top, w, w);
  r([146, 138, 192], x - w, top, 2 * w, h - w);
  oval(r, stone, x - 1, top, w - 1, w - 1);
  r(stone, x - w, top, 2 * w - 2, h - w);
  r(white, x - w + 2, top - 2, 1, 4);
  if (carved) {
    r([146, 138, 192], x - 3, top - 2, 2, 2);
    r([146, 138, 192], x, top - 2, 2, 2);
    r([146, 138, 192], x - 3, top, 5, 1);
    r([146, 138, 192], x - 2, top + 1, 3, 1);
    r([146, 138, 192], x - 1, top + 2, 1, 1);
  }
  r(moss, x - w - 1, y - 2, 4, 2);
  r(leaf, x - w, y - 3, 2);
  r(moss, x + w - 3, y - 1, 4);
}

// A cat loafing on whatever is at `x, y`. `eye` 0 is asleep, 0.5 stirring
// and 1 looking; `ear` lifts its ears a unit and `tail` swings its tail.
export function cat(r, x, y, { eye = 0, ear = 0, tail = 0, fur = [64, 52, 104], tip = [112, 96, 164] } = {}) {
  x = round(x);
  y = round(y);
  const hx = x - 5, hy = y - 8;
  // The tail hangs off the shelf.
  r(plum, x + 13, y - 4, 4, 4);
  r(plum, x + 15 + tail, y, 3, 6);
  r(fur, x + 14, y - 3, 2, 3);
  r(fur, x + 16 + tail, y, 1, 5);
  oval(r, plum, x + 4, y - 6, 12, 6);
  oval(r, fur, x + 4, y - 5, 11, 5);
  for (const d of [-1, 1]) {
    gable(r, plum, hx + d * 5, hy - 4 - ear, 3, 5, d);
    gable(r, fur, hx + d * 5, hy - 4 - ear, 2, 3, d);
    r(pink, hx + d * 5 - (d < 0 ? 0 : 1), hy - 5 - ear);
  }
  oval(r, plum, hx, hy, 9, 7);
  oval(r, fur, hx, hy, 8, 6);
  for (const d of [-1, 1]) {
    const ex = hx + d * 4;
    if (eye >= 1) {
      r(gold, ex - 2, hy - 3, 4, 4);
      r(white, ex - 2, hy - 3);
      r(plum, ex, hy - 3, 1, 4);
    } else if (eye > 0) {
      r(gold, ex - 2, hy - 1, 4, 1);
      r(plum, ex - 2, hy - 2, 4, 1);
    } else {
      r(tip, ex - 1, hy, 3);
      r(tip, ex - 2, hy - 1);
      r(tip, ex + 2, hy - 1);
    }
    r(tip, hx + d * 7 - (d < 0 ? 2 : 0), hy + 2, 3);
  }
  r(pink, hx - 1, hy + 2, 2);
  r(tip, hx - 1, hy + 4, 2);
  r(tip, x - 2, y - 2, 3, 2);
  r(tip, x + 6, y - 2, 3, 2);
}

// An owl perched at `x, y`. A `hoot` puffs it up.
export function owl(r, x, y, { hoot = false, blink = false, fur = [176, 136, 164], belly = [246, 228, 214] } = {}) {
  x = round(x);
  y = round(y);
  const a = hoot ? 8 : 7, b = 8, cy = y - b;
  for (const d of [-1, 1]) {
    gable(r, plum, x + d * 5, cy - b + 3, 3, 5, d);
    gable(r, fur, x + d * 5, cy - b + 3, 2, 3, d);
  }
  oval(r, plum, x, cy, a + 1, b + 1);
  oval(r, fur, x, cy, a, b);
  oval(r, belly, x, cy + 3, a - 3, b - 4);
  for (let i = 0; i < 3; i++) r(fur, x - 2 + i * 2 - (i === 1 ? 1 : 0), cy + 2 + (i % 2) * 2, 2, 1);
  r([146, 108, 140], x - a, cy, 2, 5);
  r([146, 108, 140], x + a - 2, cy, 2, 5);
  for (const d of [-1, 1]) {
    const ex = x + d * 3;
    oval(r, gold, ex, cy - 3, 3, 3);
    oval(r, white, ex, cy - 3, 2, 2);
    if (blink) r(plum, ex - 2, cy - 3, 4, 1);
    else r(plum, ex - 1, cy - 4, 2, 2);
  }
  r(amber, x - 1, cy - 1, 2, hoot ? 3 : 2);
  r(amber, x - 3, y, 2, 1);
  r(amber, x + 1, y, 2, 1);
}

// A bare tree on the ground at `x, y`.
export function tree(r, x, y, c = shade) {
  x = round(x);
  r(c, x - 2, y - 20, 4, 20);
  r(c, x - 3, y - 4, 6, 4);
  for (const [dx, dy, w, h] of [[2, -24, 2, 6], [4, -27, 2, 4], [4, -27, 6, 2], [-8, -18, 7, 2], [-9, -24, 2, 7], [-12, -25, 4, 2], [-1, -30, 2, 10], [-4, -33, 4, 2], [8, -31, 2, 5]])
    r(c, x + dx, y + dy, w, h);
}
