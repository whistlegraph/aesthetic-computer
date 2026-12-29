// onebut-art, 26.12.28
// The look the one-button games share: fat pixels on a grid that fits the
// screen, a plum outline, a sky, a ground, and the bun who plays every game.

import { glow } from "./games.mjs?v=c059ec1ad4c7";
import { set, type } from "./onebut-type.mjs?v=27888a5863ed";

const { min, max, round, floor, ceil, sin, cos, sqrt, abs, PI } = Math;

export const plum = [72, 40, 81], cream = [255, 250, 228], white = [255, 255, 255];
export const pink = [255, 132, 164], rose = [226, 84, 128], frost = [255, 226, 230];
export const gold = [255, 207, 82], amber = [244, 150, 70], ice = [135, 207, 242];
export const glass = [206, 247, 252], leaf = [126, 218, 140], moss = [70, 168, 124];
export const bark = [164, 108, 96], dusk = [112, 89, 204];

// A steady scatter: the same `n` always gives the same share of 1.
export const hash = (n) => {
  const x = sin(n * 127.1 + 3.7) * 43758.5453;
  return x - floor(x);
};

// The grid for this screen. One unit is `s` pixels; the scene is `W` by `H`
// units, `cx` is its middle and `floor` is where things stand. `r` paints a
// box in units; `at(x, y)` gives a brush with its origin moved there.
export function stage({ screen, ink }) {
  const { width, height } = screen;
  const s = max(1, floor(min(width / 84, height / 76)));
  const W = ceil(width / s), H = ceil(height / s);
  const at = (ox, oy) => (c, x, y, w = 1, h = 1) => {
    const l = round(ox + x) * s, t = round(oy + y) * s;
    const dx = round(ox + x + w) * s - l, dy = round(oy + y + h) * s - t;
    if (dx > 0 && dy > 0) ink(c).box(l, t, dx, dy);
  };
  return { s, W, H, cx: round(W / 2), floor: min(H - 12, round(H / 2) + 24), r: at(0, 0), at, ink, screen };
}

export function oval(r, c, x, y, a, b) {
  for (let j = -b; j < b; j++) {
    const dx = round(a * sqrt(1 - ((j + 0.5) / b) ** 2));
    r(c, x - dx, y + j, dx * 2);
  }
}

// Rows of letters, each letter a color in `colors`. `dir` -1 mirrors it.
export function pixel(r, rows, colors, x, y, dir = 1) {
  rows.forEach((row, j) => {
    for (let i = 0; i < row.length; i++) {
      const color = colors[row[i]];
      if (color) r(color, x + (dir > 0 ? i : row.length - 1 - i), y + j);
    }
  });
}

export function glint(r, x, y, a, color = white) {
  r(color, x - a, y, 2 * a + 1);
  r(color, x, y - a, 1, 2 * a + 1);
}

export const candy = { "#": plum, h: pink, w: white, y: gold, g: amber, l: leaf, m: moss, r: rose, c: cream, i: ice };
export const heart = [".#.#.", "#h#h#", "#whh#", ".#h#.", "..#.."];
export const hollow = { "#": [150, 120, 160], h: [222, 206, 226], w: [222, 206, 226] };
export const quaver = ["..###", "..#y#", "..#.#", "###.#", "#y#..", "###.."];
const flower = [".w.", "wyw", ".w.", ".m."];

export function sky({ r, W, H }, top, bottom) {
  for (let y = 0; y < H; y++) {
    const t = min(1, (y / H) * 1.2);
    r(top.map((c, k) => round(c + (bottom[k] - c) * t)), 0, y, W);
  }
}

export function stars({ r, W, floor: f }, beat, count = 14) {
  for (let i = 0; i < count; i++) {
    const big = (floor(beat * 2) + i) % 5 === 0;
    glint(r, round(hash(i) * W), round(hash(i + 40) * (f - 16)) + 3, big ? 1 : 0, i % 3 ? white : cream);
  }
}

export function cloud(r, x, y, k = 1, shadow = [222, 214, 250]) {
  const puffs = [[-9, 1, 4], [-4, -2, 5], [2, -3, 6], [8, 0, 4]];
  for (const [dy, color] of [[1, shadow], [0, white]])
    for (const [px, py, radius] of puffs)
      oval(r, color, x + round(px * k), y + round(py * k) + dy, round(radius * k), max(1, round(radius * k * 0.7)));
}

// A slow drift of clouds across the sky.
export function clouds(st, beat, shadow) {
  const span = st.W + 40;
  for (let i = 0; i < 3; i++)
    cloud(st.r, ((hash(i + 7) * span + beat * (0.7 + i * 0.3)) % span) - 20, 9 + i * 8 + round(hash(i) * 4), i === 1 ? 1 : 0.7, shadow);
}

export function sun(r, x, y, beat, color = gold) {
  for (let i = 0; i < 8; i++) {
    const a = (i / 8) * 2 * PI + beat * 0.2, far = 11 + (floor(beat) % 2);
    r([255, 240, 170], x + cos(a) * far, y + sin(a) * far, 2, 2);
  }
  oval(r, plum, x, y, 8, 8);
  oval(r, color, x, y, 7, 7);
  r(white, x - 4, y - 4, 2, 2);
}

export function moon(r, x, y) {
  oval(r, [250, 240, 190], x, y, 8, 8);
  oval(r, cream, x - 1, y - 1, 6, 6);
  r([232, 216, 170], x + 2, y + 2, 2, 2);
  r([232, 216, 170], x - 3, y - 2, 2);
}

// Round hills along the horizon, `shift` units to the left.
export function hills({ r, W, floor: f }, color, shift = 0, size = 13) {
  const gap = size * 2 + 6, off = ((shift % gap) + gap) % gap;
  for (let x = -gap - off; x < W + gap; x += gap) {
    oval(r, color, x + size, f, size + 4, size);
    oval(r, color, x + size * 2 + 3, f, size, round(size * 0.6));
  }
}

// The ground from the floor down: a lit edge, flecks, and a flower or two.
export function land({ r, W, H, floor: f }, top, body, shift = 0, flowers = true) {
  r(body, 0, f, W, H - f);
  r(top, 0, f, W, 2);
  const span = W + 24, far = round(shift);
  for (let i = 0; i < 26; i++) {
    const x = ((((hash(i) * span - far) % span) + span) % span) - 12;
    const y = f + 4 + round(hash(i + 90) * max(1, H - f - 7));
    if (flowers && i % 6 === 0 && y < H - 4) pixel(r, flower, candy, x, y - 3);
    else r(top, x, y, 2 + (i % 2));
  }
}

function face(r, x, y, look) {
  for (const d of [-1, 1]) {
    const ex = x + d * 4;
    if (look === "sleep") {
      r(plum, ex - 1, y + 1, 3);
      r(plum, ex + d * 2, y);
    } else if (look === "joy") {
      r(plum, ex - 1, y - 1, 3);
      r(plum, ex - 2, y);
      r(plum, ex + 2, y);
    } else if (look === "dizzy") {
      r(plum, ex - 1, y - 1, 3, 3);
      r(cream, ex, y - 1);
      r(cream, ex - 1, y);
      r(cream, ex + 1, y);
      r(cream, ex, y + 1);
    } else {
      const wow = look === "wow";
      r(plum, ex - 1, y - 1 - wow, 2 + wow, 3 + wow);
      r(white, ex - 1, y - 1 - wow);
    }
  }
  r(rose, x - 1, y + 2, 2);
  if (look === "wow" || look === "dizzy") r(plum, x - 1, y + 4, 2, 2);
  else if (look === "joy") {
    r(plum, x - 2, y + 3, 4);
    r(rose, x - 1, y + 4, 2);
  } else {
    r(plum, x - 2, y + 3);
    r(plum, x + 1, y + 3);
    r(plum, x - 1, y + 4, 2);
  }
}

// The bun. `x, y` is the ground between its feet. `squash` flattens it by
// that many units (a landing), and a negative one stretches it (a hop);
// `ears` 0 stand up and fold out and down as the number grows.
export function bun(r, x, y, { look = "open", squash = 0, ears = 0, fur = cream, shade = [240, 214, 214], puffed = false } = {}) {
  x = round(x);
  y = round(y);
  const a = 9 + squash, b = 8 - squash, cy = y - b;
  for (const d of [-1, 1]) {
    const ex = x + d * (4 + ears), ey = cy - b - 4 + ears * 2;
    oval(r, plum, ex, ey, 3, 7);
    oval(r, fur, ex, ey, 2, 6);
    oval(r, pink, ex, ey + 1, 1, 4);
  }
  oval(r, plum, x, cy, a + 1, b + 1);
  oval(r, shade, x, cy, a, b);
  oval(r, fur, x, cy - 1, a - 1, b - 1);
  r(white, x - a + 3, cy - b + 2, 2);
  for (const d of [-1, 1]) {
    oval(r, plum, x + d * 5, y, 3, 2);
    r(fur, x + d * 5 - 2, y - 1, 4);
    const wide = puffed ? 3 : 2;
    r(pink, x + d * (a - 3) - (d < 0 ? 0 : wide - 1), cy + 1, wide, puffed ? 2 : 1);
  }
  face(r, x, cy - 2, look);
}

// A small round bird on its feet at `x, y`.
export function bird(r, x, y, color = ice, dir = 1) {
  x = round(x);
  y = round(y);
  oval(r, plum, x, y - 3, 4, 4);
  oval(r, color, x, y - 3, 3, 3);
  r(white, x - 1, y - 2, 3, 2);
  r(amber, x + dir * 3, y - 4, 2);
  r(plum, x + dir, y - 5);
  r(amber, x - 1, y, 1);
  r(amber, x + 1, y, 1);
}

// What flies off a result: hearts for a win, drops for a loss.
export function shower(st, x, y, t, won) {
  if (t < 0 || t > 3.5) return;
  for (let i = 0; i < 9; i++) {
    const a = hash(i + 11) * PI + PI, far = (6 + hash(i) * 22) * (1 - (1 - min(1, t / 1.6)) ** 2);
    const px = x + cos(a) * far * 1.3, py = y + sin(a) * far + (won ? -t * 3 : t * t * 3);
    if (!won) st.r(ice, px, py + 8, 1, 2);
    else if (i % 3 === 0) pixel(st.r, quaver, candy, px - 2, py - 3);
    else if (i % 3 === 1) pixel(st.r, heart, candy, px - 2, py - 2);
    else glint(st.r, px, py, t < 1.6 ? 1 : 0, i % 2 ? gold : white);
  }
}

// The run along the top: a mark for every game of the lap. One won is a
// heart, one lost a hollow heart, the one now playing hops on the beat, and
// the tally at the end is a star. It starts clear of the corner label.
const star = ["..#..", ".#y#.", "#yyy#", ".#y#.", "..#.."];
const dot = [".....", ".###.", ".#c#.", ".###.", "....."];
const lit = [".###.", "#ywy#", "#yyy#", "#yyy#", ".###."];
function timeline(st, r, pop) {
  const { pipeline, currentIndex, marks = [] } = r.run, n = pipeline.length, step = 7;
  const label = ceil((pipeline[currentIndex].piece.split(":")[0].length * 6 + 14) / st.s);
  const x0 = max(label, round(st.W / 2 - (n * step - 2) / 2)), y = max(2, round(6 / st.s));
  // A pale plate under it, so the marks read on a night sky as on a day one.
  st.r([255, 255, 255, 60], x0 - 2, y - 1, (n - 1) * step + 9, 7);
  st.r(plum, x0 + 2, y + 2, (n - 1) * step + 1, 1);
  pipeline.forEach((slot, i) => {
    const x = x0 + i * step, done = i === currentIndex && r.result ? r.result : marks[i];
    if (done === "win") pixel(st.r, heart, candy, x, y);
    else if (done === "lose") pixel(st.r, heart, hollow, x, y);
    else if (i === currentIndex) pixel(st.r, lit, candy, x, y - (pop ? 1 : 0));
    else pixel(st.r, /^tally/.test(slot.piece) ? star : dot, candy, x, y);
  });
}

// Over the scene: the run's timeline, a pip for each beat left, and the
// words, in the announcer's letters (onebut-type). `r` is the round from
// onebut. Large and in front is what the announcer sings, each syllable
// hopping and turning gold on the clock tick it is heard at (`r.said`), and
// after the result the word for it. Along the bottom is what to do.
export function frame(st, r, word) {
  const { W, H, s, ink, screen } = st, left = max(0, ceil(r.beats - max(0, r.beat)));
  const pop = r.beat - floor(r.beat) < 0.25;
  glow(st); // 🟢🔴 A win flashes green and a loss red, as in every AC game (GAMES.md).
  if (r.run) timeline(st, r, pop);
  if (!r.result) for (let i = 0; i < left; i++) {
    const x = round(W / 2 - left * 2) + i * 4, last = i === left - 1;
    st.r(plum, x, H - 5 - (last && pop), 3, 3);
    st.r(left < 4 ? pink : cream, x + 1, H - 4 - (last && pop));
  }
  const box = (c, x, y, w, h) => ink(c).box(x, y, w, h), mid = round(screen.width / 2), wide = screen.width - 6 * s;
  // The big words sit in the sky: under the corner label and the timeline, over the scene (some 56 units of it stand on the floor).
  const top = max(r.run ? 12 * s : 22, round(screen.height * 0.1)), room = (st.floor - 56) * s - top;
  const now = r.clock.time().getTime(), said = r.said;
  if (r.result) {
    const won = r.result === "win", since = r.beat - r.at;
    const fit = set([...(won ? "yay!" : "aww")].map((letter) => [letter]), wide, max(room, round(screen.height * 0.13)), 4 * s, s);
    // A win's letters dance; a loss's sag, each a little further than the last.
    const lift = (w, i) => (won ? round(fit.k * (1 + sin(since * 2 * PI - i * 0.9))) : -min(2 * fit.k, round(since * fit.k * (1 + (i % 2)))));
    type(box, fit, mid, top + 2 * fit.k, { edge: plum, plain: won ? gold : frost, rim: s, lift });
  } else if (said?.sung && now < said.till + 250) {
    type(box, set(said.sung, wide, room, 3 * s, s), mid, top + 2 * s, { t: (now - said.at) / 1000, edge: plum, plain: cream, lit: gold, sung: pink, rim: s });
  }
  if (!r.result && word !== "" && word != null) {
    const fit = set(String(word), wide, max(10, H - 12 - st.floor) * s, 2 * s, s);
    // Before the game opens the words hop together; in it, one a beat, in turn.
    const lift = (w) => (pop && (r.beat < 0 || floor(r.beat) % fit.words === w) ? s : 0);
    type(box, fit, mid, (H - 9) * s - fit.h, { edge: plum, plain: r.beat < 0 ? gold : white, rim: s, lift });
  }
  if (r.alone && r.result) ink(255, 255, 255, 150).write("again in a moment", { center: "x", y: screen.height - 12 });
}
