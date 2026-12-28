// Purrfait, 26.12.27.01.16
// Drop flying ice cream kittens onto a sundae. Stack them nose to nose for extra points.

const { min, max, round, floor, sin, cos, PI, abs, sign } = Math;
const tau = 2 * PI, layer = 11, sweet = 6, reach = 21;
const fall = .34, settle = .29, levelLimit = 10000; // AC's ranked run limit
const plum = [72, 40, 81], cream = [255, 252, 225], white = [255, 255, 255];
const pink = [255, 103, 138], jam = [199, 50, 106], gold = [255, 207, 82];
const frost = [255, 223, 225], ice = [135, 207, 242], glass = [204, 249, 254];
const skies = [
  [[138, 164, 255], [255, 201, 188]],
  [[255, 136, 189], [255, 224, 131]],
  [[62, 53, 153], [190, 135, 243]],
  [[78, 197, 239], [192, 252, 209]],
  [[112, 89, 204], [255, 156, 173]],
  [[67, 126, 221], [131, 249, 231]],
];
const flavors = [
  [[255, 236, 180], [255, 193, 116], [236, 136, 91]],
  [[255, 184, 207], [251, 129, 165], [219, 86, 143]],
  [[164, 248, 217], [82, 211, 193], [53, 166, 173]],
  [[208, 190, 255], [164, 143, 236], [131, 100, 191]],
  [[255, 203, 149], [249, 147, 95], [226, 97, 87]],
  [[189, 228, 255], [122, 187, 251], [96, 128, 206]],
  [[255, 248, 227], [208, 160, 146], [153, 101, 103]],
];
let width, height, s, view, sky, theme, cup, cats, wings, clouds, pile;
let stack, flyer, mode, age, seed, skyIndex, sparkles;
let score, best = 0, streak, perfects, rescue, hit, beat, step, syncAt;
let board = [], boardState, boardRequest = 0, player, result, runId = 0;
let refreshAt = Infinity, cardCache, spaceDown = false;

const leaderboard = "/api/nom-scores";
function identity(handle) {
  const name = handle?.();
  return typeof name === "string" && name ? "@" + name.replace(/^@/, "") : "";
}

async function readBoard() {
  const id = ++boardRequest;
  refreshAt = Infinity;
  boardState ??= "loading";
  try {
    const response = await fetch(leaderboard + "?game=purrfait", {
      cache: "no-store", signal: AbortSignal.timeout(9000),
    });
    if (!response.ok) throw Error();
    const { scores } = await response.json();
    if (!Array.isArray(scores)) throw Error();
    if (id !== boardRequest) return;
    board = scores;
    boardState = "ready";
    const own = board.find(row => row.handle === player);
    if (own) best = max(best, own.score);
  } catch {
    if (id === boardRequest) boardState = "offline";
  } finally {
    if (id === boardRequest) {
      refreshAt = beat + (boardState === "offline" ? 16 : 40);
      cardCache = undefined;
    }
  }
}

async function finish({ net, handle }) {
  const id = runId;
  player = identity(handle);
  if (!player) {
    if (boardState !== "loading") readBoard();
    return;
  }
  result = "saving";
  try {
    // AC supplies the identity. Send only the numbers from this finished run.
    const reply = await net.userRequest("POST", leaderboard, {
      game: "purrfait", score, level: stack.length - 1, correct: perfects,
    });
    if (reply.ok) {
      if (id === runId) result = reply.run;
      if (reply.run.handle === player) best = max(best, reply.run.score);
    } else if (id === runId) result = reply.status === 401 ? "signed out" : "not saved";
  } catch {
    if (id === runId) result = "not saved";
  }
  readBoard();
}

let connected = false;
async function sync(clock) {
  syncAt = Infinity;
  // A disconnected player can still play on the local clock.
  try {
    if (!connected && typeof fetch === "function") {
      const reply = await fetch("/api/clock", { method: "HEAD", signal: AbortSignal.timeout(1800) });
      if (!reply.ok) return;
    }
    connected = await clock.resync();
  } catch {
    connected = false;
  } finally {
    syncAt = clock.time().getTime() + 30000;
  }
}

function boot({ clock, handle }) {
  beat = clock.time().getTime() / 500;
  step = floor(beat);
  player = identity(handle);
  reset();
  sync(clock);
  readBoard();
}

// The scenery uses its own stream, so resizing never changes the upcoming drops.
function generator(state) {
  return () => {
    state = (Math.imul(state, 1664525) + 1013904223) >>> 0;
    return state / 4294967296;
  };
}

function reset() {
  runId++;
  seed = floor(Math.random() * 4294967296);
  const roll = generator(seed);
  skyIndex = skyIndex === undefined ? floor(roll() * skies.length) :
    (skyIndex + 1 + floor(roll() * (skies.length - 1))) % skies.length;
  pile = sky = result = cardCache = undefined;
  stack = [{ x: 0, flavor: floor(roll() * flavors.length * 3) }];
  score = streak = perfects = hit = 0;
  rescue = false;
  next();
}

function next() {
  mode = "swing";
  age = 0;
  const n = stack.length, target = stack[n - 1];
  const roll = generator(seed + Math.imul(n, 0x9e3779b9));
  const side = abs(target.x) > 10 ? -sign(target.x) : roll() < .5 ? -1 : 1;
  const hue = (target.flavor + 1 + floor(roll() * (flavors.length - 1))) % flavors.length;
  const flavor = hue + flavors.length * floor(roll() * 3);
  const span = n === 1 ? 18 : 36;
  const difficulty = min(1, (n - 1) / 14);
  const speed = 1.9 + difficulty * (2.25 + roll() * .65);
  const curve = (roll() - .5) * (.24 + difficulty * .48);
  const wave = 2 + floor(roll() * 3);
  const hop = roll() * 5;
  flyer = { x: side * span, flavor, side, span, speed, curve, wave, hop, lift: 0 };
}

function grid(v) { return round(round(v) * s); }
function lane(x) { return round(x * view.travel / 36); }

function brush({ ink, box }, x0, y0) {
  return (c, x, y, w = 1, h = 1) => {
    const l = grid(x), t = grid(y);
    const dx = grid(x + w) - l, dy = grid(y + h) - t;
    if (dx && dy) ink(c).box(x0 + l, y0 + t, dx, dy);
  };
}

function oval(r, c, x, y, a, b) {
  for (let j = -b; j < b; j++) {
    const dx = round(a * Math.sqrt(1 - ((j + .5) / b) ** 2));
    r(c, x - dx, y + j, dx * 2);
  }
}

function pixel(r, rows, colors, x, y, dir = 1) {
  rows.forEach((row, j) => {
    for (let i = 0; i < row.length; i++) {
      const color = colors[row[i]];
      if (color) r(color, x + dir * i, y + j);
    }
  });
}

const heart = [
  ".##...##.", "#hh#.#hh#", "#hwh#hhh#", "#hhhhhhh#", ".#hhhhh#.", "..#hhh#..",
  "...#h#...", "....#....",
];
const wing = [
  ".....###.", "...##ww#.", "..#www#..", ".#wwwww##",
  "#wwwwwww#", "#wwwww##.", ".#bbw#...", "..###....",
];
const star = [
  ".....##.....", "....#yy#....", "....#wy#....", "...#wwyy#...",
  "###wyyyyy###", "#wyyyyyyyyy#", ".#yyyyyyyy#.", "..#yyyyyy#..",
  "..#yyyyyy#..", ".#yyg##gyy#.", ".#yg#..#gy#.", ".###....###.",
];
const crown = [
  "......##......", ".#...#yy#...#.", "#y#..#yy#..#y#", "#yy##ywyy##yy#",
  "#yyyywwyyyyyy#", ".#yyyyyyyyyy#.", ".#gggyhhyggg#.",
  ".#yyyyyyyyyy#.", ".############.",
];
const miniStar = [
  "....#....", "...#y#...", "..#wyy#..", "##wyyyy##", "#yyyyyyy#",
  ".#yyyyy#.", "..#ygy#..", ".#yg#gy#.", ".##...##.",
];
const miniCrown = [
  "....#....", "#..#y#..#", "#y#wy#yy#", "#yyyyyyy#",
  ".#gyyyg#.", ".#ygggy#.", ".#######.",
];
const again = [
  "....#####....", "..#########.#", ".###.....####", ".##......####",
  "##......#####", "##.....######", "##...........", "##...........",
  "##.........##", ".##.......##.", ".###.....###.", "..#########..",
  "....#####....",
];
const candy = { "#": plum, h: pink, w: white, b: glass, y: gold, g: [249, 146, 73] };

function glint(r, x, y, a, color = white) {
  r(color, x - a, y, 2 * a + 1);
  r(color, x, y - a - 1, 1, 2 * a + 3);
  if (a >= 3) r(color, x - 1, y - 1, 3, 3);
}

// Three pixel silhouettes share a baseline. Keeping the outline one pixel
// thick through the bounce also keeps the whiskers and eyes sharp.
const poses = [
  { top: -6, ear: 9, foot: 5, widths: [5,9,11,12,13,14,14,14,13,12,11,9,6] },
  { top: -4, ear: 11, foot: 3, widths: [7,11,14,16,17,17,16,14,10] },
  { top: -8, ear: 8, foot: 7, widths: [4,7,9,10,11,12,12,12,12,12,12,11,11,10,9,6] },
];

function scoop(r, flavor, pose) {
  const [fur, shade, stripe] = flavors[flavor % flavors.length];
  const { top, ear, foot, widths } = poses[pose];
  const coat = floor(flavor / flavors.length);
  const sides = [-1, 1];
  for (const d of sides) {
    const tint = d < 0 && coat === 1 ? stripe : fur;
    const earX = d * ear;
    for (let j = 0; j < 8; j++) {
      const a = 1 + floor(j * .56);
      const x = earX + d * (1 - floor(j / 3));
      r(plum, x - a, top + j - 4, 2 * a);
      if (j > 0) r(tint, x - a + 1, top + j - 4, 2 * a - 2);
      if (j > 2) r(pink, x - a + 2, top + j - 4, 2 * a - 4);
    }
  }
  for (let j = 0; j < widths.length; j++) {
    const w = widths[j], y = top + j;
    r(plum, -w, y, w * 2);
    if (!j || j === widths.length - 1) continue;
    const inner = min(w - 1, widths[j - 1], widths[j + 1]);
    r(y >= foot - 1 ? stripe : shade, -inner, y, 2 * inner);
    const inset = y >= foot - 2 ? 3 : y > 0 ? 1 : 0;
    if (y < foot - 1) r(fur, -inner, y, inner * 2 - inset);
  }
  if (coat === 0) {
    for (const x of [-3, 0, 3]) r(shade, x - 1, top + 1, 2, x ? 2 : 3);
  } else if (coat === 1) {
    oval(r, shade, -6, top + 4, 4, 2);
    oval(r, stripe, 7, top + 3, 2, 1);
    oval(r, cream, 0, 1, 4, pose === 1 ? 2 : 3);
    r(cream, -2, top + 2, 4, -top - 1);
  } else {
    for (const [x, y, color] of [[-7,2,pink], [-3,1,white], [-1,3,stripe],
      [2,1,pink], [6,2,white], [9,3,gold]]) r(color, x, top + y, 2);
  }
  r(white, -9, top + 2, 3);
  r(white, -11, top + 3, 2);
  for (const d of sides) {
    const cheek = d * ear, edge = d * widths[-top];
    r(pink, cheek - 2, 1, 4, 2);
    r(frost, cheek - 1, 1, 1);
    r(plum, edge - 2, 0, 4);
    r(plum, edge - 1, 2, 2);
    r(plum, edge + (d < 0 ? -2 : 1), 3);
    const x = d * (ear - 3);
    oval(r, plum, x, foot, 3, 2);
    r(shade, x - 2, foot - 1, 4, 2);
    r(fur, x - 2, foot - 1, 4);
    r(white, x - 1, foot - 1);
  }
}

function face(r, eyes, pose = 0) {
  const wide = pose === 1;
  for (const d of [-1, 1]) {
    const x = d * (wide ? 7 : eyes === "blink" ? 6 : 5);
    if (eyes === "blink") {
      r(plum, x - 2, 1, 4);
      r(plum, x + (d < 0 ? -3 : 2), 0);
    } else if (eyes === "joy") {
      r(plum, x - 2, 0, 4);
      r(plum, x - 1, -1, 2);
      r(plum, x - 2, 1);
      r(plum, x + 1, 1);
    } else {
      const u = x + (d < 0 ? -1 : 0);
      r(plum, u - 1, -1, 3, 3);
      r(plum, u, -2, 1, 5);
      r(white, u, -1);
    }
  }
  if (eyes === "joy") {
    r(plum, -2, 1, 4, 2);
    r(plum, -1, 3, 2);
    r(pink, -1, 2, 2);
  } else {
    r(plum, -1, 1, 2);
    r(plum, -3, 2, 2);
    r(plum, 1, 2, 2);
    r(plum, -3, 1);
    r(plum, 2, 1);
  }
}

function parfait(r) {
  for (let j = 0; j < 19; j++) {
    const x = 18 - floor(j / 3);
    r(plum, x - 2, j - 18, 6);
    if (j) for (let i = -1; i < 3; i++)
      r((j + floor(i * .7)) % 6 < 3 ? cream : pink, x + i, j - 18);
  }
  for (let j = 0; j < 8; j++) r(plum, -15 - floor(j * j / 13), -9 - j);
  r([40,147,122], -20, -15, 5, 2);
  r([104,232,168], -22, -16, 5, 2);
  oval(r, plum, -15, -7, 5, 5);
  oval(r, jam, -15, -7, 4, 4);
  oval(r, pink, -16, -8, 3, 3);
  r(white, -17, -10, 2, 2);
  for (const x of [-12, -6, 0, 6, 12]) {
    oval(r, plum, x, -2, 6, 5);
    oval(r, cream, x, -2, 5, 4);
  }
  if (!view.compact) {
    oval(r, plum, 0, 18, 11, 3);
    oval(r, ice, 0, 18, 9, 2);
    r(glass, -8, 17, 15, 2);
    r(white, -7, 17, 4);
    r(plum, -4, 10, 8, 8);
    r(ice, -3, 11, 6, 7);
    r(white, -2, 11, 2, 6);
  }
  for (let j = 0; j < 12; j++) {
    const w = round(17 * Math.sqrt(1 - (j / 12) ** 2));
    r(plum, -w, j, 2 * w);
    if (j === 11) continue;
    r(ice, -w + 1, j, 2 * w - 2);
    r(glass, -w + 2, j, 2 * w - 5);
    r(j < 5 ? jam : j < 8 ? pink : cream, -w + 4, j, 2 * w - 8);
    r(white, -w + 2, j, 2);
  }
  r(plum, -19, -2, 38, 5);
  r(ice, -18, -1, 36, 3);
  r(white, -18, -1, 36);
  for (let j = -2; j <= 2; j++) oval(r, cream, j * 5, 3, 2, 2 + (j + 2) % 2);
  if (view.compact) {
    pixel(r, heart, candy, -4, 3);
    glint(r, -14, 1, 1);
    return;
  }
  for (const d of [-1, 1]) {
    oval(r, plum, d * 4, 12, 4, 4);
    oval(r, jam, d * 4, 12, 3, 3);
    oval(r, pink, d * 4, 11, 2, 2);
    r(frost, d * 4 - 1, 10, 2);
  }
  pixel(r, heart, candy, -4, 8);
  glint(r, 14, 4, 1);
  glint(r, -15, 0, 1);
}

function cloud(r, size, shadow) {
  const puffs = [[-14, 1, 5], [-6, -3, 7], [2, -4, 9], [10, -1, 6], [16, 1, 4]];
  for (const [dy, color] of [[2, shadow], [0, frost], [-1, cream]]) {
    for (const [x, y, radius] of puffs)
      oval(r, color, round(x * size), round(y * size * .72) + dy,
        round(radius * size), round(radius * size * .72));
    r(color, -14 * size, dy, round(28 * size), round(4 * size));
  }
}

// Keep the rules in game units. The camera, pixel size, play lane and
// scoreboard are all chosen together from the drawable area.
function layout(width, height, results) {
  const sideFit = min(width / 100, height / 75);
  const topFit = min(width / 60, (height - 20) / 86);
  const split = width >= 100 && (width >= height * 1.18 || floor(sideFit) > floor(topFit));
  const fit = split ? sideFit : topFit;
  const dot = fit >= 1 ? floor(fit) : max(.1, fit);
  const w = floor(width / dot), h = floor(height / dot);
  const extent = min(w - 4, split ? 180 : 100);
  const left = floor((w - extent) / 2);
  const field = !split ? extent : results
    ? max(45, min(floor(extent * .43), extent - 3 - Math.ceil(96 / dot)))
    : floor(extent * .61);
  const center = left + floor(field / 2);
  const travel = min(24, floor(field / 2) - 17);
  const panelW = split ? extent - field - 3 : min(94, extent);
  const panelX = split ? left + extent - panelW : floor((w - panelW) / 2);
  const safe = max(3, Math.ceil(20 / dot));
  // A stemless bowl saves nine rows for the flying cat on short screens.
  const compact = h < (split ? 89 : safe + 105);
  const start = split ? max(compact ? 17 : 19, round(h * .21))
    : max(safe + (compact ? 30 : 35), round(h * .3));
  const base = min(h - (compact ? 19 : 30), round((compact ? .83 : .79) * h));
  const ceiling = min(base, max(start + (compact ? 27 : 29), round(.545 * h)));
  return { dot, w, h, split, compact, results, center, field, travel, panelX, panelW, safe, start, base, ceiling };
}

function reframe(screen, painting) {
  pile = cardCache = undefined;
  width = screen.width;
  height = screen.height;
  view = layout(width, height, mode === "over");
  s = view.dot;
  const sprite = (w, h, draw) => painting(2 * round(w * s), 2 * round(h * s), a =>
    draw(brush(a, round(w * s), round(h * s))));
  cats = poses.map((_, p) => Array.from({ length: flavors.length * 3 }, (_, i) =>
    sprite(22, 15, r => scoop(r, i, p))));
  wings = [-1, 1].map(d => sprite(6, 5, r => pixel(r, wing, candy, d * -4, -4, d)));
  cup = sprite(29, 27, parfait);
  clouds = [1, .65].map(k => sprite(21, 13, r => cloud(r, k, [237, 180, 222])));
  sky = undefined;
}

function light(painting, i) {
  theme = i;
  const roll = generator(seed + i * 70567);
  const index = (skyIndex + i * 5) % skies.length;
  const tint = skies[floor(roll() * skies.length)];
  const mix = .12 + .24 * roll();
  const [from, to] = skies[index].map((a, j) => a.map((v, k) => v + (tint[j][k] - v) * mix));
  sparkles = Array.from({ length: 17 }, () => [roll() - .5, roll() * .82 + .08]);
  const phase = roll() * tau;
  sky = painting(width, height, a => {
    const r = brush(a, 0, 0);
    const w = width / s, h = height / s;
    for (let y = 0; y < height; y += max(1, s)) {
      const t = min(1, y / height * 1.22);
      const color = from.map((c, k) => round(c + (to[k] - c) * (k ? t * t : t)));
      a.ink(color).box(0, y, width, max(1, s));
    }
    for (let i = 1; i < w * h / 250; i++) {
      const x = roll() * w, y = roll() * h;
      r([255, 255, 249, 120], x, y, i % 3 ? 1 : 2, 1);
    }
    for (const [dy, color] of [[-5, frost], [-3, cream], [-2, [255, 225, 202]], [8, cream]]) {
      for (let i = -1; i <= w / 17 + 1; i++) {
        const lift = 12 * (2 * i * 17 / w - 1) ** 2;
        oval(r, color, i * 17, h + dy + 4 * cos(i * 4 + phase) - lift, 16, 13);
      }
    }
  });
}

const digits = ["75557","26227","71747","71717","55711","74717","74757","71111","75757","75717"];
function number(r, n, x, y, fill = cream, unit = 2) {
  const advance = unit === 2 ? 9 : 4;
  for (const pad of unit === 1 ? [0] : [1, 0]) {
    for (const [i, d] of [...String(n)].entries()) {
      for (let j = 0; j < 5; j++) for (let k = 0; k < 3; k++) {
        if (digits[d][j] & 4 >> k) {
          r(pad || unit === 1 ? plum : fill, x + k * unit + i * advance - pad,
            y + j * unit - pad, unit + 2 * pad, unit + 2 * pad);
        }
      }
    }
  }
}

function burst(r, x, y) {
  const t = 1 - hit / .8;
  const festival = (stack.length - 1) % 5 === 0;
  for (let j = 0; j < 12; j++) {
    const side = j % 2 ? 1 : -1;
    const [u, v] = sparkles[j];
    const speed = (festival ? 40 : 19) * (1 - (1 - t) ** 3);
    const px = x + side * (12 + speed * (.6 + .7 * abs(u)));
    const py = y - 3 + 10 * v - (festival ? 32 : 18) * (v + .45) * sin(t * PI);
    if (festival && j < 4 && t < .7) pixel(r, star, candy, px - 6, py - 6);
    else if (j % 3 === 0) glint(r, px, py, round(2 * (1 - t)), cream);
    else r([pink, gold, white, ice][j % 4], px, py, 1, 1 + j % 2);
  }
  if (streak && t < .8) {
    const count = String(streak).length, big = count < 4;
    const span = 11 + (big ? 9 : 4) * count;
    const left = -floor(view.field / 2);
    const u = max(left, min(-left - span, x - floor(span / 2)));
    const v = y - 14 - t * 14;
    pixel(r, heart, candy, u, v);
    number(r, streak, u + 11, v + (big ? -1 : 1), cream, big ? 2 : 1);
  }
}

// Only sleeping cats in view go into this layer. Rebuild on a catch or resize.
function freeze(painting, n, top) {
  const cx = grid(view.travel + 23), bottom = view.h - top + layer + 1;
  return painting(cx * 2, grid(bottom), a => {
    const base = grid(n * layer + 5);
    if (base - cup.height / 2 < bottom * s) a.paste(cup, cx - cup.width / 2, base - cup.height / 2);
    const count = min(n, floor((bottom + 15) / layer));
    for (let j = count; j > 0; j--) {
      const cat = stack[n - j], spr = cats[0][cat.flavor];
      const x = cx + grid(lane(cat.x)), y = grid(j * layer);
      a.paste(spr, x - spr.width / 2, y - spr.height / 2);
      face(brush(a, x, y), "blink");
    }
  });
}

function roundBox(r, c, x, y, w, h, bevel) {
  r(c, x, y + bevel, w, h - bevel * 2);
  for (let i = 0; i < bevel; i++) {
    const inset = bevel - i;
    r(c, x + inset, y + i, w - inset * 2);
    r(c, x + inset, y + h - 1 - i, w - inset * 2);
  }
}

function biscuit(r, x, y, w, h) {
  if (view.split) {
    for (const u of [x + 8, x + w - 10]) {
      r(plum, u - 1, 0, 4, y + 1);
      r(gold, u, 0, 2, y);
      for (let j = y - 3; j >= 0; j -= 4) {
        r(cream, u, j);
        r(cream, u + 1, j - 1);
      }
    }
  }
  roundBox(r, plum, x, y, w, h, 4);
  roundBox(r, jam, x + 1, y + 1, w - 2, h - 2, 3);
  roundBox(r, pink, x + 1, y + 1, w - 2, h - 3, 3);
  roundBox(r, frost, x + 1, y + 1, w - 2, h - 5, 3);
  roundBox(r, cream, x + 1, y + 1, w - 2, h - 6, 3);
  r(white, x + 4, y + 1, w - 8, 1);
  if (view.split) {
    for (const u of [x + 9, x + w - 9]) {
      oval(r, plum, u, y, 3, 3);
      oval(r, gold, u, y, 2, 2);
      r(white, u - 1, y - 1);
    }
  }
}

function counter(r, icon, value, cx, cy, room) {
  const count = String(value).length;
  const unit = count <= 3 && count * 9 + icon[0].length + 1 <= room ? 2 : 1;
  const digitsW = count * (unit === 2 ? 9 : 4) - 1;
  const small = icon === crown ? miniCrown : miniStar;
  const mark = digitsW + 2 + icon[0].length > room ? small : icon;
  const lead = digitsW + 11 <= room ? mark[0].length + 2 : 0;
  const x = cx - floor((digitsW + lead) / 2);
  if (lead) pixel(r, mark, candy, x, cy - floor(mark.length / 2));
  number(r, value, x + lead + unit - 1, cy - floor(unit * 2.5),
    icon === crown ? gold : white, unit);
}

const emptyHeart = { "#": [164, 78, 115], h: frost, w: white };
const bonusHeart = { ...candy, h: gold };
const smallHeart = [".##.##.", "#wh#hh#", "#hhhhh#", ".#hhh#.", "..#h#..", "...#..."];
const littleHeart = [".#.#.", "#h#h#", "#hhh#", ".#h#.", "..#.."];
function meter(r, cx, cy, pulse, mark) {
  const stride = mark === heart ? 12 : mark === smallHeart ? 9 : 6;
  for (let i = 0; i < 3; i++) {
    const colors = rescue ? bonusHeart : i < streak ? candy : emptyHeart;
    const bob = rescue ? round(sin(beat * tau - i * .65)) : i < streak ? round(pulse) : 0;
    pixel(r, mark, colors, cx + (i - 1) * stride - floor(mark[0].length / 2),
      cy - floor(mark.length / 2) + bob);
  }
}

function hud(r, pulse) {
  const { panelX: x, panelW: w, split, compact, safe, h } = view;
  const mid = x + floor(w / 2), pop = hit > 0 ? round(sin(hit * PI / .8)) : 0;
  if (split) {
    const y = max(10, round(h * .235)), extra = best > score ? 15 : 0;
    biscuit(r, x, y, w, 38 + extra);
    counter(r, star, score, mid, y + 11 - pop, w - 6);
    for (let i = 5; i < w - 5; i += 3) r([249, 170, 157], x + i, y + 19, 2);
    if (extra) counter(r, crown, best, mid, y + 27, w - 6);
    meter(r, mid, y + 26 + extra, pulse, w < 39 ? smallHeart : heart);
  } else {
    biscuit(r, x, safe, w, compact ? 16 : 19);
    const cy = safe + (compact ? 7 : 8);
    const tight = String(score).length * 4 > w - 35;
    const reserve = tight ? 22 : 32;
    const divider = x + w - reserve;
    counter(r, compact ? miniStar : star, score, floor((x + divider) / 2),
      compact ? cy : cy - pop, w - reserve - 1);
    r(frost, divider, cy - 4, 1, 9);
    meter(r, divider + reserve / 2, cy, pulse, tight ? littleHeart : smallHeart);
  }
}

// The result panel opens over the free part of the play lane on a phone.
// In landscape it replaces the score sign and leaves the whole tower in view.
function scoreCard(painting, text) {
  const { h, split, safe, panelX: x, panelW: w } = view;
  const mine = typeof result === "object" && result;
  const personal = mine && !board.some(row => row.handle === mine.handle);
  let status = "";
  if (typeof result === "string") status = result;
  else if (boardState === "offline" && !personal) status = "scores offline";
  else if (!player) status = "sign in to rank";
  else if (!mine && boardState === "loading") status = "loading...";
  else if (!mine && !board.length) status = "no scores yet";
  const footer = Number(!!status || !!personal);
  const half = floor(w / 2) - 4;
  const stacked = 4 * String(max(score, best)).length + 10 > half;
  const head = stacked ? 39 : 25;
  const narrow = w * s < 74 || (w * s < 90 && max(best, board[0]?.score || 0) >= 100000);
  const rowH = narrow ? 16 : max(8, Math.ceil(10 / s));
  const room = split ? h - 12 : h - safe - (view.compact ? 31 : 51);
  const capacity = max(1, min(5, floor((room - head) / rowH) - footer));
  const pages = max(1, Math.ceil(board.length / capacity));
  const side = floor(age / 4) % pages;
  if (cardCache?.side === side && cardCache.result === result) return cardCache;
  const count = Math.ceil(board.length / pages);
  const page = board.slice(side * count, (side + 1) * count);
  if (personal) page.push(mine);
  const height = head + rowH * (count + footer);
  const y = split ? max(3, floor((h - height) * .4)) : safe;
  const mid = x + floor(w / 2);
  const image = painting(width, grid(y + height), a => {
    const r = brush(a, 0, 0);
    biscuit(r, x, y, w, height);
    if (stacked) {
      counter(r, star, score, mid, y + 10, w - 6);
      counter(r, crown, best, mid, y + 24, w - 6);
    } else {
      counter(r, star, score, x + round(w / 4), y + 10, half);
      counter(r, crown, best, x + round(3 * w / 4), y + 10, half);
      r(frost, mid, y + 5, 1, 10);
    }
    for (let i = 4; i < w - 4; i += 3) r([249,170,157], x + i, y + head - 8, 2);

    const size = max(1, floor(min(s * .7, (w - 5) * s / 96)));
    const measure = str => text.width(str) * size / s;
    const write = (str, u, v, c = plum) => a.ink(c).write(str,
      { x: round(u * s), y: round(v * s - 5 * size), size }, undefined, undefined, false);
    page.forEach((entry, i) => {
      const own = entry.handle === player;
      const row = own && mine && mine.score > entry.score ? mine : entry;
      const rowY = y + head - 7 + i * rowH;
      const cy = rowY + (narrow ? 5 : rowH / 2);
      if (own || i % 2) r(own ? frost : white, x + 2, rowY, w - 4, rowH);
      const value = String(row.score);
      const right = x + w - 4 - (narrow ? 0 : measure(value));
      const rank = row.rank ? String(row.rank) : "-";
      const left = x + 6 + max(measure("9"), measure(rank));
      write(rank, left - 2 - measure(rank), cy, jam);
      let name = row.handle;
      if (measure(name) > right - left - 2) {
        while (name.length && measure(name + "..") > right - left - 2) name = name.slice(0, -1);
        name += "..";
      }
      write(name, left, cy, own ? jam : plum);
      if (narrow) number(r, row.score, right - 4 * value.length + 1, rowY + 10, plum, 1);
      else write(value, right, cy);
    });
    if (status) {
      const short = { "scores offline": "offline", "sign in to rank": "sign in",
        "no scores yet": "no scores", "loading...": "loading" };
      const label = measure(status) > w - 5 ? short[status] || status : status;
      write(label, mid - measure(label) / 2, y + height - 7 - rowH / 2, jam);
    }
    if (pages > 1) for (let i = 0; i < pages; i++)
      r(i === side ? gold : jam, mid - pages * 2 + 4 * i, y + height - 4, 3, 2);
  });
  cardCache = { image, result, side, bottom: y + height };
  return cardCache;
}

function replay(r, y) {
  oval(r, plum, 0, y, 12, 12);
  oval(r, jam, 0, y, 11, 11);
  oval(r, pink, 0, y - 1, 11, 9);
  r(frost, -5, y - 9, 7);
  pixel(r, again, { "#": plum }, -6, y - 6);
  pixel(r, again, { "#": white }, -6, y - 7);
}

function paint({ screen, painting, paste, ink, box, text }) {
  if (!screen.width || !screen.height) return;
  if (width !== screen.width || height !== screen.height) reframe(screen, painting);
  if (view.results !== (mode === "over")) {
    view = layout(width, height, mode === "over");
    pile = cardCache = undefined;
  }
  const { w, h, start, center, base, ceiling, split } = view, n = stack.length - 1;
  const nextTheme = floor(n / 5);
  if (!sky || theme !== nextTheme) light(painting, nextTheme);
  paste(sky, 0, 0);
  const api = { ink, box }, cx = grid(center);
  const at = (x, y) => brush(api, cx + grid(x), grid(y));
  const stamp = (pic, x, y) => paste(pic, cx + grid(x) - pic.width / 2, grid(y) - pic.height / 2);
  const topAt = i => max(ceiling, base - i * layer);
  const top = topAt(n), pulse = sin(beat * tau);
  const glide = mode === "settle" ? max(0, 1 - age / settle) ** 2 : 0;
  const card = mode === "over" && scoreCard(painting, text);
  const button = card ? (split ? round(top * .47) : card.bottom + 14) : 0;
  const y0 = card ? max(top, button + 27) : top - glide * (top - topAt(n - 1) + layer);
  for (let i = 0; i < 4; i++) {
    const x = w * [.05, .96, .03, .92][i] + 4 * sin(beat * .24 + i);
    stamp(clouds[i === 0 || i === 3 ? 1 : 0], x - center,
      h * [.26, .33, .64, .74][i] + 2 * sin(beat * .5 + i));
  }
  const r = at(0, 0);
  for (let i = 0; i < sparkles.length; i++) {
    const x = (sparkles[i][0] + .5) * w - center, y = sparkles[i][1] * h;
    if (abs(x) > 24 || y < h * .24) glint(r, x, y, round(1 + sin(beat * PI + i)), i % 3 ? white : cream);
  }

  if (card && !split && card.bottom + 49 > h) {
    const y = round((card.bottom + h) / 2);
    paste(card.image, 0, 0);
    stamp(wings[0], -15, y - 1 + round(pulse * 2));
    stamp(wings[1], 15, y - 1 + round(pulse * 2));
    replay(r, y + round(pulse));
    return;
  }

  if (!n) stamp(cup, 0, y0 + 5);
  else {
    pile ??= freeze(painting, n, top);
    paste(pile, cx - pile.width / 2, grid(y0));
  }
  function kitty(cat, y, eyes, pose = 0) {
    const x = lane(cat.x);
    stamp(cats[pose][cat.flavor], x, y);
    face(at(x, y), eyes, pose);
  }
  const target = stack[n];
  const sleepy = mode === "over" || beat % 5 < .15;
  if (mode === "settle" && age < .105) kitty(target, y0 + 2, "joy", 1);
  else if (mode === "settle" && age < .205) kitty(target, y0 - 2, "joy", 2);
  else kitty(target, y0, hit > .24 ? "joy" : sleepy ? "blink" : "open");

  if (mode === "swing" || mode === "drop" || mode === "miss" || mode === "save") {
    const dest = top - layer, x = lane(flyer.x);
    const y = mode === "swing" ? start + pulse + flyer.lift * .65 :
      mode === "drop" ? start + flyer.bob + (dest - start - flyer.bob) * (age / fall) ** 2 :
      mode === "save" ? dest - 17 * sin(PI * age / .5) :
      dest + (h - dest + 17) * (age / .58) ** 2;
    if (mode === "save" || mode === "swing") {
      const fold = max(0, 21 + abs(x) - floor(view.field / 2));
      for (const i of [0, 1]) {
        const d = i * 2 - 1;
        stamp(wings[i], x + d * (16 - fold), y + round(pulse * 2) - 3 - round(fold / 2));
      }
    }
    if (mode === "save") {
      pixel(r, heart, bonusHeart, x - 4, y - 19);
    }
    if (mode === "swing") {
      flyer.seen = flyer.x;
      flyer.bob = y - start;
      const linedUp = abs(flyer.x - target.x) <= sweet;
      const gap = top - y - 23;
      for (let j = 0; j < 4; j++) {
        const t = (beat * .7 + j / 4) % 1;
        if (t < .82 && gap > 6) glint(r, x, y + 9 + t * gap, t < .34 ? 1 : 0, linedUp ? gold : cream);
      }
      if (linedUp) {
        const close = top - y < 28;
        pixel(r, close ? littleHeart : smallHeart, candy, lane(target.x) - (close ? 2 : 3),
          top - (close ? 16 : 17) + round(pulse));
      }
    }
    kitty(flyer, y, mode === "miss" ? "blink" : mode === "swing" ? "open" : "joy");
    if ((n + 1) % 5 === 0 && (mode === "swing" || mode === "drop"))
      pixel(r, crown, candy, x - 7, !split && view.compact ? max(view.safe + 17, y - 13) : y - 13);
  }
  if (hit > 0) burst(r, lane(target.x), y0);
  if (card) {
    paste(card.image, 0, 0);
    replay(r, button + round(pulse));
  } else hud(brush(api, 0, 0), pulse);
}

function blip(sound, tone, slide, duration, volume = .2) {
  sound?.synth?.({ type: "sine", tone, slide, duration, volume, attack: .004, decay: duration * .75 });
}

function mew(sound, happy) {
  sound?.synth?.({
    type: "triangle", tone: happy ? 530 : 620, slide: happy ? 940 : 210,
    formant: { vowel: happy ? "i" : "o", scale: 1.25 }, noise: .04,
    vibrato: { depth: .42, rate: 12 }, lowpass: 3100,
    attack: .031, duration: happy ? .23 : .39, decay: .16, volume: .18,
  });
}

function act({ event, sound }) {
  if (event.is("reframed")) width = 0;
  if (event.is("keyboard:up:space")) spaceDown = false;
  if (!event.is("touch") && !event.is("keyboard:down:space")) return;
  if (event.is("keyboard:down:space")) {
    if (spaceDown) return;
    spaceDown = true;
  }
  if (mode === "over") {
    reset();
    blip(sound, 440, 920, .15);
    return;
  }
  if (mode !== "swing") return;
  mode = "drop";
  // The last visible pose decides the catch, even between frames.
  flyer.x = flyer.seen ?? flyer.x;
  flyer.bob ??= 0;
  age = 0;
  blip(sound, 720 + (flyer.flavor % flavors.length) * 42, 310, .17);
}

function land(sound, perfect) {
  streak = perfect ? streak + 1 : 0;
  if (perfect) {
    flyer.x = stack[stack.length - 1].x;
    perfects++;
    if (streak === 3) rescue = true;
  }
  stack.push({ flavor: flyer.flavor, x: flyer.x });
  pile = undefined;
  score += 1 + streak;
  best = max(score, best);
  mode = "settle";
  age = 0;
  hit = .8;
  blip(sound, 290, perfect ? 870 + min(streak, 8) * 75 : 570, .14);
  if (perfect) mew(sound, true);
}

function sim(api) {
  const { clock, sound } = api;
  const now = clock.time().getTime();
  if (now >= syncAt) sync(clock);
  beat = now / 500;
  const tick = floor(beat);
  if (tick > step && mode === "swing" && score > 0) {
    blip(sound, tick % 2 ? 370 : 247, 135, .065, .075);
  }
  step = tick;
  const dt = 1 / 120;
  age += dt;
  hit = max(0, hit - dt);
  const n = stack.length - 1, target = stack[n];
  if (mode === "over") {
    if (beat >= refreshAt) readBoard();
  } else if (mode === "swing") {
    const t = age * flyer.speed;
    // Keep the phase monotone and the full width reachable on every sweep.
    const phase = t + flyer.curve * sin(flyer.wave * t) / flyer.wave;
    flyer.x = flyer.side * cos(phase) * flyer.span;
    flyer.lift = flyer.hop * (.5 - .5 * cos(phase * flyer.wave));
  } else if (mode === "drop" && age >= fall) {
    const gap = flyer.x - target.x;
    if (abs(gap) <= reach) land(sound, abs(gap) <= sweet);
    else if (rescue) {
      rescue = false;
      streak = 0;
      flyer.from = flyer.x;
      mode = "save";
      age = 0;
      mew(sound, true);
      blip(sound, 330, 1260, .3);
    } else {
      mode = "miss";
      age = 0;
      mew(sound, false);
      blip(sound, 260, 82, .36, .12);
    }
  } else if (mode === "save") {
    const t = min(1, age / .5);
    flyer.x = flyer.from + (target.x - flyer.from) * t * t * (3 - 2 * t);
    if (t >= 1) land(sound, false);
  } else if (mode === "settle") {
    if (age > settle) {
      if (n < levelLimit) next();
      else {
        mode = "over";
        age = 0;
        finish(api);
      }
    }
  } else if (mode === "miss") {
    flyer.x += sign(flyer.x - target.x) * 75 * dt;
    if (age > .58) {
      mode = "over";
      age = 0;
      finish(api);
    }
  }
}

export { boot, paint, act, sim };
