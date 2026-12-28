// Toons, 26.12.27.00.27
// Fetch! Tap to roll the cartoon. Tap again to call another pup.

export const fps = 24, frames = 408;
const { sin, cos, PI, min, max, floor } = Math;
const ink = "#191835", blue = "#3257ec", sky = "#9be9ff", paper = "#fff6df";
const milk = "#fffef4", gold = "#ffdc31", orange = "#ff953d", red = "#ff4054";
const pink = "#ff90b0", mint = "#88dfbf", teal = "#339e9c";

const unit = (f, a, b) => min(1, max(0, (f - a) / (b - a)));
const ease = (f, a, b) => { const x = unit(f, a, b); return x * x * (3 - 2 * x); };
const arc = x => 4 * x * (1 - x);
const mix = (a, b, t) => a + (b - a) * t;
const two = f => 2 * floor(f / 2);

// A cel is a drawing with a local pivot. One pen for the worker and the film.
let g;
function at(x, y, angle = 0, sx = 1, sy = sx) {
  g.save();
  g.translate(x, y);
  g.rotate(angle);
  g.scale(sx, sy);
}
function end() { g.restore(); }

function finish(fill, stroke, width) {
  if (fill) { g.fillStyle = fill; g.fill(); }
  if (stroke) { g.strokeStyle = stroke; g.lineWidth = width; g.stroke(); }
}

function oval(x, y, rx, ry, fill, stroke, width = 5, a = 0) {
  g.beginPath();
  g.ellipse(x, y, rx, ry, a, 0, 2 * PI);
  finish(fill, stroke, width);
}

function box(x, y, w, h, color) {
  g.fillStyle = color;
  g.fillRect(x, y, w, h);
}

// Absolute pen strokes. Canvas in Node doesn't have the browser's Path2D.
const paths = new Map();
function shape(d, fill, stroke = ink, width = 5) {
  let p = paths.get(d);
  if (!p) {
    p = d.match(/[MLQCZ]|-?\d+(?:\.\d+)?/g).map(s => isNaN(s) ? s : +s);
    paths.set(d, p);
  }
  g.beginPath();
  for (let i = 0; i < p.length;) {
    switch (p[i++]) {
      case "M": g.moveTo(p[i++], p[i++]); break;
      case "L": g.lineTo(p[i++], p[i++]); break;
      case "Q": g.quadraticCurveTo(p[i++], p[i++], p[i++], p[i++]); break;
      case "C": g.bezierCurveTo(p[i++], p[i++], p[i++], p[i++], p[i++], p[i++]); break;
      case "Z": g.closePath(); break;
      default: throw Error("Bad stroke " + d);
    }
  }
  finish(fill, stroke, width);
}
const stroke = (d, color = ink, w = 4) => shape(d, null, color, w);

function slash(x, y, x2, y2, color = ink, width = 4) {
  g.beginPath();
  g.moveTo(x, y);
  g.lineTo(x2, y2);
  finish(null, color, width);
}

function spark(x, y, size, color = gold, a = 0) {
  at(x, y, a, size / 20);
  shape("M0 -24 Q3 -4 18 -2 Q4 2 1 22 Q-3 3 -19 1 Q-3 -5 0 -24Z", color, ink, 3);
  end();
}

function heart(x, y, size, a = 0, color = red) {
  at(x, y, a, size / 25);
  shape("M0 23 C-47 -5 -18 -37 0 -15 C18 -40 45 -7 0 23Z", color, ink, 4);
  stroke("M-16 -6 Q-15 -14 -10 -14", milk, 3);
  end();
}

function rays(x, y, angle, k = 1, color = ink) {
  at(x, y, angle, k);
  stroke("M0 -12 L14 -28 M7 0 L34 -2 M4 11 L21 22", color, 6);
  end();
}

function eye(x, y, rx, ry, dx, dy, blink = false, a = 0) {
  at(x, y, a, rx / 18, ry / 26);
  if (blink) {
    stroke("M-15 3 Q0 -9 15 1", ink, 5);
  } else {
    oval(0, 0, 18, 26, milk, ink, 3.5);
    oval(dx * 8.5, dy * 10 + 1, 8.6, 13, ink);
    oval(dx * 8.5 + 2, dy * 10 - 5, 3.1, 4, milk);
  }
  end();
}

// The point is the registration mark. The eraser can look back at the dog.
function pencil(x, y, angle, scale, mood = "happy", speech) {
  at(x, y, angle, scale);
  shape("M0 0 L46 -24 L227 -24 Q250 -23 250 0 Q250 24 227 24 L46 24Z", gold);
  shape("M38 11 L200 10 L204 21 L46 21Z", orange, null);
  stroke("M52 -14 L192 -14", "#fff391", 6);
  shape("M0 0 L46 -24 Q39 -13 50 -9 Q40 2 50 10 Q42 15 46 24Z", "#ffcb91", ink, 4);
  shape("M0 0 L19 -10 Q15 -1 20 10Z", red, ink, 4);
  shape("M196 -24 L231 -24 C260 -24 257 24 230 24 L196 24Z", pink);
  stroke("M220 -15 Q239 -18 242 -7", milk, 4);
  shape("M187 -25 L209 -25 L209 25 L187 25Z", sky, ink, 4);
  stroke("M192 -19 L204 -19 M192 15 L204 15 M192 20 L204 20", ink, 2.5);
  stroke("M70 6 L65 12 M78 6 L73 12 M86 6 L81 12", ink, 2.4);

  at(163, -1, 0, 0.84);
  const scared = mood === "eek", closed = mood === "blink" || mood === "squeeze";
  for (const side of [-1, 1]) {
    eye(side * 12, -3, 11, scared ? 18 : 15, mood === "look" ? 1 : -0.7, 0.4, closed);
  }
  if (speech) {
    at(0, 17, 0, 0.44, 0.41);
    lip(speech);
    end();
  } else if (scared) oval(0, 17, 5, 6, ink);
  else if (mood === "flat" || mood === "squeeze") slash(-7, 16, 6, 16);
  else stroke("M-8 14 Q0 23 8 14", ink, 3.4);
  end();
  end();
}

function twig(x, y, angle, k = 1, along = 1, fork = 1) {
  at(x, y, angle, k);
  for (const [color, w] of [[ink, 17], [red, 10], ["#ffafb6", 2.5]]) {
    const h = w < 3 ? -2 : 0;
    if (along > 0) slash(-63, h, -63 + 126 * along, h, color, w);
    if (fork > 0) slash(12, h, 12 + 26 * fork, h - 35 * fork, color, w);
  }
  end();
}

// Pip's profile. The muzzle, lids, ear and tongue have their own clocks.
function nose(x, y, a, k = 1) {
  at(x, y, a, k);
  shape("M-26 -8 C-22 -22 24 -21 27 -8 C32 6 7 23 -3 21 Q-30 10 -26 -8Z", ink, ink, 2);
  oval(-9, -8, 9, 4, milk, null, 0, -0.25);
  end();
}

function ear(x, y, angle, k = 1, color = blue) {
  at(x, y, angle, k);
  shape("M2 0 C-21 9 -53 49 -41 77 C-31 101 13 97 19 70 C25 46 11 22 14 6 Q13 -6 2 0Z", color);
  shape("M-41 62 Q-32 87 -9 81 Q14 79 16 56 Q25 87 -10 93 Q-44 94 -41 62Z", ink, null);
  stroke("M-27 43 Q-22 30 -12 20", sky, 4);
  end();
}

function tongue(x, y, a) {
  at(x, y, a);
  shape("M-14 -2 Q-13 15 -20 27 C-30 52 7 57 12 32 Q17 12 12 0Z", pink, ink, 4);
  stroke("M0 4 Q1 19 -4 26", red, 3);
  end();
}

// Shared mouth drawings for the speaking take. The teeth are clipped to
// the lip contour so that every size closes cleanly, including on Pencil.
function lip({ pose, level }) {
  if (pose === "M") return stroke("M-22 -3 Q-2 8 22 -4", ink, 4);
  let w = pose === "O" ? 0.47 : pose === "E" ? 1.08 : 0.94;
  let h = (pose === "F" ? 0.41 : pose === "E" ? 0.79 : 1.28) * (0.33 + 0.82 * level);
  at(0, 0, -0.07, w, h);
  const d = pose === "O" ? "M-20 -4 C-20 -23 18 -21 20 -5 C21 20 -23 21 -20 -4Z"
    : "M-26 -8 Q-3 -4 24 -11 C31 6 -17 31 -26 -8Z";
  shape(d, ink, ink, 3.2);
  g.save();
  g.clip();
  oval(1, 15, 17, 10, pink);
  if (pose !== "O") shape("M-23 -13 L24 -18 L21 -4 Q-5 3 -21 -3Z", milk, null);
  g.restore();
  end();
}

function head(f, { look = 0.9, up = 0, blink, mouth = "pant", fly = 0, alert = 0, speech } = {}) {
  const t = two(f);
  ear(16, -50, 0.18 + 1.5 * fly + 1.85 * alert, 0.8);
  shape("M-60 -14 Q-63 -47 -39 -61 Q-49 -68 -49 -78 Q-37 -76 -22 -72 Q-29 -82 -23 -90 Q-9 -84 -2 -71 C29 -73 50 -49 47 -10 Q75 -5 94 -13 C117 21 83 49 49 51 Q28 74 -15 61 Q-27 60 -44 45 L-64 46 L-54 32 L-71 25 L-59 14Z", milk);
  shape("M-34 11 Q-20 0 -6 8 C7 15 4 38 -10 40 Q-34 41 -34 11Z", sky, null);
  if (speech) {
    at(41, 36, 0.04, 1.05);
    lip(speech);
    end();
  } else if (mouth === "pant" || mouth === "bark") {
    at(0, 0, 0, 1, mouth === "bark" ? 1.23 : 1);
    shape("M7 18 Q37 40 83 25 C69 54 25 69 7 18Z", ink, ink, 3);
    if (mouth === "pant") tongue(34, 43, 0.13 + 0.14 * sin(t * 0.55) + 0.85 * fly);
    else shape("M27 42 Q42 31 57 44 Q43 55 27 42Z", red, null);
    end();
  } else if (mouth === "oh") oval(39, 39, 8, 10, ink);
  else stroke("M6 22 Q34 44 77 25", ink, 4);
  stroke("M1 24 Q4 16 12 17 M79 23 Q91 15 94 0", ink, 4);
  eye(29, -29, 18, 28, look, up, blink, -0.12);
  eye(-3, -30, 21, 31, look, up, blink, 0.09);
  stroke("M-22 -65 Q-13 -73 -3 -68 M25 -63 Q35 -67 41 -56", ink, 4);
  for (const [x, y] of [[49, 6], [61, 12], [48, 16]]) oval(x, y, 2.4, 2.4, ink);
  nose(96, -8, -0.19);
  ear(-53, -47, 0.12 + sin(t * 0.36) * 0.06 + fly * 1.12 + alert * 1.88);
}

function scarf(f, fly = 0) {
  at(-32, 3, 0.16 * sin(two(f) * 0.44) + 0.4 * fly);
  shape("M0 0 C-21 -11 -33 -1 -73 -14 L-64 3 L-84 11 Q-45 29 0 9Z", red);
  stroke("M-19 6 Q-41 12 -55 6", ink, 3);
  end();
  shape("M-41 -7 Q0 4 39 -11 L44 10 Q6 34 -40 12Z", red);
  oval(20, 20, 10, 11, gold, ink, 4);
  slash(17, 16, 15, 20, milk, 3);
}

function tail(x, y, a, k = 1) {
  at(x, y, a, k);
  shape("M0 7 C-38 25 -79 -5 -75 -38 Q-72 -56 -61 -42 Q-35 -16 -3 -14", milk);
  shape("M-74 -24 Q-74 -59 -61 -42 L-42 -28 Q-51 -21 -51 -1 Q-70 -10 -74 -24Z", blue, ink, 4);
  end();
}

function paw(x, y, a = 0, color = milk) {
  at(x, y, a);
  shape("M-17 -14 Q-15 -25 2 -18 Q29 -19 26 -1 Q15 3 -15 0 Q-21 -5 -17 -14Z", color);
  stroke("M6 -1 Q3 -9 8 -12 M16 -1 Q13 -7 16 -10", ink, 2.6);
  end();
}

function sit(f, { tilt = 0, bob = 0, crouch = 0, ...face } = {}) {
  const t = two(f);
  tail(-63, -48, sin(t * 0.65) * 0.61 - 0.1, 0.97);
  at(0, 0, 0, 1 + 0.1 * crouch, 1 - 0.29 * crouch);
  shape("M13 -119 Q57 -112 52 -82 Q68 -68 54 -49 L62 -16 L36 -10 L18 -38 L-40 -17 Q-90 -12 -76 -56 Q-64 -90 -32 -111Z", milk);
  shape("M-70 -64 Q-39 -104 -22 -90 C-6 -73 -29 -53 -45 -54Z", blue, null);
  paw(56, 0, 0, sky);
  shape("M-70 -30 Q-83 -60 -60 -72 C-27 -86 -16 -46 -32 -23 L-17 -14 Q-43 4 -70 -12Z", milk);
  paw(-32, 0);
  shape("M-14 -65 Q-5 -48 -3 -12 L25 -14 L21 -54", milk);
  paw(14, 0);
  at(10 + crouch * 12, -99 + bob, tilt * 0.6 - 0.05);
  scarf(t);
  at(0, -68, tilt, 1.08);
  head(t, face);
  end();
  end();
  end();
}

// A gallop from the ground up. Each row holds the rise and tilt of the back,
// then the toe and wrist of the rear and front legs. The far pair lands first.
const stride = [
  [14,  0.09, -132, -43, -99, -49,  138, -36,  92, -52],
  [ 3,  0.18, -114, -44, -99, -39,  102,  -4,  80, -43],
  [-7,  0.08,  -58, -31, -65, -44,   40,   0,  66, -25],
  [ 0, -0.06,   22, -14,   4, -51,    0, -22,  39, -29],
  [-4, -0.21,  -19,   0, -26, -35,   46, -40,  27, -53],
  [ 6, -0.16,  -94, -10, -83, -30,  108, -49,  68, -55],
];

function leg(x, y, [tx, ty, wx, wy], color) {
  const a = Math.atan2(ty - wy, tx - wx) - 1.4;
  const ax = tx + 9 * sin(a), ay = ty - 10 * cos(a);
  for (const [width, pen] of [[31, ink], [21, color]]) {
    g.beginPath();
    g.moveTo(x, y);
    g.quadraticCurveTo(wx, wy, ax, ay);
    finish(null, pen, width);
  }
  paw(tx, ty, a * 0.62, color);
}

function run(f, carry = false) {
  const i = floor(f / 2) % stride.length;
  const [lift, tilt, ...near] = stride[i], far = stride[(i + 1) % stride.length];
  const y = -85 - lift, fly = [1, 0.92, 0.73, 0.54, 0.52, 0.84][i];
  tail(-65, y - 52 * tilt, 0.08 + tilt * 2.1, 1.02);
  leg(-51, y - 51 * tilt, far.slice(2, 6), sky);
  leg(47, y + 47 * tilt, far.slice(6), sky);
  at(0, y, tilt, 0.84 + 0.25 * fly, 1.24 - 0.28 * fly);
  shape("M-68 22 Q-98 -27 -46 -41 Q-4 -40 35 -47 Q94 -55 83 -8 Q82 46 25 21 Q-19 9 -49 32Z", milk);
  shape("M-61 -35 Q-50 -43 -16 -39 Q-7 -16 -34 -11 Q-53 -10 -61 -35Z", blue, null);
  end();
  leg(-51, y - 51 * tilt, near.slice(0, 4), milk);
  leg(47, y + 47 * tilt, near.slice(4), milk);
  at(60, y - 32 + 47 * tilt, 0.32 + tilt * 0.5);
  scarf(f, fly);
  end();
  at(84, y - 81 + tilt * 54, tilt * 0.51 - 0.03, 0.98);
  head(f, { fly, mouth: carry ? "smile" : "pant", blink: carry && i === 3 });
  if (carry) {
    // Bite just behind the point. Keep the face on the eraser side visible.
    at(174, 48, tilt * 0.37, -1, 1);
    pencil(0, 0, 0, 1.18, i === 1 ? "blink" : "flat");
    end();
    shape("M17 20 Q39 34 73 20 Q44 17 17 20Z", milk, null);
    stroke("M18 21 Q42 33 72 22", ink, 5);
    shape("M26 24 L33 36 L41 27 M55 27 L62 37 L68 24", milk, ink, 3);
  }
  end();
}

function portrait(f, { bite = false, wink = false, k = 0, coat = blue, stick = false, speech } = {}) {
  const t = two(f), wag = sin(t * 0.36);
  ear(-78, -57, 0.32 + 0.12 * wag + k, 1.23, coat);
  at(0, 0, 0, -1, 1);
  ear(-78, -57, 0.32 - 0.12 * wag + k, 1.23, coat);
  end();
  shape("M-76 -16 C-94 -58 -69 -96 -32 -99 L-45 -118 Q-11 -116 -6 -108 L-1 -128 Q20 -119 23 -101 C75 -97 89 -54 75 -11 Q111 8 86 33 L96 45 L70 43 C47 89 -48 84 -73 46 L-96 42 L-84 30 Q-106 5 -76 -16Z", milk, ink, 6);
  oval(-58, -5, 21, 17, sky);
  oval(58, -5, 21, 17, sky);
  const blink = t === 16 || t === 340;
  eye(-28, -48, 25, 36, 0.57, 0.33, blink, 0.1);
  eye(28, -48, 25, 36, -0.57, 0.33, blink || wink, -0.1);
  stroke("M-54 -81 Q-43 -95 -33 -91 M35 -90 Q47 -92 54 -81");
  shape("M-55 18 Q0 41 55 18 Q0 109 -55 18Z", ink);
  if (bite) {
    if (stick) twig(14, 49, -0.09, 1.97);
    else pencil(-161, 46, 0, 1.4, t === 358 || t === 386 ? "squeeze" : t > 368 ? "look" : "flat", speech);
  } else tongue(0, 44, 0.07 * wag);
  shape("M-57 0 Q-65 37 -23 30 Q-6 27 0 19 Q12 32 34 31 Q60 29 59 0", milk, null);
  stroke("M-60 14 Q-42 45 0 20 Q42 44 60 14 M0 -3 L0 20", ink, 5.5);
  for (const x of [-1, 1]) {
    for (const [u, v] of [[34, 6], [44, 0], [46, 11]]) oval(x * u, v, 2.3, 2.3, ink);
  }
  if (bite) {
    for (const x of [-35, 35]) {
      at(x, 30);
      shape("M-7 0 L-1 12 L7 0Z", milk, ink, 3);
      end();
    }
  }
  nose(0, -7, 0, 1.34);
}

// The same sheet of exercise paper runs under every shot. The far doodles
// move only a little when Pip runs. The daisies fly past the camera.
let left, top, width, height;
function page(scroll = 0) {
  box(left, top, width, height, paper);
  for (let y = 20 - Math.ceil((20 - top) / 47) * 47; y < top + height; y += 47) {
    slash(left, y, left + width, y, "#d1e4ea", 1.7);
  }
  for (let x = 62 - (scroll % 740); x < left + width; x += 740) {
    slash(x, top, x - 6, top + height, "#ffc5ba", 2.5);
  }
}

function cloud(x, y, s) {
  at(x, y, 0, s);
  shape("M-71 3 Q-73 -17 -47 -18 C-49 -66 19 -72 22 -30 Q48 -49 56 -12 Q81 -14 83 0 Q6 7 -71 3Z", milk, "#8da8df", 3);
  stroke("M-14 13 L52 10 M-53 11 L-33 12", "#8da8df", 3);
  end();
}

function sun(x, y) {
  at(x, y);
  for (let i = 0; i < 14; i++) {
    at(0, 0, i * PI / 7);
    slash(0, -52, i % 3 - 1, -66 - 9 * (i % 2), orange, 4);
    end();
  }
  oval(0, 0, 43, 43, gold);
  stroke("M15 12 Q2 31 -17 13 M-16 -6 L-16 -12 M14 -7 L14 -13", "#b56a4e", 4);
  end();
}

function flower(x, y, s, a, color = milk) {
  at(x, y, a, s);
  stroke("M0 5 Q10 -51 0 -72", ink, 5);
  shape("M4 -19 Q-21 -20 -19 -44 Q3 -42 4 -19 M5 -9 Q15 -38 37 -29 Q35 -13 5 -9", teal, ink, 4);
  at(0, -68);
  shape("M-5 -13 C-4 -39 25 -29 16 -8 C42 -10 35 18 13 11 C25 39 -10 38 -7 15 C-26 34 -41 5 -19 0 C-42 -19 -14 -34 -5 -13Z", color, ink, 4);
  oval(0, 0, 10, 10, gold, ink, 3);
  end();
  end();
}

function field(f, scroll = 0) {
  page(scroll * 0.06);
  const extra = min(160, -top * 0.59);
  sun(117 - scroll * 0.018, 123 - extra);
  for (let x = -850 - (scroll * 0.11 % 700); x < left + width + 200; x += 700) {
    cloud(x + 387, 140 - extra + 0.02 * f, 0.79);
    cloud(x + 757, 222 - extra, 0.64);
    cloud(x + 118, 310, 0.55);
    at(x + 555, 205 - extra);
    stroke("M-18 -7 Q-4 -9 0 2 Q7 -13 20 -12 M15 11 Q23 9 26 15 Q31 6 38 6", "#758fce", 3);
    end();
  }
  for (let x = -790 - (scroll * 0.29 % 635); x < left + width; x += 635) {
    at(x, 444);
    shape("M-1 3 L-1 -43 Q78 -143 183 -74 Q287 -115 430 -62 Q566 -117 638 -43 L640 4Z", "#c3edf3", null);
    shape("M0 13 Q31 -63 92 -42 C84 -104 134 -104 150 -70 Q175 -93 192 -37 Q240 -83 286 -22 Q319 -64 368 -42 Q424 -117 466 -39 Q486 -68 522 -49 C570 -127 635 -83 650 -16 L650 12Z", "#92d9db", null);
    stroke("M69 -24 L87 -27 M73 -17 L117 -20 M385 -38 L391 -48 M398 -44 L406 -55 M412 -42 L417 -48 M568 -23 L597 -28", teal, 3);
    end();
  }
  box(left, 431, width, height + top - 430, mint);
  slash(left, 432, width + left, 432, ink, 4);
  for (let x = -800 - (scroll % 577); x < left + width; x += 577) {
    at(x, 431);
    shape("M-1 26 Q142 12 293 32 Q501 41 583 22 L583 112 Q320 141 -1 105Z", "#b9f2cf", null);
    stroke("M23 34 L80 33 M26 39 L55 40 M281 83 L311 81 M389 52 L473 48 M477 49 L496 49 M362 144 L410 141 M253 119 L261 110 M262 119 L273 114", teal, 3);
    stroke("M94 1 L84 -13 M102 1 L106 -20 M111 1 L122 -9 M501 6 L493 -6 M509 3 L516 -6", ink, 3.7);
    end();
  }
  for (let x = -820 - (scroll * 1.4 % 654); x < width + left + 160; x += 654) {
    const y = 655 + extra;
    flower(x + 214, y, 1.12, -0.24 + 0.04 * sin(two(f) / 7));
    flower(x + 745, y + 6, 1.42, 0.23 + 0.04 * cos(two(f) / 7), pink);
    at(x + 244, y);
    stroke("M0 0 Q-6 -30 -14 -41 M4 0 L17 -35 M13 3 L42 -17", ink, 5);
    end();
    if (extra > 0) {
      flower(x + 285, y + 90, 0.84, -0.23, gold);
      flower(x + 651, y + 79, 1.06, 0.23);
    }
  }
}

function shadow(x, y, w, h = 14) {
  oval(x, y, w, h, teal, null, 0, -0.018);
  slash(x - 0.83 * w, y + h, x - 0.54 * w, y + h + 1, teal, 3);
}

function dust(x, y, size, a = 0) {
  at(x, y, a, size);
  shape("M-16 7 C-38 9 -40 -11 -23 -15 C-18 -40 14 -34 13 -18 Q36 -28 33 -3 Q45 7 32 12 Q21 17 -16 7Z", milk, ink, 3.5);
  stroke("M-21 -6 Q-16 -18 -7 -14", "#a5bddf", 3.5);
  end();
}

function trail(f, x, y, sign = 1) {
  for (let i = 0; i < 4; i++) {
    const q = ((f + 3 * i) % 12) / 12;
    dust(x - sign * (q * 108 + 15), y - 45 * q - i % 2 * 10, 0.97 - 0.86 * q, -q * sign);
  }
}

function burst(x, y, color, flash, spin = 0) {
  box(left, top, width, height, color);
  at(x, y, spin);
  const n = 19, reach = width + height;
  g.beginPath();
  for (let i = 0; i < n * 2; i++) {
    const r = i % 2 ? 82 + sin(i * 13) * 64 : reach;
    const a = i * PI / n;
    g.lineTo(r * cos(a), r * sin(a));
  }
  g.closePath();
  finish(flash, null);
  end();
}

// Hand-lettered like a title painted straight on the cel.
const title = [
  "M0 0 L79 -3 L77 29 L36 30 L35 48 L68 47 L67 73 L34 74 L31 116 L1 116Z",
  "M0 0 L75 0 L74 28 L32 27 L32 43 L65 42 L66 68 L32 68 L33 88 L77 86 L76 114 L1 115Z",
  "M0 0 L92 1 L91 32 L62 32 L64 115 L28 115 L29 31 L1 31Z",
  "M85 19 L65 40 C41 12 28 43 34 72 Q40 99 67 74 L87 96 C59 133 0 121 0 58 C0 -4 52 -18 85 19Z",
  "M0 0 L32 -2 L34 38 L55 40 L56 0 L90 -2 L88 114 L56 115 L55 72 L33 73 L33 115 L1 115Z",
  "M0 0 L42 -1 L36 75 L8 75Z M5 88 Q24 81 37 87 L38 115 Q19 121 6 115Z",
];
function letters(f, read) {
  const initials = [
    "M0 23 L8 0 L17 23 M4 15 L13 15",
    "M15 3 C-2 -10 -6 33 16 21",
    "M0 0 L17 0 M8 0 L8 23",
    "M8 0 C20 -1 20 24 8 23 C-4 23 -3 -1 8 0Z",
    "M8 0 C19 -2 21 22 9 23 C-3 24 -5 2 8 0Z",
    "M0 23 L0 0 L15 22 L15 0",
    "M14 2 C1 -7 -6 10 7 11 C24 13 12 29 0 21",
  ];
  at(319, 66, -0.06, 1.26);
  for (let i = 0; i < initials.length; i++) {
    at(-95 + i * 25 + (i >= 2 ? 15 : 0), -11 + i % 2 * 1.5);
    stroke(initials[i], milk, 4.6);
    end();
  }
  rays(112, 2, 0.12, 0.6, pink);
  rays(-108, 4, PI, 0.6, pink);
  end();
  for (let layer = 0; layer <= 2; layer++) {
    for (let i = 0; i < title.length; i++) {
      const t = unit(f, i, 8 + i), scale = read ? 1 : 0.8 + 0.2 * t + 0.22 * arc(t);
      const a = (i - 2.5) / 2.5;
      at([91, 182, 277, 375, 479, 566][i], 172 + 24 * a * a, a * 0.16 - 0.038 + 0.018 * sin(two(f) * 0.36 + i), scale * 1.08);
      at(i === 5 ? -21 : -42, [-46, -46, -58][layer]);
      if (layer === 0) shape(title[i], ink, milk, 16);
      if (layer === 1) shape(title[i], ink, ink, 9);
      if (layer === 2) shape(title[i], i === 5 ? red : gold, ink, 8);
      end();
      end();
    }
  }
}

function cover(f, read) {
  burst(320, 390, "#223cb6", blue, -0.09);
  const tall = min(84, -top * 0.42);
  at(0, -tall);
  letters(f, read);
  end();
  const t = read ? 1 : unit(f, 4, 17);
  const k = 1.45 * (0.82 + 0.18 * t + 0.23 * arc(t));
  at(320, 468 + 62 * (1 - t) + 4 * sin(two(f) * 0.37), -0.045 + 0.052 * sin(two(f) * 0.32), k);
  at(0, 76, 0, 1.55);
  scarf(f, 0.5);
  end();
  portrait(f, { wink: f >= 24 && f <= 28, k: 0.28 * arc(t) });
  end();
  spark(87, 342, 23, gold, 0.15);
  spark(52, 373, 11, milk);
  spark(552, 299, 14, milk, 0.06);
  spark(573, 499, 24, pink, 0.17);
  spark(138, 546, 17, gold);
  if (read) playButton(577 + tall * 0.86);
}

function playButton(y) {
  at(320, y, -0.06, 1.12);
  oval(0, 5, 45, 45, ink, milk, 5);
  oval(0, -2, 45, 45, red, ink, 5);
  shape("M-11 -25 L24 -3 L-12 19Z", milk, ink, 4);
  stroke("M-34 -13 Q-29 -28 -19 -29", pink, 5);
  end();
}

// The stick is two strokes. Move the tip along those same two lines.
function drawStick(f, { clock = f, speech, hover = 0, lean = 0 } = {}) {
  field(clock);
  const along = unit(f, 52, 66), fork = unit(f, 71, 78);
  const wind = ease(f, 85, 99), toss = unit(f, 99, 114);
  const after = ease(f, 99, 107), exit = ease(f, 104, 118);
  const sx = 439 - 62 * wind + 426 * toss;
  const sy = 346 + 50 * wind - 150 * toss - 135 * arc(toss);
  const angle = -0.18 - 0.36 * wind + 3.9 * toss;
  const size = 1.25;
  const point = mix(-63 + 126 * along, 12, ease(f, 66, 71)) + 26 * fork;
  const lift = -35 * fork - 34 * arc(unit(f, 66, 71));
  const tx = sx + size * (point * cos(angle) - lift * sin(angle));
  const ty = sy + size * (point * sin(angle) + lift * cos(angle));
  const swing = ease(f, 79, 89);
  const px = mix(tx, 423 - 126 * wind + 186 * after + 470 * exit, swing);
  const py = mix(ty, 382 + 60 * wind - 191 * after - 150 * exit, swing);
  const drop = ease(f, 36, 51);
  const crouch = ease(f, 86, 101) - ease(f, 102, 108);
  const boing = arc(unit(f, 44, 50));
  const jump = unit(f, 105, 125);
  const dogX = 175 - 34 * crouch + 695 * jump ** 1.65;
  const dogY = 501 - 70 * arc(jump);

  shadow(dogX, 504, 122 - 39 * arc(jump));
  if (f < 109) {
    at(dogX, dogY, 0, 1.13 - 0.04 * boing, 1.13 + 0.073 * boing);
    sit(clock, {
      crouch, bob: 3 * sin(two(clock) * 0.42), tilt: -0.18 + 0.35 * drop - 0.19 * along - 0.1 * after,
      up: mix(-0.94, 0.84, drop) - 0.44 * along - 1.3 * after,
      blink: f === 80 || f === 81, mouth: f < 44 ? "pant" : f < 50 ? "bark" : f < 85 ? "oh" : "smile",
    });
    end();
    if (boing > 0) rays(345, 239, -0.38, boing, red);
    if (f >= 78 && f < 87) spark(539, 352, 19 * arc(unit(f, 77, 87)));
  } else {
    trail(f, dogX - 101, 509);
    at(dogX, dogY, -0.07, 1.28, 1.04);
    run(f - 109);
    end();
  }
  twig(sx, sy, angle, size, along, fork);
  if (f >= 100 && f < 109) {
    at(361, 392, -0.48);
    stroke("M-79 21 Q-20 43 109 -21 M-29 46 Q42 46 126 -7", milk, 8);
    end();
  }
  pencil(px + 75 * (1 - drop), py - 398 * (1 - drop) + hover, -1.11 + 0.23 * along + 0.31 * swing - 0.58 * after + 0.72 * exit + lean, 1.16,
    f >= 88 && f < 95 ? "blink" : f > 106 ? "look" : "happy", speech);
}

function chase(f) {
  const t = f - 124, brake = ease(t, 40, 57);
  const travel = t < 40 ? t : 40 + 16 * (1 - (1 - unit(t, 40, 63)) ** 2);
  field(f, 25 * travel);
  const dogX = 146 + 79 * ease(t, 0, 30) + 69 * brake;
  const y = 495, first = unit(t, 0, 23), bounce = unit(t, 23, 40), roll = unit(t, 40, 48);
  const height = (1 - first) * 221 + 143 * arc(first) + 143 * arc(bounce) + 32 * arc(roll);
  const x = 473 + 60 * first - 27 * bounce - 47 * brake;
  const a = -2 * PI * (1 - first) - 2 * PI * (1 - bounce) - 0.06 - 0.44 * arc(roll);
  shadow(x, 501, 69 - height / 7, 8);
  twig(x, 491 - height, a, 1.06);
  if (t === 23 || t === 24 || t === 40 || t === 41) rays(x + 68, 476, -0.74, 0.74);
  if (t < 38) {
    at(dogX - 55, 311);
    stroke("M-142 -28 L-73 -28 M-169 -7 L-43 -8 M-131 2 L-61 2 M-192 43 L-127 43", ink, 4);
    end();
  }
  shadow(dogX, y + 4, 122);
  if (t < 55) trail(f, dogX - 85, y + 4);
  if (t < 43) {
    at(dogX, y, 0, 1.07);
    run(t);
  } else {
    at(dogX - 36 * brake, y, -0.21 * (1 - brake), 1.09, 1 + 0.14 * sin(PI * brake));
    sit(f, { tilt: 0.23 * brake, crouch: 0.56 * brake, up: 1, mouth: "oh", blink: t < 49 });
  }
  end();
}

function sniff(f, { pip, pen, hover = 0 } = {}) {
  field(f, 1399);
  const t = two(f), dip = Math.max(arc(unit(t, 188, 196)), arc(unit(t, 198, 206)));
  const glance = ease(t, 212, 216), perk = ease(f, 217, 224), ready = ease(f, 228, 236);
  const leap = unit(f, 235, 239);
  const look = 0.58 + 0.11 * dip - 0.84 * perk + 0.16 * ready;
  const x = 148 + 5 * dip - 49 * ready + 170 * leap;
  const y = 300 + 21 * dip - 23 * perk + 51 * ready - 105 * leap;
  shadow(404, 529, 153, 18);
  twig(406, 517, -0.09, 2.02);
  at(x - 99, y + 154, 0.45 - 0.51 * perk, 2.32);
  shape("M-110 460 Q-106 137 -37 -20 L32 -30 Q58 14 46 32 Q62 44 47 67 Q43 186 100 460Z", milk);
  scarf(f);
  end();
  at(x, y, look, 1.93 + leap * 0.37, 1.93 - ready * 0.23);
  head(f, { up: 0.98 - 1.68 * glance, blink: t === 208 || t === 232, mouth: perk > 0.5 ? "smile" : "oh", alert: perk - ready * 0.59, speech: pip });
  end();
  if (dip > 0) {
    at(350, 453, 0.67, dip);
    stroke("M3 0 Q17 -11 32 -9 M0 -13 Q17 -27 23 -24", ink, 5);
    end();
  }
  const enter = ease(f, 202, 214), recoil = ease(f, 225, 237);
  pencil(433 + 41 * recoil, -97 + 484 * enter - 126 * recoil + hover, -1.09 + 0.17 * recoil, 1.48, f < 225 ? "happy" : "eek", pen);
  if (f > 217 && f < 228) rays(342, 144, -0.64, 1.3 * arc(unit(f, 217, 228)), red);
}

// One cut to the pencil's size. Hold on the eyes, then close both jaws on ones.
function gulp(f, speech) {
  burst(360, 300, red, "#ff7374", 0.15);
  const q = unit(f, 239, 247), bite = ease(f, 249, 254);
  const y = 319 + 5 * sin(two(f) * 2);
  at(366, y, -0.18 + q * 0.17);
  pencil(-433, 0, 0, 2.89, f < 252 ? "eek" : "squeeze", speech);
  if (f < 251) {
    at(97, -62 - 43 * q, -0.76 * q, 0.98 + q * 0.6);
    shape("M0 0 C0 -25 13 -33 21 -35 Q30 0 0 0Z", sky);
    end();
    rays(-94, -111, -2.34, 1.48, milk);
  }
  end();
  if (f >= 245) {
    const rush = ease(f, 245, 250);
    at(-438 + 678 * rush, 300 + 12 * bite, 0.04);
    for (const side of [-1, 1]) {
      at(0, side * (267 - 203 * bite), 0, 1, -side);
      shape("M-1220 -650 L-1200 -9 Q-215 10 -159 8 L-124 50 L-109 7 L-32 9 L-3 39 L11 6 Q86 7 101 -63 Q109 -234 -82 -254 L-402 -650Z", milk, ink, 10);
      if (side < 0) {
        nose(79, -97, 0.05, 3.3);
        oval(-50, -60, 7, 7, ink);
        oval(-15, -94, 7, 7, ink);
        oval(-4, -51, 7, 7, ink);
      } else {
        at(-142, -30, PI - 1, 3.1);
        tongue(0, 0, -0.12);
        end();
      }
      end();
    }
    end();
  }
}

function tussle(f) {
  const t = f - 254;
  if (t < 3) {
    burst(326, 309, ink, gold, 0);
    spark(326, 309, 195, red, 0.21);
    return;
  }
  field(f, 1400);
  shadow(424, 503, 168);
  twig(443, 489, -0.14, 1.13);
  const q = unit(t, 3, 26);
  at(362 + 278 * q, 331 - 76 * arc(q), 0, 0.98 + arc(q) * 0.19);
  at(0, 0, two(t) * 0.39);
  pencil(20, -22, 0.08, 1.08, "eek");
  ear(-89, -45, 1.1, 1.21);
  tail(-34, 100, -1.24, 1.23);
  paw(0, -173, PI);
  end();
  for (let i = 0; i < 10; i++) {
    const a = i * PI / 5 + two(t) * 0.15;
    const r = 56 + 15 * sin(4 * i + two(t));
    oval(99 * cos(a), 86 * sin(a), r, r, milk, ink, 6);
  }
  oval(0, 0, 125, 111, milk);
  at(0, 0, two(t) * -0.43);
  stroke("M-79 6 C-76 -55 -9 -69 57 -43 M-19 -63 Q9 -72 45 -60 M-47 42 Q19 74 76 3 M51 54 L67 44", ink, 6);
  end();
  end();
  spark(193 - 53 * q, 211 - 72 * q, 32 - 18 * q, t * 0.15);
  spark(143 - 71 * q, 353 - 84 * q, 19, red, 0.68);
  dust(255 - q * 101, 439 + q * 30, 1.38 - q, 0.3);
}

function home(f) {
  const t = f - 280, q = ease(t, 0, 43);
  field(f, 1400 - 451 * q);
  const x = 862 - 551 * q, y = 490;
  const stickX = 438 + 451 * q;
  shadow(stickX, 502, 89, 9);
  twig(stickX, 491, -0.14, 1.13);
  if (t < 13) {
    for (let i = 0; i < 4; i++) dust(568 + (i % 2) * 66, 320 + 69 * floor(i / 2) - t * 5, 1.4 - t * 0.1);
  }
  if (t < 36) trail(f, x + 116, y, -1);
  shadow(x, y + 5, 155);
  at(x + 40, y, 0, -1.33, 1.33);
  run(t < 40 ? t : 40, true);
  end();
  if (t > 35) rays(123, 329, PI + 0.14, 1.08 * arc(unit(t, 35, 45)), red);
}

function iris(x, y, radius) {
  g.beginPath();
  g.rect(left - 1, top - 1, width + 2, height + 2);
  g.arc(x, y, radius, 0, PI * 2, true);
  g.fillStyle = ink;
  g.fill("evenodd");
}

function prize(f, guests, speech) {
  const t = two(f), q = unit(f, 324, 336), h = min(-top * 0.42, 89);
  burst(320, 353, gold, "#ffb52d", 0.2);
  const y = 274 + 2.4 * sin(t / 4) + 413 * (1 - q) - 50 * arc(q);
  const a = 0.07 * sin(t * 0.21) - 0.025 + 0.085 * ease(t, 362, 370);
  at(320, y, a, 1.61);
  shape("M-75 240 Q-74 100 -41 62 L38 65 Q80 108 72 240Z", milk, ink, 6);
  at(0, 85, 0, 1.38);
  scarf(t);
  end();
  portrait(f, { bite: true, wink: f >= 351 && f < 356, k: 0.36 * arc(q), speech });
  end();
  const ledge = 474 + 0.55 * h;
  box(left, ledge, width, height + top - ledge, paper);
  slash(left, ledge, width + left, ledge, ink, 7);
  for (let i = 1; i < 11; i++) slash(left, ledge + i * 47, left + width, ledge + 47 * i, "#cbdde8", 2.4);
  for (const side of [-1, 1]) {
    const up = ease(f, 324 + (side + 1) * 2, 331 + (side + 1) * 2);
    if (!up) continue; // A zero scale invalidates the rest of a Cairo tape.
    at(320 + side * 117, ledge + 23 * up, -side * 0.07, -side * 2.26 * up, 2.26 * up);
    paw(0, 0);
    end();
  }
  if (f > 336) {
    const pop = unit(f, 336, 345);
    heart(133, 121 - h * 0.7 + 5 * sin(t * 0.25), 38 * (pop + 0.64 * arc(pop)), -0.26);
    spark(525, 153 - h, 28 * pop, milk, 0.12);
    spark(551, 110 - h, 12 * pop, red, 0.22);
    rays(89, 371, 2.8, pop);
  }
  for (let i = 0; i < guests; i++) {
    const p = unit(f, 342 + 7 * i, 352 + 7 * i);
    const x = [121, 517, 320][i], y = 751 - 161 * p - 53 * arc(p) + 0.79 * h + 5 * sin(t / 4 + i);
    if (!p) continue;
    at(x, y + (1 - p) * -top, [0.064, -0.091, 0][i], 0.68);
    at(0, 238, 0, 1.32);
    tail(-58, -39, 0.36 * sin(t * 0.38), 0.86);
    shape("M-42 -134 Q-59 -104 -57 -59 Q-99 -42 -76 -6 L73 -6 Q98 -42 57 -58 Q60 -106 41 -134Z", milk, ink, 6);
    stroke("M-68 -62 Q-49 -68 -46 -32 M65 -62 Q48 -73 43 -34 M-13 -77 L-16 -12 M12 -78 L15 -12", ink, 5);
    for (const s of [-1, 1]) {
      at(s * 32, 0, 0, s, 1);
      paw(24, -2, 0, sky);
      paw(-6, 6);
      end();
    }
    end();
    at(0, 79, 0, 1.32);
    scarf(f);
    end();
    portrait(f - 6 * i, { bite: i === 0, stick: true, coat: [orange, pink, teal][i], k: 0.46 * arc(p) });
    end();
  }
  if (f >= 375) {
    const r = mix(Math.hypot(width, height), 57, ease(f, 375, 388)) * (1 - ease(f, 396, 406));
    iris(320 + 1.61 * (67 * cos(a) - 46 * sin(a)), y + 1.61 * (67 * sin(a) + 46 * cos(a)), r);
  }
}

// Width and height are in paper units. Open the page around a square safe
// area so a vertical tape gets more sky and foreground without letterboxing.
function onPaper(context, paintCel) {
  g = context;
  g.save();
  g.resetTransform();
  const w = g.canvas.width, h = g.canvas.height, scale = min(w, h) / 640;
  width = w / scale;
  height = h / scale;
  left = (640 - width) / 2;
  top = (640 - height) / 2;
  at(-left * scale, -top * scale, 0, scale);
  g.lineJoin = g.lineCap = "round";
  paintCel();
  end();
  g.restore();
  g = null;
}

function picture(frame, guests, poster, tap) {
  const f = floor(frame);
  if (poster || f < 36) cover(f, poster);
  else if (f < 124) drawStick(f);
  else if (f < 186) chase(f);
  else if (f < 238) sniff(f);
  else if (f < 254) gulp(f);
  else if (f < 280) tussle(f);
  else if (f < 324) home(f);
  else prize(f, guests);
  if (tap && f > tap.frame && f < tap.frame + 16) {
    const u = unit(f, tap.frame, tap.frame + 16);
    heart(left + tap.x * width, top + tap.y * height - 83 * u, 34 * arc(u), u * 0.68 - 0.4);
  }
}

export function draw(context, frame, guests = 0, poster = false, tap = null) {
  onPaper(context, () => picture(frame, guests, poster, tap));
}

// The talking cut and the original share the same ink and pivots.
export const cels = {
  onPaper, at, end, head, sit, paw, scarf, portrait, tail, pencil, twig, field, shadow, cover,
  drawStick, chase, sniff, gulp, tussle, home, prize, iris, heart, spark, rays, page, burst, box,
  slash, oval, shape, finish, run, trail, letters, playButton,
  get bounds() { return { left, top, width, height }; },
};

// Pose the three players together without giving away the last shot.
export function still(context) {
  onPaper(context, () => {
    field(52);
    shadow(165, 501, 132);
    at(172, 497, 0, 1.17);
    sit(52, { tilt: -0.11, up: -0.64 });
    end();
    pencil(358, 330, -0.9, 1.24);
    twig(453, 355, -0.27, 1.18);
  });
}

export function card(context, avatar = false) {
  onPaper(context, () => {
    if (!avatar && width < 1198) return cover(18, false);
    burst(320, 317, "#223cb6", blue, 0.18);
    if (!avatar) {
      at(-304, 171, -0.085, 1.065);
      letters(18, true);
      end();
      spark(-127, 113, 25, pink);
      spark(286, 479, 31, gold);
      spark(716, 127, 25, milk);
    }
    at(avatar ? 320 : 645, 352, 0.085, avatar ? 1.82 : 1.61);
    at(0, 76, 0, 1.5);
    scarf(18);
    end();
    portrait(18);
    end();
  });
}

// Two strides per turn of the stick for the looping cover.
export function chaseLoop(context, frame) {
  const t = frame % 24, f = t % 12;
  onPaper(context, () => {
    burst(320, 390, "#223cb6", blue, -0.09);
    at(0, -11);
    letters(18, true);
    end();
    box(left, 510, width, height, mint);
    slash(left, 510, left + width, 510, ink, 5);
    for (let x = -f * 24; x < left + width; x += 288) {
      slash(x, 591, x + 103, 591, teal, 4);
      slash(x + 116, 591, x + 135, 591, teal, 4);
      slash(x + 192, 617, x + 237, 617, teal, 4);
      slash(x + 112, 531, x + 187, 531, teal, 3);
    }
    shadow(232, 572, 137);
    shadow(536, 569, 72, 9);
    twig(534, 410 + 25 * cos(PI * f / 6), PI * t / 12 - 0.13, 1.16);
    trail(f, 100, 564);
    stroke("M6 346 L102 346 M-15 390 L71 390 M8 451 L113 451", milk, 6);
    at(214, 570, 0, 1.06);
    run(f);
    end();
  });
}

// All cues have a frame address, including paw contacts. The tape renderer
// runs AC's speaker voices at those same addresses without recording a tab.
export const cues = [];
function cue(f, kind, params) { cues.push({ f, kind, params }); }
function slide(f, tone, end, seconds, volume, pan = 0, type = "sine") {
  cue(f, "synth", { type, tone, slide: end, duration: seconds, attack: 0.035, decay: 0.73, volume, pan });
}
function air(f, duration, volume, pan, cutoff, direction = "out") {
  cue(f, "breath", { duration, pressure: 0.91, cutoff, direction, volume, pan });
}
function bubble(f, radius, pan = 0) {
  cue(f, "bubble", { radius, rise: 0.37, volume: 0.21 / (17.2133 * 1000 * (radius / 1000) ** 1.5), pan });
}
function knock(f, pitch, gain, pan) {
  slide(f, pitch, pitch * 0.42, 0.084, 0.24 * gain, pan);
  slide(f, pitch * 2.68, pitch * 2.14, 0.037, 0.14 * gain, pan, "triangle");
  air(f, 0.061, 0.31 * gain, pan, 2470);
}
function yap(f, pitch, pan) {
  cue(f, "howl", { pitch, slide: pitch * 0.49, vowel: "a", rasp: 0.39, scale: 1.48,
    vibrato: 0.1, attack: 0.014, release: 0.07, duration: 0.178, volume: 0.68, pan });
  air(f + 2, 0.13, 0.35, pan, 1500);
}

bubble(0, 8, -0.5);
bubble(5, 5, 0.38);
slide(8, 154, 739, 0.31, 0.15);
yap(18, 510, 0);
cue(26, "chirp", { pitch: 1450, slide: 2890, count: 1, volume: 0.25 });
air(36, 0.62, 0.48, 0.52, 1050, "in");
slide(36, 1370, 311, 0.62, 0.1, 0.4);
yap(44, 447, -0.36);
for (const [start, count] of [[52, 7], [71, 4]]) {
  knock(start, 760, 0.65, 0.38);
  for (let i = 0; i < count; i++) {
    air(start + 2 * i, 0.103, 0.55 - 0.1 * (i % 3), 0.2 + 0.05 * i, 3100 + 715 * (i % 4));
    slide(start + 2 * i, 995 + 80 * (i % 3), 762, 0.082, 0.038, 0.26, "triangle");
  }
}
bubble(80, 3, 0.43);
slide(87, 466, 113, 0.56, 0.11, -0.12, "triangle");
air(94, 0.29, 0.42, -0.16, 1490, "in");
knock(99, 315, 1.36, 0.18);
slide(99, 422, 2443, 0.54, 0.13, 0.57);
air(100, 0.53, 0.64, 0.54, 2200);
yap(105, 612, -0.32);
air(109, 0.66, 0.66, 0.12, 1610);
for (const start of [124, 136, 148, 160, 292, 304, 316]) {
  const pan = start < 180 ? -0.32 : (316 - start) / 39;
  knock(start + 2, 302, 0.56, pan);
  knock(start + 4, 259, 0.78, pan - 0.1);
  knock(start + 8, 213, 0.73, pan);
  air(start + 5, 0.18, 0.51, pan, 1215);
}
air(124, 1.58, 0.28, -0.09, 540);
for (const [f, p] of [[147, 370], [164, 416], [172, 532]]) {
  knock(f, p, 0.94, 0.53);
  bubble(f, 3.7, 0.46);
}
slide(165, 1153, 282, 0.46, 0.14, -0.24, "triangle");
air(166, 0.58, 0.57, -0.43, 2940);
for (const f of [189, 199]) {
  air(f, 0.168, 0.99, -0.07, 1840, "in");
  air(f + 2, 0.11, 0.38, -0.08, 4850, "in");
}
slide(205, 729, 385, 0.33, 0.068, 0.59);
bubble(215, 6, -0.19);
slide(218, 210, 948, 0.32, 0.15, -0.32);
cue(226, "growl", { pitch: 149, size: 0.69, rasp: 0.37, duration: 0.43, volume: 0.72, pan: -0.26 });
cue(238, "howl", { pitch: 665, slide: 1110, vowel: "i", scale: 1.74,
  duration: 0.32, attack: 0.03, release: 0.07, rasp: 0.025, vibrato: 1.7, volume: 0.69 });
bubble(243, 2.9, 0.37);
air(247, 0.28, 0.63, -0.27, 2210, "in");
knock(254, 194, 1.43, 0.08);
slide(254, 132, 53, 0.35, 0.32, 0);
for (const f of [257, 260, 264, 269, 273, 276]) {
  const pan = 0.08 + (f - 257) / 35;
  air(f, 0.21, 0.59, pan, 925 + (f % 5) * 476);
  knock(f, 196 + (f % 3) * 147, 0.9, pan);
}
yap(263, 525, 0.23);
slide(270, 779, 194, 0.42, 0.12, 0.53);
cue(283, "chirp", { pitch: 2110, slide: 1470, count: 2, rate: 7, volume: 0.21, pan: -0.3 });
air(295, 0.84, 0.23, 0.28, 830);
slide(324, 99, 525, 0.4, 0.19);
knock(328, 277, 0.81, -0.27);
knock(332, 264, 0.72, 0.26);
bubble(338, 4.1, -0.25);
cue(351, "chirp", { pitch: 1230, slide: 2230, count: 2, rate: 14, volume: 0.22 });
cue(364, "howl", { pitch: 332, slide: 507, vowel: "u", scale: 1.23, duration: 0.35,
  attack: 0.03, release: 0.14, rasp: 0.1, volume: 0.46, pan: 0.2 });
slide(378, 421, 153, 0.42, 0.084, 0.11);
bubble(390, 5.3, 0.23);
slide(398, 838, 167, 0.33, 0.13);
cues.sort((a, b) => a.f - b.f);

export function meta() {
  return {
    title: "AC Toons · Fetch!",
    desc: "Pip chases a drawing. Tap to play, then tap up to three times to call the other pups.",
  };
}

// The audience can call the only dog who knows how to play fetch.
export function callPup(show, x, y) {
  if (show.frame >= 375) return;
  show.guests = min(3, show.guests + 1);
  show.tap = { x, y, frame: show.frame };
}

export function newShow() {
  return { frame: 0, guests: 0, tap: null };
}

let show, start, nextCue, fallback;
const voices = new Map();

export function boot({ cursor }) {
  cursor("native");
  show = null;
  fallback = null;
}

export function act({ event: e, screen, sound, needsPaint }) {
  if (e.is("reframed")) return needsPaint();
  if (!e.is("touch") && !e.is("keyboard:down:space") && !e.is("keyboard:down:enter")) return;
  needsPaint();
  if (show && show.frame < 375) {
    callPup(show, e.is("touch") ? e.x / screen.width : 0.5, e.is("touch") ? e.y / screen.height : 0.5);
    const voice = sound?.chirp?.({ pitch: 830, slide: 1730, count: 1, volume: 0.19 });
    if (voice) voices.set(voice, performance.now() + 170);
    return;
  }
  stopVoices();
  show = newShow();
  start = performance.now();
  nextCue = 0;
}

export function sim({ sound, needsPaint }) {
  if (!show) return;
  const now = performance.now();
  const frame = floor((now - start) * fps / 1000);
  if (show.frame !== frame) needsPaint();
  show.frame = frame;
  for (const [voice, until] of voices) if (until < now) voices.delete(voice);
  if (show.frame >= frames) {
    show = null;
    stopVoices();
    return;
  }
  while (nextCue < cues.length && cues[nextCue].f <= show.frame) {
    const { f, kind, params } = cues[nextCue++];
    if (show.frame - f > 2) continue; // Skip old sounds after a background tab wakes.
    const voice = sound?.[kind]?.(params);
    if (voice) voices.set(voice, now + 1000 * (params.duration || 1));
  }
}

function pixels({ width: w, height: h, pixels }, paintCel) {
  if (!fallback || fallback.canvas.width !== w || fallback.canvas.height !== h) {
    fallback = new OffscreenCanvas(w, h).getContext("2d", { willReadFrequently: true });
  }
  paintCel(fallback);
  pixels.set(fallback.getImageData(0, 0, w, h).data);
}

export function preview({ screen }) { pixels(screen, ctx => card(ctx)); }
export function icon({ screen }) { pixels(screen, ctx => card(ctx, true)); }

function paintFrame(ctx) {
  if (show) draw(ctx, show.frame, show.guests, false, show.tap);
  else draw(ctx, 18, 0, true);
}

export function paint({ hd, screen, wipe }) {
  const layer = hd?.();
  if (layer) {
    wipe(25, 24, 53);
    paintFrame(layer.ctx);
  } else pixels(screen, paintFrame);
  return false; // Keep the HD bitmap in place until sim requests the next cel.
}

function stopVoices() {
  for (const voice of voices.keys()) voice.kill(0.02);
  voices.clear();
}

export function leave() {
  stopVoices();
  fallback = show = null;
}
