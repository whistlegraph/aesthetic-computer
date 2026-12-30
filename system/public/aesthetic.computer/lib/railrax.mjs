// Railrax, 26.12.30
// What the railrax games share. Each is a room of a fairground ride: a cart
// on a rail carries the camera through it (the world is taprax's, rax's
// renderer behind a film camera: lib/taprax.mjs), and the gun in the bun's
// paws is drawn along the bottom of the screen in the fat pixels of the
// one-button games. The rail does the aiming. The button fires.

import { amber, bark, cream, frame, glass, glint, gold, ice, leaf, moss, oval, pink, plum, rose, white } from "./onebut-art.mjs?v=16c7405c05a4";
import { set, type } from "./onebut-type.mjs?v=27888a5863ed";

const { abs, ceil, cos, floor, max, min, round, sin, PI } = Math;

// 🛤️ The cart rocks as it rolls: a bump over a joint on each beat, and a slow lean.
export const rock = (b) => ({ y: 0.03 * max(0, cos(b * 2 * PI)) ** 6, roll: 0.012 * sin((b * PI) / 2) });

// A share of the way from 0 to 1, with no corner at either end.
export const ease = (t) => (t <= 0 ? 0 : t >= 1 ? 1 : 0.5 - 0.5 * cos(PI * t));

// 🎯 Where a place in the world lands on the screen, in its pixels. `p` is
// the projector a `shot` hands to its `draw`. Null behind the eye.
export function sight(p, [x, y, z], { width, height }) {
  const { eye, right, up, forward } = p, v = [x - eye.x, y - eye.y, z - eye.z];
  const along = (axis) => axis[0] * v[0] + axis[1] * v[1] + axis[2] * v[2], deep = along(forward);
  if (deep < 0.05) return null;
  return [width * (0.5 + (along(right) * p.sx) / deep / 2), height * (0.5 - (along(up) * p.sy) / deep / 2)];
}
export const middle = ({ width, height }) => [width / 2, height / 2];

// The sights: four ticks round a point of the screen.
export function sights({ r, s }, [x, y], color = white) {
  const u = round(x / s - 0.5), v = round(y / s - 0.5);
  for (const [c, rim] of [[plum, 1], [color, 0]]) {
    for (const d of [-5, 3]) {
      r(c, u + d - rim, v - rim, 3 + 2 * rim, 1 + 2 * rim);
      r(c, u - rim, v + d - rim, 1 + 2 * rim, 3 + 2 * rim);
    }
  }
}

// A straight line of fat pixels from one point of the screen to another: a ray.
export function beam({ r, s }, [x0, y0], [x1, y1], color, thick = 1) {
  const n = max(1, ceil(max(abs(x1 - x0), abs(y1 - y0)) / s));
  for (let i = 0; i <= n; i++) r(color, (x0 + ((x1 - x0) * i) / n) / s - thick / 2, (y0 + ((y1 - y0) * i) / n) / s - thick / 2, thick, thick);
}

// Water, from the gun to where it lands: it rises, falls and breaks up as it goes.
export function stream({ r, s }, [x0, y0], [x1, y1], beat) {
  const n = max(4, ceil(max(abs(x1 - x0), abs(y1 - y0)) / s)), rise = min(9, n / 3) * s;
  for (let i = 0; i <= n; i++) {
    const t = i / n, x = x0 + (x1 - x0) * t, y = y0 + (y1 - y0) * t - sin(t * PI) * rise;
    if ((i + round(beat * 24)) % 5 === 0) continue; // Drops, not a rod.
    r(plum, x / s - 1, y / s - 1, 3, 3);
    r(i % 3 ? ice : white, x / s, y / s);
  }
}

// 🔫 The guns. Each is seen from behind: narrow at its far end, wide at
// the near one, with a band or two across it and something of its own at
// the tip.
const looks = {
  cork: { body: bark, light: [208, 152, 134], dark: [116, 70, 68], band: [176, 184, 204] },
  ray: { body: [120, 110, 220], light: [178, 170, 250], dark: [78, 66, 160], band: gold },
  water: { body: [92, 190, 236], light: glass, dark: [52, 130, 190], band: amber },
  dart: { body: leaf, light: [196, 242, 196], dark: moss, band: amber },
  party: { body: pink, light: [255, 198, 216], dark: rose, band: gold },
};

// Draw the gun `kind` along the bottom of the screen, as large as the
// screen has room for. `aim` is the point of the screen it points at, and
// it leans that way. `kick` is 1 as it fires and falls back to 0. `loaded`
// is whether what it fires sits at its tip. `tank` is how full a water
// pistol is, 0 to 1. Returns its tip in screen pixels, for what comes out.
export function gun(st, kind, { aim, kick = 0, loaded = true, tank = 1 } = {}) {
  const { r, s, W, H, cx } = st, look = looks[kind];
  const tall = max(20, min(round(H * 0.29), round(W * 0.55))), k = tall / 25, q = (n) => round(n * k); // Its tip stays under the sights.
  const thin = q(3), wide = q(8); // Its half width at each end.
  const by = H + q(2) + round(kick * 3 * k), ty = by - tall;
  const tx = round(cx + max(-0.2 * W, min(0.2 * W, ((aim ? aim[0] / s : cx) - cx) * 0.4)));
  const row = (j) => ({ x: round(tx + ((cx - tx) * j) / tall), half: round(thin + ((wide - thin) * j) / tall) + (j > tall * 0.8 ? q(1.5) : 0), y: ty + j });
  r(plum, tx - thin - 1, ty - 1, 2 * thin + 2);
  for (let j = 0; j < tall; j++) {
    const { x, half, y } = row(j);
    r(plum, x - half - 1, y, 2 * half + 2);
    r(look.body, x - half, y, 2 * half);
    r(look.light, x - half + 1, y, max(1, round(half * 0.35)));
    r(look.dark, x + half - q(2), y, q(2));
    r(look.light, x - (k > 1.5 ? 1 : 0), y, k > 1.5 ? 2 : 1); // The rib down its back.
  }
  for (const share of [0.24, 0.56]) {
    const { x, half, y } = row(round(tall * share));
    r(plum, x - half - 2, y - 1, 2 * half + 4, q(2) + 2);
    r(look.band, x - half - 1, y, 2 * half + 2, q(2));
    r(white, x - half, y, max(1, q(1)), 1);
  }
  // Its rear sight: two posts the far end shows between.
  const notch = row(round(tall * 0.72));
  for (const d of [-1, 1]) {
    r(plum, notch.x + d * q(2.5) - q(1), notch.y - q(2) - 1, q(2) + 2, q(2) + 2);
    r(look.dark, notch.x + d * q(2.5) - q(1) + 1, notch.y - q(2), q(2), q(2));
  }
  if (kind === "water") { // Its tank is glass, and shows what is left.
    const from = round(tall * 0.62), to = round(tall * 0.94);
    for (let j = from; j < to; j++) {
      const { x, half, y } = row(j), inner = j > from && j < to - 1, wet = (to - 1 - j) / (to - 2 - from) <= tank && tank > 0;
      r(plum, x - half + q(2), y, 2 * half - 2 * q(2));
      if (inner) r(wet ? [40, 120, 226] : [222, 244, 250], x - half + q(2) + 1, y, 2 * half - 2 * q(2) - 2);
      if (inner && wet) r(ice, x - half + q(2) + 1, y, q(1.5));
    }
    r(plum, tx - q(2), ty - q(4), 2 * q(2), q(4));
    r(amber, tx - q(2) + 1, ty - q(4) + 1, 2 * q(2) - 2, q(4) - 1);
  } else if (kind === "cork") {
    r(plum, tx - thin, ty - q(5), 2 * thin, q(5));
    if (loaded) {
      r(amber, tx - thin + 1, ty - q(5) + 1, 2 * thin - 2, q(5) - 1);
      r([255, 214, 160], tx - thin + 1, ty - q(5) + 1, max(1, q(1)), q(5) - 1);
    }
  } else if (kind === "ray") { // A bulb that lights as it fires.
    oval(r, plum, tx, ty - q(4), q(4) + 1, q(4) + 1);
    oval(r, kick > 0.3 ? white : pink, tx, ty - q(4), q(4), q(4));
    r(white, tx - q(2), ty - q(6), max(1, q(1)), max(1, q(1)));
  } else if (kind === "dart") {
    if (loaded) {
      r(plum, tx - q(1) - 1, ty - q(6), 2 * q(1) + 2, q(6));
      r(rose, tx - q(1), ty - q(6), 2 * q(1), q(6));
      r(plum, tx - q(3) - 1, ty - q(9) - 1, 2 * q(3) + 2, q(3) + 2);
      r(pink, tx - q(3), ty - q(9), 2 * q(3), q(3));
    }
  } else { // A horn that opens out.
    for (let i = 0; i < q(6); i++) {
      r(plum, tx - thin - 2 - i, ty - 1 - i, 2 * (thin + i) + 4);
      r(i >= q(6) - max(1, q(1)) ? rose : gold, tx - thin - 1 - i, ty - 1 - i, 2 * (thin + i) + 2);
    }
    r(plum, tx - thin - 1 - q(6), ty - 1 - q(6), 2 * (thin + q(6)) + 2);
  }
  // The paws that hold it.
  const hold = row(tall - q(7));
  for (const d of [-1, 1]) {
    const px = hold.x + d * (hold.half + q(1));
    oval(r, plum, px, hold.y, q(3.5) + 1, q(3) + 1);
    oval(r, cream, px, hold.y, q(3.5), q(3));
    r(pink, px - q(1), hold.y, 2 * q(1), max(1, q(1)));
  }
  const tip = [(tx + 0.5) * s, (ty - q(kind === "party" ? 8 : 5)) * s];
  if (kick > 0.45 && kind !== "water" && kind !== "ray") {
    glint(r, tx, round(tip[1] / s) - 1, q(4), white);
    glint(r, tx, round(tip[1] / s) - 1, q(2), gold);
  }
  return tip;
}

// What is left to fire, stacked up the left edge from the bottom: a pip each.
export function ammo({ r, H }, left, color = amber) {
  for (let i = 0; i < left; i++) {
    r(plum, 2, H - 8 - i * 6, 10, 5);
    r(color, 3, H - 7 - i * 6, 8, 3);
    r(white, 3, H - 7 - i * 6, 2, 1);
  }
}

// 🗣️ Over the scene, as `frame` (onebut-art) lays it: the pips of the beats
// left, the flash of a result and what the announcer sings. But the bottom
// of this screen is the gun's, so what to do is written across the top,
// where the sung words go, whenever nothing is being sung. New words are
// called out by the ad-lib voice.
export function words(st, r, word) {
  frame(st, r, "");
  r.told ||= new Set(); // A phrase is called out once a round, however often it comes back.
  if (word && !r.result && !r.told.has(word) && r.adlib?.(String(word)) !== false) r.told.add(word);
  const { s, ink, screen } = st, now = r.clock.time().getTime();
  if (!word || r.result || (r.said?.sung && now < r.said.till + 250)) return;
  const fit = set(String(word), screen.width - 6 * s, max(10 * s, round(screen.height * 0.14)), 2 * s, s);
  const pop = r.beat - floor(r.beat) < 0.25;
  const lift = (w) => (pop && (r.beat < 0 || floor(r.beat) % fit.words === w) ? s : 0);
  type((c, x, y, w, h) => ink(c).box(x, y, w, h), fit, round(screen.width / 2), max(22, round(screen.height * 0.1)) + 2 * s, { edge: plum, plain: r.beat < 0 ? gold : white, rim: s, lift });
}

// 🧩 Shapes for a `build` (lib/taprax.mjs `shape`), colors as 0xRRGGBB.
// The rail the cart rides, running along z: two rails and a tie a metre.
export function rails({ box }, from, to, y = 0) {
  const mid = (from + to) / 2, long = to - from;
  for (const x of [-0.45, 0.45]) box(x, y + 0.08, mid, 0.08, 0.08, long, 0xb5b2bc, 0x8e8c99, 0xd9d9e0);
  for (let z = ceil(from); z <= to; z++) box(0, y + 0.02, z, 1.4, 0.05, 0.18, 0x6b4a3f, 0x53372f, 0x86614f);
}

// A flat round face, looking back along z at the camera that rides toward
// it. With `other` it is cut in eight wedges of two colors.
export function disc({ tri }, [x, y, z], r, color, sides = 16, other = color) {
  for (let i = 0; i < sides; i++) {
    const a = (i / sides) * 2 * PI, b = ((i + 1) / sides) * 2 * PI;
    tri([x, y, z], [x + cos(a) * r, y + sin(a) * r, z], [x + cos(b) * r, y + sin(b) * r, z], floor((i * 8) / sides) % 2 ? other : color);
  }
}

// A row of small lamps on a line: out of focus, each is a soft disc.
export function bulbs({ box }, count, place, size = 0.16) {
  for (let i = 0; i < count; i++) box(...place(i), size, size, size, [0xffd60a, 0xff8fa3, 0x7ce2fe, 0xfff7c2][i % 4]);
}

// 🎉 What flies off a thing that is hit: `bits` (shapes) thrown out from
// `spot`, `t` beats on, falling as they go.
export function burst(p, bits, [x, y, z], t, count = 14, far = 1.6) {
  if (t < 0 || t > 3) return;
  const fly = min(1.4, t) * far;
  for (let i = 0; i < count; i++)
    p.draw(bits[i % bits.length], x + sin(i * 2.4) * fly, y + cos(i * 1.7) * fly - t * t * 0.45, z + sin(i * 4.1) * fly * 0.5, t * 6 + i, i);
}
