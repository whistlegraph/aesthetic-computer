// 🎆 Fireworks: a few shells rising and bursting behind a page, for the
// prompt at the turn of the year. Like lib/snowflakes.mjs they keep no
// state: a shell's place is a function of its number and the time.

const hash = (i, s) => { const v = Math.sin(i * 12.9898 + s * 78.233) * 43758.5453; return v - Math.floor(v); };

const RISE = 0.25, DONE = 0.85; // Of a shell's lap: the climb, then the burst, then a dark sky.

export const FIREWORKS_FRAME_MS = 40; // Quick enough for sparks, well short of 60 a second.

function rgb(hue, light) {
  const f = (n) => { const k = (n + hue / 30) % 12; return Math.round(255 * (light - Math.min(light, 1 - light) * Math.max(-1, Math.min(k - 3, 9 - k, 1)))); };
  return [f(0), f(8), f(4)];
}

// `dark` is the paper: bright sparks on a dark page, deep ones on a light page.
export function paintFireworks({ ink, screen: { width: w, height: h } }, dark, { top = 0, alpha = 235 } = {}, t = performance.now() / 1000) {
  const count = Math.max(3, Math.min(7, Math.round((w * h) / 14000)));
  const light = dark ? 0.7 : 0.42;
  const dot = (x, y, c, a) => { if (y >= top && a > 4) ink(c[0], c[1], c[2], Math.round(a)).box(Math.round(x), Math.round(y), 1, 1); };
  for (let i = 0; i < count; i++) {
    const period = 4 + hash(i, 1) * 3.5;
    const tt = t + hash(i, 2) * period;
    const lap = Math.floor(tt / period), u = tt / period - lap;
    if (u > DONE) continue;
    const seed = i * 7.13 + lap * 17.31; // A new shell on every lap.
    const x = (0.1 + 0.8 * hash(seed, 3)) * w;
    const peak = top + (0.12 + 0.38 * hash(seed, 4)) * (h - top);
    const hue = hash(seed, 5) * 360;
    const color = rgb(hue, light);
    if (u < RISE) {
      const v = u / RISE, y = h + (peak - h) * (1 - (1 - v) * (1 - v));
      const pale = dark ? [255, 240, 200] : [120, 95, 40];
      for (let k = 0; k < 4; k++) dot(x + Math.sin(v * 9 + i) * 1.5, y + k * 2, pale, alpha * (1 - v * 0.4) * (1 - k / 4));
      continue;
    }
    const v = (u - RISE) / (DONE - RISE);
    const R = Math.min(w, h - top) * (0.14 + 0.16 * hash(seed, 7));
    const n = 20 + Math.floor(hash(seed, 6) * 16);
    const second = hash(seed, 10) > 0.5 ? rgb(hue + 50, light) : color; // Some shells are two colours.
    const turn = hash(seed, 8) * 6.283;
    if (v < 0.1) for (const [dx, dy] of [[0, 0], [-1, 0], [1, 0], [0, -1], [0, 1]]) dot(x + dx, peak + dy, dark ? [255, 255, 255] : color, alpha * (1 - v * 10));
    for (let k = 0; k < n; k++) {
      if (v > 0.6 && hash(k + seed, Math.floor(t * 12)) < 0.35) continue; // They twinkle as they die.
      const ang = (k / n) * 6.283 + turn, speed = 0.55 + 0.45 * hash(seed * 7 + k, 9);
      const c = k % 2 ? second : color;
      for (let tail = 0; tail < 4; tail++) {
        const vv = v - tail * 0.035;
        if (vv <= 0) continue;
        const r = R * speed * (k % 3 ? 1 : 0.55) * (1 - (1 - vv) ** 3); // Every third spark keeps to an inner ring.
        dot(x + Math.cos(ang) * r, peak + Math.sin(ang) * r + vv * vv * R * 0.45, c, alpha * (1 - v * v) * (1 - tail / 4));
      }
    }
  }
}
