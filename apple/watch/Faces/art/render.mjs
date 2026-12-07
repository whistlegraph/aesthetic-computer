// 🖼️ Render Wrist Prompt (face.mjs) to PNGs for a watchOS Photos face.
//
//   Run from an output directory: node /path/to/render.mjs writes portrait.png, album/ and sheet.png.
//   node render.mjs --now      also now.png: this minute's sky over 90026,
//                              with the weather the prompt reads (/rax/weather)
//
// The AC-pixel layer is painted at 160 × 196 by a small stand-in for AC's
// graph ($.ink/box/plot/line/circle/painting/paste/wipe) and scaled ×5 with
// no smoothing to 800 × 980. The letters are YWFT Processing, drawn as
// vectors at that size, and the glaze glow is lib/glazes/prompt/prompt.wgsl's
// `glowAt`, screen-blended per pixel. Native drawing only: no browser.

import { readFileSync, writeFileSync, mkdirSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { createCanvas, registerFont, ImageData } from "canvas";
import { paint } from "./face.mjs";
import { songs } from "../../../../system/public/aesthetic.computer/disks/song.mjs";

const HERE = process.cwd() + "/";
const AC = fileURLToPath(new URL("../../../../system/public/aesthetic.computer/", import.meta.url));
const TYPE = fileURLToPath(new URL("../../../../system/public/type/webfonts/", import.meta.url));
registerFont(TYPE + "ywft-processing-bold.ttf", { family: "YWFT Processing", weight: "bold" });

const SCALE = 5, W = 160, H = 196; // 800 × 980 on the wrist

// 🎨 A stand-in for AC's graph over an RGBA buffer, alpha-blended like `ink`.
function surface(width, height) {
  const pixels = new Uint8ClampedArray(width * height * 4);
  let c = [255, 255, 255, 255];
  const $ = { screen: { width, height, pixels } };
  const put = (x, y, r = c[0], g = c[1], b = c[2], a = c[3]) => {
    x = Math.floor(x); y = Math.floor(y);
    if (x < 0 || y < 0 || x >= width || y >= height || a <= 0) return;
    const i = (y * width + x) * 4, k = a / 255, da = pixels[i + 3] / 255;
    const oa = k + da * (1 - k);
    for (let j = 0; j < 3; j++) {
      const s = [r, g, b][j];
      pixels[i + j] = oa > 0 ? (s * k + pixels[i + j] * da * (1 - k)) / oa : 0;
    }
    pixels[i + 3] = oa * 255;
  };
  $.ink = (...v) => {
    if (v.length === 1) c = [v[0], v[0], v[0], 255];
    else if (v.length === 2) c = [v[0], v[0], v[0], v[1]];
    else c = [v[0], v[1], v[2], v[3] ?? 255];
    return $;
  };
  $.box = (x, y, w, h, mode) => {
    x = Math.round(x); y = Math.round(y); w = Math.round(w); h = Math.round(h);
    if (mode === "outline") {
      for (let i = 0; i < w; i++) put(x + i, y), put(x + i, y + h - 1);
      for (let j = 1; j < h - 1; j++) put(x, y + j), put(x + w - 1, y + j);
    } else for (let j = 0; j < h; j++) for (let i = 0; i < w; i++) put(x + i, y + j);
    return $;
  };
  $.plot = (x, y) => (put(x, y), $);
  $.line = (x0, y0, x1, y1) => {
    x0 = Math.round(x0); y0 = Math.round(y0); x1 = Math.round(x1); y1 = Math.round(y1);
    const dx = Math.abs(x1 - x0), dy = -Math.abs(y1 - y0), sx = x0 < x1 ? 1 : -1, sy = y0 < y1 ? 1 : -1;
    let e = dx + dy;
    for (;;) {
      put(x0, y0);
      if (x0 === x1 && y0 === y1) break;
      const e2 = 2 * e;
      if (e2 >= dy) { e += dy; x0 += sx; }
      if (e2 <= dx) { e += dx; y0 += sy; }
    }
    return $;
  };
  $.circle = (cx, cy, r, filled) => {
    for (let y = -r; y <= r; y++) for (let x = -r; x <= r; x++) {
      const d = x * x + y * y;
      if (filled ? d <= r * r : Math.abs(Math.sqrt(d) - r) < 0.5) put(cx + x, cy + y);
    }
    return $;
  };
  $.wipe = (...v) => { $.ink(...v); for (let y = 0; y < height; y++) for (let x = 0; x < width; x++) put(x, y, c[0], c[1], c[2], 255); return $; };
  $.painting = (w, h, fn) => { const p = surface(w, h); fn(p); return { width: w, height: h, pixels: p.screen.pixels }; };
  $.paste = (bitmap, x, y, scale = 1) => {
    const { width: bw, height: bh, pixels: src } = bitmap;
    for (let j = 0; j < bh; j++) for (let i = 0; i < bw; i++) {
      const s = (j * bw + i) * 4;
      if (!src[s + 3]) continue;
      for (let v = 0; v < scale; v++) for (let u = 0; u < scale; u++)
        put(x + i * scale + u, y + j * scale + v, src[s], src[s + 1], src[s + 2], src[s + 3]);
    }
    return $;
  };
  return $;
}

// 🙂 December Baby's moods, read from its own source so the faces follow it.
// Each face is KidLisp (`ink` and `box`), baked once at 8 × 6.
function moodsFromSource() {
  const src = readFileSync(AC + "lib/december-baby.mjs", "utf8");
  const moods = {}, faces = {};
  for (const m of src.matchAll(/(\w+): \{ hue: ([\d.]+)(, angel: true)?, face: `([^`]*)`/g)) {
    const [, name, hue, angel, lisp] = m;
    moods[name] = { hue: +hue, angel: !!angel };
    faces[name] = surface(8, 6).painting(8, 6, (p) => {
      for (const [, verb, args] of lisp.matchAll(/\((ink|box) ([^)]*)\)/g)) p[verb](...args.trim().split(/\s+/).map(Number));
    });
  }
  const order = /const ORDER = \[([^\]]*)\]/.exec(src)[1].match(/\w+/g);
  return { moods, faces, order, keys: notepatKeys() };
}

// 🎹 notepat's own map from note to the key that plays it.
function notepatKeys() {
  const src = readFileSync(AC + "disks/notepat.mjs", "utf8");
  const body = /const NOTE_TO_KEYBOARD_KEY = \{([^}]*)\}/.exec(src)[1];
  return Object.fromEntries([...body.matchAll(/"?([+\-]*[a-g]#?)"?:\s*"([^"]+)"/g)].map((m) => [m[1], m[2]]));
}

// 💡 prompt.wgsl `glowAt`, per pixel: a soft glow of the mood's hue where the
// guide stands, a slow pulse, and for an angel a ring. Screen-blended.
function glowAt(img, w, h, glow, seconds) {
  const [gx, gy, r, hw] = glow;
  if (r <= 0) return;
  const angel = hw >= 1 ? 1 : 0, hue = hw % 1;
  const tint = [0, 2 / 3, 1 / 3].map((o) => {
    const v = Math.min(1, Math.max(0, Math.abs(((hue + o) % 1) * 6 - 3) - 1));
    return v + (1 - v) * 0.35;
  });
  const pulse = 0.85 + 0.15 * Math.sin(seconds * 5);
  const aspect = w / h;
  for (let y = 0; y < h; y++) for (let x = 0; x < w; x++) {
    const dx = ((x + 0.5) / w - gx) * aspect, dy = (y + 0.5) / h - gy;
    const dd = dx * dx + dy * dy, g = Math.exp(-dd / (r * r));
    const band = (Math.sqrt(dd) - r * 0.9) / (r * 0.12);
    const ring = angel * Math.exp(-band * band);
    const k = g * 0.22 * pulse + ring * 0.3;
    if (k < 0.002) continue;
    const i = (y * w + x) * 4;
    for (let j = 0; j < 3; j++) {
      const c = img[i + j] / 255;
      img[i + j] = 255 * (1 - (1 - c) * (1 - tint[j] * k));
    }
  }
}

// 🖼️ One frame.
function render(scene, res) {
  const $ = surface(W, H);
  const out = paint($, scene, res);
  const canvas = createCanvas(W * SCALE, H * SCALE);
  const ctx = canvas.getContext("2d");
  const small = createCanvas(W, H);
  small.getContext("2d").putImageData(new ImageData($.screen.pixels, W, H), 0, 0);
  ctx.imageSmoothingEnabled = false;
  ctx.patternQuality = "nearest";
  ctx.drawImage(small, 0, 0, W * SCALE, H * SCALE);

  // 🎶 The sung letters: YWFT Processing, with December Baby's caption
  // shadow (9, 13, 23) one AC pixel down and right. The stem is about one
  // AC pixel wide at this size, so the type sits on the same grid.
  const size = scene.type ?? 76;
  ctx.font = `bold ${size}px "YWFT Processing"`;
  ctx.textAlign = "center";
  ctx.textBaseline = "alphabetic";
  for (const l of out.letters) {
    const x = Math.round(l.x * SCALE), y = Math.round(l.y * SCALE + size * 0.27);
    ctx.fillStyle = "rgb(9, 13, 23)";
    ctx.fillText(l.text, x + SCALE, y + SCALE);
    ctx.fillStyle = `rgb(${l.color.join(",")})`;
    ctx.fillText(l.text, x, y);
  }

  const img = ctx.getImageData(0, 0, W * SCALE, H * SCALE);
  glowAt(img.data, W * SCALE, H * SCALE, out.glow, (scene.spin ?? 0) / 1000);
  ctx.putImageData(img, 0, 0);
  return { canvas, out };
}

// 🗓️ Scenes. A clock hour over 90026 (Los Angeles) on a given day.
const LA = (y, mo, d, h, mi = 0) => Date.UTC(y, mo - 1, d, h + 8, mi); // PST, December
const hash = (i, s) => { const v = Math.sin(i * 12.9898 + s * 78.233) * 43758.5453; return v - Math.floor(v); };

const res = moodsFromSource();
const lines = Object.entries(songs).flatMap(([key, song]) => {
  const all = [];
  let at = 0, line = [];
  const beats = song.beats || song.notes.map(() => 1);
  for (const n of song.notes) {
    line.push({ name: n, beat: beats[at] ?? 1, syllable: song.lyrics?.[at] });
    const b = beats[at] ?? 1;
    if ((b >= 1.5 && line.length >= 4) || line.length >= 9) { all.push(line); line = []; }
    at++;
  }
  if (line.length >= 4) all.push(line);
  return all.map((l, i) => ({ song: key, index: i, line: l }));
});
const lineOf = (song, i) => lines.filter((l) => l.song === song)[i]?.line;

function scene(i, over = {}) {
  return {
    time: LA(2026, 12, 7, 0), moods: res.moods, mood: res.order[i % res.order.length],
    side: i % 2 ? -1 : 1, offset: 0.12 + hash(i, 1) * 0.1, height: 0.7 + hash(i, 2) * 0.05,
    spin: 1000 + hash(i, 3) * 9000, drift: hash(i, 4) * 600, dark: true, u: 3,
    line: lines[(i * 5) % lines.length].line, ...over,
  };
}

mkdirSync(HERE + "album", { recursive: true });

// The portrait: a clear December night, December Baby happy, singing
// the first line of "Twinkle Twinkle Little Star" under the prompt's stars.
const portrait = scene(0, { time: LA(2026, 12, 7, 21), mood: "happy", side: 1, offset: 0.07, height: 0.72,
  spin: 3300, line: lineOf("twinkle", 0) });
writeFileSync(HERE + "portrait.png", render(portrait, res).canvas.toBuffer("image/png"));

// The album: every two hours of a December day, each with its own mood,
// song line and weather, so the Photos face changes on every raise.
const songsByFrame = ["twinkle", "row", "weasel", "kid", "mmm"];
const frames = [];
for (let k = 0; k < 12; k++) {
  const hour = (k * 2 + 1) % 24;
  const song = songsByFrame[k % songsByFrame.length];
  const count = lines.filter((l) => l.song === song).length;
  const weather = k === 3 ? { at: LA(2026, 12, 7, hour), cloud: 0.7, rain: 0, snow: 0.5, wind: 3, from: 270 }
    : k === 8 ? { at: LA(2026, 12, 7, hour), cloud: 0.5, rain: 0, snow: 0, wind: 4, from: 250 } : null;
  const s = scene(k + 1, { time: LA(2026, 12, 7, hour, 20), weather, line: lineOf(song, Math.floor(k / 5) % count) });
  const { canvas } = render(s, res);
  const name = `album/${String(k + 1).padStart(2, "0")}.png`;
  writeFileSync(HERE + name, canvas.toBuffer("image/png"));
  frames.push({ name, canvas, hour, mood: s.mood, song });
}

// A contact sheet for looking at the set.
const cols = 4, tw = 200, th = 245, sheet = createCanvas(cols * tw, Math.ceil(frames.length / cols) * th);
const sc = sheet.getContext("2d");
frames.forEach((f, i) => sc.drawImage(f.canvas, (i % cols) * tw, Math.floor(i / cols) * th, tw, th));
writeFileSync(HERE + "sheet.png", sheet.toBuffer("image/png"));
writeFileSync(HERE + "album/album.json", JSON.stringify(frames.map(({ name, hour, mood, song }) => ({ name, hour, mood, song })), null, 2));

if (process.argv.includes("--now")) {
  let weather = null;
  try {
    const r = await fetch("https://aesthetic.computer/rax/weather", { signal: AbortSignal.timeout(5000) });
    if (r.ok) weather = await r.json();
  } catch {}
  const t = Date.now();
  const s = scene(Math.floor(t / 60000), { time: t, weather, spin: t % 100000 });
  writeFileSync(HERE + "now.png", render(s, res).canvas.toBuffer("image/png"));
  console.log("now.png", weather ? "with weather" : "clear sky");
}
console.log("portrait.png, album/01–12.png, sheet.png");
