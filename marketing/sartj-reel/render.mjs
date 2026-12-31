#!/usr/bin/env node
// render.mjs — Self-Actualization Replaces the Journey, vertical reel / story.
//
// One pass: each scene's source is shown whole — the widescreen recording at full
// width, never cropped, over a blurred enlargement of itself, because the four superimposed games
// put their subjects anywhere in the frame. The word-timed caption sits
// beneath it, and the frame goes to the encoder with the narration over an ambient stretch of the game's radio.
// No side stamps, no progress bar: the host app supplies its own furniture.
//
//   node marketing/sartj-reel/tts.mjs && node marketing/sartj-reel/render.mjs [--open]

import { spawn, spawnSync } from "node:child_process";
import { once } from "node:events";
import { readFileSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { createCanvas, loadImage, registerFont } from "canvas";
import { spawnFFmpegEncode } from "../../pop/lib/preview-shared.mjs";

const ROOT = dirname(fileURLToPath(import.meta.url));
const OUT = resolve(ROOT, "out");
const SRC = resolve(OUT, "src");
const W = 1080, H = 1920, FPS = 30;
const LEAD = 0.4; // picture and street sound before the first word
const TAIL = 1.6; // hold after the last word

registerFont("/System/Library/Fonts/Supplemental/Arial Bold.ttf", { family: "Cap", weight: "bold" });
registerFont("/System/Library/Fonts/Supplemental/Courier New Bold.ttf", { family: "Code", weight: "bold" });

const narration = readFileSync(resolve(ROOT, "narration.txt"), "utf8").trim();
const words = JSON.parse(readFileSync(resolve(OUT, "words.json"), "utf8"));
const speechEnd = words.at(-1).toMs / 1000;
const TOTAL = LEAD + speechEnd + TAIL;

// A scene starts when its phrase is spoken and runs until the next one.
// video: [file, in-point seconds]
// still: [file, zoom-from, zoom-to] (fitted to the picture box, then eased in)
// code:  [file, first line, last line] (the real file from the ThinkPad, scrolled)
const SCENES = [
  ["In 2012,", "video", "01.island.m4v", 2],
  ["Four PlayStation", "still", "07.png", 1.0, 1.06],
  ["and a video mixer", "still", "06.png", 1.0, 1.08],
  ["I bought my", "code", "software/emuclient(.)/config/PS3_LINUX_sixaxis_usb_x4.xml", 1, 14],
  ["because I needed", "still", "manual-front-controls.png", 1.0, 1.05],
  ["A script starts", "code", "software/emuclient(.)/macros/macro.txt", 34, 104],
  ["Then you steer", "video", "04.etc.m4v", 108.5],
  ["while the screen", "video", "03.sunset.m4v", 2],
  ["The ones you", "video", "04.etc.m4v", 130.2],
  ["or swimming", "video", "01.island.m4v", 98],
  ["The title comes", "still", "manual-back-journey.png", 1.0, 1.06],
  ["In an expansion", "video", "02.drive.m4v", 322],
  ["Self-Actualization Replaces", "video", "03.sunset.m4v", 138],
];

const charTime = (phrase) => {
  const at = narration.indexOf(phrase);
  if (at < 0) throw new Error(`scene phrase not in narration: ${phrase}`);
  let seen = 0;
  for (const m of narration.matchAll(/\S+/g)) {
    if (m.index >= at) return words[seen].fromMs / 1000;
    seen++;
  }
};
const starts = SCENES.map(([phrase], i) => (i === 0 ? 0 : LEAD + charTime(phrase)));
const scenes = SCENES.map(([, kind, file, a, b], i) => ({
  kind, file, a, b, start: starts[i], end: starts[i + 1] ?? TOTAL,
}));

// ── captions: short phrases, broken at punctuation, each word lighting as spoken ──
const phrases = [];
let cur = [];
for (const w of words) {
  cur.push(w);
  if (/[.,:;]$/.test(w.text) || cur.length >= 4) { phrases.push(cur); cur = []; }
}
if (cur.length) phrases.push(cur);

const canvas = createCanvas(W, H);
const ctx = canvas.getContext("2d");
const FONT_PX = 78, LINE_H = 94, CAP_Y = 1300, CAP_MAX_W = W - 180;
// The picture box: full width, 16:9, sitting above centre.
const PW = W, PH = 608, PY = 520;

function drawCaption(t) {
  const ms = (t - LEAD) * 1000;
  const i = phrases.findIndex((p, k) => ms >= p[0].fromMs - 120 && ms < (phrases[k + 1]?.[0].fromMs ?? p.at(-1).toMs + 900) - 120);
  if (i < 0) return;
  ctx.font = `bold ${FONT_PX}px Cap`;
  ctx.textBaseline = "alphabetic";
  ctx.textAlign = "left";
  ctx.lineJoin = "round";
  const space = ctx.measureText(" ").width;
  // One line when it fits; otherwise the two-line split with the nearest widths.
  const items = phrases[i].map((w) => ({ w, ww: ctx.measureText(w.text).width }));
  const width = (line) => line.reduce((s, x) => s + x.ww, 0) + space * (line.length - 1);
  let lines = [items];
  if (width(items) > CAP_MAX_W) {
    let best = 1;
    for (let k = 1; k < items.length; k++) {
      const d = (j) => Math.abs(width(items.slice(0, j)) - width(items.slice(j)));
      if (d(k) < d(best)) best = k;
    }
    lines = [items.slice(0, best), items.slice(best)];
  }
  lines.forEach((line, li) => {
    let x = (W - width(line)) / 2;
    const y = CAP_Y + li * LINE_H;
    for (const { w, ww } of line) {
      ctx.strokeStyle = "rgba(0,0,0,0.9)";
      ctx.lineWidth = 14;
      ctx.strokeText(w.text, x, y);
      ctx.fillStyle = ms >= w.fromMs ? "#ffffff" : "rgba(255,255,255,0.45)";
      ctx.fillText(w.text, x, y);
      x += ww + space;
    }
  });
}

// ── audio: narration over an ambient stretch of The Journey, the radio station
// the title names. No game sound. Mastered toward −14 LUFS. ──
const mix = resolve(OUT, "mix.wav");
const audio = spawnSync("ffmpeg", [
  "-hide_banner", "-loglevel", "error", "-y",
  "-i", resolve(OUT, "narration.mp3"),
  "-ss", "3", "-t", String(TOTAL), "-i", resolve(SRC, "journey-bed.mp3"),
  "-filter_complex",
  `[0:a]adelay=${LEAD * 1000}:all=1,apad[v];` +
  `[1:a]volume=4dB,afade=t=in:d=0.4,afade=t=out:st=${TOTAL - 1.5}:d=1.5[b];` +
  `[v][b]amix=inputs=2:duration=shortest:normalize=0,loudnorm=I=-12:TP=-1.5:LRA=11[m]`,
  "-map", "[m]", "-t", String(TOTAL), "-ar", "48000", mix,
], { stdio: "inherit" });
if (audio.status !== 0) throw new Error("audio mix failed");

// ── picture ──
const outPath = resolve(OUT, "self-actualization-replaces-the-journey-reel.mp4");
const enc = spawnFFmpegEncode({ audioPath: mix, w: W, h: H, fps: FPS, outPath, crf: 20 });
const write = async () => { if (!enc.stdin.write(canvas.toBuffer("raw"))) await once(enc.stdin, "drain"); };
const ease = (x) => x * x * (3 - 2 * x);
let frame = 0;

// Every scene draws into `pic`, the 16:9 picture box. compose() then fills the
// rest of the frame with that same picture, enlarged, blurred and dimmed, so
// nothing is letterboxed and nothing outside the box is invented.
const pic = createCanvas(PW, PH), pctx = pic.getContext("2d");
const half = createCanvas(72, 128), hctx = half.getContext("2d"); // stepped down so text averages out instead of striping
const tiny = createCanvas(18, 32), tctx = tiny.getContext("2d");
const mid = createCanvas(144, 256), mctx = mid.getContext("2d");
async function compose(dim = 0.5) {
  const sw = (PH * 9) / 16; // the 9:16 column of the picture that covers the frame
  tctx.imageSmoothingQuality = "high";
  hctx.imageSmoothingQuality = "high";
  hctx.drawImage(pic, (PW - sw) / 2, 0, sw, PH, 0, 0, 72, 128);
  tctx.drawImage(half, 0, 0, 18, 32);
  mctx.imageSmoothingQuality = "high";
  mctx.drawImage(tiny, 0, 0, 144, 256);
  ctx.imageSmoothingQuality = "high";
  ctx.drawImage(mid, -60, -107, W + 120, H + 214);
  ctx.fillStyle = `rgba(0,0,0,${dim})`; ctx.fillRect(0, 0, W, H);
  ctx.drawImage(pic, 0, PY);
  drawCaption(frame / FPS);
  await write();
  frame++;
}

for (const sc of scenes) {
  const n = Math.round(sc.end * FPS) - Math.round(sc.start * FPS);
  if (sc.kind === "still") {
    const img = await loadImage(resolve(SRC, sc.file));
    const fit = Math.max(PW / img.width, PH / img.height); // cover the box
    for (let k = 0; k < n; k++) {
      const z = fit * (sc.a + (sc.b - sc.a) * ease(k / Math.max(1, n - 1)));
      const dw = img.width * z, dh = img.height * z;
      pctx.imageSmoothingQuality = "high";
      pctx.drawImage(img, (PW - dw) / 2, (PH - dh) / 2, dw, dh);
      await compose();
    }
    continue;
  }
  if (sc.kind === "code") {
    // Lines of the file as written; comments bright, the rest dim. The file's
    // name stays pinned to the top of the box as the attribution.
    const lines = readFileSync(resolve(SRC, sc.file), "utf8").split(/\r?\n/).filter((l) => l.trim());
    const PX = 40, LH = 52, HEAD = 76, rows = (PH - HEAD) / LH;
    for (let k = 0; k < n; k++) {
      const top = sc.a - 1 + (Math.max(sc.a - 1, sc.b - rows) - (sc.a - 1)) * ease(k / Math.max(1, n - 1));
      pctx.fillStyle = "#12291d"; pctx.fillRect(0, 0, PW, PH);
      pctx.font = `bold ${PX}px Code`; pctx.textAlign = "left"; pctx.textBaseline = "alphabetic";
      for (let i = Math.floor(top); i < top + rows + 1 && i < lines.length; i++) {
        const text = lines[i].replace(/^( *)/, (m) => " ".repeat(m.length / 2));
        pctx.fillStyle = /^\s*(#|<controller|<device)/.test(lines[i]) ? "#7dffa8" : "rgba(210,235,220,0.5)";
        pctx.fillText(text, 36, HEAD + (i - top + 1) * LH - 12);
      }
      pctx.fillStyle = "#12291d"; pctx.fillRect(0, 0, PW, HEAD - 8);
      pctx.fillStyle = "#ffffff"; pctx.font = `bold 34px Code`;
      pctx.fillText(sc.file.split("/").pop(), 36, 46);
      await compose(0.12); // already dark: dimming it further reads as black bars
    }
    continue;
  }
  const dec = spawn("ffmpeg", [
    "-loglevel", "error", "-ss", String(sc.a), "-i", resolve(SRC, sc.file),
    "-vf", `fps=${FPS},scale=${PW}:${PH}:flags=lanczos`,
    "-frames:v", String(n), "-f", "rawvideo", "-pix_fmt", "rgba", "-",
  ], { stdio: ["ignore", "pipe", "inherit"] });
  const bytes = PW * PH * 4, buf = Buffer.alloc(bytes), img = pctx.createImageData(PW, PH);
  let off = 0, got = 0;
  for await (const chunk of dec.stdout) {
    let c = 0;
    while (c < chunk.length) {
      const take = Math.min(bytes - off, chunk.length - c);
      chunk.copy(buf, off, c, c + take); off += take; c += take;
      if (off === bytes) {
        off = 0; got++;
        img.data.set(buf); pctx.putImageData(img, 0, 0);
        await compose();
      }
    }
  }
  if (got !== n) throw new Error(`${sc.file} @${sc.a}s gave ${got} of ${n} frames`);
}
enc.stdin.end();
await once(enc, "close");
console.log(`✓ ${outPath} · ${(frame / FPS).toFixed(1)} s · ${scenes.length} scenes`);
if (process.argv.includes("--open")) spawn("open", [outPath], { detached: true, stdio: "ignore" }).unref();
