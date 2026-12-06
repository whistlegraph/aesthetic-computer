// gpuchat, 2026.12.06
// A benchmark: a screen of chat drawn through the GPU display list
// (lib/gpu-frame.mjs) with atlas text (lib/gpu-text.mjs), no pixel buffer.
// It answers one question before laklok is converted: does a full screen of
// scrolling chat reach the display's rate at 2560×1440?
//
//   gpuchat        the GPU path (the pixel path until the renderer answers)
//   gpuchat cpu    the same picture on the pixel buffer, to compare
//
// The room is invented: fixed handles, pseudo-random words, always scrolling,
// so every frame is a whole new picture. The readout bottom left is the
// paints a second this piece counts itself; `window.gpuchat` on the page
// side is not set — read the readout, or count frames from outside.

import { GpuFrame } from "../lib/gpu-frame.mjs";
import { GlyphAtlas } from "../lib/gpu-text.mjs";

const { floor, max } = Math;
const CELL_W = 6, CELL_H = 12, ROW = 12, HEADER = 34;
const BG = [180, 100, 60], STRIPE_A = [122, 60, 26], STRIPE_B = [150, 78, 34], TEXT = [255, 255, 240];
const STAMP = [225, 175, 141], HANDLES = [[217, 204, 255], [143, 227, 255], [102, 255, 127], [229, 255, 102], [255, 204, 234]];
const NAMES = ["@ler", "@klokke", "@himmel", "@sten", "@fyr", "@regn"];
const WORDS = "hej med jer det er en god dag i dag og vi ses snart ved havnen klokken slår tolv nu kommer solen frem over taget kaffe på vej".split(" ");

let frame, atlas, forceCpu = false, rows = [], scroll = 0;
let count = 0, since = 0, rate = 0, path = "cpu";

// One invented message per row, the same every run.
function makeRows(n) {
  let seed = 7;
  const next = () => (seed = (seed * 1103515245 + 12345) & 0x7fffffff) / 0x7fffffff;
  rows = [];
  for (let i = 0; i < n; i++) {
    const who = floor(next() * NAMES.length), words = 3 + floor(next() * 22);
    let text = "";
    for (let w = 0; w < words; w++) text += (w ? " " : "") + WORDS[floor(next() * WORDS.length)];
    rows.push({ who, text, stamp: `${10 + (i % 13)}:${String((i * 7) % 60).padStart(2, "0")}` });
  }
}

function boot({ params, gpuFrame, hud }) {
  forceCpu = params[0] === "cpu";
  frame = new GpuFrame(1 << 20);
  atlas = new GlyphAtlas(CELL_W, CELL_H);
  makeRows(400);
  scroll = count = rate = 0; since = performance.now();
  hud.labelBack();
  if (!forceCpu) gpuFrame?.probe?.();
}

// The picture, drawn once through either pen: `box(x, y, w, h, color)` and
// `write(str, x, y, color)`.
function picture(screen, box, write) {
  const w = screen.width, h = screen.height;
  for (let x = -14; x < w; x += 14) { // header stripes, sliding
    const sx = x + (floor(scroll / 2) % 28);
    box(sx, 0, 14, HEADER, floor(x / 14) % 2 ? STRIPE_A : STRIPE_B);
  }
  box(0, HEADER, w, 1, STAMP);
  const first = floor(scroll / ROW), offset = scroll % ROW;
  const chars = floor((w - 12) / CELL_W);
  for (let i = 0, y = HEADER + 4 - offset; y < h - 18; i++, y += ROW) {
    if (y < HEADER + 2) continue;
    const row = rows[(first + i) % rows.length], name = NAMES[row.who];
    write(name, 6, y, HANDLES[row.who % HANDLES.length]);
    const room = chars - name.length - 1 - row.stamp.length - 1;
    const said = row.text.length > room ? row.text.slice(0, max(0, room)) : row.text;
    write(said, 6 + (name.length + 1) * CELL_W, y, TEXT);
    write(row.stamp, w - 6 - row.stamp.length * CELL_W, y, STAMP);
  }
  box(0, h - 16, w, 16, STRIPE_A);
  write(`${path} ${rate} paints/s  ${w}x${h}`, 6, h - 14, TEXT);
}

function paint($) {
  const { screen, gpuFrame, painting, ink, wipe } = $;
  count++;
  const now = performance.now();
  if (now - since >= 1000) { rate = Math.round((count * 1000) / (now - since)); count = 0; since = now; }
  scroll++;

  if (!forceCpu && gpuFrame?.available) {
    path = "gpu";
    const glyph = (ch) => painting(CELL_W, CELL_H, (p) => p.ink(255, 255, 255).write(ch, { x: 0, y: 0 }));
    frame.reset();
    frame.clear(...BG);
    picture(screen,
      (x, y, w, h, c) => { frame.ink(c[0], c[1], c[2]); frame.box(x, y, w, h); },
      (str, x, y, c) => { frame.ink(c[0], c[1], c[2]); atlas.text(frame, str, x, y, glyph); });
    gpuFrame.send(frame.take(), false, null, atlas.take());
    return false; // no pixels changed; sim asks for the next frame
  }

  path = "cpu";
  wipe(...BG);
  picture(screen,
    (x, y, w, h, c) => ink(...c).box(x, y, w, h),
    (str, x, y, c) => ink(...c).write(str, { x, y }));
}

// Returning false from paint rests the piece, and a needsPaint called inside
// paint is overridden by that return: the next frame is asked for here.
function sim({ needsPaint }) {
  if (path === "gpu") needsPaint();
}

function meta() {
  return { title: "gpuchat", desc: "A screen of chat on the GPU display list: a benchmark." };
}

export { boot, paint, sim, meta };
