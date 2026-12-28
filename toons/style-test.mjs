// node toons/style-test.mjs [folder]
// One shot of Fetch! redrawn in the hand from hand.mjs, as a still and a
// three-second loop, to judge the look before any episode is redrawn.
import { createCanvas } from "canvas";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { pipeline } from "node:stream/promises";
import {
  caption, curve, fat, graphite, green, letter, line, notebook, orange, outline, pencil, pink, place, red,
  scribble, turn, yellow, blue, PI,
} from "./hand.mjs";

const { sin, cos, min, max, floor } = Math;
const W = 1080, H = 1080, fps = 24, frames = 72;
const unit = (f, a, b) => min(1, max(0, (f - a) / (b - a)));
const ease = u => u * u * (3 - 2 * u);

// The twig is one gesture: out along the stick, back a little, up the fork.
const twig = [[588, 668], [700, 646], [846, 612], [760, 630], [742, 634], [790, 548]];

function sun(g, x, y, boil) {
  const ring = Array.from({ length: 9 }, (_, i) => [x + 58 * cos(i * 0.7), y + 56 * sin(i * 0.7)]);
  scribble(g, ring, { color: yellow, gap: 9, angle: 0.5, seed: 21, boil, alpha: 0.9 });
  outline(g, ring, { color: orange, width: 3.2, seed: 22, boil });
  for (let i = 0; i < 11; i++) {
    const a = i * PI * 2 / 11 + 0.2, near = 74 + (i % 2) * 6, far = 104 + (i % 3) * 12;
    pencil(g, line([[x + near * cos(a), y + near * sin(a)], [x + far * cos(a), y + far * sin(a)]]),
      { color: orange, width: 4.4, seed: 30 + i, boil });
  }
  for (const side of [-1, 1]) pencil(g, curve([[x + side * 20 - 7, y - 12], [x + side * 20, y - 19], [x + side * 20 + 7, y - 12]]),
    { width: 2.6, seed: 45 + side, boil });
  pencil(g, curve([[x - 24, y + 12], [x - 8, y + 28], [x + 12, y + 27], [x + 26, y + 10]]), { color: red, width: 3.4, seed: 47, boil });
}

function daisy(g, x, y, boil, seed, tint = pink) {
  pencil(g, curve([[x, y], [x - 8, y + 50], [x + 6, y + 104], [x - 2, y + 150]]), { color: green, width: 3.6, seed, boil });
  for (let i = 0; i < 7; i++) {
    const a = i * PI * 2 / 7 + seed, petal = [[0, 0], [16, -15], [42, -10], [48, 0], [40, 11], [15, 13]];
    const pts = petal.map(p => turn(p, a, [x + 14 * cos(a), y + 14 * sin(a)]));
    scribble(g, pts, { color: tint, gap: 6, angle: a + 1.2, seed: seed + i, boil, alpha: 0.75, cross: false });
    outline(g, pts, { width: 2.2, seed: seed + 20 + i, boil, amp: 1.2 });
  }
  const spiral = Array.from({ length: 22 }, (_, i) => [x + i * 0.7 * cos(i * 0.75), y + i * 0.7 * sin(i * 0.75)]);
  pencil(g, curve(spiral, false, 3), { color: orange, width: 2.6, seed: seed + 50, boil, amp: 0.6 });
}

function grass(g, x, y, wide, boil, seed) {
  const pts = [];
  for (let i = 0; i <= wide / 13; i++) pts.push([x + i * 13, y + (i % 2 ? -34 - (i * 7 % 19) : 8 + (i * 5 % 7))]);
  pencil(g, line(pts, 6), { color: green, width: 4, seed, boil, amp: 2.4, alpha: 0.8 });
  pencil(g, line(pts.map(([px, py], i) => [px + 6, py + (i % 2 ? 9 : 3)]), 6), { color: "#7ccf3c", width: 3, seed: seed + 1, boil, amp: 2.4, alpha: 0.55 });
}

// Pip after the dalmatian sheets: an upright potato of a body with a small
// head set on top, ears scribbled in black, a red slab of tongue, spots left
// as empty ovals and yellow rubbed onto the paws.
function pip(g, ox, oy, s, f, boil, look) {
  const pant = sin(f * 0.9), bob = 3 * sin(f * 0.45), wag = 0.5 * sin(f * 0.8);
  const P = pts => place(pts, [ox, oy], s);
  const Hd = pts => place(pts.map(([x, y]) => [x, y + bob]), [ox, oy], s);

  const tail = [[78, -70], [112, -96], [128, -140], [108, -168], [92, -150]].map(p => turn([p[0] - 78, p[1] + 70], wag * 0.5, [78, -70]));
  pencil(g, curve(P(tail)), { width: 3.2, seed: 60, boil });

  const body = [[-70, 0], [-84, -120], [-72, -232], [-40, -262], [40, -264], [74, -236], [88, -118], [74, 2], [22, 9], [-24, 7]];
  for (const side of [-1, 1]) {
    const foot = [[side * 52, -8], [side * 118, 4], [side * 150, 20], [side * 132, 34], [side * 58, 24]];
    outline(g, P(foot), { width: 3, seed: 70 + side, boil });
    for (let i = 0; i < 3; i++) pencil(g, line(P([[side * (120 + i * 9), 12 + i * 3], [side * (133 + i * 8), 22 + i * 3]])),
      { width: 2.2, seed: 74 + i + side, boil, amp: 0.6 });
  }
  g.save();
  g.fillStyle = "#fbfbf7";
  g.globalAlpha = 0.9;
  g.beginPath();
  curve(P(body), true).forEach(([x, y], i) => g[i ? "lineTo" : "moveTo"](x, y));
  g.fill();
  g.restore();
  outline(g, P(body), { width: 3.3, seed: 80, boil });

  const spots = [[-36, -200, 15, 20], [28, -176, 19, 15], [-46, -120, 12, 18], [40, -104, 15, 21], [2, -60, 13, 10], [-30, -36, 9, 13], [46, -36, 10, 9], [4, -140, 8, 11]];
  spots.forEach(([x, y, rx, ry], i) => {
    const ring = Array.from({ length: 7 }, (_, k) => [x + rx * cos(k * 0.9 + i), y + ry * sin(k * 0.9 + i)]);
    if (i % 3 === 0) scribble(g, P(ring), { color: graphite, gap: 4, angle: 0.6 + i, seed: 90 + i, boil, alpha: 0.4, cross: false });
    outline(g, P(ring), { width: 2.1, seed: 100 + i, boil, amp: 1 });
  });

  for (const side of [-1, 1]) {
    const arm = [[side * 50, -246], [side * 58, -196], [side * 54, -150], [side * 50, -128]];
    const paw = [[side * 42, -150], [side * 62, -152], [side * 66, -120], [side * 54, -104], [side * 42, -116]];
    scribble(g, P(paw), { color: yellow, gap: 6, angle: 1.4, seed: 110 + side, boil, alpha: 0.95, cross: false, inset: 1 });
    pencil(g, curve(P(arm)), { width: 2.8, seed: 114 + side, boil });
  }

  const head = [[-58, -300], [-66, -350], [-42, -392], [8, -404], [52, -390], [70, -346], [60, -300], [20, -282], [-26, -284]];
  g.save();
  g.fillStyle = "#fbfbf7";
  g.beginPath();
  curve(Hd(head), true).forEach(([x, y], i) => g[i ? "lineTo" : "moveTo"](x, y));
  g.fill();
  g.restore();
  for (const side of [-1, 1]) {
    const sway = side * 4 * sin(f * 0.45 + side);
    const ear = [[side * 56, -374], [side * 92 + sway, -362], [side * 106 + sway, -320], [side * 94 + sway, -286], [side * 68, -296], [side * 60, -336]];
    scribble(g, Hd(ear), { color: "#1d1d22", gap: 4.5, angle: side * 0.9, seed: 120 + side, boil, alpha: 0.92 });
    outline(g, Hd(ear), { width: 2.8, seed: 124 + side, boil });
  }
  outline(g, Hd(head), { width: 3.3, seed: 130, boil });

  // Heavy lids over eyes that slide toward whatever is happening.
  const blink = f % 53 > 49;
  for (const side of [-1, 1]) {
    const ex = side * 24 + 2, ey = -350;
    const top = [[ex - 15, ey + 2], [ex - 4, ey - 9], [ex + 8, ey - 8], [ex + 16, ey + 1]];
    const low = [[ex - 15, ey + 2], [ex - 2, ey + 9], [ex + 10, ey + 7], [ex + 16, ey + 1]];
    pencil(g, curve(Hd(top)), { width: 2.6, seed: 140 + side, boil, amp: 0.8 });
    pencil(g, line(Hd([[ex - 17, ey - 5], [ex + 17, ey - 6]])), { width: 2.4, seed: 144 + side, boil, amp: 0.7 });
    if (!blink) {
      pencil(g, curve(Hd(low)), { width: 2.2, seed: 148 + side, boil, amp: 0.8 });
      const px = ex + 5 * look[0], py = ey + 1 + 3 * look[1];
      const pupil = Array.from({ length: 6 }, (_, k) => [px + 4.6 * cos(k), py + 4.6 * sin(k)]);
      scribble(g, Hd(pupil), { color: "#111", gap: 2.4, angle: 0.4, seed: 150 + side, alpha: 1, inset: 1 });
    }
  }
  const nose = [[-6, -326], [6, -332], [20, -328], [22, -318], [8, -312], [-6, -317]];
  scribble(g, Hd(nose), { color: "#1d1d22", gap: 3.4, angle: 0.3, seed: 160, boil, alpha: 0.95, inset: 1 });
  outline(g, Hd(nose), { width: 2.4, seed: 161, boil, amp: 0.8 });
  pencil(g, curve(Hd([[-20, -304], [-6, -298], [8, -302], [22, -297], [36, -304]])), { width: 2.4, seed: 162, boil, amp: 0.8 });
  const reach = 46 + 9 * pant;
  const tongue = [[-3, -300], [-7, -300 + reach * 0.6], [3, -300 + reach], [18, -300 + reach * 0.94], [23, -300 + reach * 0.4], [20, -301]];
  scribble(g, Hd(tongue), { color: red, gap: 5, angle: 1.35, seed: 170, boil, alpha: 0.95, inset: 0.94 });
  outline(g, Hd(tongue), { width: 2.6, seed: 171, boil, amp: 1 });
  pencil(g, line(Hd([[8, -296], [9, -300 + reach * 0.7]])), { color: "#8a1216", width: 1.8, seed: 172, boil, amp: 0.6, alpha: 0.6 });
}

// The pencil is a pencil first: two long sides, a scalloped collar, a ferrule
// and a rubber. Highlighter for the paint. One sleepy eye and a red mouth.
function drawPencil(g, tip, a, s, boil, f) {
  const Q = pts => place(pts, tip, s, a);
  const shaft = [[58, -23], [270, -23], [270, 23], [58, 23]];
  scribble(g, Q(shaft), { color: yellow, gap: 9, angle: a + 0.12, seed: 200, boil, alpha: 0.92, closed: false, inset: 0.97, cross: false });
  scribble(g, Q([[294, -23], [322, -23], [336, -10], [336, 10], [322, 23], [294, 23]]), { color: pink, gap: 6, angle: a + 1.1, seed: 203, boil, alpha: 0.9, closed: false, inset: 0.95 });
  scribble(g, Q([[270, -23], [294, -23], [294, 23], [270, 23]]), { color: "#9aa0ad", gap: 5, angle: a + PI / 2, seed: 205, boil, alpha: 0.7, closed: false, inset: 1, cross: false });
  scribble(g, Q([[0, 0], [17, -8], [17, 8]]), { color: "#17171b", gap: 3, angle: a + 0.8, seed: 207, alpha: 1, closed: false, inset: 1 });
  pencil(g, line(Q([[0, 0], [58, -23], [272, -24], [296, -23], [322, -23]])), { width: 3.1, seed: 210, boil });
  pencil(g, line(Q([[0, 0], [58, 23], [272, 24], [296, 23], [322, 23]])), { width: 3.1, seed: 211, boil });
  pencil(g, curve(Q([[322, -23], [336, -13], [339, 0], [336, 13], [322, 23]])), { width: 3, seed: 212, boil });
  pencil(g, line(Q([[58, -23], [70, -12], [58, -4], [71, 5], [58, 13], [68, 20], [58, 23]])), { width: 2.6, seed: 213, boil, amp: 1 });
  for (const x of [270, 282, 294]) pencil(g, line(Q([[x, -24], [x + 1, 24]])), { width: 2.4, seed: 214 + x, boil, amp: 0.8 });
  pencil(g, line(Q([[17, -8], [18, 8]])), { width: 2, seed: 219, boil, amp: 0.5 });
  const blink = (f + 20) % 61 > 57;
  for (const [ex, lid] of [[150, 220], [186, 224]]) {
    pencil(g, curve(Q([[ex - 12, -4], [ex - 2, -15], [ex + 10, -5]])), { width: 2.5, seed: lid, boil, amp: 0.7 });
    pencil(g, line(Q([[ex - 14, -9], [ex + 13, -10]])), { width: 2.3, seed: lid + 1, boil, amp: 0.6 });
    if (!blink) {
      pencil(g, curve(Q([[ex - 12, -4], [ex - 1, 2], [ex + 10, -5]])), { width: 2, seed: lid + 2, boil, amp: 0.7 });
      scribble(g, Q(Array.from({ length: 6 }, (_, k) => [ex - 5 + 3.6 * cos(k), -5 + 3.6 * sin(k)])),
        { color: "#111", gap: 2.2, seed: lid + 3, alpha: 1, inset: 1, closed: false });
    }
  }
  const lips = [[156, 9], [166, 5], [172, 8], [179, 5], [188, 10], [172, 17]];
  scribble(g, Q(lips), { color: red, gap: 3, angle: a, seed: 230, boil, alpha: 0.95, inset: 1 });
  outline(g, Q(lips), { width: 1.8, seed: 231, boil, amp: 0.5 });
}

function along(path, u) {
  const lens = [0];
  for (let i = 1; i < path.length; i++) lens.push(lens[i - 1] + Math.hypot(path[i][0] - path[i - 1][0], path[i][1] - path[i - 1][1]));
  const want = u * lens[lens.length - 1];
  let i = 1;
  while (i < path.length - 1 && lens[i] < want) i++;
  const t = (want - lens[i - 1]) / (lens[i] - lens[i - 1] || 1);
  return [path[i - 1][0] + (path[i][0] - path[i - 1][0]) * t, path[i - 1][1] + (path[i][1] - path[i - 1][1]) * t];
}

export function draw(g, f) {
  const boil = floor(f / 2);
  notebook(g, W, H);
  // Margin notes, the way a page of the notebooks carries its own script.
  letter(g, "Fetch!  a pencil draws a stick.", 64, 78, 25, { color: green, seed: 300, width: 2.3 });
  letter(g, "Pip takes it from there.", 64, 122, 25, { color: green, seed: 301, width: 2.3 });
  g.save();
  g.fillStyle = yellow;
  g.globalAlpha = 0.85;
  g.fillRect(806, 44, 226, 40);
  g.restore();
  letter(g, "AC 26.12.27.20", 818, 76, 22, { seed: 310, width: 2.4 });

  sun(g, 168, 268, boil);
  grass(g, 110, 842, 470, boil, 320);
  daisy(g, 936, 700, boil, 330);
  daisy(g, 846, 762, boil, 340, "#ffd23f");

  // The gesture: wet and dark while the point is on it, red once it dries.
  const drawn = ease(unit(f, 8, 46)), dry = unit(f, 50, 62);
  const path = line(twig, 4);
  const tip = along(path, drawn);
  if (drawn > 0) {
    pencil(g, path, { color: "#5d0f14", width: 15, seed: 400, amp: 1.6, upto: drawn, alpha: 0.95 * (1 - dry) });
    if (dry > 0) pencil(g, path, { color: red, width: 15, seed: 400, amp: 1.6, upto: drawn, alpha: 0.95 * dry });
    pencil(g, path.map(([x, y]) => [x - 2, y - 4]), { color: "#ff9a9a", width: 3, seed: 401, amp: 1.6, upto: drawn, alpha: 0.5 * dry });
  }
  const lift = ease(unit(f, 46, 58));
  const point = [tip[0] + 26 * lift, tip[1] - 60 * lift];
  const look = [Math.sign(point[0] - 360) * min(1, Math.abs(point[0] - 360) / 300), (point[1] - 460) / 400];
  pip(g, 330, 836, 1.12, f, boil, look);
  drawPencil(g, point, -0.98 + 0.05 * sin(f * 0.7) * (1 - lift) - 0.16 * lift, 1.4, boil, f);

  caption(g, ["Pip! I drew you the best", "stick in the universe!"], W / 2, 968, 31, { boil });
}

if (import.meta.url === new URL(process.argv[1], "file:").href) {
  const folder = process.argv[2] || "toons/out/style";
  mkdirSync(folder, { recursive: true });
  const page = createCanvas(W, H), g = page.getContext("2d");
  draw(g, Number(process.env.FRAME ?? 66));
  writeFileSync(join(folder, "Style.png"), page.toBuffer("image/png"));
  const card = createCanvas(W, 420), c = card.getContext("2d");
  notebook(c, W, 420, { top: 60 });
  fat(c, "FETCH!", W / 2, 290, 170, { align: "center", colors: [yellow, pink, "#19e3ff", orange, green, red] });
  writeFileSync(join(folder, "Title.png"), card.toBuffer("image/png"));
  if (process.argv[3] !== "still") {
    const ff = spawn("ffmpeg", ["-nostdin", "-v", "error", "-y", "-f", "rawvideo", "-pix_fmt", "bgra", "-s:v", W + "x" + H,
      "-framerate", String(fps), "-i", "pipe:0", "-vf", "scale=out_color_matrix=bt709:out_range=tv",
      "-pix_fmt", "yuv420p", "-c:v", "libx264", "-crf", "16", "-preset", "veryfast", "-threads:v", "2",
      "-movflags", "+faststart", join(folder, "Style.mp4")], { stdio: ["pipe", "ignore", "inherit"] });
    function* pictures() {
      for (let loop = 0; loop < 3; loop++) for (let f = 0; f < frames; f++) {
        draw(g, f);
        yield page.toBuffer("raw");
      }
    }
    await Promise.all([once(ff, "close"), pipeline(pictures(), ff.stdin)]);
  }
  console.log(folder);
}
