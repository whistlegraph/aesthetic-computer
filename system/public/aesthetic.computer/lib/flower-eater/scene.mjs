import { finished, mirrored, noise, travel } from "./meadow.mjs";
import { pen, ink, paper, rose, lemon, tau, ease } from "./pen.mjs";
import { flowers, crumbs } from "./flowers.mjs";
import { girl } from "./girl.mjs";
import { printing, rhythm } from "./print.mjs";

const { min, max, cos, sin, floor } = Math;
const RGB = (a, b, q) => "rgb(" + a.map((n, i) => Math.round(n + (b[i] - n) * q)).join(",") + ")";

function backdrop(p, g, w, h, ground, time) {
  const { ctx, stroke, fill, curve, cross, oval, line } = p;
  const n = g.night / 30,
    d = travel(g),
    warm = (g.mood + 100) / 200;
  const sky = ctx.createLinearGradient(0, 0, 0, ground);
  const day = [149 + warm * 94, 213 + warm * 4, 239 - warm * 60];
  sky.addColorStop(0, RGB(day, [31, 24, 67], n));
  sky.addColorStop(1, RGB([255, 239, 203], [83, 76, 149], n));
  ctx.fillStyle = sky;
  ctx.fillRect(0, 0, w, h);
  const edge = RGB([45, 43, 51], [255, 236, 170], n);
  const gold = n > 0.45 ? lemon : paper;
  // The hanging stars on the margins of Tall Flower Eater.
  for (let i = 0; i < w / 52; i++) {
    const x = i * 52 + noise(i) * 22,
      y = 11 + noise(i + 1) * 26;
    line(x, -3, x + 1, y, 1.6, edge, 0.79);
    cross(x + 1, y, 4 + noise(i + 3) * 3, edge, 0.91, 1.65);
    if (i % 3 === 0) line(x - 6, y + 1, x + 8, y - 1, 1.4, edge, 0.87);
  }
  for (let i = 0; i < 36; i++) {
    const x = noise(i * 9 + g.seed) * w,
      y = (noise(i * 7 + 9) * ground + time * 0.07) % ground;
    const r = 2 + noise(i + 11) * 3 + sin(i + time * 0.06);
    cross(x, y, r, gold, 0.54 + 0.38 * n, 1.7);
    if (i % 3 === 1) line(x - r * 1.4, y, x + r * 1.4, y, 1.55, gold);
  }
  // Parallax rows are deliberately small and never grow faces.
  for (let j = 0; j < 2; j++) {
    const shift = d * (0.09 + 0.19 * j),
      base = ground - 91 + 44 * j;
    ctx.beginPath();
    ctx.moveTo(-6, h);
    for (let x = -6; x <= w + 10; x += 7) {
      const u = x + shift;
      ctx.lineTo(x, base + 16 * sin(u * 0.013 - 2 * j) + 8 * sin(u * 0.027 + j));
    }
    ctx.lineTo(w + 10, h);
    ctx.closePath();
    fill(RGB(j ? [124, 187, 114] : [175, 207, 144], j ? [35, 61, 89] : [58, 84, 110], n));
    stroke(ink, 1.9, 0.48);
  }
  const first = floor((d * 0.43) / 46) - 1;
  for (let i = first; i < first + w / 46 + 3; i++) {
    const x = i * 46 + noise(i) * 26 - d * 0.43,
      y = ground - 13 - noise(i + 2) * 26;
    const tip = y - 9 - noise(i + 7) * 32;
    curve(x, y, x - 3, y - 11, x + 3, tip, 1.5, ink, 0.67);
    for (let k = 0; k < 5; k++) {
      const b = (tau * k) / 5;
      oval(
        x + 3 + 5 * cos(b),
        tip + 5 * sin(b),
        4.6,
        2.5,
        [paper, rose, lemon][Math.abs(i) % 3],
        b,
        0.84,
      );
    }
    oval(x + 3, tip, 2.9, 2.9, ink, 0, 0.81);
  }
  ctx.fillStyle = RGB([68, 147, 81], [25, 42, 67], n);
  ctx.fillRect(0, ground, w, h - ground);
  curve(-4, ground - 1, w / 2, ground + 3, w + 6, ground - 1, 2.8);
  for (let i = floor(d / 19); i < floor(d / 19) + w / 19 + 2; i++) {
    const x = i * 19 - d,
      y = ground + noise(i) * 4;
    curve(x, y, x + 1, y - 5, x + 4, y - 5 - noise(i) * 13, 1.65, ink, 0.8);
    line(x, y - 1, x - 3, y - 3 - noise(i + 7) * 6, 1.3, ink, 0.64);
    oval(x, y + 21, 8, 2.3 + noise(i) * 7, ink, -0.53, 0.22);
  }
}

function signature(p, w, h) {
  // A hand-cut paper edge, like the back of the 2019 workshop sheet.
  const { ctx, stroke } = p;
  ctx.beginPath();
  for (let side = 0; side < 4; side++) {
    for (let i = 0; i < 56; i++) {
      const a = 9 + (i * (w - 18)) / 56,
        b = i % 2 ? 14 : 9;
      if (side === 0) ctx.lineTo(a, b);
      if (side === 1) ctx.lineTo(w - b, a);
      if (side === 2) ctx.lineTo(w - a, h - b);
      if (side === 3) ctx.lineTo(b, h - a);
    }
  }
  ctx.closePath();
  stroke(paper, 4, 0.8);
  stroke(ink, 1.15, 0.74);
}

// Make room for the title and ease in with her first reach. A change of
// camera never changes which stem is in her hands.
export function viewScale(g, width, height) {
  return min(width / 448, height / (446 - 86 * ease(g.tick / 36)));
}

export function scene(makeCanvas) {
  const memory = printing(makeCanvas);
  return function draw(ctx, g, width, height, time) {
    const p = pen(ctx),
      done = finished(g);
    const scale = done ? width / 620 : viewScale(g, width, height);
    const w = width / scale,
      h = height / scale;
    const ground = done ? 534 : h - min(h * 0.205, 126);
    const x = max(148, w * (done ? 0.31 : 0.288));
    if (done) time = 0;
    ctx.save();
    ctx.scale(scale, scale);
    if (mirrored(g)) {
      ctx.translate(w, 0);
      ctx.scale(-1, 1);
    }
    backdrop(p, g, w, h, ground, time);
    // Portrait screens have room above her. A wide view leaves space
    // beside her. The keepsake always lives on the same square sheet.
    const margin = done ? 37 : 22;
    const tall = h / w > 0.89;
    const left = tall ? margin : x + 10;
    const top = done ? 36 : 32;
    const skyHeight = ground - top - (tall ? 150 : 76);
    memory(p, g, left, top, w - left - margin, skyHeight, scale, x + 34, ground - 164);
    ctx.save();
    ctx.translate(x, ground);
    if (!done) flowers(p, g, w - x, time);
    if (mirrored(g)) {
      ctx.save();
      ctx.scale(1, -0.49);
      ctx.globalAlpha = 0.32;
      ctx.translate(-192, -292);
      girl(p, g, time);
      ctx.restore();
    }
    ctx.save();
    ctx.translate(-192, -292);
    girl(p, g, time);
    ctx.restore();
    crumbs(p, g);
    ctx.restore();
    if (done) {
      rhythm(p, g, 32, h - 24, w - 64, 4.6);
      signature(p, w, h);
    }
    ctx.restore();
  };
}
