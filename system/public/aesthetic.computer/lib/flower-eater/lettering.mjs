// Brush lettering in a 48-unit hand. The O is a flower.
import { ink, paper, rose, lemon, vermillion, tau } from "./pen.mjs";

const glyphs = {
  F: [
    35,
    [
      [-1, 14, 1, -3, 22, 1, 39, 2],
      [19, 3, 20, 21, 11, 42, 8, 50],
      [4, 28, 14, 22, 31, 23],
    ],
  ],
  l: [20, [[3, 38, 26, 11, 15, -6, 9, 6, 1, 20, -4, 60, 19, 42]]],
  o: [41],
  w: [45, [[4, 22, -3, 58, 14, 55, 20, 25, 14, 62, 39, 51, 39, 21, 37, 37, 49, 29]]],
  e: [31, [[2, 37, 31, 37, 30, 15, 16, 19, 0, 23, -7, 65, 33, 39]]],
  r: [
    31,
    [
      [4, 22, 9, 28, 4, 48],
      [7, 38, 14, 16, 30, 17, 25, 26],
    ],
  ],
  E: [39, [[35, 9, 26, -7, 1, 10, 15, 20, 23, 25, 31, 18, 20, 22, -12, 32, 0, 64, 39, 38]]],
  a: [36, [[27, 23, 9, 11, -3, 44, 7, 48, 18, 53, 25, 32, 27, 21, 24, 44, 25, 54, 38, 41]]],
  t: [
    27,
    [
      [16, 8, 11, 27, -8, 66, 27, 42],
      [0, 24, 12, 21, 27, 22],
    ],
  ],
};

function word(p, text, x, y, t) {
  const { ctx, oval, stroke } = p;
  const spots = [];
  for (const char of text) {
    const [width, paths = []] = glyphs[char];
    spots.push({ char, x, paths });
    x += width;
  }
  for (const [width, color, dy] of [
    [18, paper, 1],
    [16, ink, 3],
    [14, ink, 0],
    [9, vermillion, 0],
  ]) {
    for (const spot of spots) {
      ctx.save();
      ctx.translate(spot.x, y + dy);
      ctx.transform(1, 0, -0.19, 1, 8, 0);
      for (const path of spot.paths) {
        ctx.beginPath();
        ctx.moveTo(path[0], path[1]);
        for (let i = 2; i < path.length; ) {
          if (path.length - i === 4) {
            ctx.quadraticCurveTo(...path.slice(i));
            break;
          }
          ctx.bezierCurveTo(...path.slice(i, i + 6));
          i += 6;
        }
        stroke(color, width);
      }
      ctx.restore();
    }
  }
  const o = spots.find((s) => s.char === "o");
  if (!o) return;
  ctx.save();
  ctx.translate(o.x + 19, y + 32);
  for (let i = 0; i < 7; i++) {
    const a = (tau * i) / 7 + t * 0.014;
    oval(14 * Math.cos(a), 14 * Math.sin(a), 10, 6.8, lemon, a, 1, 2.4);
  }
  oval(0, 0, 10, 10, ink);
  oval(3, -3, 3, 3, paper);
  oval(-4, 4, 2, 2, rose);
  ctx.restore();
}

export function title(p, w, h, t, pad) {
  const { ctx } = p;
  const stacked = h > w * 1.19;
  const wide = w > h * 1.35;
  const room = h * 0.79 - 250 * Math.min(w / 448, h / 446);
  const height = stacked ? 136 : 69;
  const span = stacked ? 229 : 414;
  const scale = Math.min((w * (wide ? 0.72 : 0.9)) / span, Math.max(1, room - pad - 2) / height);
  const y = pad + (room - pad - height * scale) * 0.5 + 10 * scale;
  ctx.save();
  ctx.translate(w / 2, y);
  ctx.scale(scale, scale);
  ctx.rotate(-0.045);
  if (stacked) {
    word(p, "Flower", -103, 0, t);
    word(p, "Eater", -85, 63, t);
  } else {
    word(p, "Flower", -193, 0, t);
    word(p, "Eater", 30, 0, t);
  }
  ctx.restore();
}
