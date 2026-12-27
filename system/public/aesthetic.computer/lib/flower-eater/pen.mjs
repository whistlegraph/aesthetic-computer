// Silk's basic idea was a library of stamps. Use the same pen paths at
// the heart of a flower, in the sky, and in the saved print.
export const ink = "#21172b",
  paper = "#fff5dc",
  leaf = "#36824d",
  rose = "#ff7393",
  blue = "#3976df",
  vermillion = "#ee4032",
  lemon = "#ffce34",
  olive = "#1db3a5",
  peach = "#ff9051",
  violet = "#a58ff9";
export const tones = [vermillion, blue, olive];
export const tau = Math.PI * 2;
export const unit = (x) => Math.min(1, Math.max(0, x));
export const ease = (x) => 1 - (1 - unit(x)) ** 3;
const { sin, cos, max, PI } = Math;
const flowerInk = [
  rose,
  leaf,
  ink,
  ink,
  olive,
  ink,
  peach,
  olive,
  peach,
  lemon,
  ink,
  leaf,
  blue,
  blue,
  leaf,
  rose,
  leaf,
];

// Front projection of the original Wand recording, rax/flower-seeds.mjs, FF 60.
// A lift flag starts a stroke. The last seven bits are the drawing clock.
const bytes = Uint8Array.from(
  atob(
    "Ujd6EdEvV4BXWXkPMRKMAWVkeQ35KdABuFGBCc5MwgKvan0J7mWHAl+AdgnoSCwDc49tCdlt9gO3f1kJxU0KBL2WTwmv0e8EjKpDCaP1eARWqkwN7JsgBGqdwyOC2skGbJrHDlyZapVqmsIOXJlqFWWhyATcocGZZKLFBNyhwRlwo8YE3KHBmnCixATcocEaZaHHAWr0rZ9dm9ABy5FQIHCixAGPEkKhcqXNAb7fciFsmccKwqVkqm5xzwr3y4oqbzvFCv1Ipyxhq8QUEvfft3KswBSSs6U3e5+8FFzgnThlkL4UjedkOmOuvxTyhmq7XZi/FKKl/jtvlLsUnrv3PFyztjH0/kLAerOzMV/BnkF4jbAxF2SAQnCixwG/zb/hhZ/HBPz//GOEk8cF/P/8Y4mmyAYSIApjipbGBykvCmOKpMgHpcVp44GnzAdw2+ZkgJfAB3Db5uWOpMoHiPv8ZYmSygd1rq5mopfDB2ebm2acpsgHXIqKZpaayQRciopmkKXMAlN8fGaLgcgBU3x8ZmeaxQO7/Pn3V4bVAe51yXlZlrYBY7OB+0OOugGLifh8WJe1AYLZzXxHlbkBtd6ufFSfsgH5nbH9Vam2AbeB1H1MpbgFqLZxfmWyuQOb+Uf/ZMC/A57g9n8=",
  ),
  (c) => c.charCodeAt(0),
);
const paths = [];
for (let i = 0; i < bytes.length; i += 8) {
  const x = 128 - bytes[i],
    y = 124 - bytes[i + 1],
    r = bytes[i + 3],
    t = bytes[i + 7];
  if (t >= 128) paths.push([]);
  paths[paths.length - 1].push({ x, y, r, t: (t & 127) / 127 });
}

export function pen(ctx) {
  ctx.lineCap = "round";
  ctx.lineJoin = "round";
  const fill = (c, a = 1) => {
    const opacity = ctx.globalAlpha;
    ctx.globalAlpha *= a;
    ctx.fillStyle = c;
    ctx.fill();
    ctx.globalAlpha = opacity;
  };
  const stroke = (c = ink, w = 2, a = 1) => {
    ctx.strokeStyle = c;
    const opacity = ctx.globalAlpha;
    ctx.globalAlpha *= a;
    ctx.lineWidth = w;
    ctx.stroke();
    ctx.globalAlpha = opacity;
  };
  function line(x, y, X, Y, w = 1.7, c = ink, a = 1) {
    ctx.beginPath();
    ctx.moveTo(x, y);
    ctx.lineTo(X, Y);
    stroke(c, w, a);
  }
  function oval(x, y, rx, ry, c, angle = 0, a = 1, border = 0) {
    ctx.beginPath();
    ctx.ellipse(x, y, rx, ry, angle, 0, tau);
    fill(c, a);
    if (border) stroke(ink, border);
  }
  function curve(x, y, X, Y, u, v, w = 2, c = ink, a = 1) {
    ctx.beginPath();
    ctx.moveTo(x, y);
    ctx.quadraticCurveTo(X, Y, u, v);
    stroke(c, w, a);
  }
  function poly(points, c, border = 0, a = 1) {
    ctx.beginPath();
    for (const [x, y] of points) ctx.lineTo(x, y);
    ctx.closePath();
    fill(c, a);
    if (border) stroke(ink, border);
  }
  function cross(x, y, r, c = ink, a = 1, w = 1.4) {
    line(x - r, y - r * 0.8, x + r, y + r, w, c, a);
    line(x - r * 0.77, y + r, x + r, y - r * 1.13, w, c, a);
  }
  function mark(k, x, y, r, turn = 0, a = 1, p = 1, small = false) {
    ctx.save();
    ctx.translate(x, y);
    ctx.rotate(turn);
    if (k === 2) {
      const colors = flowerInk;
      const s = r / 70;
      paths.forEach((points, j) => {
        const c = small ? ink : colors[j];
        for (let n = 1; n < points.length; n++) {
          const A = points[n - 1],
            B = points[n];
          if (A.t > p) break;
          const f = A.t === B.t ? 1 : unit((p - A.t) / (B.t - A.t));
          line(
            A.x * s,
            A.y * s,
            (A.x + (B.x - A.x) * f) * s,
            (A.y + (B.y - A.y) * f) * s,
            max(small ? 1 : 1.3, (3 + A.r * 0.36) * s),
            c,
            a,
          );
        }
      });
    } else if (k === 1) {
      ctx.beginPath();
      for (let n = 0; n <= 100 * p; n++) {
        const q = n / 100,
          angle = q * PI * 5;
        ctx.lineTo(r * q * cos(angle), r * q * sin(angle));
      }
      stroke(small ? ink : blue, max(1.8, r * 0.088), a);
    } else {
      ctx.beginPath();
      for (let n = 0; n <= 5 * p; n++) {
        const angle = -1.75 + (tau * n * 2) / 5;
        ctx.lineTo(r * cos(angle), r * sin(angle));
      }
      stroke(small ? ink : vermillion, max(1.6, r * 0.082), a);
    }
    ctx.restore();
  }

  return { ctx, fill, stroke, line, oval, curve, poly, cross, mark };
}
