// 📄 The prompt's turned-down corner, painted a pixel of the page at a time
// (rax-sheet.mjs puts it over the hole into rax). The flap is the paper's back,
// folded up across the corner's diagonal; the rax mark is printed on it, and
// where a letter runs off the flap it frays like a quilt's edge, its threads
// coming and going; now and then a glint runs along the flap's edge.
// (2026-12-09, @jeffrey: "build it into the page corner … aware of … the edges
// of … each character … glitching out like a frayed quilt edge".)

const PAPER = [0xba, 0xb8, 0xb5], EDGE = [0xff, 0xf9, 0xe9], CREASE = [0x69, 0x68, 0x77];
const SHADOW = [0x52, 0x50, 0x5a], GLINT = [0xff, 0xff, 0xff]; // (a print's shadow on the paper, not the HUD's black)
const FRAY_MS = 110; // the threads' flicker
const GLINT_EVERY = 4200, GLINT_MS = 900;

// How far the flap stands up, in the corner's own pixels: it breathes, leans
// in under the pointer, and lies down as the paper starts to turn.
export function cornerLift(side, { breath = 0, near = false, travel = 0 } = {}) {
  return Math.round((27 + 3 * breath + (near ? 2 : 0) - 10 * travel) * side / 36);
}

// A key that changes exactly when the picture would: paint again only then.
export function cornerKey(side, lift, now, motion = true) {
  if (!motion) return `${side}:${lift}`;
  const u = now % GLINT_EVERY;
  return `${side}:${lift}:${Math.floor(now / FRAY_MS)}:${u < GLINT_MS ? Math.floor(u / 16) : -1}`;
}

// → RGBA for a side × side canvas; clear where the page and the hole show.
// `paper: false` gives the print alone (the turning page's back carries it).
export function paintCorner(side, lift, { mark = null, now = 0, motion = true, paper = true } = {}) {
  const rgba = new Uint8ClampedArray(side * side * 4);
  const tipX = Math.max(1, Math.min(side - 1, Math.round(side / 2 - lift / 2)));
  const tipY = side - lift - tipX;
  // The flap's free edge, column by column: from the corner's foot up to the
  // tip, then down to its right end. It lies above the crease (x + y = side - 1).
  const edgeY = (x) => Math.round(x <= tipX ? side + (tipY - side) * x / tipX : tipY * (side - x) / (side - tipX));
  const flap = (x, y) => x >= 0 && y >= 0 && x < side && y < side && x + y < side - 1 && y >= edgeY(x);
  const put = (x, y, c, a = 255) => {
    if (x < 0 || y < 0 || x >= side || y >= side) return;
    const i = (y * side + x) * 4;
    rgba[i] = c[0]; rgba[i + 1] = c[1]; rgba[i + 2] = c[2]; rgba[i + 3] = a;
  };
  const mix = (a, b, t) => a.map((v, i) => v + (b[i] - v) * t);

  // 🧵 Deterministic noise per pixel and moment, so a frame is reproducible.
  const tick = motion ? Math.floor(now / FRAY_MS) : 0;
  const noise = (x, y, k = 0) => {
    let h = (x * 374761393 + y * 668265263 + (tick + k) * 2147483647) | 0;
    h = Math.imul(h ^ (h >>> 13), 1274126177);
    return ((h ^ (h >>> 16)) >>> 0) / 4294967296;
  };

  // The glint's head, in pixels along the edge from the foot (A) over the tip (T) to the end (B).
  const A = [0, side], T = [tipX, tipY], B = [side, 0];
  const lenAT = Math.hypot(T[0] - A[0], T[1] - A[1]), lenTB = Math.hypot(B[0] - T[0], B[1] - T[1]);
  const u = (now % GLINT_EVERY) / GLINT_MS;
  const glint = motion && u < 1 ? (1 - (1 - u) ** 2) * (lenAT + lenTB + 8) - 4 : null;
  const along = (x, y) => {
    const onto = (P, Q, len) => {
      const t = Math.max(0, Math.min(1, ((x - P[0]) * (Q[0] - P[0]) + (y - P[1]) * (Q[1] - P[1])) / len ** 2));
      return [t * len, Math.hypot(P[0] + (Q[0] - P[0]) * t - x, P[1] + (Q[1] - P[1]) * t - y)];
    };
    const [s1, d1] = onto(A, T, lenAT), [s2, d2] = onto(T, B, lenTB);
    return d1 <= d2 ? [s1, d1] : [lenAT + s2, d2];
  };
  // Only the edge and the pixel inside it catch the light.
  const shine = (x, y) => {
    if (glint === null) return 0;
    const [s, d] = along(x + .5, y + .5);
    return d < 2 ? Math.max(0, 1 - Math.abs(s - glint) / 2.5) : 0;
  };

  // The paper, its lit edge (the side facing up and left), and the crease.
  for (let x = 0; x < side && paper; x++) {
    for (let y = 0; y < side; y++) {
      if (!flap(x, y)) continue;
      const lit = !flap(x - 1, y) && x + y < side - 2 || !flap(x, y - 1);
      const s = shine(x, y);
      put(x, y, lit ? mix(EDGE, GLINT, s) : mix(PAPER, GLINT, s * .7));
      // At the glint's head the light spills a pixel off the edge, onto the page.
      if (lit && s > .6) put(!flap(x - 1, y) ? x - 1 : x, !flap(x - 1, y) ? y : y - 1, GLINT, Math.round(255 * (s - .4) / .6));
    }
    put(x, side - 1 - x, CREASE);
  }
  // ✨ As the glint turns the tip, the tip catches the light.
  if (glint !== null && Math.abs(glint - lenAT) < 1.5) {
    for (const [dx, dy] of [[-1, 0], [0, -1], [-2, 0], [0, -2]]) put(tipX + dx, tipY + dy, GLINT, dx + dy === -2 ? 140 : 255);
  }

  if (mark) printMark(mark, side, { flap, put, noise, at: markAt(mark, side) });
  return rgba;
}

// Where the mark sits: as much of it on the flap at rest as will go.
const placed = new Map();
function markAt(mark, side) {
  const key = `${side}:${mark.w}:${mark.h}`;
  if (placed.has(key)) return placed.get(key);
  const lift = cornerLift(side, { breath: .5 });
  const tipX = Math.max(1, Math.round(side / 2 - lift / 2)), tipY = side - lift - tipX;
  const edgeY = (x) => Math.round(x <= tipX ? side + (tipY - side) * x / tipX : tipY * (side - x) / (side - tipX));
  const flap = (x, y) => x >= 0 && y >= 0 && x < side && y < side && x + y < side - 1 && y >= edgeY(x);
  let best = [0, 0], most = -1;
  for (let oy = -2; oy < side - 4; oy++) for (let ox = -2; ox < side - 4; ox++) {
    let n = 0;
    for (const p of mark.pixels) if (flap(ox + p.x, oy + p.y)) n++;
    if (n > most) { most = n; best = [ox, oy]; }
  }
  placed.set(key, best);
  return best;
}

// Each pixel of a letter on the flap is printed, with its shadow on the paper.
// One off the flap is a thread: the further out, the likelier it has come away,
// and the threads that are left come and go, and slip a pixel along their row.
function printMark(mark, side, { flap, put, noise, at: [ox, oy] }) {
  const outside = (x, y) => {
    for (let r = 1; r <= 4; r++)
      for (let dy = -r; dy <= r; dy++) for (let dx = -r; dx <= r; dx++)
        if ((Math.abs(dx) === r || Math.abs(dy) === r) && flap(x + dx, y + dy)) return r;
    return 5;
  };
  const kept = [0, .8, .5, .25, .1, 0];
  const threads = [];
  for (const p of mark.pixels) {
    const x = ox + p.x, y = oy + p.y;
    if (flap(x, y)) {
      if (flap(x + 1, y + 1)) put(x + 1, y + 1, SHADOW);
      continue;
    }
    const d = outside(x, y);
    if (noise(x, y) >= kept[d]) continue;
    const tx = x + (noise(x, y, 7) < .3 ? (noise(x, y, 9) < .5 ? -1 : 1) : 0);
    threads.push({ x: tx, y, c: p.color, d });
    // A loose end hangs on, a pixel or two further from the flap.
    if (noise(x, y, 11) < .4) {
      const away = x + y >= side - 1 ? 1 : -1, across = noise(x, y, 13) < .5;
      const reach = noise(x, y, 17) < .5 ? 1 : 2;
      for (let k = 1; k <= reach; k++)
        threads.push({ x: tx + (across ? away * k : 0), y: y + (across ? 0 : away * k), c: p.color, d: d + k });
    }
  }
  for (const p of mark.pixels) {
    const x = ox + p.x, y = oy + p.y;
    if (!flap(x, y)) continue;
    // At the edge the weave is thin: now and then a pixel shows the paper through.
    const thin = !flap(x + 1, y) || !flap(x, y + 1) || !flap(x - 1, y) || !flap(x, y - 1);
    if (!(thin && noise(x, y, 3) < .18)) put(x, y, hex(p.color));
  }
  for (const t of threads) if (!flap(t.x, t.y)) put(t.x, t.y, hex(t.c), t.d > 2 ? 150 : 255);
}

const hex = (c) => typeof c === "string"
  ? [parseInt(c.slice(1, 3), 16), parseInt(c.slice(3, 5), 16), parseInt(c.slice(5, 7), 16)]
  : [c >> 16 & 255, c >> 8 & 255, c & 255];
