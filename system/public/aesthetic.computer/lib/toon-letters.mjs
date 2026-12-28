// Lettering for toons: single-stroke capitals on a 4 × 6 grid.
//
// A letter is a few pen strokes, so words are drawn by the same line as the
// picture: thin for a note, thick for a caption, or fat and coloured inside a
// black line the way the Whistlegraph wordmark is. It imports nothing.

export const round = new Set("BCDGJOPQRSU0235689?");
export const glyphs = {
  A: [[[0, 6], [2, 0], [4, 6]], [[1, 3.7], [3, 3.7]]],
  B: [[[0, 6], [0, 0]], [[0, 0], [2.6, 0], [3.6, 0.9], [3.6, 2.1], [2.6, 3], [0, 3]], [[2.6, 3], [4, 3.9], [4, 5.1], [3, 6], [0, 6]]],
  C: [[[4, 1.1], [3, 0], [1.2, 0], [0, 1.4], [0, 4.6], [1.2, 6], [3, 6], [4, 4.9]]],
  D: [[[0, 6], [0, 0]], [[0, 0], [2.2, 0], [4, 1.7], [4, 4.3], [2.2, 6], [0, 6]]],
  E: [[[4, 0], [0, 0], [0, 6], [4, 6]], [[0, 3], [3, 3]]],
  F: [[[4, 0], [0, 0], [0, 6]], [[0, 3], [3, 3]]],
  G: [[[4, 1.1], [3, 0], [1.2, 0], [0, 1.4], [0, 4.6], [1.2, 6], [3, 6], [4, 4.9], [4, 3.3], [2.3, 3.3]]],
  H: [[[0, 0], [0, 6]], [[4, 0], [4, 6]], [[0, 3], [4, 3]]],
  I: [[[2, 0], [2, 6]], [[1, 0], [3, 0]], [[1, 6], [3, 6]]],
  J: [[[3.6, 0], [3.6, 4.7], [2.7, 6], [1.2, 6], [0.2, 4.7]]],
  K: [[[0, 0], [0, 6]], [[4, 0], [0, 3.5]], [[1.4, 2.5], [4, 6]]],
  L: [[[0, 0], [0, 6], [4, 6]]],
  M: [[[0, 6], [0, 0], [2, 3.5], [4, 0], [4, 6]]],
  N: [[[0, 6], [0, 0], [4, 6], [4, 0]]],
  O: [[[2, 0], [0.6, 0.7], [0, 2.2], [0, 3.8], [0.6, 5.3], [2, 6], [3.4, 5.3], [4, 3.8], [4, 2.2], [3.4, 0.7], [2, 0]]],
  P: [[[0, 6], [0, 0], [2.8, 0], [4, 1], [4, 2.4], [2.8, 3.4], [0, 3.4]]],
  Q: [[[2, 0], [0.6, 0.7], [0, 2.2], [0, 3.8], [0.6, 5.3], [2, 6], [3.4, 5.3], [4, 3.8], [4, 2.2], [3.4, 0.7], [2, 0]], [[2.5, 4.3], [4.3, 6.3]]],
  R: [[[0, 6], [0, 0], [2.8, 0], [4, 1], [4, 2.4], [2.8, 3.4], [0, 3.4]], [[2, 3.4], [4, 6]]],
  S: [[[4, 1], [3, 0], [1, 0], [0, 1], [0, 2], [1, 3], [3, 3], [4, 4], [4, 5], [3, 6], [1, 6], [0, 5]]],
  T: [[[0, 0], [4, 0]], [[2, 0], [2, 6]]],
  U: [[[0, 0], [0, 4.5], [1, 6], [3, 6], [4, 4.5], [4, 0]]],
  V: [[[0, 0], [2, 6], [4, 0]]],
  W: [[[0, 0], [1, 6], [2, 2.5], [3, 6], [4, 0]]],
  X: [[[0, 0], [4, 6]], [[4, 0], [0, 6]]],
  Y: [[[0, 0], [2, 3], [4, 0]], [[2, 3], [2, 6]]],
  Z: [[[0, 0], [4, 0], [0, 6], [4, 6]]],
  0: [[[2, 0], [0.8, 0.7], [0.3, 2.2], [0.3, 3.8], [0.8, 5.3], [2, 6], [3.2, 5.3], [3.7, 3.8], [3.7, 2.2], [3.2, 0.7], [2, 0]]],
  1: [[[1, 1.3], [2.2, 0], [2.2, 6]], [[1, 6], [3.4, 6]]],
  2: [[[0, 1.3], [1, 0], [3, 0], [4, 1.3], [3.6, 2.8], [0, 6]], [[0, 6], [4, 6]]],
  3: [[[0, 0.8], [1, 0], [3, 0], [4, 1], [4, 2], [3, 3], [1.6, 3]], [[3, 3], [4, 4], [4, 5], [3, 6], [1, 6], [0, 5.2]]],
  4: [[[3, 6], [3, 0], [0, 4], [4, 4]]],
  5: [[[4, 0], [0.4, 0], [0.2, 2.6]], [[0.2, 2.6], [2.6, 2.4], [4, 3.5], [4, 4.8], [3, 6], [1, 6], [0, 5]]],
  6: [[[3.6, 0.4], [2, 0], [0.6, 1.3], [0, 3], [0, 4.8], [1, 6], [3, 6], [4, 4.8], [4, 3.8], [3, 2.8], [1, 2.8], [0, 3.8]]],
  7: [[[0, 0], [4, 0], [1.6, 6]]],
  8: [[[2, 3], [0.6, 2.2], [0.4, 1], [1.2, 0], [2.8, 0], [3.6, 1], [3.4, 2.2], [2, 3], [0.4, 3.9], [0, 5], [1, 6], [3, 6], [4, 5], [3.6, 3.9], [2, 3]]],
  9: [[[4, 2.4], [3, 3.4], [1, 3.4], [0, 2.4], [0, 1.2], [1, 0], [3, 0], [4, 1.2], [4, 3], [3.4, 4.8], [2, 6], [0.6, 5.8]]],
  ".": [[[1.9, 5.5], [2.2, 6]]],
  ",": [[[2.1, 5.3], [1.5, 6.9]]],
  "!": [[[2, 0], [2, 4.1]], [[1.9, 5.6], [2.1, 6]]],
  "?": [[[0.4, 1.3], [1.4, 0], [2.8, 0], [3.8, 1.2], [3.5, 2.5], [2, 3.4], [2, 4.3]], [[1.9, 5.6], [2.1, 6]]],
  "-": [[[0.8, 3.2], [3.2, 3.2]]],
  "'": [[[2.1, 0], [1.8, 1.5]]],
  ":": [[[1.9, 1.8], [2.1, 2.2]], [[1.9, 5.2], [2.1, 5.6]]],
  "[": [[[2.8, -0.5], [1.3, -0.5], [1.3, 6.5], [2.8, 6.5]]],
  "]": [[[1.2, -0.5], [2.7, -0.5], [2.7, 6.5], [1.2, 6.5]]],
};

export const slim = ".,!':", thin = "I1";
export const advance = ch => ch === " " ? 3.2 : slim.includes(ch) ? 2.4 : thin.includes(ch) ? 3.5 : "MW".includes(ch) ? 5.7 : 5.3;
export const inset = ch => slim.includes(ch) ? -1.3 : thin.includes(ch) ? -0.9 : 0;
export const measure = (text, size) => [...text.toUpperCase()].reduce((w, ch) => w + advance(ch), 0) * size / 6;


/** Break words into rows no wider than `room`, keeping the rows near the same length. */
export function wrap(text, size, room) {
  const words = text.split(" "), rows = [];
  let row = "";
  for (const word of words) {
    const next = row ? row + " " + word : word;
    if (row && measure(next, size) > room) { rows.push(row); row = word; }
    else row = next;
  }
  if (row) rows.push(row);
  if (rows.length === 2) {
    let best = rows, gap = Math.abs(measure(rows[0], size) - measure(rows[1], size));
    for (let i = 1; i < words.length; i++) {
      const a = words.slice(0, i).join(" "), b = words.slice(i).join(" ");
      const d = Math.abs(measure(a, size) - measure(b, size));
      if (Math.max(measure(a, size), measure(b, size)) <= room && d < gap) { best = [a, b]; gap = d; }
    }
    return best;
  }
  return rows;
}

/**
 * The pen strokes of a line of text: [{ n, pts, round }], n counting letters.
 * `y` is the baseline. `jolt(n)` may return [dx, dy, turn] to knock a letter
 * about, which is how a title gets its bounce.
 */
export function strokes(text, x, y, size, { align, track = 1, jolt } = {}) {
  const unit = size / 6, out = [];
  let pen = x - (align === "center" ? measure(text, size) * track / 2 : 0), n = 0;
  for (const ch of text.toUpperCase()) {
    const [dx, dy, turn] = jolt?.(n) || [0, 0, 0], c = Math.cos(turn), s = Math.sin(turn);
    for (const stroke of glyphs[ch] || []) out.push({
      n, round: round.has(ch) && stroke.length > 3,
      pts: stroke.map(([u, v]) => {
        const lx = (u + inset(ch) - 2) * unit, ly = (v - 3) * unit;
        return [pen + 2 * unit + dx + lx * c - ly * s, y - 3 * unit + dy + lx * s + ly * c];
      }),
    });
    pen += advance(ch) * unit * track;
    n++;
  }
  return out;
}
