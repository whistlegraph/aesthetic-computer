import { model, smallGlyphs, textGlyphs } from './paint.mjs';
import { callHeat, COUNT_MAX } from './trick-calls.mjs';
import { letterFor } from './tramp-alphabet.mjs';
import { animalSprite } from './tramp-animals.mjs';

const SUP = '⁰¹²³⁴⁵⁶⁷⁸⁹';
const sup = k => String(k).replace(/\d/g, d => SUP[d]);
const signed = k => (k ? (k > 0 ? '+' : '−') + Math.abs(k) : '');
const FIB = [1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233, 377, 610, 987];
const FACT = [1, 1, 2, 6, 24, 120, 720];
const unique = list => list.filter((way, i) => list.findIndex(other => other[1] === way[1]) === i);

// 🪜 The streak at which each style of math first shows. The very first
// bounce is already worked out two ways, and the notation arrives a little at
// a time over the single digits, so a bouncer picks it up by eye: every
// expression stands beside its answer, and beads count it out.
export const LEVELS = {
  sum: 1, times: 1, minus: 1, square: 1, fact: 1, work: 1, power: 1,
  div: 2, fib: 2, root: 2,
  frac: 3, sigma: 3, squares: 3,
  cube: 4, run: 4, place: 4,
};

// Every way this file knows to reach n, as [style, expression]. `plain` ones
// suit any number. A `show` one is exact and rare: the number is a square, a
// cube, a higher power, a factorial, a Fibonacci or a triangular number.
// a/b is drawn as a stacked fraction and Σk as the sum of 1 to k.
function ways(n) {
  const plain = [], show = [];
  let factor = Math.min(12, Math.floor(Math.sqrt(n)));
  while (factor > 1 && n % factor) factor--;
  if (factor > 1 || n < 4) plain.push(['times', factor + '×' + n / factor]);
  plain.push(['sum', Math.floor(n / 2) + '+' + Math.ceil(n / 2)]);
  // Step back from the next ten, or from the next five when that is nearer.
  const back = n % 10 > 5 ? 10 - n % 10 : 5 - n % 5;
  plain.push(['minus', (n + back) + '−' + back]);
  const share = 2 + n % 4, parts = 2 + (n + 1) % 3;
  plain.push(['div', n * share + '÷' + share], ['frac', n * parts + '/' + parts]);
  const fib = FIB.lastIndexOf(n);
  if (fib > 1) show.push(['fib', FIB[fib - 2] + '+' + FIB[fib - 1]]);
  if (n > 20 && n % 10) plain.push(['place', (n - n % 10) + '+' + n % 10]);
  if (n > 100 && n % 100 > 9) plain.push(['place', (n - n % 100) + '+' + n % 100]);
  if (n % 3 === 0 && n > 5) plain.push(['run', [n / 3 - 1, n / 3, n / 3 + 1].join('+')]);
  // Alternate which side of a square we land on as the streak climbs.
  const root = n % 2 ? Math.floor(Math.sqrt(n)) : Math.ceil(Math.sqrt(n));
  (root ** 2 === n ? show : plain).push(['square', root + '²' + signed(n - root ** 2)]);
  const cube = Math.round(Math.cbrt(n));
  if (cube ** 3 === n) show.push(['cube', cube + '³']);
  else if (cube > 1 && Math.abs(n - cube ** 3) < 10) plain.push(['cube', cube + '³' + signed(n - cube ** 3)]);
  for (let base = 2; base < 6; base++) {
    for (let power = 4, value = base ** 4; value <= n; value *= base, power++) {
      if (value === n) show.push(['power', base + sup(power)]);
    }
  }
  // Nothing doubled is one, and doubled once is two.
  if (n < 3) show.push(['power', '2' + sup(n - 1)]);
  const two = Math.round(Math.log2(n)), off = n - 2 ** two;
  if (two > 3 && off && Math.abs(off) < 4) plain.push(['power', '2' + sup(two) + signed(off)]);
  // n = (a−b)(a+b) for the closest pair of factors that share a parity.
  for (let d = Math.floor(Math.sqrt(n)); d > 0; d--) {
    const e = n / d;
    if (n % d || e === d || (e - d) % 2) continue;
    plain.push(['squares', (e + d) / 2 + '²−' + (e - d) / 2 + '²']);
    break;
  }
  if (n < 100) plain.push(['root', '√' + n * n]);
  if (n < 22) plain.push(['root', '∛' + n ** 3]);
  // A factorial is written out beside itself: 4! = 4×3×2×1.
  const whole = FACT.indexOf(n, 2);
  if (whole > 1) plain.push(['work', Array.from({ length: whole }, (_, i) => whole - i).join('×')]);
  if (n === 1) show.push(['fact', '0!']);
  for (let k = 2; k < FACT.length; k++) {
    const rest = n - FACT[k];
    if (!rest) show.push(['fact', k + '!']);
    else if (Math.abs(rest) < 2 * k) plain.push(['fact', k + '!' + signed(rest)]);
  }
  const steps = (Math.sqrt(8 * n + 1) - 1) / 2;
  if (steps === 4) show.push(['run', '1+2+3+4']);
  else if (Number.isInteger(steps) && steps > 1) show.push(['sigma', 'Σ' + steps]);
  const met = list => list.filter(way => n >= LEVELS[way[0]]);
  return { plain: met(plain), show: unique(met(show)) };
}

// Both sides share the big number as their answer, each by a different style
// of math. A show-off goes on the right. The streak turns through the rest,
// so no two counts in a row are worked out the same way.
function pick(n, room, before) {
  const { plain, show } = ways(n);
  const fits = list => list.filter(way => bounceSpan(way[1]) <= room);
  const stars = fits(show), work = fits(plain).find(way => way[0] === 'work');
  const pool = fits(plain).filter(way => way !== work);
  const take = (turn, not, nor) => {
    const rest = pool.filter(way => !not || (way[1] !== not[1] && way[0] !== not[0] && way[0] !== nor));
    return rest[turn % rest.length];
  };
  const right = stars[n % stars.length] || take(n * 3 + 1);
  let left = right && (right[0] === 'fact' && work || take(n, right));
  if (left && before && left[0] === before[0][0] && right[0] === before[1][0]) left = take(n, right, left[0]) || left;
  return left ? [left, right] : null;
}
// → [[style, expression], [style, expression]], or null where nothing fits.
// `room` is the width to fit in, in pixels of the small face (bounceSpan).
const told = new Map();
export function bounceMath(n, room = 35) {
  if (!(n >= 1 && n <= COUNT_MAX)) return null;
  let row = told.get(room);
  if (!row) told.set(room, row = []);
  while (row.length <= n) row.push(row.length ? pick(row.length, room, row.at(-1)) : null);
  return row[n];
}
export const bounceEquations = (n, room) => bounceMath(n, room)?.map(way => way[1]) || null;

// Seven columns, nine rows. A two-pixel stroke leaves room for the light
// travelling up the face, even when the number squashes against the mat.
const digits = [
  [62,127,99,99,99,99,99,127,62],
  [12,28,60,12,12,12,12,62,62],
  [62,127,99,3,14,56,96,127,127],
  [126,127,3,3,30,3,3,127,126],
  [6,14,30,54,102,127,127,6,6],
  [127,127,96,126,127,3,3,127,126],
  [30,62,96,126,127,99,99,127,62],
  [127,127,3,6,12,24,24,24,24],
  [62,127,99,99,62,99,99,127,62],
  [62,127,99,99,127,63,3,62,60],
];
// The same seven-by-nine face as the numbers, with a wide stem so the
// moving reflection still reads as the rider presses the cloth.
const capitals = {
  A:[28,62,119,99,99,127,127,99,99], B:[126,127,99,99,126,99,99,127,126],
  C:[31,63,112,96,96,96,112,63,31], D:[124,126,103,99,99,99,103,126,124],
  E:[127,127,96,96,126,96,96,127,127], F:[127,127,96,96,126,126,96,96,96],
  G:[62,127,99,96,111,103,99,127,62], H:[99,99,99,127,127,99,99,99,99],
  I:[126,126,24,24,24,24,24,126,126], J:[63,63,6,6,6,6,102,126,60],
  K:[99,103,110,124,120,124,110,103,99], L:[96,96,96,96,96,96,96,127,127],
  M:[99,119,127,127,107,99,99,99,99], N:[99,99,115,123,127,111,103,99,99],
  O:[62,127,99,99,99,99,99,127,62], P:[126,127,99,99,127,126,96,96,96],
  Q:[62,127,99,99,99,107,110,62,7], R:[126,127,99,99,126,124,110,103,99],
  S:[63,127,96,112,62,7,3,127,126], T:[127,127,28,28,28,28,28,28,28],
  U:[99,99,99,99,99,99,99,127,62], V:[99,99,99,99,99,119,54,62,28],
  W:[99,99,99,99,107,107,127,119,99], X:[99,99,119,62,28,62,119,99,99],
  Y:[99,99,99,119,62,28,28,28,28], Z:[127,127,7,14,28,56,112,127,127],
};
// 🔤 The count changes typeface every second bounce. A liquid-crystal face
// is built from its seven segments: top, upper left and right, middle, lower
// left and right, bottom.
const segments = [0b1110111, 0b0010010, 0b1011101, 0b1011011, 0b0111010, 0b1101011, 0b1101111, 0b1010010, 0b1111111, 0b1111011];
const crystal = segments.map(lit => Array.from({ length: 9 }, (_, row) => {
  const bar = row % 4 === 0 && lit & (64 >> row / 4 * 3) ? 62 : 0;
  const side = row % 4 ? (lit & (row < 4 ? 32 : 4) ? 96 : 0) | (lit & (row < 4 ? 16 : 2) ? 3 : 0) : 0;
  return bar | side;
}));
// `lean` is how far a row stands to the right of the one beneath its foot,
// in columns from 0 to 1. `dots` draws each pixel apart, as lamps.
const faces = [
  { bits: digits, lean: r => (8 - r) / 8 },
  { bits: crystal, lean: () => .5 },
  { bits: digits, lean: r => (8 - r) / 8, dots: true },
  { bits: digits, lean: (r, i) => (1 + Math.sin(r * 1.1 + i * 2)) / 2 },
  { bits: crystal, lean: r => (8 - r) / 8, dots: true },
];
const outline = 0x140e30, pink = 0xff60b5, mint = 0x64ffe0, gold = 0xffea68, white = 0xffffff;
const sparkColors = [gold, mint, pink, white];
const ramps = [
  [0xedffff, 0x79ffef, 0x3eeed1, 0x24c4fb, 0x3471dc],
  [0xfffbd9, 0xffef62, 0xffc346, 0xff8243, 0xe93d66],
  [0xfff1fc, 0xffa8eb, 0xff67cb, 0xfc4197, 0xa62bdd],
  [0xffffc5, 0xffed54, 0xff9841, 0xff5283, 0xda37d6],
];
const alphabetRamps = [...ramps.slice(0,3),[0xffffef,0xe7ff83,0xabff42,0x42ed9d,0x39cfee]];
export function letterFace(letter) {
  return {bits:capitals[letter],ramp:alphabetRamps[(letter.charCodeAt(0)-65)%4]};
}
// 🎨 Each style of math has its own colours and its own way of arriving.
// `terms` colours the numbers of an expression in turn, `sign` the operators
// between them, `mark` whatever is done to a number (a power, a root, a !).
// hop: each glyph jumps in.   drop: each falls into place.
// roll: digits spin like a counter and settle.   wave: a ripple runs along.
const themes = {
  times:   { terms: [mint, 0x58a8ff], sign: pink, mark: gold, enter: 'hop' },
  sum:     { terms: [gold, 0xffa24a], sign: mint, mark: white, enter: 'drop' },
  minus:   { terms: [0xff9d8a, 0xffd9a0], sign: 0x7fd8ff, mark: white, enter: 'drop' },
  div:     { terms: [0xa9b8ff, 0x6fe0ff], sign: gold, mark: white, enter: 'roll' },
  frac:    { terms: [0x6fe0ff, 0xffb0e0], sign: gold, mark: white, enter: 'roll' },
  sigma:   { terms: [gold, pink], sign: mint, mark: 0xff9bd3, enter: 'roll' },
  place:   { terms: [0x8cf0ff, 0xb9ff8a], sign: pink, mark: white, enter: 'roll' },
  run:     { terms: [pink, gold, mint, 0x8db4ff], sign: 0xc8a0ff, mark: white, enter: 'wave' },
  fib:     { terms: [0xffc346, 0xff8243], sign: 0x9dff6e, mark: white, enter: 'wave' },
  square:  { terms: [0xd0acff, 0xff9bd3], sign: mint, mark: gold, enter: 'hop' },
  squares: { terms: [0xff9bd3, 0x9db4ff], sign: gold, mark: mint, enter: 'wave' },
  cube:    { terms: [0xff8fd0, 0xffd485], sign: mint, mark: 0x9dff6e, enter: 'drop' },
  power:   { terms: [0x9dff6e, 0xe8ff7a], sign: pink, mark: 0x6fe0ff, enter: 'roll' },
  root:    { terms: [0x7dffb0, 0x7dffb0], sign: pink, mark: gold, enter: 'roll' },
  fact:    { terms: [0xff7088, 0xffc0a0], sign: mint, mark: gold, enter: 'hop' },
  work:    { terms: [0xff7088, 0xffc0a0, gold, mint, 0x8db4ff], sign: pink, mark: gold, enter: 'drop' },
};

// HUD coordinates are measured from the upper left, in whole game pixels.
const pixels = (rect, W, H) => (x, y, w, h, color, depth = 0) =>
  rect(W / 2 - x - w, H / 2 - y - h, depth * .000001, w, h, color);

// Three columns, five rows: the raised digits of a power.
const raised = [
  [7,5,5,5,7], [2,6,2,2,7], [7,1,7,4,7], [7,1,7,1,7], [5,5,7,1,1],
  [7,4,7,1,7], [7,4,7,5,7], [7,1,1,1,1], [7,5,7,5,7], [7,5,7,1,7],
];
// ✏️ Real mathematical signs, which neither typeface carries, as [column,
// row, width, height] strokes: the small face first, then font_1.
const signs = {
  '×': [[[0,2,1,1], [2,2,1,1], [1,3,1,1], [0,4,1,1], [2,4,1,1]],
    [[0,1,1,1], [4,1,1,1], [1,2,1,1], [3,2,1,1], [2,3,1,1], [1,4,1,1], [3,4,1,1], [0,5,1,1], [4,5,1,1]]],
  '÷': [[[0,3,3,1], [1,1,1,1], [1,5,1,1]], [[0,3,5,1], [2,1,1,1], [2,5,1,1]]],
  '−': [[[0,3,3,1]], [[0,3,5,1]]],
  // The radical's bar starts here and runs on over the digits it covers.
  '√': [[[2,-2,2,1], [2,-1,1,6], [1,5,1,2], [0,3,1,2]],
    [[4,-2,3,1], [4,-1,1,5], [3,4,1,3], [2,4,1,2], [1,3,1,2], [0,3,1,1]]],
  'Σ': [[[0,0,3,1], [0,1,1,2], [1,3,1,1], [0,4,1,2], [0,6,3,1]],
    [[0,0,5,1], [4,1,1,1], [1,1,1,1], [2,2,1,1], [3,3,1,1], [2,4,1,1], [1,5,1,1], [4,5,1,1], [0,6,5,1]]],
};
// A glyph as strokes in its cell: seven rows from the top, in font_1 or,
// when `compact`, MatrixChunky8.
const strokeCache = new Map();
// Extra phonetic glyphs for the AC face. High bit on the left.
const ipa = {
  'æ':[0,0,54,9,63,72,55], 'ɛ':[0,0,15,16,14,16,15],
  'ɑ':[0,0,15,17,17,17,15], 'ʌ':[0,0,4,10,10,17,17],
  'ɪ':[0,0,14,4,4,4,14], 'ʊ':[0,0,27,17,17,17,14],
  'ɡ':[0,0,15,17,17,17,15,1,14], 'ŋ':[0,0,30,17,17,17,17,1,6],
  'ʒ':[0,0,31,2,4,2,1,17,14],
  'ʃ':[3,4,4,4,4,4,4,4,24], 'ə':[0,0,14,1,31,17,14],
  'ɝ':[0,0,13,18,12,16,15], 'ɚ':[0,0,13,2,30,18,12],
};
function strokes(ch, compact) {
  const id = ch + Number(compact);
  let made = strokeCache.get(id);
  if (made) return made;
  made = [];
  const power = SUP.indexOf(ch);
  if (ipa[ch]) {
    const mask = ch==='æ' ? 64 : 16;
    ipa[ch].forEach((bits,row)=>{
      for (let col=0;mask>>col;col++) if (bits & (mask>>col)) made.push([col,row,1,1]);
    });
  } else if (power >= 0) {
    raised[power].forEach((bits, row) => {
      for (let col = 0; col < 3; col++) if (bits & (4 >> col)) made.push([col, row - 2, 1, 1]);
    });
  } else if (signs[ch]) made = signs[ch][compact ? 0 : 1];
  else {
    const faces = compact ? smallGlyphs[ch].rects : textGlyphs[ch];
    for (const f of faces) made.push([f.left, Number(compact) - f.y - f.h, f.right - f.left, f.h]);
  }
  strokeCache.set(id, made);
  return made;
}

// 📐 An expression as cells of notation. Most are one glyph. A fraction
// stacks its two numbers over a bar, Σ carries its limits above and below,
// a root's bar runs over its digits and a cube root wears a small 3.
function cells(line) {
  const out = [];
  let under = false, term = 0;
  const parts = /^(=?)(?:(\d+)\/(\d+)|Σ(\d+))?(.*)$/u.exec(line);
  if (parts[1]) out.push({ ch: '=', sign: true });
  if (parts[2]) out.push({ frac: [parts[2], parts[3]] });
  if (parts[4]) out.push({ sigma: parts[4] }, { ch: 'k', sign: true });
  for (const ch of parts[5]) {
    const digit = /\d/.test(ch), root = ch === '√' || ch === '∛';
    if (under && !digit) out.at(-1).last = true;
    under = root || (under && digit);
    if (!digit && !root && ch !== '=' && ch !== '!' && !SUP.includes(ch)) term++;
    out.push(root ? { ch: '√', index: ch === '∛', sign: true } : { ch, term, under: under && digit, sign: !digit });
  }
  if (under) out.at(-1).last = true;
  return out;
}
// How far a cell moves the pen and how wide its ink is, in font pixels.
function reach(cell, compact) {
  const glyph = compact ? 3 : 5, gap = compact ? 1 : 2;
  const ink = cell.frac ? Math.max(cell.frac[0].length, cell.frac[1].length) * 4 - 1
    : cell.sigma ? Math.max(glyph, cell.sigma.length * 4 - 1)
    : cell.index ? glyph + 3 : glyph;
  return { ink, advance: ink + gap };
}
const span = (list, compact) => list.reduce((w, cell) => w + reach(cell, compact).advance, -(compact ? 1 : 2));
// The width of an expression in pixels of the small face at scale one.
export const bounceSpan = line => span(cells(line), true);

// 🧮 The same quantity counted out in beads: an array for a product, a
// square for a square, a staircase for a run of numbers, ten to a row for a
// sum. A bead taken away or shared out to someone else is a ghost.
// → { cols, rows, beads: [[column, row, 0 | 1 | 'ghost', order 0…1]] } or null.
function picture(style, text, n) {
  const [a, b = 0, c] = text.match(/\d+/g).map(Number), beads = [];
  // A difference of squares can need far more beads than its answer.
  // Reject oversized pictures before building the grid or spreading it into Math.max.
  const maxCols = 24, maxRows = 14;
  if (n > maxCols * maxRows || (style === 'squares' && a > maxRows)) return null;
  const grid = (rows, cols, ink, left = 0) => {
    for (let r = 0; r < rows; r++) for (let q = 0; q < cols; q++) beads.push([left + q, r, ink(r, q), r / rows]);
  };
  const frame = (count, ink) => {
    const wide = count > 10 ? 10 : 5;
    for (let i = 0; i < count; i++) beads.push([i % wide, Math.floor(i / wide), ink(i), i / count]);
  };
  const stairs = rows => rows.forEach((len, r) => {
    for (let q = 0; q < len; q++) beads.push([q, r, r % 2, r / rows.length]);
  });
  const less = text.includes('−');
  if (style === 'times') grid(a, b, r => r % 2);
  else if ((style === 'sum' || style === 'fib') && b < 13) stairs([a, b]);
  else if (style === 'sum' || style === 'fib' || style === 'place') frame(n, i => Number(i >= a));
  else if (style === 'minus') frame(a, i => (i < n ? 0 : 'ghost'));
  else if (style === 'run') stairs(c ? text.split('+').map(Number) : []);
  else if (style === 'sigma') stairs(Array.from({ length: a }, (_, i) => i + 1));
  else if (style === 'div' || style === 'frac') grid(b, n, r => (r ? 'ghost' : 0));
  // A root is the side of its square, or the edge of its cube cut in slices.
  else if (style === 'root' && text[0] === '√') grid(n, n, r => Number(!r));
  else if (style === 'root') for (let i = 0; i < n; i++) grid(n, n, r => Number(!r && !i), i * (n + 1));
  else if (style === 'fact' || style === 'work') {
    // The work of k!: a pair, three of those side by side for 3!, four such
    // blocks for 4! and five rows of them for 5!, landing a group at a time.
    const k = style === 'work' ? a : Number(text[0]), rest = style === 'work' ? 0 : less ? -b : b;
    const blocks = k > 3 ? k > 4 ? 20 : 4 : 1, total = FACT[k] ?? 999;
    for (let i = 0; i < total && k < 6; i++) {
      const block = Math.floor(i / 6), q = Math.floor(i % 6 / 2), r = i % 2;
      const at = k < 3 ? [0, i] : [block % 4 * 4 + q, Math.floor(block / 4) * 3 + r];
      beads.push([...at, i >= total + rest ? 'ghost' : k < 4 ? q % 2 : (block + Math.floor(block / 4)) % 2, block / blocks]);
    }
    const foot = beads.length ? 2 + Math.max(...beads.map(bead => bead[1])) : 0;
    for (let i = 0; i < rest && beads.length; i++) beads.push([i, foot, 1, 1]);
  }
  else if (style === 'squares') grid(a, a, (r, q) => (r < b && q < b ? 'ghost' : 0));
  else if (style === 'cube' && !b) for (let i = 0; i < a; i++) grid(a, a, () => i % 2, i * (a + 1));
  else if (style === 'square') {
    grid(a, a, (r, q) => (less && r * a + q >= n ? 'ghost' : 0));
    if (!less) for (let i = 0; i < b; i++) beads.push([i % a, a + Math.floor(i / a), 1, 1]);
  }
  const cols = 1 + Math.max(...beads.map(bead => bead[0])), rows = 1 + Math.max(...beads.map(bead => bead[1]));
  if (!beads.length || cols > maxCols || rows > maxRows) return null;
  return { cols, rows, beads };
}
const ghost = 0x6a5a9c;

// One expression beside the count, drawn again each frame of the bounce.
// It writes itself out in reading order as the rider leaves the mat, each
// cell flashing as it lands, while its beads drop into place; a light walks
// along it on the way down, as the ghosts blink, and it sinks with the count
// when the mat is pressed. `edge` is the side nearest the count and `dir`
// which way from there the expression runs (-1 left, 1 right).
function expression(line, style, n, edge, dir, cy, s, compact, available, radius, W, H) {
  const theme = themes[style], list = cells(line);
  const width = span(list, compact) * s, x = dir < 0 ? edge - width : edge;
  const top = cy - Math.floor(7 * s / 2), gap = compact ? 1 : 2;
  const tone = k => theme.terms[k % theme.terms.length];
  // Colour the numbers of the expression in turn, and lay the cells out.
  let pen = 0, low = 6;
  for (const cell of list) {
    cell.at = pen;
    cell.ink = cell.ch === '=' ? gold : cell.frac || cell.sigma || cell.ch === 'k' ? theme.sign
      : !cell.sign ? tone(cell.term) : cell.ch === '√' || cell.ch === '!' || SUP.includes(cell.ch) ? theme.mark : theme.sign;
    if (cell.frac || cell.sigma) low = 12;
    pen += reach(cell, compact).advance;
  }
  const digits = (out, text, col, row, ink, spin, small) => {
    for (const d of text) {
      for (const [q, r, w, h] of strokes(String((+d + spin) % 10), small)) out(col + q, row + r, w, h, ink);
      col += small ? 4 : 7;
    }
  };
  // The strokes of one cell, with its digits turned on by `spin`.
  function write(cell, out, spin) {
    const { ink, advance } = reach(cell, compact);
    if (cell.frac) {
      const [over, by] = cell.frac;
      digits(out, over, (ink + 1 - over.length * 4) >> 1, -5, tone(0), spin, true);
      out(0, 3, ink, 1, cell.ink);
      digits(out, by, (ink + 1 - by.length * 4) >> 1, 5, tone(1), spin, true);
    } else if (cell.sigma) {
      const glyph = compact ? 3 : 5, bound = col => (ink + 1 - col * 4) >> 1;
      for (const [q, r, w, h] of strokes('Σ', compact)) out(((ink - glyph) >> 1) + q, r, w, h, theme.mark);
      [...cell.sigma].forEach((d, i) => {
        for (const [q, r] of strokes(SUP[(+d + spin) % 10], true)) out(bound(cell.sigma.length) + i * 4 + q, r - 4, 1, 1, tone(0));
      });
      for (const [q, r] of strokes(SUP[1], true)) out(bound(1) + q, r + 10, 1, 1, tone(1));
    } else if (cell.ch === '√') {
      const shift = cell.index ? 3 : 0;
      if (shift) for (const [q, r] of strokes(SUP[3], true)) out(q, r - 1, 1, 1, tone(1));
      for (const [q, r, w, h] of strokes('√', compact)) out(shift + q, r, w, h, cell.ink);
    } else {
      const ch = spin && !cell.sign ? String((+cell.ch + spin) % 10) : cell.ch;
      for (const [q, r, w, h] of strokes(ch, compact)) out(q, r, w, h, cell.ink);
      if (cell.under) out(0, -2, cell.last ? ink : advance, 1, theme.mark);
    }
  }
  // Beads go outboard of the expression where there is room, else beneath it.
  const art = picture(style, line.replace(/=/g, ''), n);
  let beads = null;
  for (let p = 2 * s + 1; art && !beads && p > 1; p--) {
    const w = art.cols * p - 1, h = art.rows * p - 1, off = width + 3 * s;
    const under = top + (low + 1) * s + 4;
    if (off + w + 2 <= available && h + 4 <= 2 * radius) beads = { p, x: dir < 0 ? x - 3 * s - w : x + off, y: cy - (h >> 1) };
    else if (w + 2 <= available && under + h + s + 2 <= cy + radius + 4) beads = { p, x: dir < 0 ? edge - w : edge, y: under };
  }
  function draw(rect, beat, still) {
    const box = pixels(rect, W, H), t = beat.progress;
    const rise = !still && beat.phase === 'rise', fall = !still && beat.phase === 'fall';
    const sink = !still && beat.phase === 'compress' ? Math.round(t * t * s) : 0;
    const lit = fall ? Math.floor(t * (list.length + 6)) - 3 : -1;
    for (let i = 0; i < list.length; i++) {
      const cell = list[i];
      let flash = i === lit, dy = sink, spin = 0;
      if (rise) {
        const at = (t - i * .045) / .2;
        if (at < 0) break;
        const left = 1 - at;
        flash = left <= 0 && at < 1.5;
        if (left > 0) {
          if (theme.enter === 'hop') dy = -Math.round(Math.sin(Math.PI * at) * 2 * s);
          else if (theme.enter === 'drop') dy = -Math.round(left * left * 3 * s);
          else if (theme.enter === 'wave') dy = Math.round(Math.sin(at * 9) * left * 2 * s);
          else spin = Math.ceil(left * 5) * (i + 3);
        }
      }
      write(cell, (col, row, w, h, ink) => {
        const left = x + (cell.at + col) * s, y = top + dy + row * s;
        box(left - 1, y - 1, w * s + 2, h * s + 3, outline, 2);
        box(left, y, w * s, h * s, flash ? white : ink);
      }, spin);
    }
    if (!beads) return;
    const { p } = beads, size = Math.max(1, p - 1);
    for (const [col, row, kind, order] of art.beads) {
      // Each bead falls the last of its way as its turn comes up.
      const at = rise ? (t * 1.4 - order * .8) / .15 : 1;
      if (at < 0 || (kind === 'ghost' && fall && Math.floor(t * 8) % 2)) continue;
      const drop = at < 1 ? Math.round((1 - at) ** 2 * 2 * p) : 0;
      const left = beads.x + col * p, y = beads.y + row * p + sink - drop;
      box(left - 1, y - 1, size + 2, size + 2, outline, 2);
      box(left, y, size, size, at < 1 ? white : kind === 'ghost' ? ghost : tone(kind));
    }
  }
  const bounds = { x: x - 1, y: top - 1, w: width + 2, h: 7 * s + 3 };
  if (beads) {
    const right = Math.max(bounds.x + bounds.w, beads.x + art.cols * beads.p), foot = Math.max(bounds.y + bounds.h, beads.y + art.rows * beads.p);
    bounds.x = Math.min(bounds.x, beads.x - 1);
    bounds.y = Math.min(bounds.y, beads.y - 1);
    bounds.w = right - bounds.x;
    bounds.h = foot - bounds.y;
  }
  return { style, line, draw, bounds, beads: beads && art.beads.length };
}

// Keep the spark shower inside the space between the count and its expressions.
// Its age comes entirely from the flight, including after reconciliation.
function sparks(box, cx, cy, half, pad, h, heat, age) {
  const size = Math.max(1, Math.round(h / 24));
  const reach = Math.max(0, pad - 2 * size - 1);
  for (const side of [-1, 1]) {
    for (let i = 0; i < 2 + heat * 2; i++) {
      const t = (age - i * .035) / (.54 + (i % 3) * .14);
      if (t < 0 || t >= 1) continue;
      const x = cx + side * (half + Math.round(reach * (1 - (1 - t) ** 2)));
      const y = cy + Math.round(h * (.32 - ((i * 5 + side + 8) % 9) * .08 - .82 * t + .96 * t * t));
      const ink = sparkColors[i % sparkColors.length], r = Math.round(size * (1 - t));
      if (i % 3 === 0 && r) {
        box(x - 2 * r, y, 4 * r + 1, 1, ink);
        box(x, y - 2 * r, 1, 4 * r + 1, ink);
        box(x, y, 1, 1, white);
      } else {
        box(x - r, y - r, 1 + r * 2, 1 + r * 2, ink);
      }
    }
  }
}

// Write the word and its pronunciation in the same order. Matching ink
// joins the sound to its spelling, even when one takes more space.
function exampleSide(example, edge, dir, cy, h, available, W, H, animal) {
  const accent = dir<0 ? gold : mint;
  function row(text, mark, phonetic, last=example.last) {
    const cells = [];
    let pen = 0;
    for (const [i,ch] of [...text].entries()) {
      const shapes = strokes(ch,false);
      const left = Math.min(...shapes.map(s=>s[0])), right = Math.max(...shapes.map(s=>s[0]+s[2]));
      const index = i-Number(phonetic), focus = last ? index>=mark : index<mark;
      cells.push({shapes, x:pen-left, ink:ch==='/' ? 0xcac8f7 : focus ? accent : white});
      pen += right-left+1;
    }
    const width = pen-1;
    const s = Math.min(Math.max(1,Math.round(h/(phonetic?19:14))),Math.floor((available-2)/width));
    return {cells,s,w:s*width};
  }
  const word = row(example.word,example.letters,false);
  let ipa = example.phones;
  let phones = row('/'+ipa+'/',example.sound,true);
  if (!phones.s) {
    // On the narrowest displays keep the featured sound under the word.
    ipa = example.last ? ipa.slice(example.sound) : ipa.slice(0,example.sound);
    phones = row('/'+ipa+'/',ipa.length,true,false);
  }
  if (!word.s || !phones.s) return null;
  const width = Math.max(word.w,phones.w);
  let mid = edge+dir*Math.ceil((width+2)/2);
  const gap = 2*word.s+2;
  const top = cy-Math.ceil((word.s*9+gap+phones.s*9)/2);
  const bounds = {x:mid-Math.ceil(width/2)-1,y:top-word.s-1,w:width+2,h:12*word.s+gap+10*phones.s+3};
  // Keep the animal with its word when a high bounce carries the cloth
  // out of the picture. Stack the pair on portrait screens.
  const sprite = example.word===animal && animalSprite(animal);
  let scale, x, foot;
  if (sprite) {
    scale = Math.max(1,Math.round(h/17));
    if (W>H && bounds.w+(sprite.width+3)*scale<=available) {
      const more = (sprite.width+3)*scale;
      x = mid+dir*Math.ceil((width+more)/2);
      foot = cy+Math.floor(sprite.height*scale/2);
      if (dir<0) bounds.x-=more;
      bounds.w+=more;
    } else {
      scale = Math.min(scale,Math.floor((available-1)/sprite.width));
      const wide = sprite.width*scale;
      const extra = Math.max(0,wide-bounds.w);
      mid += dir*Math.ceil(extra/2);
      x = mid;
      foot = bounds.y+bounds.h+(sprite.height+4)*scale;
      bounds.h+=(sprite.height+4)*scale;
      if (dir<0) bounds.x-=extra;
      bounds.w+=extra;
    }
  }
  function draw(rect,beat,still) {
    const box = pixels(rect,W,H);
    const sink = !still && beat.phase==='compress' ? Math.round(beat.progress**2*word.s) : 0;
    if (scale) {
      const t = beat.phase==='rise' ? beat.progress : beat.phase==='fall' ? 1-beat.progress : 0;
      const hop = still ? 0 : Math.round(scale*3*Math.sin(Math.PI*t));
      sprite.draw(box,x,foot-hop,scale,dir<0,sink);
    }
    for (const line of [word,phones]) {
      const {s,w,cells} = line, y = top + (line===phones ? 9*word.s+gap : 0);
      for (const [i,cell] of cells.entries()) {
        const t = !still && beat.phase==='rise' ? (beat.progress-i*.032-(line===phones ? .1 : 0))/.19 : 1;
        if (t<0) continue;
        const dy = sink-(t<1 ? Math.round(Math.sin(t*Math.PI)*s) : 0);
        for (const [x,r,a,b] of cell.shapes) {
          const left=mid-Math.ceil(w/2)+(x+cell.x)*s, row=y+dy+r*s;
          box(left-1,row-1,a*s+2,b*s+3,outline,2);
          box(left,row,a*s,b*s,cell.ink);
        }
      }
    }
  }
  return {style:'alphabet', line:example.word, phones:ipa, bounds, draw};
}

// A plan lasts one takeoff, whether it's a number or a letter.
export function bounceCounter(n, W, H, safeX, alphabet = false) {
  const lesson = alphabet && letterFor(n);
  const value = lesson ? lesson.letter : String(n), heat = callHeat(n), ramp = lesson ? letterFace(value).ramp : ramps[heat];
  const face = lesson ? {bits:capitals,lean:()=>.5} : faces[Math.floor((n - 1) / 2) % faces.length];
  const room = Math.floor(W / 2) - safeX;
  const columns = value.length * 8;
  const size = Math.min(H, W * 1.35, 540);
  const h = Math.max(10, Math.min(Math.round(size * (lesson ? .125 : .06 + .01 * Math.min(n, 8))),
    Math.floor(room * .82 * 9 / columns)));
  const cell = h / 9, pad = Math.ceil(Math.min(h * .55, room * (lesson && room<60 ? .05 : .12)));
  const cx = Math.round(W / 2), radius = Math.ceil(h * .7) + 1;
  // Leave the rider's head and the landing point clear below the words.
  const cy = Math.min(Math.round(H * (lesson ? .215 : .43)), Math.floor(H / 2) - radius - 6);
  const gap = Math.ceil(columns * cell / 2) + pad + 4;
  const sides = [], available = room - gap - 1;
  // Ask only for expressions that fit here in the small face at one pixel.
  const math = !lesson && bounceMath(n, Math.min(35, available - 4));
  if (lesson) {
    for (const [i,example] of lesson.examples.entries()) {
      const dir = i ? 1 : -1;
      const side = exampleSide(example,cx+dir*gap,dir,cy,h,available,W,H,lesson.animal);
      if (side) sides.push(side);
    }
  } else if (math) {
    const left = math[0][1] + '=', right = '=' + math[1][1];
    const widest = compact => Math.max(span(cells(left), compact), span(cells(right), compact));
    // Prefer font_1, then MatrixChunky8 at the same height, before shrinking.
    const scale = Math.min(Math.round(h / 16), Math.floor(available / widest(true)));
    if (scale > 0) {
      const compact = widest(false) * scale > available;
      const side = (line, way, dir) => expression(line, way[0], n, cx + dir * gap, dir, cy, scale, compact, available, radius, W, H);
      sides.push(side(left, math[0], -1), side(right, math[1], 1));
    }
  }
  const prefix = sides.length || lesson ? 0 : 5;
  const half = Math.ceil((columns + prefix) * cell / 2);
  const bounds = { x: cx - half - pad, y: cy - radius, w: 2 * (half + pad), h: radius * 2 };

  function draw(rect, beat, still) {
    const box = pixels(rect, W, H);
    const rise = !still && beat.phase === 'rise';
    const pop = rise ? Math.max(0, 1 - beat.progress * 3) ** 2 : 0;
    const press = !still && beat.phase === 'compress' ? beat.progress ** 2 : 0;
    const height = Math.max(9, Math.round(h * (1 + .14 * pop - .18 * press)));
    const top = cy + Math.floor(h / 2) - height;
    const edge = Math.max(1, Math.round(cell * .52)), drop = Math.round(cell * .75);
    const split = Math.round(pop * cell), lamp = face.dots ? Math.max(1, Math.round(cell * .3)) : 0;
    if (rise && pad > 3) sparks(box, cx, cy, half, pad, h, heat, beat.progress);
    function stripe(x, y, w, tall, ink, shade) {
      if (split) {
        box(x - edge - split, y, w, tall, mint, 5);
        box(x + edge + split, y, w, tall, pink, 5);
      }
      box(x - edge, y - edge, w + edge * 2, tall + edge * 2 + drop, outline, 4);
      box(x, y + drop, w, tall, shade, 3);
      box(x, y, w, tall, ink, 1);
    }
    const col = i => cx - half + Math.round(i * cell);
    const row = i => top + Math.round(i * height / 9);
    if (prefix) {
      // The three axis colours of the Rax X meet in the multiplier.
      for (let r = 0; r < 5; r++) {
        const arm = (c, ink) => stripe(col(.5 + c * .8), row(r + 2),
          Math.ceil(cell), row(r + 3) - row(r + 2), ink, 0x902897);
        arm(r, r === 2 ? 0x61ff87 : 0xff5576);
        if (r !== 2) arm(4 - r, 0x58a8ff);
      }
    }
    // A narrow diagonal reflection travels over the actual strokes.
    const sweep = rise ? beat.progress / .72 : !still && beat.phase === 'fall' ? 1 - beat.progress : -1;
    for (let i = 0; i < value.length; i++) {
      const glyph = face.bits[value[i]];
      const colors = heat === 3 && i < value.length - 1 ? ramps[0] : ramp;
      for (let r = 0; r < 9; r++) {
        const start = prefix + 8 * i + face.lean(r, i);
        const band = Math.floor((r + 1) / 2), y = row(r), full = row(r + 1) - y;
        const shine = col(prefix - 2 + (columns + 8) * sweep - r * .65);
        for (let c = 0; c < 7;) {
          if (!(glyph[r] & (64 >> c))) { c++; continue; }
          const x = col(start + c++);
          while (!face.dots && c < 7 && (glyph[r] & (64 >> c))) c++;
          const end = Math.max(x + 1, col(start + c) - lamp), tall = Math.max(1, full - lamp);
          stripe(x, y, end - x, tall, colors[band], 0x562494);
          if (band && end - x >= edge * 3) box(x, y, edge, tall, colors[band - 1]);
          const glint = Math.max(x, shine), last = Math.min(end, shine + (rise ? 3 : 1) * edge);
          if (last > glint) box(glint, y, last - glint, tall, rise ? white : colors[0]);
        }
      }
    }
  }
  return { n, W, H, safeX, bounds, sides, draw, alphabet, letter:lesson?.letter, face: faces.indexOf(face) };
}
