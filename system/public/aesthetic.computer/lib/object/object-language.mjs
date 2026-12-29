import { read, compile, objectLight } from './object-compiler.mjs';

export const OBJECT_FORMAT = 'oskiewar-object-v1';
const cache = new Map();
const identity = [0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1];
const FADE = 1000; // an ink's red at or over this names a fade (admit `fade`), never a colour
// 🫀 What a body may read of the creature wearing it, besides the clock, and
// the range each can take (for the bounds). The room knows none of these: its
// hit boxes are the body's with every one at rest, so they change how a
// creature looks and never where it can be hit.
//   hit       seconds since a round last landed on it (large when none has)
//   hurt      1 once it has lost half its rounds, else 0
//   speed     metres a second over the ground
//   distance  metres it has come, for a stride that keeps to the ground
//   look      radians its attention is to its left (+) or right (-) of where it faces
//   temper    0 at ease … 1 at the end of its patience
//   voice     0 silent … 1 at the loudest of a call: how far its mouth is open
// And what hangs on it (a loose hide, a belly: the page keeps each on a spring, view.mjs catShown), in radians:
//   sway      how far it has swung to the body's left (+) or right, behind a turn
//   sag       how far it has dropped (-) under a footfall or a landing, or risen (+) after one
//   surge     1 at rest; over it, swung forward as the body stops, and under it, back as the body starts
export const BODY_STATES = Object.freeze({ hit: [0, Infinity], hurt: [0, 1], speed: [0, 40], distance: [0, Infinity], look: [-1.6, 1.6], temper: [0, 1], voice: [0, 1], sway: [-1.6, 1.6], sag: [-1.6, 1.6], surge: [0, 2] });
const STATE_NAMES = Object.keys(BODY_STATES);
// (The shared compiler has no words for the last six: they go to it as six of a figure's it does have. A word left unset is 0 there, and `cock` is 1: so `surge` rests at 1.)
const STATE_WORDS = { look: 'heading', temper: 'lean', voice: 'pitch', sway: 'cylinder', sag: 'spent', surge: 'cock' }, wordOf = (name) => STATE_WORDS[name] || name;
const colors = {
  white: [255, 255, 255],
  black: [0, 0, 0],
  gray: [128, 128, 128],
  red: [255, 0, 0],
  pink: [255, 105, 180],
  cyan: [0, 255, 255],
  yellow: [255, 255, 0],
  blue: [40, 90, 255],
  green: [40, 200, 80],
  orange: [255, 140, 0],
  purple: [150, 70, 220],
  brown: [130, 80, 40],
  grey: [128, 128, 128],
};
const fail = (message) => {
  throw Error(message);
};
const add = (a, b) => [a[0] + b[0], a[1] + b[1]];
const neg = (a) => [-a[1], -a[0]];
const mul = (a, b) => {
  if (a.every((x) => x === 0) || b.every((x) => x === 0)) return [0, 0];
  const v = [a[0] * b[0], a[0] * b[1], a[1] * b[0], a[1] * b[1]];
  return [Math.min(...v), Math.max(...v)];
};
// A limb swinging a few degrees does not sweep a whole circle. Include the
// interval endpoints and every extremum, so these remain conservative bounds.
const trig = (op, a) => {
  if (a[0] === a[1]) return [Math[op](a[0]), Math[op](a[0])];
  if (
    !a.every(Number.isFinite) ||
    a[1] - a[0] >= Math.PI * 2 ||
    a.some((v) => Math.abs(v) > 1e8)
  )
    return [-1, 1];
  const shift = op === 'cos' ? Math.PI / 2 : 0,
    lo = a[0] + shift,
    hi = a[1] + shift;
  let min = Math.min(Math.sin(lo), Math.sin(hi)),
    max = Math.max(Math.sin(lo), Math.sin(hi));
  const contains = (phase) =>
    Math.ceil((lo - phase) / (2 * Math.PI)) <=
    Math.floor((hi - phase) / (2 * Math.PI));
  if (contains(Math.PI / 2)) max = 1;
  if (contains((3 * Math.PI) / 2)) min = -1;
  return [min, max];
};
const exact = (r) => Number.isFinite(r[0]) && r[0] === r[1];
const finite = (r) => r.every(Number.isFinite);
// Pattern ops are for sound only: shapes keep to the shared dialect.
const SOUND_OPS = ['floor', 'frac', 'pulse', 'pick'];
function expression(form, env, depth = 0, sound = false) {
  if (depth > 12) fail('Expression nesting exceeds 12');
  if (typeof form === 'number') {
    if (!Number.isFinite(form) || Math.abs(form) > 10000)
      fail('Numbers must be finite and at most 10000');
    return { code: form, range: [form, form] };
  }
  if (typeof form === 'string') {
    if (!Object.hasOwn(env, form)) fail(`Unknown value: ${form}`);
    return env[form];
  }
  if (!Array.isArray(form) || form.length < 2 || form.length > 9)
    fail('Invalid expression');
  const [op, ...rest] = form,
    args = rest.map((f) => expression(f, env, depth + 1, sound)),
    r = args.map((a) => a.range);
  let range;
  if (op === '+') range = r.reduce(add, [0, 0]);
  else if (op === '-')
    range =
      r.length === 1
        ? neg(r[0])
        : r.slice(1).reduce((a, b) => add(a, neg(b)), r[0]);
  else if (op === '*') range = r.reduce(mul, [1, 1]);
  else if (op === '/' && r.length === 2 && exact(r[1]) && r[1][0] !== 0)
    range = mul(r[0], [1 / r[1][0], 1 / r[1][0]]);
  else if (['sin', 'cos'].includes(op) && r.length === 1)
    range = trig(op, r[0]);
  else if (op === 'abs' && r.length === 1)
    range = [
      r[0][0] <= 0 && r[0][1] >= 0 ? 0 : Math.min(...r[0].map(Math.abs)),
      Math.max(...r[0].map(Math.abs)),
    ];
  else if (['min', 'max'].includes(op))
    range = [Math[op](...r.map((x) => x[0])), Math[op](...r.map((x) => x[1]))];
  else if (sound && op === 'floor' && r.length === 1)
    range = [Math.floor(r[0][0]), Math.floor(r[0][1])];
  else if (sound && op === 'frac' && r.length === 1) range = [0, 1];
  else if (sound && op === 'pulse' && r.length === 1) range = [0, 1];
  else if (sound && op === 'pick' && r.length >= 2)
    range = [Math.min(...r.slice(1).map((x) => x[0])), Math.max(...r.slice(1).map((x) => x[1]))];
  else if (!sound && SOUND_OPS.includes(op))
    fail(`${op} is for tones only`);
  else fail(`Unsupported expression: ${op}; use + - * / sin cos abs min max`);
  if (range.some(Number.isNaN)) fail('Expression is not finite');
  if (exact(range)) return { code: range[0], range, cost: 1, depth: 0 };
  const cost = 1 + args.reduce((n, a) => n + (a.cost || 1), 0),
    nesting = 1 + Math.max(...args.map((a) => a.depth || 0));
  if (cost > 256 || nesting > 12)
    fail('Expression exceeds its instruction budget');
  return {
    code: [op, ...args.map((a) => a.code)],
    range,
    cost,
    depth: nesting,
  };
}
function transformed(bounds, transforms) {
  let b = bounds.map((a) => a.slice());
  for (const t of transforms.toReversed()) {
    if (t.kind === 'move') b = b.map((a, i) => add(a, t.args[i]));
    if (t.kind === 'scale') b = b.map((a, i) => mul(a, t.args[i]));
    if (t.kind === 'rotate') {
      const u = (t.axis + 1) % 3,
        v = (t.axis + 2) % 3,
        c = trig('cos', t.angle),
        s = trig('sin', t.angle);
      const a = add(mul(b[u], c), neg(mul(b[v], s))),
        d = add(mul(b[u], s), mul(b[v], c));
      b[u] = a;
      b[v] = d;
    }
  }
  return b;
}
const boxOf = (b) => ({
  x: (b[0][0] + b[0][1]) / 2,
  y: (b[1][0] + b[1][1]) / 2,
  z: (b[2][0] + b[2][1]) / 2,
  w: b[0][1] - b[0][0],
  h: b[1][1] - b[1][0],
  d: b[2][1] - b[2][0],
  color: 0xc0c0c0,
});

// Lettering for (text "..."): capitals three cells wide and five tall, rows
// top first. A wider or taller glyph says so by its row length and count.
const LETTERS = {
  A: '010 101 111 101 101', B: '110 101 110 101 110', C: '011 100 100 100 011',
  D: '110 101 101 101 110', E: '111 100 110 100 111', F: '111 100 110 100 100',
  G: '011 100 101 101 011', H: '101 101 111 101 101', I: '111 010 010 010 111',
  J: '001 001 001 101 010', K: '101 101 110 101 101', L: '100 100 100 100 111',
  M: '10001 11011 10101 10001 10001', N: '1001 1101 1011 1001 1001',
  O: '111 101 101 101 111', P: '110 101 110 100 100', Q: '010 101 101 110 011',
  R: '110 101 110 101 101', S: '011 100 010 001 110', T: '111 010 010 010 010',
  U: '101 101 101 101 111', V: '101 101 101 101 010',
  W: '10001 10001 10101 11011 10001', X: '101 101 010 101 101',
  Y: '101 101 010 010 010', Z: '111 001 010 100 111',
  Æ: '01111 10100 11111 10100 10111', Ø: '01101 10010 10101 01001 10110',
  Å: '010 000 010 101 111 101 101',
  0: '010 101 101 101 010', 1: '010 110 010 010 111', 2: '110 001 010 100 111',
  3: '110 001 010 001 110', 4: '101 101 111 001 001', 5: '111 100 110 001 110',
  6: '011 100 110 101 010', 7: '111 001 010 010 010', 8: '010 101 010 101 010',
  9: '010 101 011 001 110',
  '.': '0 0 0 0 1', ',': '00 00 00 01 10', '!': '1 1 1 0 1',
  '?': '110 001 010 000 010', '-': '000 000 111 000 000',
  '+': '000 010 111 010 000', ':': '0 1 0 1 0', "'": '1 1 0 0 0',
  '/': '001 001 010 100 100', ' ': '00 00 00 00 00',
};
const letterCache = new Map();
// One glyph as few rectangles: runs along each row, joined to the same run
// in the row beneath. [x0, y0, x1, y1] in cells, y up from the baseline.
function letterRects(ch) {
  if (letterCache.has(ch)) return letterCache.get(ch);
  const rows = LETTERS[ch].split(' '),
    open = new Map(),
    rects = [];
  rows.forEach((row, r) => {
    const top = rows.length - r,
      seen = new Set();
    for (let c = 0; c < row.length; c++) {
      if (row[c] !== '1') continue;
      let e = c;
      while (row[e + 1] === '1') e++;
      const key = `${c}-${e}`;
      seen.add(key);
      if (open.has(key)) open.get(key)[1] = top - 1;
      else {
        const rect = [c, top - 1, e + 1, top];
        open.set(key, rect);
        rects.push(rect);
      }
      c = e;
    }
    for (const key of [...open.keys()]) if (!seen.has(key)) open.delete(key);
  });
  const out = { rects, width: rows[0].length, rows: rows.length };
  letterCache.set(ch, out);
  return out;
}
// A line of lettering as flat quads on z=0: centred on x, standing on y=0,
// read left to right along +x from the -z side.
function lettering(words, height) {
  const cell = height / 5,
    quads = [];
  let width = -1,
    tall = 5;
  const placed = [...words].map((ch) => {
    const g = letterRects(ch),
      at = width + 1;
    width = at + g.width;
    tall = Math.max(tall, g.rows);
    return [g, at];
  });
  const left = -(width * cell) / 2,
    r = (n) => Math.round(n * 10000) / 10000;
  for (const [g, at] of placed)
    for (const [x0, y0, x1, y1] of g.rects) {
      const a = r(left + (at + x0) * cell), b = r(left + (at + x1) * cell),
        lo = r(y0 * cell), hi = r(y1 * cell);
      quads.push(['quad', a, lo, 0, b, lo, 0, b, hi, 0, a, hi, 0]);
    }
  return { quads, bounds: [[left, -left], [0, tall * cell], [0, 0]] };
}

// A bounded admission pass, not a second evaluator. Accepted forms retain the
// shared dialect's semantics. Loops unroll here; only transforms can animate.
function admit(source, lenient = false) {
  if (typeof source !== 'string' || source.length > 8000)
    fail('Object source must be at most 8000 characters');
  let depth = 0;
  for (const c of source.replace(/;[^\n]*/g, '')) {
    // 12 for Aesel; two more levels are left for the fitting wrapper.
    if (c === '(' && ++depth > 14) fail('Object nesting exceeds 12');
    if (c === ')' && --depth < 0) fail('Unexpected closing parenthesis');
  }
  if (depth) fail('Finish the open parentheses');
  // Surface pragmas keep the geometry readable by earlier object viewers.
  const program = read(source.replace(/^\s*;\s*#surface\s+(metal|steel|plain|gloss|iridescent|emissive|[#$][A-Za-z0-9]{2,16})\s*$/gm, '(material $1)')),
    boxes = [];
  let count = 0,
    work = 0,
    animated = false;
  // The syntax tree, kept for drawing it in space: each node has its source
  // text, its parent, and the primitives (box indices) beneath it.
  const nodes = [{ id: 0, parent: -1, text: '', boxes: [] }];
  const tones = [];
  // Fur per primitive (null when bare), in box order.
  const furs = [];
  const materials = new Map(), SURFACE = Symbol();
  const volumes = [], balls = new Map();
  let goo = null, fieldBounds;
  const objectForms = ['slab', 'orb', 'capsule', 'tri', 'quad', 'patch', 'goo', 'material', 'move', 'rotate', 'scale', 'ink', 'fade', 'repeat', 'chain', 'let', 'def', 'fur', 'tone', 'text'];

  const fades = [];
  let fur = null;
  const node = (parent, text) => {
    nodes.push({ id: nodes.length, parent, text, boxes: [] });
    return nodes.length - 1;
  };
  const extent = [
    [Infinity, -Infinity],
    [Infinity, -Infinity],
    [Infinity, -Infinity],
  ];
  const env = {
    time: { code: 'time', range: [-Infinity, Infinity] },
    // Beats at 120 BPM from the Unix epoch: the clock AC's clock.mjs keeps.
    beat: { code: 'beat', range: [-Infinity, Infinity] },
    pi: { code: Math.PI, range: [Math.PI, Math.PI] },
    tau: { code: 2 * Math.PI, range: [2 * Math.PI, 2 * Math.PI] },
    ...Object.fromEntries(STATE_NAMES.map((name) => [name, { code: wordOf(name), range: BODY_STATES[name] }])),
  };
  function include(placed) {
    if (placed.some((r) => !finite(r))) fail('Expression is not finite');
    // A smooth union can extend beyond both spheres. Apply the same smooth
    // minimum to each supporting plane for placement, keeping collisions
    // per orb. Two coincident orbs grow by a quarter of the blend distance.
    if (goo) {
      const k = goo.blend;
      const lower = (a, b) => Math.min(a, b) - .25 * k * Math.max(0, 1 - Math.abs(a - b) / k) ** 2;
      if (fieldBounds) placed = placed.map(([lo, hi], i) => [
        lower(lo, fieldBounds[i][0]), -lower(-hi, -fieldBounds[i][1]),
      ]);
      fieldBounds = placed;
    }
    placed.forEach(([lo, hi], i) => {
      extent[i][0] = Math.min(extent[i][0], lo);
      extent[i][1] = Math.max(extent[i][1], hi);
    });
    if (!lenient && (placed[0][0] < -6.001 || placed[0][1] > 6.001 ||
      placed[2][0] < -6.001 || placed[2][1] > 6.001 ||
      placed[1][0] < -0.001 || placed[1][1] > 10.001))
      fail('Keep the entire animation inside x/z -6..6 and y 0..10; move rotating wings higher');
  }
  function body(forms, scope, transforms = [], parent = 0) {
    const local = { ...scope },
      out = [];
    let material = scope[SURFACE];
    for (const f of forms) {
      if (++work > 512) fail('Object exceeds its instruction budget');
      if (!Array.isArray(f) || typeof f[0] !== 'string')
        fail('Expected an object form');
      const [op, ...args] = f;
      if (goo && !['orb', 'ink', 'move', 'rotate', 'repeat', 'let', 'def'].includes(op))
        fail('Inside goo use orbs, ink, move, rotate, repeat or bindings');
      if (op === 'let' || op === 'def') {
        if (
          args.length !== 2 ||
          typeof args[0] !== 'string' ||
          !/^[a-z][a-z0-9-]{0,24}$/.test(args[0]) ||
          ['time', 'pi', 'tau', '__proto__', 'constructor'].includes(args[0])
        )
          fail('Invalid binding');
        const e = expression(args[1], local);
        if (op === 'def' && !exact(e.range))
          fail('def must be constant; use let for animation');
        local[args[0]] = e;
        continue;
      }
      if (op === 'material') {
        const [name] = args;
        if (args.length !== 1 || typeof name !== 'string' || !/^(plain|metal|steel|gloss|iridescent|emissive|[#$][a-zA-Z0-9]{2,16})$/.test(name))
          fail('Use plain, metal, steel, gloss, iridescent, emissive, a #painting or a $piece for a surface');
        material = local[SURFACE] = name === 'plain' ? null : name;
        continue;
      }
      if (op === 'goo') {
        if (volumes.length >= 4) fail('Use at most 4 goo volumes');
        if (fur || material === 'metal' || material === 'steel' || /^[#$]/.test(material))
          fail('Goo takes plain, gloss, iridescent or emissive ink without fur');
        const blend = expression(args[0], local).range;
        if (!exact(blend) || blend[0] < .005 || blend[0] > 2)
          fail('goo needs a constant blend distance from .005 to 2');
        let scale = 1;
        for (const t of transforms) if (t.kind === 'scale') {
          if (t.args.some(([v]) => v !== t.args[0][0])) fail('Use uniform scale around goo');
          scale *= t.args[0][0];
        }
        if (!(scale * blend[0] > 0)) fail('goo scale is too small');
        goo = { blend: blend[0] * scale, material, balls: [], start: 0, end: 0 };
        fieldBounds = null;
        volumes.push(goo);
        const parts = body(args.slice(1), local, transforms, node(parent, head(f, 2)));
        if (!goo.balls.length) fail('goo needs at least one orb');
        goo = null;
        out.push(['move', 0, 0, 0, ...parts]);
        continue;
      }
      // Fur grows along the outward normals of the shapes inside.
      if (op === 'fur') {
        const numeric = args.filter((a) => typeof a === 'number' || (Array.isArray(a) && !objectForms.includes(a[0])));
        const n = Math.min(2, numeric.length);
        const values = args.slice(0, n).map((a) => expression(a, local));
        if (!n || values.some((v) => !exact(v.range)))
          fail('fur needs a constant length, then an optional density');
        const length = values[0].range[0],
          density = n > 1 ? values[1].range[0] : 60;
        if (length < 0.01 || length > 2) fail('fur length must be .01..2');
        if (density < 1 || density > 400) fail('fur density must be 1..400 per square metre');
        const saved = fur;
        fur = { length, density };
        out.push(...body(args.slice(n), local, transforms, node(parent, head(f, n + 1))));
        fur = saved;
        continue;
      }
      // 🦴 A chain of joints: a tail, a spine, a leg. Each link is drawn inside the one before it, where the word
      // `next` stands, so a turn at one joint carries every joint after it. (Written out it would nest past the limit.)
      if (op === 'chain') {
        const e = expression(args[0], local), name = args[1], links = e.range[0];
        if (!exact(e.range) || !Number.isInteger(links) || links < 1 || links > 16)
          fail('chain needs a constant count from 1 to 16');
        if (typeof name !== 'string' || name === 'next' || Object.hasOwn(local, name) || !/^[a-z][a-z0-9-]{0,24}$/.test(name))
          fail('Use a new chain index name');
        const forms = args.slice(2), count = (form) => form === 'next' ? 1 : Array.isArray(form) ? form.reduce((n, inner) => n + count(inner), 0) : 0;
        if (count(forms) !== 1) fail('chain needs the word next once, where the next link goes');
        const link = (i) => forms.flatMap(function put(form) {
          if (form === name) return [i];
          if (form === 'next') return i + 1 < links ? link(i + 1) : [];
          return Array.isArray(form) ? [form.flatMap(put)] : [form];
        });
        out.push(...body(link(0), local, transforms, node(parent, head(f, 3))));
        continue;
      }
      if (op === 'repeat') {
        const e = expression(args[0], local);
        if (
          !exact(e.range) ||
          !Number.isInteger(e.range[0]) ||
          e.range[0] < 1 ||
          e.range[0] > 16
        )
          fail('repeat needs a constant count from 1 to 16');
        const named = typeof args[1] === 'string';
        if (
          named &&
          (Object.hasOwn(local, args[1]) ||
            !/^[a-z][a-z0-9-]{0,24}$/.test(args[1]))
        )
          fail('Use a new repeat index name');
        const loop = node(parent, head(f, named ? 3 : 2));
        for (let i = 0; i < e.range[0]; i++)
          out.push(
            ...body(
              args.slice(named ? 2 : 1),
              {
                ...local,
                ...(named ? { [args[1]]: { code: i, range: [i, i] } } : {}),
              },
              transforms,
              loop,
            ),
          );
        continue;
      }
      if (op === 'move' || op === 'scale' || op === 'rotate') {
        const axis = 'xyz'.indexOf(args[0]);
        const n =
          op === 'rotate'
            ? 2
            : op === 'scale' &&
                Array.isArray(args[1]) &&
                objectForms.includes(args[1][0])
              ? 1
              : 3;
        if (op === 'rotate' && (typeof args[0] !== 'string' || axis < 0))
          fail('rotate needs x, y or z');
        const es = args
          .slice(op === 'rotate' ? 1 : 0, n)
          .map((a) => expression(a, local));
        if (es.length !== (op === 'rotate' ? 1 : n)) fail(`Invalid ${op}`);
        const ranges = es.map((e) => e.range);
        if (op !== 'rotate' && ranges.some((r) => !finite(r)))
          fail('Movement must be bounded; use sin or cos of time');
        if (
          op === 'scale' &&
          ranges.some((r) => !exact(r) || r[0] <= 0 || r[0] > 10)
        )
          fail('scale needs positive constants at most 10');
        const t =
          op === 'rotate'
            ? { kind: op, axis, angle: ranges[0] }
            : {
                kind: op,
                args: n === 1 ? [ranges[0], ranges[0], ranges[0]] : ranges,
              };
        const branch = node(parent, head(f, n + 1));
        const nested = body(args.slice(n), local, [...transforms, t], branch);
        if (nested.length)
          out.push([
            op,
            ...(op === 'rotate' ? [args[0]] : []),
            ...es.map((e) => e.code),
            ...nested,
          ]);
        continue;
      }
      if (op === 'ink') {
        const values =
          args.length === 1 && colors[args[0]]
            ? colors[args[0]]
            : args.map((a) => {
                const e = expression(a, local);
                if (!exact(e.range)) fail('Ink must be constant');
                return e.range[0];
              });
        if (values.length !== 3 || values.some((v) => v < 0 || v > 255))
          fail('ink needs RGB values from 0 to 255');
        out.push(['ink', ...values]);
        continue;
      }
      // 🌈 (fade from to [x|y|z]): an ink that runs from one colour to another
      // across whatever it paints, up y unless another axis is named. Each
      // colour is a name or r g b. It costs nothing to draw: a triangle's
      // corners carry their own colours and the screen blends between them.
      if (op === 'fade') {
        const rest = [...args], ends = [];
        const axis = ['x', 'y', 'z'].includes(rest.at(-1)) ? 'xyz'.indexOf(rest.pop()) : 1;
        while (rest.length && ends.length < 2) {
          if (typeof rest[0] === 'string' && colors[rest[0]]) { ends.push(colors[rest.shift()]); continue; }
          const rgb = rest.splice(0, 3).map((a) => {
            const e = expression(a, local);
            if (!exact(e.range)) fail('Fade must be constant');
            return e.range[0];
          });
          if (rgb.length !== 3 || rgb.some((v) => !(v >= 0 && v <= 255))) fail('fade needs two colours: names, or RGB values from 0 to 255');
          ends.push(rgb);
        }
        if (ends.length !== 2 || rest.length) fail('fade needs two colours, then an optional axis x, y or z');
        if (fades.length >= 32) fail('Object has too many fades');
        fades.push({ from: ends[0], to: ends[1], axis });
        out.push(['ink', FADE + fades.length - 1, 0, 0]); // (meshData reads it back)
        continue;
      }
      // (tone frequency [wave] [volume]): an oscillator at this point in the
      // object. Frequency may follow time; it is evaluated by the listener.
      if (op === 'tone') {
        if (args.length < 1 || args.length > 3)
          fail('tone needs a frequency, then an optional wave and volume');
        const e = expression(args[0], local, 0, true);
        if (!finite(e.range) || e.range[0] < 20 || e.range[1] > 4000)
          fail('tone frequency must stay within 20..4000 Hz');
        const named = typeof args[1] === 'string';
        if (named && !WAVES.includes(args[1]))
          fail(`tone wave must be one of ${WAVES.join(' ')}`);
        const volumeForm = named ? args[2] : args[1];
        let volume = 0.3,
          level = 0.3;
        if (volumeForm !== undefined) {
          const v = expression(volumeForm, local, 0, true);
          if (!finite(v.range) || v.range[0] < 0 || v.range[1] > 1)
            fail('tone volume must stay within 0..1');
          volume = v.range[1];
          level = v.code;
        }
        if (tones.length >= 4) fail('Use at most 4 tones');
        const placed = transformed([[0, 0], [0, 0], [0, 0]], transforms);
        tones.push({
          freq: e.code,
          wave: named ? args[1] : 'sine',
          volume,
          level,
          at: placed.map(([lo, hi]) => (lo + hi) / 2),
        });
        node(parent, print(f));
        continue;
      }
      // (text "WORDS" [height]): a line of flat lettering, one shape. The
      // letters are quads, so a sign can carry its words inside the budget.
      if (op === 'text') {
        if (material?.startsWith('#')) fail('Put a painting on a quad');
        const quoted = typeof args[0] === 'string' && /^"[^"\\]*"$/.test(args[0]);
        if (!quoted || args.length > 2)
          fail('text needs words in double quotes, then an optional height: (text "OPEN" .4)');
        const words = args[0].slice(1, -1).toUpperCase();
        if (!words.trim() || [...words].length > 24)
          fail('text needs 1 to 24 characters; use another text for a second line');
        const odd = [...words].find((ch) => !Object.hasOwn(LETTERS, ch));
        if (odd) fail(`text cannot letter ${odd}; use A-Z ÆØÅ 0-9 . , ! ? - + : ' /`);
        let height = 0.3;
        if (args.length === 2) {
          const e = expression(args[1], local);
          if (!exact(e.range)) fail('Keep shapes constant; animate with move or rotate');
          height = e.range[0];
        }
        if (height < 0.05 || height > 4) fail('text height must be .05..4');
        if (++count > 32) fail('Use at most 32 shapes');
        const { quads, bounds } = lettering(words, height);
        const placed = transformed(bounds, transforms);
        include(placed);
        const leaf = node(parent, print(f));
        for (let k = leaf; k > 0; k = nodes[k].parent) nodes[k].boxes.push(boxes.length);
        nodes[0].boxes.push(boxes.length);
        furs.push(fur);
        if (material) materials.set(boxes.length, material);
        boxes.push(boxOf(placed));
        animated ||= transforms.some((t) =>
          (t.args || [t.angle]).some((r) => !exact(r)),
        );
        // Every letter in one retained part, as one shape is elsewhere.
        out.push(['move', ['*', 'time', 0], 0, 0, ...quads]);
        continue;
      }
      if (material?.startsWith('#') && op !== 'quad') fail('Put a painting on a quad');
      const arities = {
        slab: [6],
        orb: [4, 5],
        capsule: [7, 8],
        tri: [9],
        quad: [12],
        patch: [48, 49],
      };
      if (!arities[op]?.includes(args.length))
        fail(`Unsupported shape or arguments: ${op}`);
      if (++count > 32) fail('Use at most 32 shapes');
      const values = args.map((a) => {
        const e = expression(a, local);
        if (!exact(e.range))
          fail('Keep shapes constant; animate with move or rotate');
        return e.range[0];
      });
      let bounds;
      if (op === 'slab') {
        bounds = [0, 1, 2].map((i) => [values[i], values[i + 3]]);
        if (bounds.some(([lo, hi]) => hi - lo < 0.005))
          fail('slab corners must be ordered with at least .005 thickness');
      } else if (op === 'orb') {
        if (values[3] < 0.005) fail('orb radius must be at least .005');
        values[3] = Math.min(6, values[3]);
        bounds = values.slice(0, 3).map((v) => [v - values[3], v + values[3]]);
        if (goo) {
          if (goo.balls.length >= 8) fail('Use at most 8 orbs per goo');
          if (values.length === 4) values.push(6);
          const ball = { center: [0, 0, 0], radius: 0, color: null };
          balls.set(boxes.length, { goo, ball, values });
          goo.balls.push(ball);
        }
      } else if (op === 'capsule') {
        if (values[6] < 0.005) fail('capsule width must be at least .005');
        values[6] = Math.min(6, values[6]);
        bounds = [0, 1, 2].map((i) => [
          Math.min(values[i], values[i + 3]) - values[6] / 2,
          Math.max(values[i], values[i + 3]) + values[6] / 2,
        ]);
      } else {
        const lead = op === 'patch' && values.length === 49 ? 1 : 0;
        if (lead && (!Number.isInteger(values[0]) || values[0] < 1 || values[0] > 8))
          fail('patch needs 1 to 8 segments');
        bounds = [0, 1, 2].map((i) => {
          const v = values.filter((_, j) => (j - lead) % 3 === i);
          return [Math.min(...v), Math.max(...v)];
        });
      }
      if (
        (op === 'orb' && values.length === 5) ||
        (op === 'capsule' && values.length === 8)
      ) {
        const sides = values.at(-1);
        if (!Number.isInteger(sides) || sides < 3 || sides > 8)
          fail('Use 3 to 8 sides');
      }
      const placed = transformed(bounds, transforms);
      include(placed);
      const leaf = node(parent, print(f));
      for (let k = leaf; k > 0; k = nodes[k].parent) nodes[k].boxes.push(boxes.length);
      nodes[0].boxes.push(boxes.length);
      if (material) materials.set(boxes.length, material);
      furs.push(fur);
      boxes.push(boxOf(placed));
      animated ||= transforms.some((t) =>
        (t.args || [t.angle]).some((r) => !exact(r)),
      );
      // An identity transform that reads time keeps each primitive as its own
      // retained MODEL/SKETCH, also giving collision the same part placements.
      out.push(['move', ['*', 'time', 0], 0, 0, [op, ...values]]);
    }
    return out;
  }
  const plan = body(program, env);
  if (!count) fail('Object needs at least one shape');
  // (A `let` of the same name is inlined, so a state's name left in the plan is the state.)
  const text = JSON.stringify(plan), states = STATE_NAMES.filter((name) => text.includes(`"${wordOf(name)}"`));
  return { plan, boxes, animated, extent, tree: nodes, tones, furs, fades, materials, volumes, balls, states };
}
function boundsOf(points) {
  return [0, 1, 2].map((i) => {
    let lo = Infinity,
      hi = -Infinity;
    for (let j = i; j < points.length; j += 3) {
      lo = Math.min(lo, points[j]);
      hi = Math.max(hi, points[j]);
    }
    return [lo, hi];
  });
}
// 🌈 A fade's triangles are marked: their corners are coloured as they are
// drawn (`compiled`), by where each lay in the whole object at rest.
function faded(triangles, fades) {
  for (const t of triangles) {
    const fade = t.color[0] >= FADE ? fades[t.color[0] - FADE] : null;
    if (!fade) continue;
    t.fade = fade;
    t.color = [0, 1, 2].map((c) => (fade.from[c] + fade.to[c]) / 2); // (its middle, for whoever wants one colour)
  }
  return triangles;
}
function meshData(mesh, fades = []) {
  const triangles = [];
  for (let i = 0; i < mesh.faces.length; i += 10) {
    const f = mesh.faces.slice(i, i + 10);
    for (const ids of [
      [f[0], f[1], f[2]],
      ...(f[3] === f[2] ? [] : [[f[0], f[2], f[3]]]),
    ])
      triangles.push({
        points: ids.flatMap((id) =>
          Array.from(mesh.vertices.slice(id * 3, id * 3 + 3)),
        ),
        color: Array.from(f.slice(4, 7)),
        normal: Array.from(f.slice(7, 10)),
      });
  }
  return { triangles: faded(triangles, fades), bounds: boundsOf(mesh.vertices) };
}
function sketchData(sketch, fades = []) {
  const triangles = [],
    all = [];
  let i = 0;
  while (i < sketch.records.length) {
    const r = sketch.records;
    if (r[i] !== 4) fail('Only slab sketches are supported');
    const color = Array.from(r.slice(i + 6, i + 9)),
      normal = Array.from(r.slice(i + 9, i + 12)),
      n = r[i + 12];
    const p = Array.from(r.slice(i + 13, i + 13 + n * 3));
    all.push(...p);
    for (let k = 1; k < n - 1; k++)
      triangles.push({
        points: [
          ...p.slice(0, 3),
          ...p.slice(k * 3, k * 3 + 3),
          ...p.slice((k + 1) * 3, (k + 2) * 3),
        ],
        color,
        normal,
      });
    i += 13 + n * 3;
  }
  return { triangles: faded(triangles, fades), bounds: boundsOf(all) };
}
// 🐅 A running piece worn as a skin (`(material $code)`): where on its picture
// each corner lies, u, v a corner and six numbers a triangle, by part. The
// picture is laid over a cube round everything that wears it, as the object
// stands at rest, and each face takes the side of the cube it faces most. So
// one pattern runs across a body's parts, and a part that moves takes its
// patch of the picture with it.
function wrapsOf({ vertices: v, ranges }, materials) {
  const runs = new Map();
  for (const [part, name] of materials) if (name[0] === '$' && ranges[part])
    (runs.get(name) || runs.set(name, []).get(name)).push(part);
  if (!runs.size) return null;
  const wraps = new Map();
  for (const parts of runs.values()) {
    const lo = [Infinity, Infinity, Infinity], hi = [-Infinity, -Infinity, -Infinity];
    for (const part of parts) for (let i = ranges[part][0]; i < ranges[part][1]; i += 6)
      for (let k = 0; k < 3; k++) { lo[k] = Math.min(lo[k], v[i + k]); hi[k] = Math.max(hi[k], v[i + k]); }
    const side = Math.max(hi[0] - lo[0], hi[1] - lo[1], hi[2] - lo[2], 1e-6);
    for (const part of parts) {
      const [start, end] = ranges[part], uv = new Float32Array((end - start) / 3);
      for (let i = start, o = 0; i < end; i += 18) {
        const ux = v[i + 6] - v[i], uy = v[i + 7] - v[i + 1], uz = v[i + 8] - v[i + 2],
          wx = v[i + 12] - v[i], wy = v[i + 13] - v[i + 1], wz = v[i + 14] - v[i + 2];
        const nx = Math.abs(uy * wz - uz * wy), ny = Math.abs(uz * wx - ux * wz), nz = Math.abs(ux * wy - uy * wx);
        const [a, b] = nx >= ny && nx >= nz ? [2, 1] : ny >= nz ? [0, 2] : [0, 1];
        for (let c = i; c < i + 18; c += 6) {
          uv[o++] = .5 + (v[c + a] - (lo[a] + hi[a]) / 2) / side;
          uv[o++] = .5 - (v[c + b] - (lo[b] + hi[b]) / 2) / side;
        }
      }
      wraps.set(part, uv);
    }
  }
  return wraps;
}
function compiled(source) {
  if (cache.has(source)) {
    const value = cache.get(source);
    cache.delete(source);
    cache.set(source, value);
    return value;
  }
  const accepted = admit(source),
    run = compile(accepted.plan, 'rax'),
    meshes = run.meshes.map((m) => meshData(m, accepted.fades)),
    sketches = run.sketches.map((k) => sketchData(k, accepted.fades));
  let vertices = new Float64Array(512 * 18),
    length = 0,
    boxes = [],
    ranges = [],
    sampleTime, lighting,
    rendered = false,
    render = true;
  function emit(part, m, at) {
    // Transform directly into the retained buffer. These loops run for every
    // animated primitive, for both rendering and prediction; temporary arrays
    // here used to make a busy room spend much of its time allocating.
    const ox = m[at], oy = m[at + 1], oz = m[at + 2],
      xx = m[at + 3], xy = m[at + 4], xz = m[at + 5],
      yx = m[at + 6], yy = m[at + 7], yz = m[at + 8],
      zx = m[at + 9], zy = m[at + 10], zz = m[at + 11];
    let minX = Infinity, minY = Infinity, minZ = Infinity,
      maxX = -Infinity, maxY = -Infinity, maxZ = -Infinity;
    // Keep the exact sphere independent of the fallback orb's tessellation.
    const field = accepted.balls.get(boxes.length);
    if (field) {
      const { ball, values: [x, y, z, r] } = field;
      const c = ball.center;
      c[0] = ox + x * xx + y * yx + z * zx;
      c[1] = oy + x * xy + y * yy + z * zy;
      c[2] = oz + x * xz + y * yz + z * zz;
      const radius = ball.radius = r * Math.hypot(xx, xy, xz);
      ball.color = part.triangles[0].color;
      minX = c[0] - radius; maxX = c[0] + radius;
      minY = c[1] - radius; maxY = c[1] + radius;
      minZ = c[2] - radius; maxZ = c[2] + radius;
    } else for (let i = 0; i < 8; i++) {
      const x = part.bounds[0][i & 1 ? 1 : 0],
        y = part.bounds[1][i & 2 ? 1 : 0], z = part.bounds[2][i & 4 ? 1 : 0],
        wx = ox + x * xx + y * yx + z * zx,
        wy = oy + x * xy + y * yy + z * zy,
        wz = oz + x * xz + y * yz + z * zz;
      minX = Math.min(minX, wx); maxX = Math.max(maxX, wx);
      minY = Math.min(minY, wy); maxY = Math.max(maxY, wy);
      minZ = Math.min(minZ, wz); maxZ = Math.max(maxZ, wz);
    }
    boxes.push({ x: (minX + maxX) / 2, y: (minY + maxY) / 2,
      z: (minZ + maxZ) / 2, w: maxX - minX, h: maxY - minY,
      d: maxZ - minZ, color: 0xc0c0c0 });
    if (!render) return;
    const start = length, runs = fadeRuns && fadeRuns[boxes.length - 1];
    const emissive = (lighting?.material || accepted.materials.get(boxes.length - 1)) === 'emissive';
    const sun = lighting?.direction || objectLight;
    let corner = 0;
    for (const t of part.triangles) {
      if (length + 18 > vertices.length) fail('Object exceeds 512 triangles');
      const nx = t.normal[0] * xx + t.normal[1] * yx + t.normal[2] * zx,
        ny = t.normal[0] * xy + t.normal[1] * yy + t.normal[2] * zy,
        nz = t.normal[0] * xz + t.normal[1] * yz + t.normal[2] * zz,
        norm = Math.hypot(nx, ny, nz);
      const shade = norm && !emissive ? 0.72 + 0.28 * Math.max(0,
        (nx * sun[0] + ny * sun[1] + nz * sun[2]) / norm) : 1;
      const light = shade / 255, fade = runs && t.fade, from = fade && fade.from, to = fade && fade.to;
      let red = t.color[0] * light, green = t.color[1] * light, blue = t.color[2] * light;
      for (let i = 0; i < 9; i += 3) {
        if (fade) {
          const k = runs[corner + i / 3];
          red = (from[0] + (to[0] - from[0]) * k) * light;
          green = (from[1] + (to[1] - from[1]) * k) * light;
          blue = (from[2] + (to[2] - from[2]) * k) * light;
        }
        const x = t.points[i], y = t.points[i + 1], z = t.points[i + 2];
        vertices[length++] = ox + x * xx + y * yx + z * zx;
        vertices[length++] = oy + x * xy + y * yy + z * zy;
        vertices[length++] = oz + x * xz + y * yz + z * zz;
        vertices[length++] = red;
        vertices[length++] = green;
        vertices[length++] = blue;
      }
      corner += 3;
    }
    ranges[boxes.length - 1] = [start, length];
    if (field) {
      if (field.ball === field.goo.balls[0]) field.goo.start = start;
      field.goo.end = length;
    }
  }
  // 🌈 A fade is one run across all it paints in the object as it stands at
  // rest (time 0), and a part that moves takes its colours with it: every
  // corner's place in the run (0 to 1) is worked out once, here, part by part
  // in the order they are drawn, and drawing only looks it up.
  let fadeRuns = null;
  if (accepted.fades.length) {
    const spans = new Map(), placed = [];
    const note = (part, m, at) => {
      const along = new Float32Array(part.triangles.length * 3);
      part.triangles.forEach((t, n) => {
        if (!t.fade) return;
        const a = t.fade.axis, span = spans.get(t.fade) || spans.set(t.fade, [Infinity, -Infinity]).get(t.fade);
        for (let i = 0; i < 3; i++) {
          const v = m[at + a] + t.points[i * 3] * m[at + 3 + a] + t.points[i * 3 + 1] * m[at + 6 + a] + t.points[i * 3 + 2] * m[at + 9 + a];
          along[n * 3 + i] = v;
          span[0] = Math.min(span[0], v); span[1] = Math.max(span[1], v);
        }
      });
      placed.push([part, along]);
    };
    run({ time: 0 }, identity, { model: (_r, id, _m, _f, m, at) => note(meshes[id], m, at), sketch: (id, m, at) => note(sketches[id], m, at), face: () => {} });
    fadeRuns = placed.map(([part, along]) => {
      part.triangles.forEach((t, n) => {
        if (!t.fade) return;
        const [lo, hi] = spans.get(t.fade);
        for (let i = n * 3; i < n * 3 + 3; i++) along[i] = hi > lo ? (along[i] - lo) / (hi - lo) : 0;
      });
      return along;
    });
  }
  const out = {
    model: (_radius, id, _mid, _far, m, at) => emit(meshes[id], m, at),
    sketch: (id, m, at) => emit(sketches[id], m, at),
    face: () => fail('Object must use retained parts'),
  };
  // (`state`: the creature's, by BODY_STATES' names. One left out is at rest, as the compiler has it.)
  const inputs = { time: 0 };
  const posed = (state) => {
    let moved = false;
    for (const name of accepted.states) {
      const value = state?.[name];
      if (inputs[wordOf(name)] !== value) { inputs[wordOf(name)] = value; moved = true; }
    }
    return moved;
  };
  const frame = (time = 0, draw = true, light, state) => {
    time = accepted.animated ? time : 0;
    if (posed(state) || time !== sampleTime || light !== lighting || (draw && !rendered)) {
      lighting = light;
      length = 0;
      boxes = [];
      ranges = [];
      render = draw;
      inputs.time = time;
      run(inputs, identity, out);
      sampleTime = time;
      rendered = draw;
    }
    const made = vertices.subarray(0, length);
    // Same lifetime as the animated vertex buffer. The WebGPU projector
    // consumes these fields instead of projecting the indicated orb ranges.
    if (draw && accepted.volumes.length) made.volumes = accepted.volumes;
    return { vertices: made, boxes, ranges, materials: accepted.materials, wraps };
  };
  let wraps = null;
  wraps = wrapsOf(frame(0), accepted.materials); // (frame(0) also rejects excessive triangles before publication.)
  const result = {
    ...accepted,
    frame,
    parts: run.parts,
    meshes: meshes.length,
    sketches: sketches.length,
  };
  if (cache.size >= 64) cache.delete(cache.keys().next().value);
  cache.set(source, result);
  return result;
}
const WAVES = ['sine', 'square', 'triangle', 'sawtooth'];

// Evaluate an admitted expression tree (constants folded, lets inlined).
export const BPM = 120;
export const beatAt = (epochMs) => (epochMs / 60000) * BPM;

export function evaluate(code, time, beat = 0) {
  if (typeof code === 'number') return code;
  if (code === 'time') return time;
  if (code === 'beat') return beat;
  if (typeof code === 'string') return 0;
  const [op, ...rest] = code;
  const a = rest.map((c) => evaluate(c, time, beat));
  switch (op) {
    case '+': return a.reduce((x, y) => x + y, 0);
    case '-': return a.length === 1 ? -a[0] : a.slice(1).reduce((x, y) => x - y, a[0]);
    case '*': return a.reduce((x, y) => x * y, 1);
    case '/': return a[0] / a[1];
    case 'sin': return Math.sin(a[0]);
    case 'cos': return Math.cos(a[0]);
    case 'abs': return Math.abs(a[0]);
    case 'min': return Math.min(...a);
    case 'max': return Math.max(...a);
    case 'floor': return Math.floor(a[0]);
    case 'frac': return a[0] - Math.floor(a[0]);
    // A strike that decays over each unit: a bell on the beat.
    case 'pulse': return Math.exp(-6 * (a[0] - Math.floor(a[0])));
    case 'pick': {
      const n = a.length - 1, i = ((Math.floor(a[0]) % n) + n) % n;
      return a[1 + i];
    }
  }
  return 0;
}

// Strands for every furred primitive at this moment: a flat list of
// [x1 y1 z1 x2 y2 z2 r g b] per strand, outward along each face normal.
const hairCache = new Map();
export function sourceHair(shape, time = 0) {
  if (shape?.format !== OBJECT_FORMAT) return new Float32Array(0);
  const p = compiled(shape.source);
  if (!p.furs.some(Boolean)) return new Float32Array(0);
  const { vertices: v, ranges, boxes } = p.frame(time);
  const out = [];
  let seed = 1;
  const rand = () => ((seed = (seed * 16807) % 2147483647) / 2147483647);
  p.furs.forEach((f, prim) => {
    if (!f || !ranges[prim]) return;
    const [start, end] = ranges[prim],
      c = boxes[prim];
    let carry = 0;
    for (let i = start; i < end && out.length < 400 * 9; i += 18) {
      const a = [v[i], v[i + 1], v[i + 2]], b = [v[i + 6], v[i + 7], v[i + 8]], d = [v[i + 12], v[i + 13], v[i + 14]];
      const u = [b[0] - a[0], b[1] - a[1], b[2] - a[2]], w = [d[0] - a[0], d[1] - a[1], d[2] - a[2]];
      let n = [u[1] * w[2] - u[2] * w[1], u[2] * w[0] - u[0] * w[2], u[0] * w[1] - u[1] * w[0]];
      const area2 = Math.hypot(...n);
      if (!area2) continue;
      n = n.map((x) => x / area2);
      carry += (area2 / 2) * f.density;
      for (; carry >= 1; carry--) {
        let s1 = rand(), s2 = rand();
        if (s1 + s2 > 1) (s1 = 1 - s1), (s2 = 1 - s2);
        const q = [0, 1, 2].map((k) => a[k] + u[k] * s1 + w[k] * s2);
        // Point outward from the part's centre, whatever the winding.
        const out3 = [q[0] - c.x, q[1] - c.y, q[2] - c.z];
        const sign = n[0] * out3[0] + n[1] * out3[1] + n[2] * out3[2] < 0 ? -1 : 1;
        const len = f.length * (0.7 + 0.6 * rand());
        out.push(...q, q[0] + n[0] * len * sign, q[1] + n[1] * len * sign, q[2] + n[2] * len * sign, v[i + 3], v[i + 4], v[i + 5]);
      }
    }
  });
  return new Float32Array(out);
}

// The oscillators an object carries: [{ freq(time), wave, volume, at }].
export function sourceTones(shape) {
  if (shape?.format !== OBJECT_FORMAT) return [];
  return compiled(shape.source).tones.map((t) => ({
    ...t,
    frequency: (time, beat = 0) => evaluate(t.freq, time, beat),
    gain: (time, beat = 0) => Math.max(0, Math.min(1, evaluate(t.level, time, beat))),
  }));
}

// Source text back from the reader's arrays, for labels in the world.
export function print(form) {
  if (Array.isArray(form)) return `(${form.map(print).join(' ')})`;
  return typeof form === 'number' ? String(Math.round(form * 1000) / 1000) : String(form);
}
// A transform or loop shows its own arguments and elides its children.
function head(form, keep) {
  return `(${form.slice(0, keep).map(print).join(' ')} ...)`;
}

// The syntax tree of an admitted object, with each node's local bounds.
export function sourceTree(shape) {
  const p = compiled(shape.source);
  return p.tree.map((n) => ({
    ...n,
    bounds: n.boxes.length
      ? n.boxes.reduce(
          (b, i) => {
            const x = p.boxes[i];
            return {
              xMin: Math.min(b.xMin, x.x - x.w / 2),
              xMax: Math.max(b.xMax, x.x + x.w / 2),
              yMin: Math.min(b.yMin, x.y - x.h / 2),
              yMax: Math.max(b.yMax, x.y + x.h / 2),
              zMin: Math.min(b.zMin, x.z - x.d / 2),
              zMax: Math.max(b.zMax, x.z + x.d / 2),
            };
          },
          { xMin: Infinity, xMax: -Infinity, yMin: Infinity, yMax: -Infinity, zMin: Infinity, zMax: -Infinity },
        )
      : null,
  }));
}

const OUTSIDE = 'Keep the entire animation inside';
const round = (n) => Math.round(n * 10000) / 10000;

// Never refuse a program for its size: when its whole animation leaves the
// 12 × 10 × 12 volume, wrap it in (move (scale ...)) so it lands inside,
// centred and on the ground, and admit the wrapped source instead.
export function fitSource(source) {
  try {
    compiled(source);
    return source;
  } catch (error) {
    if (!String(error.message).startsWith(OUTSIDE)) throw error;
  }
  return wrapToFit(source, 11.9, 9.95);
}

// Handheld items fit a small volume, grip at the origin: scale the whole
// program to at most `size` metres on its longest side and stand it on y=0.
export function fitItemSource(source, size = 1.2) {
  const [[x0, x1], [y0, y1], [z0, z1]] = admit(source, true).extent;
  const longest = Math.max(x1 - x0, y1 - y0, z1 - z0);
  if (longest <= size && y0 >= -0.001 && Math.max(-x0, x1, -z0, z1) <= size) return source;
  const s = Math.min(1, size / Math.max(0.001, longest));
  const dx = -((x0 + x1) / 2) * s,
    dz = -((z0 + z1) / 2) * s,
    dy = -y0 * s;
  const head = /^\s*;[^\n]*\n?/.exec(source)?.[0] || '';
  return `${head}(move ${round(dx)} ${round(dy)} ${round(dz)} (scale ${round(s)} ${round(s)} ${round(s)}\n${source.slice(head.length)}\n))`;
}

function wrapToFit(source, across, tall) {
  const [[x0, x1], [y0, y1], [z0, z1]] = admit(source, true).extent;
  const s = Math.min(
    1,
    across / Math.max(0.001, x1 - x0),
    across / Math.max(0.001, z1 - z0),
    tall / Math.max(0.001, y1 - y0),
  );
  const cx = (x0 + x1) / 2,
    cz = (z0 + z1) / 2;
  // Recentre only on the axes that spill; lift onto the ground only if below it.
  const dx = x0 * s < -6 || x1 * s > 6 ? -cx * s : 0,
    dz = z0 * s < -6 || z1 * s > 6 ? -cz * s : 0,
    dy = y0 * s < 0 ? -y0 * s : y1 * s > 10 ? 10 - y1 * s : 0;
  const head = /^\s*;[^\n]*\n?/.exec(source)?.[0] || '';
  return `${head}(move ${round(dx)} ${round(dy)} ${round(dz)} (scale ${round(s)} ${round(s)} ${round(s)}\n${source.slice(head.length)}\n))`;
}

export function sourceGeometry(raw) {
  const name =
    String(raw.name || 'Object')
      .replace(/[^a-zA-Z0-9 -]/g, '')
      .trim()
      .slice(0, 32) || 'Object';
  const source = fitSource(raw.source);
  const p = compiled(source);
  return {
    format: OBJECT_FORMAT,
    name,
    source,
    boxes: p.boxes,
    animated: p.animated,
  };
}
export function sourceFrame(shape, time = 0, draw = true, light, state) {
  return compiled(shape.source).frame(time, draw, light, state);
}
// Which of BODY_STATES a body reads: none for most, and then nobody need keep them.
export const sourceStates = (shape) => shape?.format === OBJECT_FORMAT ? compiled(shape.source).states : [];
// The fur each part was given, by part: { length, density } or null. (Strands for any object: sourceHair. Shells for a body that wears a coat: fur.mjs.)
export const sourceFurs = (shape) => shape?.format === OBJECT_FORMAT ? compiled(shape.source).furs : [];
export function parseSource(text) {
  const source = String(text)
    .trim()
    .replace(/^```(?:lisp|kidlisp|scheme)?\s*/, '')
    .replace(/\s*```$/, '');
  const name = /^\s*;\s*([^\n]+)/.exec(source)?.[1] || 'Object';
  return sourceGeometry({ name, source });
}
