// 🎮 rax's controls as the room's bottom right says them, baked from rax's own modules so that a change in rax
// is a change here. Nothing of a badge, a cap or a row is written in this file: each is asked of rax.
//
//   marks     a pad's badge or a key's cap as boxes, drawn by rax's own drawSpans (rax/highlight.mjs:245) into a
//             pen that writes the boxes down: plain, in its action's colour, and lit
//   rows      what is said, by rax's own movementHints and trickHints (rax/trick-hud.mjs:14, :61), its ride
//             legend (rax/view.mjs:320 SKATE_LEGEND) and heldControlHints (rax/hud.mjs:534), coloured by
//             colourRow (rax/hud-strips.mjs:121), for every state the room has
//   numbers   the pitch of a row, the foot's step and lift, and how long each stays (rax/view.mjs, hud-strips.mjs)
//   pads      a PlayStation pad's own marks for rax's buttons (FAMILIES, below): rax draws none, so these are the
//             room's, in rax's badge and rax's colours for that pad (rax/pad-art.mjs:67)
//
// rax/view.mjs does not load outside a browser, and does not export its ride legend or its times: they are
// read out of its text, and the bake stops if they are not found there.
import { readFileSync } from 'node:fs';
import { drawSpans, hintSpans, smallSpanWidth, setPadLayout, THEME, BUTTONS } from '../../../rax/highlight.mjs';
import { padArt } from '../../../rax/pad-art.mjs';
import { colourRow, footRows, legendSpanRows } from '../../../rax/hud-strips.mjs';
import { movementHints, trickHints } from '../../../rax/trick-hud.mjs';
import { heldControlHints } from '../../../rax/hud.mjs';
import { smallGlyphs, smallWidth, INK } from '../../../rax/paint.mjs';
import { FOOTWORK } from '../../../rax/footwork.mjs';

const view = readFileSync(new URL('../../../rax/view.mjs', import.meta.url), 'utf8');
const found = (pattern, what) => {
  const m = view.match(pattern);
  if (!m) throw new Error(`legend.mjs: rax/view.mjs no longer has ${what}`);
  return m;
};
const ms = name => Number(found(new RegExp(`\\b${name} = (\\d+)`), name)[1]);
const SKATE_LEGEND = new Function(`return ${found(/const SKATE_LEGEND = (\{[\s\S]*?\n\});/, 'SKATE_LEGEND')[1]}`)();
const pitch = found(/const rowPitch = \(input === 'pad' \? (\d+) : (\d+)\) \* unit/, 'rowPitch');
const hex = color => color.toString(16).padStart(6, '0');
const TINT = -1; // a colour no cap has: where rax paints a cap in its action's colour

// rax's small() (rax/paint.mjs:320) into boxes: the glyph's faces from the text's left, y up from its line.
const pen = out => ({
  rect: (x, y, z, w, h, color) => out.push({ x, y, z, w, h, color, ink: false }),
  small: (value, cx, y, z, unit, color) => {
    let left = cx - smallWidth(value) / 2;
    for (const ch of String(value)) {
      const { advance, rects } = smallGlyphs[ch] || smallGlyphs['?'];
      for (const f of rects) out.push({ x: left + f.left, y: y + f.y, z, w: f.right - f.left, h: f.h, color, ink: true });
      left += advance;
    }
  },
  text: () => { throw new Error('legend.mjs: the small rows drew in font_1'); },
});
// One span as rax draws it, its left at 0 and its line at 0. → boxes, the farthest back first, y down.
function drawn(span) {
  const out = [], wide = smallSpanWidth([span], 1);
  drawSpans(pen(out), [span], wide / 2, 0, 1, { z: 0, step: 1, shadow: INK, tiny: true });
  return out.map((r, i) => ({ ...r, i, y: -(r.y + r.h) })).sort((a, b) => b.z - a.z || a.i - b.i);
}
const same = (a, b) => a.length === b.length && a.every((r, i) => r.x === b[i].x && r.y === b[i].y && r.w === b[i].w && r.h === b[i].h);

// A badge or a cap. Each box is [x, y, wide, tall, colour, its colour lit, what it is]:
//   ''  as it is    'tint'  a cap's outline or letters: the colour of the cap's action, where it has one
//   'dot'  a stick's dot, which goes where the stick does    'press'  a trigger's fill, as wide as it is pulled
function mark(kind, name) {
  const span = kind === 'b' ? { badge: name } : { cap: name };
  setPadLayout('standard', null);
  const plain = drawn(span), lit = drawn({ ...span, lit: true }), tinted = kind === 'k' ? drawn({ ...span, color: TINT }) : plain;
  if (!same(plain, lit) || !same(plain, tinted)) throw new Error(`legend.mjs: ${name} changes shape when lit`);
  const boxes = plain.map((r, i) => [r.x, r.y, r.w, r.h, hex(r.color), hex(lit[i].color), tinted[i].color === TINT ? 'tint' : r.z < 0 ? 'dot' : '']);
  if (kind === 'b' && /^[LR]T$/.test(name)) {
    // (Pulled all the way: the one box that was not there is the fill, rax/highlight.mjs:96.)
    setPadLayout('standard', { [name]: 1 });
    const full = drawn(span), at = full.findIndex((r, i) => !plain[i] || r.z !== plain[i].z);
    setPadLayout('standard', null);
    if (at < 0 || full.length !== plain.length + 1) throw new Error(`legend.mjs: ${name} has no fill`);
    const r = full[at];
    boxes.splice(at, 0, [r.x, r.y, r.w, r.h, hex(r.color), hex(r.color), 'press']);
  }
  const face = plain.filter(r => !r.ink && r.z > 0).at(-1); // (the nearest box behind the letters: a badge's fill, a cap's inside)
  const ink = plain.filter(r => r.ink || (r.z === 0 && kind === 'k'));
  return { wide: smallSpanWidth([span], 1), boxes, face: [face.x, face.y, face.w, face.h],
    ink: ink.length ? [Math.min(...ink.map(r => r.x)), Math.min(...ink.map(r => r.y)), Math.max(...ink.map(r => r.x + r.w)), Math.max(...ink.map(r => r.y + r.h))] : null };
}
// The dot between two controls (rax/highlight.mjs:304), which stands on half a pixel where its room is odd.
function slash(text) {
  const boxes = drawn({ text, color: THEME.dim });
  return { wide: smallSpanWidth([{ text }], 1), boxes: boxes.map(r => [r.x, r.y, r.w, r.h, hex(r.color), hex(r.color), '']) };
}

const marks = {};
// rax's spans → the room's: { b } a badge, { k, c } a cap, { d } the dot, { t, c } words.
const said = spans => spans.filter(s => s.badge || s.cap || s.text).map(s => {
  if (s.badge) { marks['b:' + s.badge] ??= mark('b', s.badge); return { b: s.badge }; }
  if (s.cap) { marks['k:' + s.cap] ??= mark('k', s.cap); return s.color == null ? { k: s.cap } : { k: s.cap, c: hex(s.color) }; }
  if (s.text.trim() === '/') { marks['d:' + s.text] ??= slash(s.text); return { d: s.text }; }
  return { t: s.text, c: hex(s.color) };
});
// Lists of rows, each kept once.
const lists = [], seen = new Map();
const keep = rows => {
  const text = JSON.stringify(rows);
  if (!seen.has(text)) { seen.set(text, lists.length + 1); lists.push(rows); }
  return seen.get(text);
};
const hint = line => said(colourRow(hintSpans(line, THEME.text))); // (rax/view.mjs:10230, :10349)
const bits = (n, names) => Object.fromEntries(names.map((name, i) => [name, !!((n >> i) & 1)]));
const key = (input, flags) => input + ':' + flags.map(Number).join('');

// 🧭 The foot (rax/view.mjs:10223 footLines): how to move while the body stands, then the next thing to try.
// The room has no wrist (`equipped` is not), no lock, and always a kite (client/Kite.luau).
const foot = {};
for (const input of ['pad', 'keys']) for (let n = 0; n < 128; n++) {
  const f = bits(n, ['still', 'learning', 'swimming', 'ground', 'third', 'jumped', 'ducked']);
  const p = { alive: true, swimming: f.swimming, onGround: f.ground };
  const lines = movementHints(p, input, { still: f.still, learning: f.learning, tried: { jump: f.jumped, duck: f.ducked }, equipped: false, povkite: true, third: f.third, locked: false, stickless: false });
  foot[key(input, Object.values(f))] = keep(lines.map(hint));
}

// 🤸 What the body can do now (rax/view.mjs:10343 trickHints). The room has rax's flips, its duck and its
// skateboard; it has no slide, wall run, hop chain or wings (client/Flip.luau:43), so those are asked as absent:
// a body going fast on the ground is asked as one going slowly, and no run has a second jump.
const tricks = {};
for (const input of ['pad', 'keys']) {
  for (let n = 0; n < 64; n++) {
    const f = bits(n, ['ground', 'swimming', 'ducked', 'flipping', 'open', 'rising']);
    const p = { alive: true, onGround: f.ground, swimming: f.swimming, crouchT: f.ducked ? 1 : 0, vx: 0, vz: 0, vy: f.rising ? 10 : 0, wings: 0, hopChain: 0,
      footTrick: f.flipping ? 'backflip' : null, flipOpen: f.flipping && f.open ? { at: 8, t0: .3 } : null };
    tricks[key(input, Object.values(f))] = keep(trickHints(p, input, null, false, false, false).map(hint));
  }
  // (On the board: down, in the air, in the air with the board turning under it, and fallen.)
  const board = { ground: { onGround: true }, air: { onGround: false }, flip: { onGround: false, flip: .5 }, bail: { onGround: true, bail: 1 } };
  for (const [name, b] of Object.entries(board)) {
    const p = { alive: true, onGround: b.onGround, monowheel: { type: 'skateboard', bail: b.bail || 0, flip: b.flip } };
    tricks[input + ':' + name] = keep(trickHints(p, input, null, false, false, false).map(hint));
  }
}

// 🛹 A board's keys, for a while after getting on (rax/view.mjs:10287, :390 legendRows). Only the rows whose
// every control the room reads are kept (rax/INPUT.md:870 R3): `reads` is what client/Io.luau and Gun.luau read.
const reads = { pad: ['LS', 'RS', 'A', 'B', 'X', 'Y', 'L3', 'R3', 'LT', 'RT', 'RB'], keys: ['w', 'a', 's', 'd', 'space', 'shift', 'c', 'x', 'b', 'z', 'f', 'e', 'caps', 'tab', '[', ']'] };
const read = input => row => row.every(s => !(s.b || s.k) || reads[input].includes(s.b || s.k));
const ride = Object.fromEntries(['pad', 'keys'].map(input =>
  [input, keep(legendSpanRows(input, {}, SKATE_LEGEND[input], hintSpans, THEME.dim).map(said).filter(read(input)))]));

// 👇 A control that is down says what it does (rax/view.mjs:10360, rax/hud.mjs:534 heldControlHints), in the
// room's own cases: on foot, with the gun, with a thing in hand, in the pool, on the board and in the air on it.
const CODES = { w: 'KeyW', a: 'KeyA', s: 'KeyS', d: 'KeyD', space: 'Space', shift: 'ShiftLeft', ctrl: 'ControlLeft', alt: 'AltLeft', c: 'KeyC', x: 'KeyX', z: 'KeyZ', b: 'KeyB', f: 'KeyF', e: 'KeyE',
  caps: 'CapsLock', tab: 'Tab', '[': 'BracketLeft', ']': 'BracketRight' }; // (🎯 the lock's keys: client/Lock.luau)
const body = { wrist: false, povkite: true, third: false, cameraStick: false };
const cases = {
  foot: body, gun: { ...body, gun: true, item: true, carryingGear: true }, item: { ...body, item: true, carryingGear: true },
  swim: { ...body, swimming: true }, board: { ...body, board: 'skateboard', vehicle: 'step off' },
  boardAir: { ...body, board: 'skateboard', vehicle: 'step off', air: true },
  // (🎯 Locked on, with the gun and with empty hands: client/Lock.luau. rax/hud.mjs:494-511.)
  lock: { ...body, gun: true, item: true, carryingGear: true, locked: true }, lockBare: { ...body, locked: true },
};
const captions = {};
for (const input of ['pad', 'keys']) for (const [name, context] of Object.entries(cases)) {
  const controls = input === 'pad' ? [...reads.pad, 'D<', 'D>'] : Object.keys(CODES);
  for (const control of controls) {
    const row = heldControlHints({}, 0, input, [input === 'pad' ? control : CODES[control]], context)[0];
    if (!row) continue;
    // (As rax/view.mjs:10366-10378: the caps, then the action, paper while held and dim after.)
    const caps = input === 'keys' ? [{ cap: row.keys[0].key }] : hintSpans(`[${row.keys[0].key}]`, THEME.text, false);
    const line = color => said(colourRow([...caps, { text: ' ' + row.action, color }]));
    const held = line(THEME.text), after = line(THEME.dim), n = caps.length;
    ((captions[input] ??= {})[name] ??= {})[control] = { action: row.action, cap: held.slice(0, n), held: held.slice(n), after: after.slice(n) };
  }
}

// 🎮 A pad said in its own buttons. rax says every pad in A, B, X and Y (rax/highlight.mjs:18 BUTTONS) and has no
// drawing of any other: its decree only names a PlayStation pad's (rax/INPUT.md:160-161: Cross, Circle, Square
// and Triangle for A, B, X and Y, R1 for RB, L2 for LT). So the marks below are the room's own, made as rax makes
// a badge. `marks`: rax's button → the mark drawn for it. `names`: what the button is called. Which pad is in
// the hand is shared/Pads.luau's to say. (An Xbox pad, and one Roblox does not know, are rax's own marks. Roblox
// does not tell a Nintendo pad from those, so there is none here.)
const FAMILIES = {
  playstation: { like: 'DualSense', marks: { A: 'cross', B: 'circle', X: 'square', Y: 'triangle', LB: 'L1', RB: 'R1', LT: 'L2', RT: 'R2' },
    names: { A: 'Cross', B: 'Circle', X: 'Square', Y: 'Triangle', LB: 'L1', RB: 'R1', LT: 'L2', RT: 'R2', LS: 'left stick', RS: 'right stick', L3: 'L3', R3: 'R3', START: 'Options', BACK: 'Create' } },
};
// The four shapes, five pixels square.
const SHAPES = {
  cross: ['#...#', '.#.#.', '..#..', '.#.#.', '#...#'],
  circle: ['.###.', '#...#', '#...#', '#...#', '.###.'],
  square: ['#####', '#...#', '#...#', '#...#', '#####'],
  triangle: ['..#..', '.#.#.', '.#.#.', '#...#', '#####'],
};
// A shape's badge, as rax's badge of a letter (rax/highlight.mjs:263-275): its shadow, its face as tall as a
// capital's, two clear pixels each side of the ink, white while held. The face is the colour rax paints that
// button on its drawing of the pad (rax/pad-art.mjs:67), and the shape rax's dark ink, as on its yellow Y
// (rax/highlight.mjs:22): those colours are light.
function shape(name, button, like) {
  const rows = SHAPES[name], model = mark('b', button), [, top, , tall] = model.face, wide = rows[0].length + 4;
  const [shadow, face] = model.boxes, ink = hex(BUTTONS.Y.ink), over = top + (tall - rows.length) / 2;
  if (!Number.isInteger(over)) throw new Error(`legend.mjs: ${name} does not stand on whole pixels`);
  const fill = padArt(like).ink[button];
  if (fill === undefined || fill === padArt('').ink[button]) throw new Error(`legend.mjs: rax/pad-art.mjs no longer paints a ${like}'s ${button}`);
  const boxes = [[1, top + 1, wide, tall, shadow[4], shadow[5], ''], [0, top, wide, tall, hex(fill), face[5], '']];
  rows.forEach((row, y) => { for (const m of row.matchAll(/#+/g)) boxes.push([2 + m.index, over + y, m[0].length, 1, ink, ink, '']); });
  return { wide: wide + 1, boxes, face: [0, top, wide, tall], ink: null, shape: [2, over, 2 + rows[0].length, over + rows.length] };
}
// A button rax has under another name: rax's own badge of the new letters. A trigger's does not light and has
// its fill (rax/highlight.mjs:76, :96), which rax gives only to the names LT and RT: they are put here.
function renamed(name, button) {
  const m = mark('b', name), press = (marks['b:' + button] ??= mark('b', button)).boxes.find(b => b[6] === 'press');
  if (!press) return m;
  const boxes = m.boxes.map(b => [b[0], b[1], b[2], b[3], b[4], b[4], b[6]]);
  boxes.splice(2, 0, [...m.face, press[4], press[5], 'press']);
  return { ...m, boxes };
}
const pads = {};
for (const [family, { like, marks: own, names }] of Object.entries(FAMILIES)) {
  for (const [button, name] of Object.entries(own)) marks['b:' + name] ??= SHAPES[name] ? shape(name, button, like) : renamed(name, button);
  pads[family] = { marks: own, names };
}

// 📐 The foot's box for one row at one unit, asked of rax's footRows (rax/hud-strips.mjs:48) on a tall and a short screen.
const tall = footRows({ unit: 1, width: 1000, height: 1000, safeX: 0, safeY: 0, wide: 0, count: 1 });
const short = footRows({ unit: 1, width: 1000, height: 100, safeX: 0, safeY: 0, wide: 0, count: 1 });
const shortUnder = Number(found(/step = \(height < (\d+) \* unit \? 11 : 14\)|rowPitch/, 'a row pitch')[1] || 240);

export const legend = () => ({
  marks, lists, first: foot, tricks, ride, captions, pads,
  // (`line`: a row's line is 4 under its top, rax/view.mjs:10480 and :13011. `keep`: a caption stays 850 ms after
  // its control is let go, rax/hud.mjs:559. `brief` and `give`: rax/view.mjs:10403, :10413.)
  pitch: { pad: Number(pitch[1]), keys: Number(pitch[2]) }, line: 4,
  foot: { step: tall.step, stepShort: short.step, shortUnder, lift: tall.lift, pad: tall.box.w },
  intro: ms('INTRO_MS') / 1000, still: ms('STILL_MS') / 1000, board: ms('BIKE_KEYS_MS') / 1000,
  lingers: Number((String(heldControlHints).match(/now - entry\.last >= (\d+)/) || [])[1] ?? NaN) / 1000,
  slideSpeed: FOOTWORK.slideSpeed,
  theme: { text: hex(THEME.text), dim: hex(THEME.dim), ink: hex(INK) },
});

// Run alone, it says what it baked: `node legend.mjs`.
if (import.meta.url === `file://${process.argv[1]}`) {
  const l = legend();
  console.log(JSON.stringify({ marks: Object.keys(l.marks), lists: l.lists.length, pitch: l.pitch, foot: l.foot, intro: l.intro, still: l.still, board: l.board, lingers: l.lingers }, null, 1));
  for (const [i, rows] of l.lists.entries()) console.log(i + 1, rows.map(row => row.map(s => s.b ? `[${s.b}]` : s.k ? `{${s.k}}` : s.d ? ' / ' : s.t).join('')).join('  |  '));
  for (const [input, byCase] of Object.entries(l.captions)) for (const [name, controls] of Object.entries(byCase))
    console.log(input, name, Object.entries(controls).map(([c, v]) => `${c}=${v.action}`).join(', '));
}
