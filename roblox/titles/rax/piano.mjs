// The walkway's piano and its voice pad for the room, out of rax's own modules (rax/bell-grip.mjs PAD, padMounts,
// VOICE_PANEL; rax/bowl-walk.mjs WALK; rax/glow-stones.mjs stonePixel, glowStones, glassTexture; rax/pool-view.mjs;
// rax/walkway-piano.mjs; rax/pieces/midi-pad.mjs KEYS; rax/panel.mjs; AC's lib/notepat-programs.mjs and
// lib/cursor-shape.mjs), and the plain tone's envelope (sounds.mjs PIANO_TONE). Written as one Luau table, which
// client/Piano.luau, client/MidiPad.luau and server/Piano.server.luau read. Lengths are rax's metres and places
// are rax's own (its z is Roblox's -z).  node roblox/titles/rax/piano.mjs
import { readFileSync, writeFileSync } from 'node:fs';
import { PAD, padMounts, VOICE_PANEL } from '../../../rax/bell-grip.mjs';
import { WALK } from '../../../rax/bowl-walk.mjs';
import { glassTexture, glowStones, stonePixel } from '../../../rax/glow-stones.mjs';
import { KEYS } from '../../../rax/pieces/midi-pad.mjs';
import { BOWL_SCREEN_REACH } from '../../../rax/panel.mjs';
import { GM_PROGRAM_NAMES } from '../../../system/public/aesthetic.computer/lib/notepat-programs.mjs';
import { cursorCells } from '../../../system/public/aesthetic.computer/lib/cursor-shape.mjs';
import { PIANO_TONE, piano, sounds } from './sounds.mjs';

const n = v => String(Math.round(v * 1e5) / 1e5);
const list = values => `{ ${values.join(', ')} }`;
const hex = rgb => '0x' + rgb.map(v => Math.max(0, Math.min(255, Math.round(v))).toString(16).padStart(2, '0')).join('');
// A number or a colour rax keeps to itself in a module: read out of its source, and missed loudly if it moves.
const source = name => readFileSync(new URL('../../../rax/' + name, import.meta.url), 'utf8');
function number(text, name) {
  const found = new RegExp('\\b' + name + '\\s*=\\s*(-?[\\d.]+)').exec(text);
  if (!found) throw new Error(`piano.mjs: ${name} is not where it was in rax`);
  return Number(found[1]);
}
function colour(text, name) {
  const found = new RegExp('\\b' + name + '\\s*=\\s*\\[(\\d+),\\s*(\\d+),\\s*(\\d+)\\]').exec(text);
  if (!found) throw new Error(`piano.mjs: ${name} is not where it was in rax`);
  return hex(found.slice(1, 4).map(Number));
}
const glow = source('glow-stones.mjs'), pool = source('pool-view.mjs'), walkway = source('walkway-piano.mjs'), pad = source('pieces/midi-pad.mjs');

// The light a key casts when it is down (glow-stones.mjs `notes`: one for each of C D E F G A B) and the letter's
// pixels (GLYPHS: seven rows of five, the first row the letter's head).
const notes = /const notes = \[([\s\S]*?)\];/.exec(glow);
if (!notes) throw new Error('piano.mjs: glow-stones.mjs notes moved');
const clear = [...notes[1].matchAll(/\[([\d.]+),([\d.]+),([\d.]+)\]/g)].map(m => m.slice(1, 4).map(v => 255 * Number(v)));
const letters = {};
for (const m of glow.matchAll(/\b([A-G]):'([01 ]+)'/g)) letters[m[1]] = m[2].split(' ');
if (clear.length !== 7 || Object.keys(letters).length !== 7) throw new Error('piano.mjs: glow-stones.mjs notes or GLYPHS moved');
// → a letter's pixels as runs along its rows: { col, row, length … }
const runs = rows => rows.flatMap((row, y) => [...row.matchAll(/1+/g)].map(m => [m.index, y, m[0].length])).flat();

// A key's colours, by rax's own software lens (glow-stones.mjs stonePixel) over the glass tile's mean grain
// (glassTexture): the pane at rest and with a foot on it, and the inlaid band near the lip (gold at every C).
const tile = new Uint8ClampedArray(64 * 64 * 4);
glassTexture(tile, 64, 64);
const grain = [0, 1, 2].map(c => { let sum = 0; for (let i = c; i < tile.length; i += 4) sum += tile[i]; return sum / (64 * 64); });
const stones = glowStones(), mounts = padMounts(), out = new Float32Array(4);
const lens = (p, r, held) => {
  const pads = padMounts();
  pads[p.k].held = held ? 1 : 0;
  const data = stones(0, pads, 1, null, null, null, null, null);
  stonePixel(out, data, Math.sin(p.yaw) * r, Math.cos(p.yaw) * r, grain, 0);
  return hex([...out.subarray(0, 3)]);
};
// (The letter is read off the middle of the key, which the lens would ink: the pane is sampled beside it.)
// (glow-stones.mjs stoneShader: `pane`, the glass beginning in from a key's edge; `band`, its circle out from the lip and half its width.)
const shader = (pattern, what) => { const found = pattern.exec(glow); if (!found) throw new Error(`piano.mjs: the shader's ${what} moved`); return Number(found[1]); };
const JOINT = shader(/pane=smoothstep\((\.\d+)-aa/, 'pane'), BAND = shader(/abs\(along-(\.\d+)\)/, 'band'), BAND_HALF = shader(/smoothstep\(\.\d+-aa,(\.\d+)\+aa,abs\(along/, 'band width');
const PANE_AT = PAD.r + 0.6, BAND_AT = WALK.inner + BAND;
const keys = mounts.filter(p => p.key).map(p => {
  const d = Math.min(p.k, PAD.count - p.k), letter = 'CDEFGAB'[d % 7];
  return `{ k = ${p.k}, yaw = ${n(p.yaw)}, x = ${n(p.x)}, z = ${n(p.z)}, midi = ${p.step + 21}, letter = "${letter}", `
    + `rest = ${lens(p, PANE_AT, false)}, lit = ${lens(p, PANE_AT, true)}, band = ${lens(p, BAND_AT, false)}, bandLit = ${lens(p, BAND_AT, true)}, light = ${hex(clear[d % 7])} }`;
});

// The pad's picture: its keys, its colours, the MIDI mark's pixels (midi-pad.mjs socket) and the mouse on it.
const mark = new Set();
{
  const cx = 13, cy = 13, r = 9; // (midi-pad.mjs paint: socket(…, 13, 13, 9, …))
  for (let a = 0; a < 64; a++) { const t = (a / 64) * Math.PI * 2; mark.add(`${Math.round(cx + Math.cos(t) * r)},${Math.round(cy + Math.sin(t) * r)}`); }
  for (let i = 0; i < 3; i++) for (let j = 0; j < 3; j++) mark.add(`${cx - 1 + i},${cy - r + j}`);
  for (let p = 0; p < 5; p++) {
    const t = Math.PI * (p / 4), px = Math.round(cx + Math.cos(t) * (r - 4)), py = Math.round(cy + 1 + Math.sin(t) * (r - 4));
    for (let i = 0; i < 2; i++) for (let j = 0; j < 2; j++) mark.add(`${px - 1 + i},${py - 1 + j}`);
  }
}
const grid = Array.from({ length: 32 }, (_, y) => Array.from({ length: 32 }, (_, x) => (mark.has(`${x},${y}`) ? '1' : '0')).join(''));
const inks = ['BLACK', 'CAP', 'CAP_OVER', 'CAP_EDGE', 'LEGEND', 'RED', 'DIM', 'TYPED'].map(name => `${name} = ${colour(pad, name)}`);
// (lib/cursor-shape.mjs cursorCells: the dab of light, the shadow, the dot and its four arms; what shows under 2% is left out.)
const cursor = down => list(cursorCells(down).filter(c => c[3] >= 0.02).map(([dx, dy, rgb, a]) => `{ ${dx}, ${dy}, ${hex(rgb)}, ${n(a)} }`));

// How loud each sound is before sound.mjs makes it as loud as a file can be, without rax's master (as obby.mjs: peaks).
const peaks = Object.entries({ ...piano(), eyeClick: sounds().eyeClick }).map(([name, samples]) => {
  let most = 0;
  for (const s of samples) most = Math.max(most, Math.abs(s));
  return `${name} = ${n(most / 1.8)}`;
});

writeFileSync(new URL('./src/shared/PianoPlan.luau', import.meta.url), `-- Made by piano.mjs from rax/bell-grip.mjs, bowl-walk.mjs, glow-stones.mjs, pool-view.mjs, walkway-piano.mjs,
-- pieces/midi-pad.mjs, panel.mjs, AC's notepat-programs.mjs and cursor-shape.mjs, and sounds.mjs. Do not edit.
-- The piano in the walkway's floor and the pad that voices it: rax's metres, rax's places (its z is Roblox's -z).
--   walk      the deck: from its inner edge to its outer, its height, and the rail's circle
--   pad       the ring of slices: how many, how much of a turn each is, and the circle their middles lie on
--   joint     how far in from a slice's edge its glass begins; bandAt, bandHalf: the inlaid band's circle and half its width
--   keys      a key: its slice, its bearing and middle, its note (MIDI), its letter, the glass at rest and lit,
--             its band at rest and lit, and the light it casts
--   letters   a letter's pixels as runs: { col, row, length … }, five across and seven down, each \`cell\` metres
--   name      how long a letter stays after its key is let go, how quick it turns to its readers, how far off
--             a reader counts, and how far off its look's middle (pool-view.mjs noteFacing)
--   hold, release   seconds a note nobody lets go is held, and a let-go note takes to die (walkway-piano.mjs)
--   tone      the plain tone (sounds.mjs PIANO_TONE): the pitch its loop is at, its rise, fall and rest level,
--             the most its wave reaches, and the gain it is played through
--   panel     the pad on the rail: its middle, the way it is turned (degrees), its size and its pixels;
--             reach: how near an aim is met
--   pad keys  { label, x, y, w, h } in the pad's pixels · inks: its colours · mark: the MIDI socket, { col, row, length … }
--   cursor    the mouse on a screen, up and down: { dx, dy, colour, how much of it shows }
--   peaks     the loudest each sound is, at rax's level of 1
--   programs  the 128 General MIDI names, the first at 1
return {
	walk = { inner = ${n(WALK.inner)}, outer = ${n(WALK.outer)}, y = ${n(WALK.y)}, railAt = ${n(WALK.railAt)} },
	pad = { count = ${PAD.count}, turn = ${n(PAD.turn)}, r = ${n(PAD.r)}, at = ${n(PAD.at)}, span = ${PAD.span} },
	joint = ${n(JOINT)}, bandAt = ${n(BAND)}, bandHalf = ${n(BAND_HALF)}, top = ${n(mounts[0].y - WALK.y)},
	keys = {
		${keys.join(',\n\t\t')},
	},
	cell = ${n(number(glow, 'cell'))}, ink = ${hex([.035, .047, .10].map(v => v * 255))},
	letters = {
		${Object.entries(letters).map(([letter, rows]) => `${letter} = ${list(runs(rows))}`).join(',\n\t\t')},
	},
	name = { seconds = ${n(number(pool, 'NAME_SECONDS'))}, turn = ${n(number(pool, 'NAME_TURN'))}, far = ${n(number(pool, 'NAME_FAR'))}, cone = ${n(number(pool, 'NAME_CONE'))} },
	hold = ${n(number(walkway, 'HOLD_MS') / 1000)}, release = ${n(number(walkway, 'RELEASE'))},
	tone = { hz = ${n(PIANO_TONE.hz)}, attack = ${n(PIANO_TONE.attack)}, decay = ${n(PIANO_TONE.decay)}, sustain = ${n(PIANO_TONE.sustain)}, peak = ${n(PIANO_TONE.peak)}, gain = ${n(PIANO_TONE.gain)}, volume = ${n(PIANO_TONE.volume)} },
	panel = { x = ${n(VOICE_PANEL.x)}, y = ${n(VOICE_PANEL.y)}, z = ${n(VOICE_PANEL.z)}, yaw = ${n(VOICE_PANEL.yaw)}, w = ${n(VOICE_PANEL.w)}, h = ${n(VOICE_PANEL.h)}, cols = ${VOICE_PANEL.cols}, rows = ${VOICE_PANEL.rows}, deep = 0.02, reach = ${BOWL_SCREEN_REACH} },
	padKeys = {
		${KEYS.map(k => `{ label = "${k.label}", x = ${k.x}, y = ${k.y}, w = ${k.w}, h = ${k.h} }`).join(',\n\t\t')},
	},
	inks = { ${inks.join(', ')} },
	typing = ${n(number(pad, 'TYPING_MS') / 1000)}, asked = ${n(number(pad, 'ASKED_MS') / 1000)},
	mark = ${list(runs(grid))},
	cursor = { up = ${cursor(false)}, down = ${cursor(true)} },
	peaks = { ${peaks.join(', ')} },
	programs = ${list(GM_PROGRAM_NAMES.map(name => JSON.stringify(name.toLowerCase())))},
}
`);
console.log(keys.length, 'keys', KEYS.length, 'pad keys', mark.size, 'pixels of the mark', GM_PROGRAM_NAMES.length, 'voices');
