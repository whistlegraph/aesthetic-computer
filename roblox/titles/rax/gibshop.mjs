// The Gib Shop for the room, out of rax's own modules, so that a number changed in rax is changed here by
// running this again:  node roblox/titles/rax/gibshop.mjs
//
//   rax/midlife.mjs       gate, tables, showroom, entryGrace, pullSeconds, drop, warning; swim, approachingEntry,
//                         descent and falling, run here for the answers the Luau port is held to
//   rax/gib-place.mjs     shopCentre, shopWalls, shopSpawn, shopEntry, throughShopExit
//   rax/partitions.mjs    GIB_PARTITION: the shop's cube, `0,-4,0`; rax/lattice.mjs EDGE, a cube's 16 m
//   rax/gib-showroom.mjs  the two palettes (water and air), which it keeps to itself: read out of its source
//   rax/rax-mark.mjs      raxMark, the mark on the end wall that is the "rax" of "rax bowl"
//
// Written as src/shared/GibShop.luau (shared/Gib.luau reads it, and server/Midlife.luau and client/Midlife.luau
// through that) and tests/gib-cases.luau (tests/gib.luau). Lengths are rax's metres.
import { readFileSync, writeFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { gate, tables, showroom, entryGrace, pullSeconds, drop, warning, swim, approachingEntry, descent, falling } from '../../../rax/midlife.mjs';
import { shopCentre, shopWalls, shopSpawn, shopEntry, throughShopExit } from '../../../rax/gib-place.mjs';
import { GIB_PARTITION } from '../../../rax/partitions.mjs';
import { EDGE } from '../../../rax/lattice.mjs';
import { raxMark } from '../../../rax/rax-mark.mjs';

const n = v => String(Math.round(v * 1e6) / 1e6 + 0);
const list = values => `{ ${values.join(', ')} }`;
// A number or a table rax keeps to itself in a module: read out of its source, and missed loudly if it moves.
const source = name => readFileSync(new URL('../../../rax/' + name, import.meta.url), 'utf8');
function number(text, name) {
  const found = new RegExp('\\b' + name + '\\s*=\\s*(-?[\\d.]+)').exec(text);
  if (!found) throw new Error(`gibshop.mjs: ${name} is not where it was in rax`);
  return Number(found[1]);
}
function found(text, pattern, what) {
  const got = pattern.exec(text);
  if (!got) throw new Error(`gibshop.mjs: ${what} is not where it was in rax`);
  return got.slice(1).map(Number);
}
function palette(text, name) {
  const found = new RegExp('const ' + name + '=\\{([^}]*)\\}').exec(text);
  if (!found) throw new Error(`gibshop.mjs: the ${name} palette is not where it was in rax`);
  const inks = [...found[1].matchAll(/(\w+):0x([0-9a-f]{6})/g)].map(m => `${m[1]} = "${m[2]}"`);
  if (inks.length !== 6) throw new Error(`gibshop.mjs: the ${name} palette is not six inks`);
  return list(inks);
}
const midlife = source('midlife.mjs'), rooms = source('gib-showroom.mjs');
const { width, ceiling, end, exit } = showroom;
const [aside] = found(midlife, /clamp\(s\.x\+dx\*stride,-([\d.]+),\1\)/, 'how far aside a swimmer goes');
const [deep] = found(midlife, /clamp\(s\.y\+dy\*stride,-([\d.]+),\1\)/, 'how far up and down a swimmer goes');
const [behind, slack] = found(midlife, /clamp\(z,-([\d.]+),enter \? showroom\.end : Math\.max\(s\.z,gate\.z-([\d.]+)\)\)/, 'how far back a swimmer goes');
const [swimPace] = found(midlife, /approachSpeed : ([\d.]+);/, "the swim's pace");
const [runPace, walkPace] = found(source('world.mjs'), /shop \? \{runSpeed:([\d.]+),walkSpeed:([\d.]+)\}/, "the shop's pace");
const box = b => `{ ${['xMin', 'xMax', 'yMin', 'yMax', 'zMin', 'zMax'].map(k => n(b[k])).join(', ')}${b.shop ? ', shop = true' : ''}${b.ceiling ? ', ceiling = true' : ''} }`;
const mark = raxMark({ glitch: 0, shadow: false });

// rax's own answers, for tests/gib.luau.
const pose = p => `{ x = ${n(p.x)}, z = ${n(p.z)}, yaw = ${n(p.yaw)}, pitch = ${n(p.pitch)} }`;
const spawns = Array.from({ length: 30 }, (_, seat) => pose(shopSpawn(seat)));
const entries = [
  { x: 0, z: 11, yaw: 0, pitch: 0 }, { x: 1.2, z: 11.02, yaw: 33, pitch: -4 }, { x: -0.7, z: 13, yaw: -120, pitch: 40 },
  { x: 0.4, z: 11, pitch: -70 }, { x: -1.6, z: 24, yaw: 5, pitch: 12 },
].map(s => `{ ${pose({ yaw: 0, pitch: 0, ...s })}, ${pose(shopEntry(s))} }`);
const exits = [[0, 3.55], [1.6, 3.55], [1.7, 3.55], [0, 1.9], [0, 1.85], [-1.1, 4.8], [4, -2]].map(([x, z]) =>
  `{ ${n(x)}, ${n(z)}, ${!!throughShopExit({ alive: true, onGround: true, x, z })} }`);
// A swim or a fall, a sixtieth at a time: what is held each step, and where the body is every tenth step
// until it is in the shop, out of time, or the steps are done.
const told = c => `{ ${n(c.fwd || 0)}, ${n(c.right || 0)}, ${c.buttons || 0}, ${n(c.yaw || 0)}, ${n(c.pitch || 0)} }`;
const runs = [
  ['water', 0, 200, () => ({ fwd: 1 })],
  ['water', 1.25, 400, i => (i < 90 ? { fwd: 1, right: 0.5, yaw: 12, pitch: 18 } : i < 150 ? null : { fwd: 1, yaw: -8, pitch: -9, buttons: i % 40 < 20 ? 1 : 0 })],
  ['water', 0, 300, i => (i < 40 ? { right: -1, buttons: 2 } : i < 80 ? { fwd: 0.1 } : { fwd: 1, yaw: 0.5 * (i - 80), pitch: 5 })],
  ['water', 0, 300, i => ({ fwd: 1, yaw: 25 })],
  ['air', 0, 90, () => ({ fwd: 1 })],
  ['air', 0, 120, i => ({ fwd: i < 50 ? 0.6 : 1, right: i < 30 ? 1 : -0.3, yaw: i < 30 ? -20 : 14, buttons: i > 20 && i < 26 ? 1 : i > 60 ? 2 : 0 })],
  ['air', 0, 120, i => (i < 12 ? null : { fwd: 1, yaw: 40 })],
].map(([kind, lead, steps, hold]) => {
  let s = kind === 'water' ? { ...descent(lead), kind } : { ...falling(0) };
  const held = [], seen = [];
  for (let i = 0; i < steps; i++) {
    const c = hold(i);
    held.push(c ? told(c) : 'false');
    s = swim(s, c, 1 / 60);
    if (i % 10 === 9 || s.phase === 'hall' || s.phase === 'return')
      seen.push(`{ ${i + 1}, "${s.phase}", ${n(s.x)}, ${n(s.y)}, ${n(s.z)}, ${n(s.vy || 0)}, ${approachingEntry(s)} }`);
    if (s.phase === 'hall' || s.phase === 'return') break;
  }
  return `{ kind = "${kind}", lead = ${n(lead)}, held = ${list(held)},\n\t\t\tseen = ${list(seen)} }`;
});

const baked = () => `-- Made by gibshop.mjs from rax/midlife.mjs, gib-place.mjs, partitions.mjs, lattice.mjs, gib-showroom.mjs and rax-mark.mjs. Do not edit.
-- Run it again when rax's shop changes:  node roblox/titles/rax/gibshop.mjs
-- The Gib Shop, in rax's metres.
--   address, cube, edge   the shop's cube in rax's lattice and a cube's side: four cubes under the origin's
--   approach   the swim or the fall to the shop, in its own coordinates (midlife.mjs): the eye starts at 0, 0, 0, ahead
--              is +z, and x is turned about when it is drawn. gate: the ring. reach: how far aside, up, down and back
--              a body may go. tables and exit: where they are on the way. floor: the gallery's floor under the eye's level
--   room       the shop as a room (gib-place.mjs): its middle is 0, 0, 0 on the floor, ahead is +z (Roblox's -z).
--              centre: the approach's z of the room's middle. half, front, back, roof: its walls. walls: shopWalls,
--              { xMin, xMax, yMin, yMax, zMin, zMax }. tables: { x, z, wide, deep, high }. exit: the hole back to the bowl
--   pace       metres a second: the swim, the fall, and a walk and a run in the shop (world.mjs:1191)
--   times      seconds: the swim, its warning, the pull down the hole, and what a body making for the ring is given
--   water, air the two palettes, by what the body died of
--   mark       the end wall's mark: its pixels across and down, and each as { x, y, colour }
return {
	address = "${GIB_PARTITION.address}", cube = { ${GIB_PARTITION.cube.x}, ${GIB_PARTITION.cube.y}, ${GIB_PARTITION.cube.z} }, edge = ${EDGE},
	approach = { gate = { x = ${n(gate.x)}, z = ${n(gate.z)}, radius = ${n(gate.radius)} }, floor = ${n(exit.y)}, ceiling = ${n(ceiling)}, ending = ${n(end)},
		reach = { x = ${n(aside)}, y = ${n(deep)}, back = ${n(behind)}, slack = ${n(slack)} }, start = ${n(falling(0).y)}, drop = ${n(falling(0).vy)},
		exit = { x = ${n(exit.x)}, z = ${n(exit.z)}, radius = ${n(exit.radius)} } },
	room = { centre = ${n(shopCentre)}, half = ${n(width)}, front = ${n(gate.z - shopCentre)}, back = ${n(end - shopCentre)}, roof = ${n(ceiling - exit.y)},
		walls = ${list(shopWalls.map(box))},
		tables = ${list(tables.map(t => `{ x = ${n(-t.x)}, z = ${n(t.z - shopCentre)}, wide = ${n(t.width)}, deep = ${n(t.depth)}, high = ${n(t.height)} }`))},
		exit = { x = ${n(-exit.x)}, z = ${n(exit.z - shopCentre)}, radius = ${n(exit.radius)} } },
	pace = { swim = ${n(swimPace)}, fall = ${number(midlife, 'approachSpeed')}, walk = ${n(walkPace)}, run = ${n(runPace)} },
	times = { swim = ${n(drop)}, warning = ${n(warning)}, pull = ${n(pullSeconds)}, grace = ${n(entryGrace)}, hold = ${number(midlife, 'strokeHold')} },
	water = ${palette(rooms, 'water')},
	air = ${palette(rooms, 'air')},
	mark = { wide = ${mark.w}, high = ${mark.h}, pixels = ${list(mark.pixels.map(p => `{ ${p.x}, ${p.y}, "${p.color.slice(1)}" }`))} },
}
`;
const cases = () => `-- Made by gibshop.mjs: rax's own answers (gib-place.mjs shopSpawn, shopEntry, throughShopExit; midlife.mjs swim, approachingEntry). Do not edit.
return {
	-- where seat 0, 1, 2 … comes in by the door
	spawns = ${list(spawns)},
	-- a body through the ring (the approach's x and z), and where the shop has it
	entries = ${list(entries)},
	-- a place in the shop, and whether a body standing there goes down the hole
	exits = ${list(exits)},
	-- held = what is held at each sixtieth: { ahead, aside, buttons, yaw, pitch } or false for nothing heard
	-- seen = { after how many steps, the phase, x, y, z, the fall's speed, whether it is making for the ring }
	runs = {
		${runs.join(',\n\t\t')},
	},
}
`;

// (parity.mjs makes these again from rax as it is now, and `titles.mjs check rax` fails when one is behind.)
export const FILES = { 'src/shared/GibShop.luau': baked, 'tests/gib-cases.luau': cases };
if (process.argv[1] === fileURLToPath(import.meta.url)) {
  for (const [file, make] of Object.entries(FILES)) writeFileSync(new URL('./' + file, import.meta.url), make());
  console.log(JSON.stringify({ address: GIB_PARTITION.address, walls: shopWalls.length, mark: mark.pixels.length, runs: runs.length }));
}
