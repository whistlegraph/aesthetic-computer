// Where the raxbowl's things are and what starts them, for the room, out of rax's own modules, so that a person
// on the web and a person in the room stand on the same stone:  node roblox/titles/rax/places.mjs
//
//   rax/bank-stone.mjs         bankButton, HEADS_BUTTON, FLOWER_BUTTON; atButton, atDoorStone, facesStone (the press)
//   rax/obby.mjs               OBBY_BUTTON, FIRE_BUTTON · rax/raxette.mjs RACK, ROCKET_BUTTON · rax/bowl-soccer.mjs SERVE
//   rax/jungle-door.mjs        JUNGLE_STONE · rax/fungus-stone.mjs DRAWING_STONE · rax/battlefield-stones.mjs fieldDoors
//   rax/view.mjs               the order the floor is given its sockets in (read from its source: it is a screen's module)
//   rax/flagstones.mjs         flagstones, run with those sockets and rax's own song for every stone's middle and note
//   rax/stone-song.mjs         StoneSong · rax/stone-plug.mjs STONE_SCALE, and a plug's colours
//   rax/heads-round.mjs        HATCHES, HATCH_HOMES, REEL_STOPS · rax/world.mjs spawnPoint, BOWL_SPAWN, skyEntry, SCHEME_LEAD
//   rax/bell-grip.mjs          CHIME, BELL_GRIP · rax/bowl-walk.mjs WALK · rax/trampoline.mjs BOWL_TRAMPOLINE
//   rax/bowl-ship.mjs          the sea clock, the oil's lip, SHIP_SEA · rax/match.mjs rimDrop (read from its source)
//
// Written as src/shared/Places.luau, which shared/Stones.luau, shared/Bank.luau and the server read, and as
// tests/places-cases.luau, rax's own answers, which tests/places.luau holds them to. A number rax keeps inside a
// module is read out of its source, and missed loudly if it moves (as piano.mjs does). Lengths are rax's metres
// and places are rax's own (its z is Roblox's -z). parity.mjs says when either file is behind rax.
import { readFileSync, writeFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { HEADS_BUTTON, FLOWER_BUTTON, atButton, atDoorStone, facesStone } from '../../../rax/bank-stone.mjs';
import { OBBY_BUTTON, FIRE_BUTTON } from '../../../rax/obby.mjs';
import { RACK, ROCKET_BUTTON } from '../../../rax/raxette.mjs';
import { SERVE } from '../../../rax/bowl-soccer.mjs';
import { JUNGLE_STONE } from '../../../rax/jungle-door.mjs';
import { DRAWING_STONE } from '../../../rax/fungus-stone.mjs';
import { fieldDoors } from '../../../rax/battlefield-stones.mjs';
import { flagstones } from '../../../rax/flagstones.mjs';
import { StoneSong } from '../../../rax/stone-song.mjs';
import { STONE_SCALE } from '../../../rax/stone-plug.mjs';
import { HATCHES, HATCH_HOMES, REEL_STOPS } from '../../../rax/heads-round.mjs';
import { bowlHeight, BOWL_COURT } from '../../../rax/skate-bowl.mjs';
import { BANK_INSETS, WALK } from '../../../rax/bowl-walk.mjs';
import { CHIME, BELL_GRIP } from '../../../rax/bell-grip.mjs';
import { BOWL_TRAMPOLINE } from '../../../rax/trampoline.mjs';
import { FULL_AT, DRAIN_AT, WASH_END, WASH_AT, SEA_PERIOD, SHIP_SEA, oilFront, oilContact } from '../../../rax/bowl-ship.mjs';
import { HZ, CFG, STAGE_HALF, BARE_STAGE, SCHEME_LEAD, BOWL_SPAWN, SKY_ENTRY_HEIGHT, spawnPoint, eyeHeightOf } from '../../../rax/world.mjs';

if (!BARE_STAGE) throw new Error('places.mjs: rax is not its open bowl here (RAX_FULL_STAGE, or a node test): run it plainly');
const n = v => String(Math.round(v * 1e5) / 1e5 || 0);
const list = values => `{ ${values.join(', ')} }`;
const hex = c => `0x${c.toString(16).padStart(6, '0')}`;
const source = name => readFileSync(new URL('../../../rax/' + name, import.meta.url), 'utf8');
// A number rax keeps to itself: the first group of `pattern` in its source.
function read(text, pattern, what) {
  const found = pattern.exec(text);
  if (!found) throw new Error(`places.mjs: ${what} is not where it was in rax`);
  return found.slice(1).map(Number);
}
const bank = source('bank-stone.mjs'), plug = source('stone-plug.mjs'), view = source('view.mjs'), match = source('match.mjs');
const world = source('world.mjs'), ship = source('bowl-ship.mjs'), tramp = source('trampoline.mjs');

// 🪨 The stones that start a thing. `on`: the room runs it. The rest are laid where rax has them, grey and dead
// (rax draws a stone that cannot be pressed the same way: stone-plug.mjs:82).
const ON = new Set(['flying-heads', 'obby', 'soccer', 'rocket']); // (⚽ Raxball: server/Raxball.luau)
const NAMED = {
  SERVE: ['soccer', 'Raxball', SERVE], OBBY_BUTTON: ['obby', 'Obby', OBBY_BUTTON], FIRE_BUTTON: ['fire', 'Sad Campfire', FIRE_BUTTON],
  FLOWER_BUTTON: ['flower', 'Freaky Flower', FLOWER_BUTTON], RACK: ['saber', 'Saber duel', RACK], HEADS_BUTTON: ['flying-heads', 'Flying Heads', HEADS_BUTTON],
  ROCKET_BUTTON: ['rocket', 'Rocket Fight', ROCKET_BUTTON], JUNGLE_STONE: ['jungle', 'Jungle door', JUNGLE_STONE], DRAWING_STONE: ['drawing', 'Drawing stone', DRAWING_STONE],
};
// The floor's sockets in the order view.mjs gives them (view.mjs:1388): the doors to the fields, then the games.
const [, order] = /socket: bowl && \[\.\.\.Object\.values\(travelSites\), \.\.\.\(activities \?\s*\[([A-Z_, ]+)\] : \[\]\)\]/.exec(view) ?? [];
if (!order || !/const travelSites = Object\.fromEntries\(fieldDoors\.map\(d=>\[d\.id,d\.site\]\)\)/.test(view)) throw new Error('places.mjs: the floor\'s sockets are not where they were in rax/view.mjs');
const sites = [
  ...fieldDoors.map(d => ({ id: d.id, name: d.label, site: d.site, door: true })),
  ...order.split(',').map(word => {
    const known = NAMED[word.trim()];
    if (!known) throw new Error(`places.mjs: rax/view.mjs has a stone this does not know: ${word.trim()}`);
    return { id: known[0], name: known[1], site: known[2], door: known[2] === JUNGLE_STONE };
  }),
];
// (bank-stone.mjs:8 seed, :21 atButton, :29 atDoorStone, :39 facesStone; stone-plug.mjs:64, :82)
const [seed, spacing] = read(bank, /const seed = \(a, spacing=([\d.]+)\) => \(\{u:([\d.]+)\*Math\.sin\(a\)/, 'a stone\'s seed').reverse();
const [reach] = read(bank, /Math\.hypot\(p\.x-button\.x, p\.z-button\.z\) < ([\d.]+) &&/, 'a stone\'s reach');
const [near] = read(bank, /bowlHeight\(p\.x,p\.z,STAGE_HALF\)\) < ([\d.]+);/, 'how near the marble a press is');
const [doorReach, doorLow, doorHigh] = read(bank, /Math\.hypot\(p\.x-stone\.x, p\.z-stone\.z\) < ([\d.]+) && feet > (-?[\d.]+) && feet < stone\.y \+ ([\d.]+);/, 'a door stone\'s reach');
const [over] = read(bank, /if \(distance < ([\d.]+)\) return true;/, 'how near a stone needs no look');
const [facing] = read(bank, /dz\*aim\.z > ([\d.]+) \* distance/, 'the look a press takes');
const [inset, faceDepth] = read(plug, /const inset=([\d.]+), faceDepth=(-?[\d.]+);/, 'a plug\'s face');
const inks = /const tint = enabled \? \[0x([0-9a-f]{6}),0x([0-9a-f]{6}),0x[0-9a-f]{6}\] : \[0x([0-9a-f]{6}),stone,stone\];/.exec(plug);
const [, stoneInk] = /^const stone = 0x([0-9a-f]{6});/m.exec(plug) ?? [];
const [, grout] = /quad\(\.\.\.pts,\[0x([0-9a-f]{6}),0x[0-9a-f]{6},stone,stone\]/.exec(plug) ?? [];
if (!inks || !stoneInk || !grout) throw new Error('places.mjs: a plug\'s colours are not where they were in rax/stone-plug.mjs');

// Every stone of the floor as rax lays it, with its sockets and its own song (view.mjs:1386).
const heightAt = (x, z) => bowlHeight(x, z, STAGE_HALF);
const song = new StoneSong(), middles = new Map();
flagstones(STAGE_HALF, heightAt, {
  court: BOWL_COURT, bowlPaint: true, bankInset: BANK_INSETS, song,
  socket: sites.map(s => ({ u: s.site.u, v: s.site.v, spacing: s.site.spacing, capture(point, edge) { middles.set(s.id, { point, edge }); } })),
});
const stones = sites.map(({ id, name, site, door }) => {
  const { point: [x, y, z], edge } = middles.get(id);
  // (A button's own middle is the same point, found alone: bank-stone.mjs:9. Raxball's is brought forward of the bank.)
  if (site !== SERVE && Math.hypot(site.x - x, site.y - y, site.z - z) > 1e-9) throw new Error(`places.mjs: ${id} is not where its own module has it`);
  // Its face, as obby.mjs has the obby's: a disc of the outline's mean reach, at the plug's size.
  const radius = edge.reduce((sum, [ex, ey, ez]) => sum + Math.hypot(ex - x, ey - y, ez - z), 0) / edge.length * STONE_SCALE * inset;
  const slot = HATCHES.indexOf(site), hatch = slot < 0 ? null : HATCH_HOMES[slot];
  return { id, name, on: ON.has(id), door, u: site.u, v: site.v, spacing: site.spacing, x, y, z, radius, hatch };
});
for (const id of ON) if (!stones.some(s => s.id === id)) throw new Error(`places.mjs: rax has no stone for ${id}`);

// 🧍 Where a body arrives (world.mjs:623 spawnPoint: round the mat, facing in), and the sky it comes back out of (:635).
const spawns = Array.from({ length: 16 }, (_, seat) => spawnPoint(seat, STAGE_HALF));
const [fall] = read(world, /y: landing\.y \+ SKY_ENTRY_HEIGHT, vy: -([\d.]+),/, 'the fall out of the sky');
const [dive] = read(world, /const DIVE_SPEED = ([\d.]+);/, 'the dive out of the sky');
// 🌊 The sea clock (bowl-ship.mjs:14, :23-30), the oil (:227-230) and what a wave leaves on the walk (match.mjs:179 rimDrop).
const [year, month, day] = read(ship, /const epoch = Date\.UTC\((\d+),(\d+),(\d+)\)\/1000,/, 'the sea\'s first second');
const [flood] = read(ship, /const FLOOD_AT = ([\d.]+);/, 'the flood');
if (!/const bearingStep = -Math\.PI\*\(3-Math\.sqrt\(5\)\);/.test(ship)) throw new Error('places.mjs: a wave\'s bearing is not where it was in rax');
const [oilLead, oilSpeed] = read(ship, /export const oilFront = t => WALK\.outer - \(t - ([\d.]+)\)\*([\d.]+);/, 'the oil\'s lip');
const [oilFrom, oilTo] = read(ship, /if \(age<([\d.]+) \|\| age>([\d.]+) \|\| !oilWave\(cycle\)/, 'the oil\'s time');
const [oilNear] = read(ship, /-oilFront\(age\)\) < ([\d.]+);/, 'the oil\'s reach');
const [dropTurn, dropSway, dropBeat, dropSkip] = read(match, /const a = slot \* Math\.PI \/ ([\d.]+) \+ ([\d.]+) \* Math\.sin\(cycle \* ([\d.]+) \+ slot \* ([\d.]+)\);/, 'a wave\'s drop');
const [dropOut, dropWander, dropStep] = read(match, /const radius = WALK\.inner \+ ([\d.]+) \+ ([\d.]+) \* Math\.cos\(cycle \+ slot \* ([\d.]+)\);/, 'a wave\'s drop');
if (!/const \{a, radius, x, z\} = rimDrop\(cycle, \(lane\+1\)\*3 \+ \(chalk \? 1 : 0\)\);/.test(match) || !/const chalk = !this\.soccer && cycle % 2 === 0;/.test(match))
  throw new Error('places.mjs: what a wave leaves is not where it was in rax/match.mjs');
const [matEdge, matSpan] = read(tramp, /\? clamp\(\(spring - ([\d.]+)\) \/ ([\d.]+), 0, 1\)/, 'the mat\'s aim');

const stone = s => `{ id = ${JSON.stringify(s.id)}, name = ${JSON.stringify(s.name)}, on = ${s.on}, door = ${s.door}, u = ${n(s.u)}, v = ${n(s.v)}, spacing = ${n(s.spacing)}, `
  + `x = ${n(s.x)}, y = ${n(s.y)}, z = ${n(s.z)}, radius = ${n(s.radius)}${s.hatch ? `, hatch = { x = ${n(s.hatch.x)}, y = ${n(s.hatch.y)}, z = ${n(s.hatch.z)} }` : ''} }`;

export const baked = () => `-- Made by places.mjs from rax/bank-stone.mjs, obby.mjs, raxette.mjs, bowl-soccer.mjs, jungle-door.mjs, fungus-stone.mjs,
-- battlefield-stones.mjs, view.mjs, stone-plug.mjs, heads-round.mjs, world.mjs, bell-grip.mjs, bowl-walk.mjs, trampoline.mjs,
-- bowl-ship.mjs and match.mjs. Do not edit. Run it again when rax moves a thing:  node roblox/titles/rax/places.mjs
-- Where the raxbowl's things are: rax's metres, rax's places (its z is Roblox's -z), the court's top at 0.
--   stones   a stone of the bank that starts a thing, in the order rax's floor takes them: its name, whether the room
--            runs it (on) and whether it is a door (reached from the water too); its seed on the unrolled marble and
--            how much of the floor it keeps clear (u, v, spacing); its middle on the bank, its face's reach, and
--            where what comes out of it comes to rest (hatch)
--   press    within \`reach\` of the stone over the ground, the feet within \`near\` of the marble, and the look within
--            \`facing\` (a cosine) of the way to it, which nobody within \`over\` needs · door: its own reach, and the feet
--            from \`low\` to \`high\` over the stone
--   plug     a stone's face: how much of its flagstone it is, and how far under the bank's face it lies
--   inks     a stone that can be pressed, its middle and its face; one that cannot; the flagstone round it and its grout
--   spawns   where a seat first stands: { x, z, yaw … }, yaw in rax's degrees · sky: how high over it a body comes
--            back, and how fast down, out of the air and out of the sea
--   lead     seconds from a press to the round · reels: when each of the three stops
--   tide     the sea clock: its first second, a wave's length, and the seconds into one that the flood starts, the
--            pool is full, it drains, it is gone, and the wave's things are left · sea: the sea's face
--   oil      the burning lip: the seconds of a wave it kills from and to, how near, and the line it is on,
--            walk.outer - (age - lead) * speed
--   drop     what a wave leaves on the walk (rimDrop): bearing = slot * pi / turn + sway * sin(cycle * beat + slot * skip),
--            radius = walk.inner + out + wander * cos(cycle + slot * step). A can's slot is three times its lane,
--            and cans come on the odd waves
--   bells    the five on the rail: a post's place in 64ths of a turn, the bracket, the hang, the cup, the fan, the grip
--   mat      the court's mat: its middle, its radius and ring, what a landing and a standing jump get back, and
--            where a full return starts and how far it is eased over
return {
	seed = ${n(seed)}, spacing = ${n(spacing)},
	stones = {
		${stones.map(stone).join(',\n\t\t')},
	},
	press = { reach = ${n(reach)}, near = ${n(near)}, facing = ${n(facing)}, over = ${n(over)} },
	door = { reach = ${n(doorReach)}, low = ${n(doorLow)}, high = ${n(doorHigh)} },
	plug = { scale = ${n(STONE_SCALE)}, inset = ${n(inset)}, depth = ${n(-faceDepth)} },
	inks = { ready = 0x${inks[2]}, readyMiddle = 0x${inks[1]}, plain = 0x${stoneInk}, plainMiddle = 0x${inks[3]}, grout = 0x${grout} },
	spawns = ${list(spawns.flatMap(p => [n(p.x), n(p.z), n(p.yaw)]))},
	spawn = { near = ${n(BOWL_SPAWN.near)}, far = ${n(BOWL_SPAWN.far)}, eye = ${n(CFG.eyeHeight)} },
	sky = { high = ${n(SKY_ENTRY_HEIGHT)}, fall = ${n(fall)}, dive = ${n(dive)} },
	lead = ${n(SCHEME_LEAD / HZ)}, reels = ${list(REEL_STOPS.map(t => n(t / HZ)))},
	tide = { epoch = ${Date.UTC(year, month, day) / 1000}, period = ${n(SEA_PERIOD)}, flood = ${n(flood)}, full = ${n(FULL_AT)}, drain = ${n(DRAIN_AT)}, ends = ${n(WASH_END)}, wash = ${n(WASH_AT)} },
	sea = ${n(SHIP_SEA.level)},
	oil = { from = ${n(oilFrom)}, to = ${n(oilTo)}, near = ${n(oilNear)}, lead = ${n(oilLead)}, speed = ${n(oilSpeed)} },
	drop = { turn = ${n(dropTurn)}, sway = ${n(dropSway)}, beat = ${n(dropBeat)}, skip = ${n(dropSkip)}, out = ${n(dropOut)}, wander = ${n(dropWander)}, step = ${n(dropStep)} },
	walk = { inner = ${n(WALK.inner)}, outer = ${n(WALK.outer)}, y = ${n(WALK.y)}, rail = ${n(WALK.rail)}, railAt = ${n(WALK.railAt)} },
	bells = { posts = ${list(CHIME.posts.map(n))}, arm = ${n(CHIME.arm)}, rise = ${n(CHIME.rise)}, lip = ${n(CHIME.lip)}, fan = ${n(CHIME.fan)}, notes = ${list(CHIME.notes.map(v => JSON.stringify(v)))},
		hold = ${n(BELL_GRIP.hold)}, reach = ${n(BELL_GRIP.reach)}, tall = ${n(BELL_GRIP.tall)}, swing = ${n(BELL_GRIP.swing)}, ease = ${n(BELL_GRIP.ease)}, high = ${n(BELL_GRIP.high)} },
	mat = { x = ${n(BOWL_TRAMPOLINE.x)}, z = ${n(BOWL_TRAMPOLINE.z)}, y = ${n(BOWL_TRAMPOLINE.height)}, half = ${n(BOWL_TRAMPOLINE.half)}, ring = ${n(BOWL_TRAMPOLINE.ring)}, back = ${n(BOWL_TRAMPOLINE.returnBoost)}, start = ${n(BOWL_TRAMPOLINE.startBoost)}, edge = ${n(matEdge)}, span = ${n(matSpan)} },
}
`;

// rax's own answers, for tests/places.luau.
// A press: someone standing at a bearing and a distance from a stone, a step over or under the marble, looking a
// way. → { stone, x, y (the feet), z, look x, look z, pressed }
function presses() {
  const rows = [];
  for (const [i, s] of stones.entries()) {
    const button = { x: s.x, y: s.y, z: s.z };
    for (const [far, turn, lift, look] of [[0, 0, 0, 0], [0.5, 1, 0, 3], [0.7, 2, 0, 3.3], [2, 4, 0, 0], [2, 4, 0, 1.2], [2, 4, 0, 1.25], [3.1, 5, 0, 0.1], [3.19, 0.3, 0, -0.4],
      [3.21, 0.3, 0, 0], [3.3, 3, 0, 0], [1.5, 2.2, 0.9, 0.2], [1.5, 2.2, 1.1, 0.2], [1.5, 2.2, -0.9, 0.2], [1, 6, 0.4, 1.9], [2.6, 1.4, 0.2, -1.2], [2.6, 1.4, 0.2, -1.24]]) {
      const x = s.x + Math.sin(turn + i) * far, z = s.z + Math.cos(turn + i) * far;
      const feet = heightAt(x, z) + lift, to = Math.atan2(s.x - x, s.z - z) + look;
      const aim = { x: Math.sin(to), z: Math.cos(to) };
      const body = { alive: true, x, z, y: feet + CFG.eyeHeight };
      if (Math.abs(eyeHeightOf(body) - CFG.eyeHeight) > 1e-9) throw new Error('places.mjs: a standing body\'s eye is not where it was in rax');
      rows.push(`{ ${i + 1}, ${n(x)}, ${n(feet)}, ${n(z)}, ${n(aim.x)}, ${n(aim.z)}, ${atButton(body, button) && facesStone(body, button, aim)}, ${atDoorStone(body, button)} }`);
    }
  }
  return rows;
}
// The oil: a wave, seconds into it, a place. → whether it burns there (bowl-ship.mjs:228 oilContact).
function oils() {
  const rows = [], [step] = [-Math.PI * (3 - Math.sqrt(5))];
  for (const cycle of [2, 6, 7, 86214, 86215, 86218])
    for (const age of [4.69, 4.71, 5, 6.3, 7.77, 9, 10.69, 10.71])
      for (const [x, z] of [[0, 0], [3, -4], [-9.5, 2], [11, 11], [-16.3, 0.4], [0, 16.5], [6.1, -12.2]]) {
        // (rax turns the wave's bearing into a whole turn: bowl-ship.mjs:27 incoming. The sine and cosine are the same.)
        const front = oilFront(age), along = x * Math.sin(cycle * step) + z * Math.cos(cycle * step);
        // (Nothing is asked within a centimetre of either edge of the lip, where the two sums differ in their last place.)
        if (Math.abs(Math.abs(along - front) - oilNear) < 0.01) continue;
        rows.push(`{ ${cycle}, ${age}, ${x}, ${z}, ${oilContact({ age, cycle, angle: (cycle * step) % (2 * Math.PI) }, x, z)} }`);
      }
  return rows;
}
export const cases = () => `-- Made by places.mjs: rax's own answers (flagstones.mjs and stone-song.mjs run with view.mjs's sockets;
-- bank-stone.mjs atButton, facesStone, atDoorStone; bowl-ship.mjs oilContact). Do not edit.
return {
	-- every stone of the floor, in the order rax numbers them: its middle (rax's x, y, z) and its note, four numbers each
	cells = ${list(song.cells.flatMap(c => [n(c.x), n(c.y), n(c.z), c.step]))},
	-- a stone (its place in Places.stones), a body's feet, the way it looks, whether that presses it, and whether it is at it as a door
	presses = {
		${presses().join(',\n\t\t')},
	},
	-- a wave, seconds into it, a place, and whether the oil burns there
	oil = {
		${oils().join(',\n\t\t')},
	},
}
`;

export const FILES = { 'src/shared/Places.luau': baked, 'tests/places-cases.luau': cases };
if (process.argv[1] === fileURLToPath(import.meta.url)) {
  for (const [file, make] of Object.entries(FILES)) writeFileSync(new URL('./' + file, import.meta.url), make());
  console.log(JSON.stringify({ stones: stones.map(s => `${s.id}${s.on ? '' : ' (grey)'}`), cells: song.cells.length, spawns: spawns.length }));
}
