// 🦋 The butterfly-wing bag for the room, out of rax's own modules (rax/wings.mjs WINGS, FLUTTER, flapLift, glideFall,
// wingModel, packModel; rax/obby.mjs wingDrop, WING_POP_TICKS) and how loud each of its sounds is (sounds.mjs wings),
// as src/shared/WingsBaked.luau; and rax's own answers
// for a spread of times in the air (wings.mjs flap, wingAir, glide, flutter, as footwork.mjs:275 calls them), as
// tests/wings-cases.luau, which tests/wings.luau holds src/shared/WingsFly.luau to. Lengths are rax's metres, and a
// model's points are rax's own (its z is Roblox's -z).  node roblox/titles/rax/wings.mjs
import { writeFileSync } from 'node:fs';
import { WINGS, FLUTTER, WING_CODE, IRID_BINS, flapLift, glideFall, flap, wingAir, glide, flutter, flutterLevel, endWings, wingHit, wingModel, packModel } from '../../../rax/wings.mjs';
import { WING_POP_TICKS, wingDrop } from '../../../rax/obby.mjs';
import { wings as wingSounds } from './sounds.mjs';

const n = v => (v === Infinity ? 'math.huge' : String(Math.round(v * 1e6) / 1e6));
const list = values => `{ ${values.join(', ')} }`;
const hex = c => c.toString(16).padStart(6, '0');

// rax's `model` (paint.mjs:157) hands a builder its tri, quad and box: here they only write down what they are given.
function taken(build) {
  const tris = [], boxes = [];
  const tri = (a, b, c, ink) => tris.push({ points: [a, b, c], inks: Array.isArray(ink) ? ink : [ink, ink, ink] });
  build({ tri, quad: (a, b, c, d, ink) => { tri(a, b, c, ink); tri(a, c, d, ink); }, box: (...box) => boxes.push(box) });
  return { tris, boxes };
}
const model = build => taken(build);

// A wing: its points once, its colours seen face on (the last bin), and for each bin only the corners that change with it.
const wings = [];
for (const part of ['upper', 'lower']) for (const side of [1, -1]) for (let lost = 0; lost <= WINGS.hp; lost++) {
  const bins = Array.from({ length: IRID_BINS }, (_, bin) => wingModel(model, part, side, lost, bin, false).tris);
  const inks = bins.map(tris => tris.flatMap(t => t.inks));
  const moving = inks[0].map((_, i) => i).filter(i => inks.some(row => row[i] !== inks[0][i]));
  wings.push(`{ part = "${part}", side = ${side}, lost = ${lost}, points = ${list(bins[0].flatMap(t => t.points.flat()).map(n))},\n\t\t\tinks = "${inks[0].map(hex).join('')}", moving = ${list(moving.map(i => i + 1))},\n\t\t\tbins = ${list(inks.map(row => `"${moving.map(i => hex(row[i])).join('')}"`))} }`);
}
const pack = packModel(model).boxes.map(([x, y, z, w, h, d, color]) => `{ ${[x, y, z, w, h, d].map(n).join(', ')}, "${hex(color)}" }`);

// The prize's way out of the stone, a tick at a time (obby.mjs:29 wingDrop).
const ticks = Array.from({ length: WING_POP_TICKS + 1 }, (_, age) => wingDrop(age));
const spit = ticks.findIndex(t => t.spit);

// How loud each of its sounds is before sound.mjs makes it as loud as a file can be (as obby.mjs: without rax's master, 1.8).
const peaks = Object.entries(wingSounds()).map(([name, samples]) => {
  let most = 0;
  for (const s of samples) most = Math.max(most, Math.abs(s));
  return `${name} = ${n(most / 1.8)}`;
});

// By the hits left: how much of a flap's lift and of the wings' lightness there is, and the fall a glide holds (wings.mjs:17).
const left = Array.from({ length: WINGS.hp + 1 }, (_, k) => k);
const strength = left.map(k => flapLift({ wings: k }, 0) / WINGS.lifts[0]);
const fall = left.map(k => glideFall({ wings: k }));

writeFileSync(new URL('./src/shared/WingsBaked.luau', import.meta.url), `-- Made by wings.mjs from rax/wings.mjs and rax/obby.mjs. Do not edit.
-- The butterfly-wing bag: rax's metres, rax's points (its z is Roblox's -z), rax's ticks (60 to the second).
--   code      the bag's $code
--   hp, lifts, rise, over, floor, float, floatGravity, gravity, refill, glideAccel, glideWish   wings.mjs:4 WINGS
--   flutter   wings.mjs:16 FLUTTER
--   strength, fall   by the hits left, from none: how much of the lift there is, and the fall a glide holds (wings.mjs:17)
--   bins      how many colours a wing has by the angle it is seen at (wings.mjs:107 IRID_BINS)
--   pop       the prize leaving the stone (obby.mjs:27): the ticks it takes, the tick it is spat at, and for each tick
--             how far open the stone is and how far along its flight the bag is
--   peaks     the loudest each of its sounds is, at rax's level of 1 (sounds.mjs wings)
--   pack      the bag's boxes from its hinge: { x, y, z, wide, high, deep, colour } (wings.mjs:154 packModel)
--   wings     a wing from its hinge, for a part, a side and the hits taken (wings.mjs:114 wingModel): its triangles'
--             points { x, y, z … }, a colour to each corner as it is in bin 0, the corners whose colour goes by the
--             bin, and those corners' colours in each bin
return {
	code = ${JSON.stringify(WING_CODE)},
	hp = ${WINGS.hp}, lifts = ${list(WINGS.lifts.map(n))}, rise = ${n(WINGS.rise)}, over = ${n(WINGS.over)}, floor = ${n(WINGS.floor)},
	float = ${n(WINGS.float)}, floatGravity = ${n(WINGS.floatGravity)}, gravity = ${n(WINGS.gravity)}, refill = ${n(WINGS.refill)},
	glideAccel = ${n(WINGS.glideAccel)}, glideWish = ${n(WINGS.glideWish)},
	flutter = { attack = ${n(FLUTTER.attack)}, decay = ${n(FLUTTER.decay)}, release = ${n(FLUTTER.release)}, push = ${n(FLUTTER.push)}, retrigger = ${n(FLUTTER.retrigger)} },
	strength = ${list(strength.map(n))}, fall = ${list(fall.map(n))},
	bins = ${IRID_BINS},
	pop = { ticks = ${WING_POP_TICKS}, spit = ${spit},
		open = ${list(ticks.map(t => n(t.open)))},
		flight = ${list(ticks.map(t => n(t.flight)))} },
	peaks = { ${peaks.join(', ')} },
	pack = {
		${pack.join(',\n\t\t')},
	},
	wings = {
		${wings.join(',\n\t\t')},
	},
}
`);

// rax's own answers. A time in the air: the bag's hits left, the rise it leaves the ground with, and for each
// tick whether jump is held ("1") and whether the body ducks ("d"). A step is footwork.mjs:275-278 and then the
// fall, as the room takes it: gravity 28 m/s² (world.mjs:504), sixty steps a second.
const GRAVITY = 28, HZ = 60;
const held = (...spans) => Array.from({ length: 300 }, (_, t) => (spans.some(([a, b]) => t >= a && t < b) ? '1' : '0')).join('');
const RUNS = [
  [3, 10, held()], // a jump, nothing pressed
  [3, 10, held([20, 22], [40, 42], [60, 62], [80, 82], [100, 102], [120, 122])], // six taps: five flaps and one too many
  [3, 10, held([45, 300])], // held from the fall on: a flutter, then the glide, and no flap comes back with none spent
  [3, 10, held([10, 12], [20, 22], [30, 32], [60, 300])], // three flaps, then a long glide that gives two back
  [3, 10, held([50, 70], [90, 110], [130, 150], [170, 260])], // flutters, each weaker
  [2, 10, held([15, 17], [50, 300])], // a torn wing
  [1, 10, held([15, 17], [30, 32], [50, 300])], // torn twice
  [0, 10, held([15, 17], [50, 300])], // ruined: nothing
  [3, 2, held([5, 7], [9, 11], [13, 15], [17, 19], [21, 23])], // flaps from a small hop, close together
  [3, -9, held([3, 5], [30, 200])], // a flap out of a fall
  [3, 14, held([4, 6], [8, 10])], // a flap on a rise already past the most
];
const runs = RUNS.map(([hits, rise, keys]) => {
  const p = { wings: hits, vy: rise }, seen = [];
  let was = false, y = 0;
  for (let t = 0; t < keys.length; t++) {
    const down = keys[t] === '1', jump = down && !was, cfg = { gravity: GRAVITY, simHz: HZ };
    was = down;
    delete p.glide;
    if (jump) flap(p, cfg);
    wingAir(p, cfg);
    if (p.wings > 0 && down && p.vy < 0) glide(p, cfg);
    flutter(p, cfg, down, jump);
    p.vy -= cfg.gravity / HZ;
    y += p.vy / HZ;
    if (t % 7 === 0 || t === keys.length - 1) seen.push([t, p.vy, y, p.flaps || 0, p.glide ? 1 : 0, flutterLevel(p, HZ), cfg.gravity]);
  }
  endWings(p);
  return `\t\t{ ${hits}, ${rise}, "${keys}", {\n${seen.map(row => `\t\t\t{ ${row.map(n).join(', ')} },`).join('\n')}\n\t\t} },`;
});
// A round at a body's wings (wings.mjs:85 wingHit): the body's place and turn, where the round is from, its way, how far it goes.
const SHOTS = [
  [{ x: 0, y: 1.7, z: 0, yaw: 0, wings: 3 }, { x: 0.4, y: 1.2, z: -5 }, { x: 0, y: 0, z: 1 }, 20],
  [{ x: 0, y: 1.7, z: 0, yaw: 0, wings: 3 }, { x: 0.4, y: 1.2, z: 5 }, { x: 0, y: 0, z: -1 }, 20],
  [{ x: 0, y: 1.7, z: 0, yaw: 0, wings: 3 }, { x: 2, y: 1.2, z: -5 }, { x: 0, y: 0, z: 1 }, 20],
  [{ x: 0, y: 1.7, z: 0, yaw: 0, wings: 0 }, { x: 0.4, y: 1.2, z: -5 }, { x: 0, y: 0, z: 1 }, 20],
  [{ x: 3, y: 2.7, z: -4, yaw: 90, wings: 2 }, { x: -6, y: 2.2, z: -4.3 }, { x: 1, y: 0, z: 0 }, 30],
  [{ x: 3, y: 2.7, z: -4, yaw: 90, wings: 2 }, { x: -6, y: 2.2, z: -4.3 }, { x: 1, y: 0, z: 0 }, 5],
  [{ x: 3, y: 2.7, z: -4, yaw: 215, wings: 1 }, { x: 5, y: 6, z: 0 }, { x: -0.371391, y: -0.742781, z: -0.557086 }, 30],
  [{ x: 0, y: 1.7, z: 0, yaw: 0, wings: 3 }, { x: -5, y: 1.0, z: -0.3 }, { x: 1, y: 0, z: 0 }, 20],
];
const shots = SHOTS.map(([p, from, dir, travel]) =>
  `\t\t{ ${[p.x, p.y, p.z, p.yaw, p.wings, from.x, from.y, from.z, dir.x, dir.y, dir.z, travel, wingHit(p, from, dir, travel)].map(n).join(', ')} },`);

writeFileSync(new URL('./tests/wings-cases.luau', import.meta.url), `-- Made by wings.mjs: rax's own answers (wings.mjs flap, wingAir, glide, flutter, flutterLevel, wingHit). Do not edit.
return {
	-- a time in the air: the hits left, the rise at the start, jump held or not at each tick, and at some ticks
	-- { the tick, the rise after it, the height, flaps spent, gliding, the flutter's level, that tick's gravity }
	runs = {
${runs.join('\n')}
	},
	-- a round: the body's eye (x, y, z), its turn in degrees, its wings' hits left; where the round is from; its
	-- way; how far it goes; and how far along it meets the wings (math.huge: it does not)
	shots = {
${shots.join('\n')}
	},
}
`);
console.log(wings.length, 'wings', pack.length, 'boxes of the bag', RUNS.length, 'times in the air', SHOTS.length, 'rounds');
