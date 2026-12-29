import { stepBell } from './bell-grip.mjs';
import { TRAINING } from './drone-training.mjs';
import { heldPose, gripPoint } from './sights.mjs';
import { officeFurnitureBoxes } from './office-furniture.mjs';
import { headUp, backflipPose } from './trick-hud.mjs';
import { landingDamage } from './landing.mjs';
import { TOWER_TRAMPOLINE, BOWL_TRAMPOLINE, trampolineContact, trampolineHeight } from './trampoline.mjs';
import { bowlDome, bowlHeight, bowlRay, SPRAY_REACH, footing, strideScale, limitBankStep } from './skate-bowl.mjs';
import { stepPole, poleStop } from './raxbowlpole.mjs';
import { stepRibbon } from './maypole.mjs';
import { catchHighBar, stepHighBar } from './high-bar.mjs';
import { WALK, walkBoxes, railStop } from './bowl-walk.mjs';
import { TRAMP_BOWL, TRAMP_BED, inTrampBowl, trampBank, trampCrossing, trampFloor, stopAtTrampHull, trampRay } from './tramp-bowl.mjs';
import { SHIP_SEA, shipBoxes, voyage, seaCurrent, waterSurface, openWater, deckWaterLevel, bowlSurface, matOpening, poolCurrent, boardWaterline, deckFeel, SKYLIGHT, skylightRadius } from './bowl-ship.mjs';
import { glassBoxes } from './glass.mjs';
import { isRideBoard, isRollerSkates, boardType, advancePipe, wheelDrive, wheelGrade, wheelMotion, WHEEL_RADIUS } from './monowheel.mjs';
import { skateDrive, skateLand, advanceBowl, skateSteps, skatePop, skateWall, SKATE } from './skateboard.mjs';
import { STAGE_RACK, STAGE_RADIO, STAGE_FLAG, stageFurnitureBoxes, wavePlatforms } from './stage-furniture.mjs';
export { STAGE_RACK, STAGE_RADIO, STAGE_FLAG };
import { BASEMENT, SEA_HALF, LEAP, floatInPool } from './basement.mjs';
import { holeAt } from './cuts.mjs';
import { objectBoxes } from './objects.mjs';
import { towerSides, carDoor } from './elevator.mjs';
import { boardWings, canSelfBop, clearFootwork, landFootwork, prepareFootwork, selfBop, wallBeside } from './footwork.mjs';
import { catchRim, stepGrip } from './obby-grip.mjs';
import { clearPinch, insideOutline, padContact, padOffset, padRide, padTop } from './obby-shapes.mjs';
import { clearSpin } from './spin.mjs';
import { descent, swim } from './midlife.mjs';
import { clearBikeTricks, rideable, jumpsOffBoard } from './bike.mjs';
import { topOf } from './orbits.mjs';
import { fromKey as cubeOf } from './lattice.mjs';
import { shopWalls } from './gib-place.mjs';
import { GIB_ROOM, inactiveRegion, partitionKey } from './partitions.mjs';
import { DIVE_ROOM, diveBoxes } from './dive.mjs';
import { battlefield } from './battlefields.mjs';
import { JUNGLE_ROOM, JUNGLE, jungleBoxes, trailY } from './jungle.mjs'; // 🌴 the mission behind the door in the pool
import { FUNGUS_ROOM, FUNGUS, fungusBoxes } from './fungus-room.mjs'; // ✏️ Fungushead's room, out of the drawing
import { DEFAULT_CFG, newState, pmove } from '../system/public/aesthetic.computer/lib/pmove.mjs';

export const HZ = 60;
export const DT = 1 / HZ;
export const PAX_PULL_TICKS = Math.round(.9 * HZ);
export const SCHEME_LEAD = 3 * HZ;
export const SCHEME_IDLE = 60 * HZ; // A serve or saber left unattended releases the other stones.
export const SCHEME_CELEBRATION = Math.round(2.4 * HZ);
export const DEBUG_RATES = Object.freeze([1, 0.5, 0.25, 0.125]);
export const INTERP_TICKS = 6;
// 🔔 How many ticks an event is still news. The page drops older ones, so a snapshot carries only these (2026-12-14: the last 32 rode every snapshot
// at 60 Hz however old, 3.4 KB of a 3.2 KB snapshot in a quiet room). Each event is still in that many snapshots in a row, so a lost or late one
// does not lose it.
export const EVENT_TICKS = 15;
// 🏃 How far a body may run ahead of the server's word, in commands: four
// seconds. The client predicts this many unanswered, and the server runs
// this many that arrive late, so the two give out at the same moment.
export const HORIZON = 240;
export const PROTOCOL = 'rax-6';
// The same wire under its old name: a page loaded before the rename still plays.
export const PROTOCOLS = [PROTOCOL, 'duel-6'];
// 🛰️ Rooms kept on another box, nearer some players (server.mjs satellite):
// a page opens its socket for one of these there instead of at home. `east`
// is the first, on the New Jersey box (2026-11-25: 78 ms from Puerto Rico
// against lith's 114). Local pages always play at home.
// `e1n0`, the block east of the plaza, is the first of the world's own blocks
// kept there: walked into from the lobby and out again (server.mjs passages).
export const ROOM_HOSTS = { east: 'nj.rax.ac', e1n0: 'nj.rax.ac' };
// 🏠 One room (2026-11-27). Three to six people are on the whole network at a
// time; spread over a lattice of blocks, a tower of floors, a basement and
// two planets they never met. So for now rax is one studio: everyone lands in
// HOME_ROOM (the plaza, walled on all four sides) and no way leads out of it.
// The blocks, the tower, the basement, the planets and the other host are all
// still here behind this one word: set it false and the world opens again.
// A room that is not a place in the world (a game's arena, a room made by
// name) is still its own room.
export const ONE_ROOM = true;
// 🧭 2026-11-27: home is no longer the plaza. It is `origin`, the first cube
// of the geometry to come (GEOMETRY.md): for now one open platform. The old
// world's plaza is still there as it stood, keyed `lobby`, and is reached
// only by asking for it: rax.ac/~plaza.
export const HOME_ROOM = 'origin';
export const PLAZA = 'lobby', PLAZA_WORD = 'plaza';
// Home's circular stage. The gun rack on the south side faces the floor.
export const STAGE = HOME_ROOM;
// Older competitive addresses and clients enter the same bowl as everyone else.
export const COMPETITIVE = 'competitive';
export const isBowl = room => room === STAGE || room === COMPETITIVE;
export const FOCUSED_BOWL = 'focused-bowl';
// 🎄 The holiday bowl (holiday.mjs): focused, with the tide held out, snow
// and lights on it, and the snowball fight (snowball.mjs) its one game.
export const HOLIDAY_BOWL = 'holiday';
// 🧊 Empty ice (2026-12-26, @jeffrey: "retiring the entire origin space and just keep 'empty ice' for now … leave the cat, and the may pole"):
// the bowl is put away, and the origin is flat ice to the horizon.
export const ICE_BOWL = 'ice';
// ✖️ Times Tower (times.mjs; 2026-12-28, @jeffrey: "modify rax origin to just be a single scheme which will be a version of our tramp multiplication roblox game"):
// the ice with one scheme on it, a tower of trampolines that asks the times tables. Whoever joins is in it. (It wound up round the maypole, which the ice had until 2026-12-29.)
export const TIMES_BOWL = 'times';
// A bowl mode as the match, the voyage and the view take it: false, true for focus, 'holiday' or 'ice' (the tower stands on the ice).
export const bowlFocused = mode => mode === TIMES_BOWL ? ICE_BOWL : mode === HOLIDAY_BOWL || mode === ICE_BOWL ? mode : mode === FOCUSED_BOWL;
export const STAGE_SPEAKER = Object.freeze({ x: STAGE_RADIO.x - .26, y: STAGE_RADIO.faceY, z: STAGE_RADIO.z + .285 });
export const TOWER_DIAL = Object.freeze({ x: STAGE_RADIO.x - .218, y: STAGE_RADIO.faceY, z: STAGE_RADIO.z - .325, yaw: STAGE_RADIO.yaw, pitch: 0, w: .38, h: .463, cols: 64, rows: 78 });
// ✨ In the one room everyone builds, and what is built is a conjuring: it
// stands this long and is gone (the keeper's stays: the room is theirs to furnish).
export const CONJURE_MS = 60_000;
export const worldPlace = (id) => id === BASEMENT || id === 'lobby' || id === 'roof' || id === 'east' || /^(floor-|pod-)/.test(id || '') || /^[ew]\d{1,4}[ns]\d{1,4}$/.test(id || '') || (!!cubeOf(id) && !partitionKey(id)); // (🧊 a cube of the lattice, lattice.mjs: until cubes are rooms of their own, every one is home; 🧩 but for the ones that are, partitions.mjs)
// (🧩 a partition is asked for by its cube or by any of its words, and is its own room: partitions.mjs)
export const placeFor = (room, one = ONE_ROOM) => (room === COMPETITIVE || room === FOCUSED_BOWL || room === HOLIDAY_BOWL || room === ICE_BOWL || room === TIMES_BOWL || inactiveRegion(room) ? HOME_ROOM : room === PLAZA_WORD ? PLAZA : room === 'zombies' || room === 'foundry' ? 'foundry-zombies' : room === 'silt' ? 'silt-zombies' : partitionKey(room) || (one && worldPlace(room) && room !== PLAZA ? HOME_ROOM : room));
// 🏙️ Where each host stands, for the line beside the ping: home (lith) is in
// Santa Clara, the satellite in New Jersey. A host not listed shows its name.
// (Said as the state it is in, two letters, beside the ping. They were 'santa clara' and 'new jersey' until 2026-11-28.)
export const HOME_CITY = 'ca';
export const HOST_CITIES = { 'nj.rax.ac': 'nj', 'rax-nj.aesthetic.computer': 'nj' };
export const servedFrom = (url, where = globalThis.location) =>
  /^(localhost|127\.|\[::1\])/.test(url.hostname) ? 'local'
  : /^(?:\d+\.\d+\.\d+\.\d+|\[.*\])$/.test(url.hostname) ? null
  : HOST_CITIES[url.host] || (url.host === where?.host || /(^|\.)(aesthetic\.computer|rax\.ac|prompt\.ac)$/.test(url.host) && !/^(rax-|nj\.)/.test(url.host) ? HOME_CITY : url.host);
export function playURL(room, home, where = globalThis.location, one = ONE_ROOM) {
  const away = one ? null : ROOM_HOSTS[room], local = /^(localhost|127\.|\[::1\])/.test(where?.hostname || '');
  const url = away && !local ? new URL(`wss://${away}/rax/play`) : new URL('./play', home);
  if (!(away && !local)) url.protocol = where?.protocol === 'https:' ? 'wss:' : 'ws:';
  return url;
}
export const KICK = Object.freeze({ contact: .2, duration: .52, reach: 1.42, damage: 20 });
export const FRAG_LIMIT = 10;
import { COLORS, seatColor } from "./spectator-models.mjs";
export { COLORS, seatColor };
// Players one room holds at once. Seats 0 and 1 keep the original duel's
// spawns; the rest stand on a ring facing the middle (2026-11-08).
export const MAX_PLAYERS = 16;
const SPAWN_YAWS = [0, 180, 90, 270, 45, 225, 135, 315];
// Half the width of a room in metres, unless the room says otherwise: a
// small studio. A room's own half-width comes from halfOf (2026-11-18);
// everything that bounds a body, a ray or a build takes it as `half`.
export const WORLD = 8;
// ✏️ Chalk (drawing in the air, and building from the drawing) is retired (2026-11-20): nothing offers it, nobody's strokes are taken or shown. The code stands behind this one word until it is cut out.
export const CHALK = false;
// The tower's rooms (the plaza and every floor) share one size. It is the
// studio's for now; the rest of rax no longer assumes so.
export const TOWER_HALF = WORLD;
// (The plain roof is a little larger than a room made by name, 2026-11-28: ten metres to an edge from its middle, twenty across.)
// ⭕ (…and round, and larger again, 2026-11-29, @jeffrey: "make the building circular and larger so we can bunny hop more": a disc fourteen metres from its middle to its edge, twenty-eight across, with no corner to stop a run that curves. A room made by name keeps its square.)
export const STAGE_HALF = TOWER_TRAMPOLINE.half;
export const halfOf = (room, space) => battlefield(room, space)?.half ?? (room === JUNGLE_ROOM ? JUNGLE.half : room === FUNGUS_ROOM ? FUNGUS.half : isBowl(room) && PLAIN_ROOF ? STAGE_HALF : room === BASEMENT ? SEA_HALF : room === 'lobby' || /^(floor-|roof$)/.test(room || '') ? TOWER_HALF : WORLD);
// The farthest a point in any room can be from its middle.
export const MAX_HALF = Math.max(WORLD, TOWER_HALF, SEA_HALF);
export const SCREEN = 40;
// The floor's paints, by the number a painted square stores (1 to 6).
export const TILE_COLORS = [0xd9534f, 0xe0b23a, 0x3fa55b, 0x3f86c9, 0x8e5bd6, 0xd66fae];

const box = (xMin, xMax, yMin, yMax, zMin, zMax) => ({
  type: 'box',
  xMin,
  xMax,
  yMin,
  yMax,
  zMin,
  zMax,
});

// 🚶 A side with a neighbour has no wall: a body walks on past it, this far
// at most, while the next block takes it over (the ground is drawn across
// the join, so nothing stops at the line).
export const OVERRUN = 16;
export const SIDES = ['west', 'east', 'south', 'north']; // in WALLS' order
// A room's four walls, drawn by the view (buildArena) at the same edges:
// one list for each size, the same list every time it is asked for.
const walled = new Map();
export function wallsOf(half = WORLD) {
  if (!walled.has(half))
    walled.set(half, [
      box(-half - 1, -half, 0, 60, -half - 1, half + 1),
      box(half, half + 1, 0, 60, -half - 1, half + 1),
      box(-half, half, 0, 60, -half - 1, -half),
      box(-half, half, 0, 60, half, half + 1),
    ]);
  return walled.get(half);
}
export const WALLS = wallsOf(WORLD);
// 🧱 A platform is a volume (2026-11-27): a block this deep whose top is the
// floor. The room made of one has no walls and no ground but the block: a
// body walks off its edge and falls, its sides are solid from below, and
// under FALL_Y the body is stood back where it arrives (match.mjs).
// It rides among a room's fixed boxes, marked `slab`; move() takes it from there.
// 🏙️ (2026-11-27: the platform is the roof of a skyscraper. TOWER_DROP metres down is the street, and a body that falls that far has hit it: FALL_Y, the eye's height over the street.)
export const TOWER_DROP = 120;
const SHAFT_INSET = 0.6; // Distance from the roof rim to the tower facade.
// (The roof is a slab forty centimetres thick now, not two metres: under it is a storey to walk in. 2026-11-28.)
export const PLATFORM_DEPTH = 0.4, FALL_Y = -TOWER_DROP + 1.6;
const ABYSS = -1e4;
const slabs = new Map();
export function slabOf(half = WORLD) {
  if (!slabs.has(half)) slabs.set(half, { ...box(-half, half, -PLATFORM_DEPTH, 0, -half, half), slab: true, ...(PLAIN_ROOF && half === STAGE_HALF && BARE_STAGE ? {ship:true} : PLAIN_ROOF ? { shaftInset: SHAFT_INSET } : {}), ...(PLAIN_ROOF && half === STAGE_HALF ? { round: half } : {}) });
  return slabs.get(half);
}
// 🧊 The ice at the origin is one flat block. Its sea stands still at the block's own height, and past the block's edge that ice is what is stood on.
export const ICE = Object.freeze({half:90, calm:128, rough:230});
const iceBoxes = Object.freeze([Object.freeze({...box(-ICE.half, ICE.half, -PLATFORM_DEPTH, 0, -ICE.half, ICE.half), slab:true, ship:true, ice:true})]);
export const iceSlab = iceBoxes[0];
// ⭕ A platform's block is a disc when it is marked `round` (its radius, about its own middle): its box is the square the disc sits in, and these say what of that square is the roof.
// Whether (x, z) is over the block.
export const onSlab = (slab, x, z) => (slab.round ? x * x + z * z <= slab.round * slab.round : x >= slab.xMin && x <= slab.xMax && z >= slab.zMin && z <= slab.zMax);
// How far out on the block (x, z) is: 0 its middle, 1 its edge, more past it.
export const slabOut = (slab, x, z) => (slab.round ? Math.hypot(x, z) / slab.round : Math.max(Math.abs(2*x - slab.xMin - slab.xMax) / (slab.xMax - slab.xMin), Math.abs(2*z - slab.zMin - slab.zMax) / (slab.zMax - slab.zMin)));
// How many metres (x, z) is in from the block's edge (less than nothing: past it).
export const slabEdge = (slab, x, z) => (slab.round ? slab.round - Math.hypot(x, z) : Math.min(slab.xMax - x, x - (slab.xMin ?? -slab.xMax), slab.zMax - z, z - (slab.zMin ?? -slab.zMax)));
// The point of the block nearest (x, z), as [x, z].
export const slabNearest = (slab, x, z) => { if (!slab.round) return [clamp(x, slab.xMin, slab.xMax), clamp(z, slab.zMin, slab.zMax)]; const d = Math.hypot(x, z); return d <= slab.round ? [x, z] : [(x / d) * slab.round, (z / d) * slab.round]; };
// 🕰️ The clock tower (2026-11-27): north of the roof, across the street, a
// tower with a clock on the face that looks at the roof.
// 🪧 West of it, on the side of a building, a billboard that runs KidLisp.
// The live stage has a roof, shaft and street. RAX_FULL_ROOF enables the city fixtures.
// 🪨 The roof bare (2026-12-05, @jeffrey: "can we remove all objects from world for now … just do empty platform in clouds … disk of stone in clouds we spawn on at 0,0,0 origin … everything else can go into storage"): the disc and the sky, nothing on it, everyone standing in at the middle. Nothing is thrown away: the furniture, the guns and gear, the trampoline and the balloons are all still here, off while this is true. RAX_FULL_STAGE=1 (or a test) has them back.
export const BARE_STAGE = !(typeof process !== 'undefined' && (process.env?.RAX_FULL_STAGE === '1' || process.env?.NODE_TEST_CONTEXT));
export const PLAIN_ROOF = !(typeof process !== 'undefined' && (process.env?.RAX_FULL_ROOF === '1' || process.env?.NODE_TEST_CONTEXT));
export const CLOCK = { x: 0, z: 22, y: 6, r: 2.6, top: 15.5 };
export const TOWER_TOP = { cap: 1.2, chimney: 4.9, wide: 1.2 };
export const BILLBOARD = { codes: ['bop', 'roz', 'berz'] }; // (the KidLisp it shows, one a minute in turn: jeffrey's three, 2026-11-28. It showed @fifi's newest.)
// 🪜 The fire escape (2026-11-27): a landing all round the roof, ESCAPE_DROP
// under its edge and ESCAPE_WIDE out from it, with a rail along its outer
// side; and on the east and west sides a flight of steps back up to the roof.
// Walk off the edge and you land on it and can climb back; run or jump off
// and you clear the rail and go down to the street. roofBoxes is everything a
// roof room has: its block (slabOf), then these, as move() reads them (a
// `platform` is stood on from above, a `stair` is climbed, the rest are solid).
// (Ten steps of 26 cm: a body steps up 32 cm at the most, and eight of 32.5 were a wall.)
export const ESCAPE_DROP = 2.6, ESCAPE_WIDE = 2.4, ESCAPE_STEPS = 10, ESCAPE_RAIL = 1, ESCAPE_RUN = 0.64;
export const OFFICE_DOOR = 1.1, OFFICE_WALL = 0.3;
// Whether a point is in the office (under the roof, over its floor, inside its walls): the camera is the body's own eye there.
export const inOffice = (p, half = WORLD) => !PLAIN_ROOF && !!p && p.y < 0 && p.y > -ESCAPE_DROP - 0.5 && Math.abs(p.x) < half && Math.abs(p.z) < half;
// 🌉 The annex (2026-11-28): on from the office. On the fire escape's east side a gate in the rail opens on stairs going down, to a glass hallway a storey lower, which runs east to a second tower. In at that tower's foot is a lobby, and in the lobby a lift, with a screen, that rides up through the roof and down again by the room's clock: five seconds at the foot, three going up, five at the top, three coming down.
// Everything about where it is, for a roof of this half-width: the gate's span along z, the stairs' and the hall's along x, the hall's floor, the tower's footprint and its roof's height and the lift's pad.
// (A body's moves come in bursts, several in one tick and none in the next, and the pad moves every tick: it holds a body standing on it from this far under or over its feet.)
export const LIFT_HOLD = 0.7;
export const LIFT_MS = { low: 5000, up: 3000, high: 5000, down: 3000 };
export function annexOf(half = WORLD) {
  const out = half + ESCAPE_WIDE, landing = -ESCAPE_DROP, hallY = landing - 2.6, run = 0.64, steps = 10;
  const stairs = { x0: out, x1: out + steps * run, steps, run, rise: (landing - hallY) / steps };
  const tower = { x0: stairs.x1 + 16, x1: stairs.x1 + 28, z0: -12, z1: 0, top: 2 };
  const lift = { x0: tower.x1 - 4.4, x1: tower.x1 - 1.6, z0: -7.4, z1: -4.6 };
  return { gate: { z0: -7, z1: -5 }, landing, hallY, stairs, hall: { x0: stairs.x1, x1: tower.x0, tall: 2.4 }, tower, lift };
}
// How high the lift's floor is, `ms` on the room's clock; and which part of its round it is in (with the seconds left of that part).
export function liftAt(ms, half = WORLD) {
  const a = annexOf(half), L = LIFT_MS, round = L.low + L.up + L.high + L.down, t = ((ms % round) + round) % round, ease = (k) => k * k * (3 - 2 * k), span = a.tower.top - a.hallY;
  if (t < L.low) return { y: a.hallY, part: 'low', left: (L.low - t) / 1000 };
  if (t < L.low + L.up) return { y: a.hallY + span * ease((t - L.low) / L.up), part: 'up', left: (L.low + L.up - t) / 1000 };
  if (t < L.low + L.up + L.high) return { y: a.tower.top, part: 'high', left: (L.low + L.up + L.high - t) / 1000 };
  return { y: a.tower.top - span * ease((t - L.low - L.up - L.high) / L.down), part: 'down', left: (round - t) / 1000 };
}
// Put every roof's lift where the clock has it (the match each tick, a page each frame: both move bodies over the same boxes).
export function stepLifts(ms) {
  for (const [half, list] of roofs) for (const b of list) if (b.lift) { const y = liftAt(ms, half).y; b.yMax = y; b.yMin = y - 0.2; }
}
// 🏙️ The city's buildings as solids: what view.mjs city() draws round a roof and move() has no need of, because no
// body gets to them. A head does (match.mjs stepHeads), and it does not fly through a building: the tower the roof
// is the top of, the clock tower with its cap and its spire, the billboard's building, the body of the annex's
// tower, and the street.
const cities = new Map();
const NO_CITY = Object.freeze([]);
export function cityBoxes(half = WORLD) {
  if (slabOf(half).ship) return NO_CITY;
  if (!cities.has(half)) {
    const drop = TOWER_DROP, c = CLOCK, wide = 2 * c.r + 2.4, T = annexOf(half).tower, hallY = annexOf(half).hallY, shaft = 2 * (half - SHAFT_INSET);
    cities.set(half, [
      box(-shaft / 2, shaft / 2, -drop, PLAIN_ROOF ? (half === STAGE_HALF ? TOWER_OFFICE.floor - 0.22 : -PLATFORM_DEPTH - 0.06) : -ESCAPE_DROP - 0.22, -shaft / 2, shaft / 2), // The shaft below the occupied storey.
      ...(PLAIN_ROOF ? [] : [
        box(c.x - wide / 2, c.x + wide / 2, -drop, c.top, c.z - wide / 2, c.z + wide / 2),
        box(c.x - wide / 2 - 0.5, c.x + wide / 2 + 0.5, c.top, c.top + TOWER_TOP.cap, c.z - wide / 2 - 0.5, c.z + wide / 2 + 0.5),
        box(c.x - TOWER_TOP.wide / 2, c.x + TOWER_TOP.wide / 2, c.top + TOWER_TOP.cap - 0.1, c.top + TOWER_TOP.cap + TOWER_TOP.chimney, c.z - TOWER_TOP.wide / 2, c.z + TOWER_TOP.wide / 2),
        box(-SCREEN - 12.2, -SCREEN - 0.2, -drop, 22, -18, 18),
        box(T.x0 + 0.3, T.x1 - 0.3, -drop, hallY - 0.2, T.z0 + 0.3, T.z1 - 0.3),
      ]),
      box(-210, 210, -drop - 1, -drop, -210, 210),
    ].map((b) => ({ ...b, city: true })));
  }
  return cities.get(half);
}
// 🤖 The lab (2026-12-02, BOTS.md): the penthouse, the top storey of the round tower under the home roof, triple height, where bots are built
// round the bike. Its floor is LAB.floor under the roof; its wall is the tower's own, with a hangar mouth open full height on the south
// (MOUTH radians either side of it). Outside the mouth an apron, and from the apron's east end a stair round the outside of the tower up
// to the roof's edge. Only under the round roof (STAGE_HALF); `labBoxes` are the solids, view.mjs buildCity 'lab' draws them.
// 🚧 (Shut for now, 2026-12-03, @jeffrey: "deprecate the hangar for now just keep the building solid": no lab, mouth, apron or stair, and no bikes parked in it; the round tower is whole up to the roof. `true` brings it all back.)
export const LAB_OPEN = false;
export const LAB = Object.freeze({ floor: -8.4, radius: STAGE_HALF - SHAFT_INSET, wall: 0.8, mouth: 0.45, pillars: 96, steps: 32, stairIn: STAGE_HALF + 0.1, stairOut: STAGE_HALF + 1.4, stairFrom: Math.PI - 0.5, stairRun: 0.64, apron: { x0: -7, x1: 7.8, z0: -16.6, z1: -12 } });
// The old socket bays still identify stored lab builds.
export const LAB_BAYS = Object.freeze([[-7.5, null], [-2.5, 'jeffrey'], [2.5, 'dreamdealer'], [7.5, 'oskie']].map(([x, owner], k) => Object.freeze({ k, x, z: 5.5, w: 3.2, d: 5, owner })));
// 🤖 Who builds in the lab (2026-12-02, @jeffrey: "its for both of us"): what they build on a bay stays, while the rest of the origin stays shut.
export const LAB_BUILDERS = Object.freeze(['jeffrey', 'dreamdealer']);
export const labBuilder = (handle) => LAB_BUILDERS.includes(String(handle || '').toLowerCase());
// The bay at (x, z) on the lab's floor, or the nearest within `reach` metres of its middle; null.
export function bayAt(x, z, reach = 3.5) {
  let best = null, near = reach;
  for (const b of LAB_BAYS) { const d = Math.hypot(x - b.x, z - b.z); if (d < near) { near = d; best = b; } }
  return best;
}
export const inLab = (p) => !!p && LAB_OPEN && PLAIN_ROOF && p.y < -PLATFORM_DEPTH && p.y > LAB.floor - 0.5 && Math.hypot(p.x, p.z) < LAB.radius;
// The angle of a point round the tower: 0 north (+z), π south, as view.mjs's rim has it.
const aroundOf = (x, z) => (Math.atan2(x, z) + 2 * Math.PI) % (2 * Math.PI);
export const inMouth = (x, z) => Math.abs(aroundOf(x, z) - Math.PI) < LAB.mouth;
export function labStair() {
  const rise = -LAB.floor / LAB.steps, mid = (LAB.stairIn + LAB.stairOut) / 2, da = LAB.stairRun / mid;
  return Array.from({ length: LAB.steps }, (_, k) => ({ k, a0: LAB.stairFrom - k * da, a1: LAB.stairFrom - (k + 1) * da, tread: LAB.floor + (k + 1) * rise }));
}
let labSolids = null;
export function labBoxes() {
  if (labSolids) return labSolids;
  if (!LAB_OPEN) return (labSolids = []);
  const R = LAB.radius, F = LAB.floor, list = [];
  // The floor: strips a metre deep across the disc, each as wide as the disc is at its nearer edge to the middle.
  for (let z0 = -R; z0 < R; z0 += 1) {
    const z1 = Math.min(R, z0 + 1), near = z0 < 0 && z1 > 0 ? 0 : Math.min(Math.abs(z0), Math.abs(z1)), w = Math.sqrt(Math.max(0, R * R - near * near));
    list.push({ ...box(-w, w, F - 0.2, F, z0, z1), platform: true, lab: 'floor' });
  }
  // The wall: pillars round the rim from the floor to the roof's underside, none in the mouth.
  const s = (Math.PI * 2 * R) / LAB.pillars / 2 + 0.02; // (each square's outer face at the rim, its inner a wall's thickness in)
  for (let k = 0; k < LAB.pillars; k++) {
    const a = ((k + 0.5) / LAB.pillars) * 2 * Math.PI;
    if (Math.abs(a - Math.PI) < LAB.mouth) continue;
    const x = Math.sin(a) * (R - s), z = Math.cos(a) * (R - s);
    list.push({ ...box(x - s, x + s, F, -PLATFORM_DEPTH, z - s, z + s), lab: 'wall' });
  }
  const A = LAB.apron;
  list.push({ ...box(A.x0, A.x1, F - 0.2, F, A.z0, A.z1), platform: true, lab: 'apron' });
  // The stair: each step a block from the apron's level up to its tread, round the outside of the tower, the last level with the roof.
  for (const { a0, a1, tread } of labStair()) {
    const xs = [], zs = [];
    for (const a of [a0, a1]) for (const r of [LAB.stairIn, LAB.stairOut]) { xs.push(Math.sin(a) * r); zs.push(Math.cos(a) * r); }
    list.push({ ...box(Math.min(...xs), Math.max(...xs), F, tread, Math.min(...zs), Math.max(...zs)), stair: true, lab: 'step' });
  }
  return (labSolids = list);
}
// The office stair bridge meets the rim one shallow step below the coping.
export const TOWER_OFFICE = Object.freeze({
  floor:-6.2, radius:STAGE_HALF-SHAFT_INSET, doorHalf:1.4, stairZ:-15.3,
  bridgeX:10.5, bridgeTop:bowlHeight(STAGE_HALF, 0, STAGE_HALF) - .12, steps:36, stairWidth:2,
});
export function inTowerOffice(p) {
  return !!p && p.y >= TOWER_OFFICE.floor && p.y < -PLATFORM_DEPTH &&
    Math.hypot(p.x,p.z) < TOWER_OFFICE.radius-.65;
}
let officeSolids;
export function towerOfficeBoxes() {
  if (officeSolids) return officeSolids;
  const {floor:F,radius:R,doorHalf,stairZ,bridgeX,bridgeTop,steps,stairWidth} = TOWER_OFFICE;
  const list = [];
  const add = (office,x0,x1,y0,y1,z0,z1,flags={}) =>
    list.push({...box(x0,x1,y0,y1,z0,z1), office, ...flags});
  // Horizontal strips form a walkable disk with a solid underside to jump against.
  const strips=24;
  for (let i=0;i<strips;i++) {
    const x0=R*(2*i/strips-1), x1=R*(2*(i+1)/strips-1);
    const width=Math.sqrt(R*R-Math.min(x0*x0,x1*x1));
    add('floor',x0,x1,F-.22,F,-width,width,{platform:true});
    add('ceiling',x0,x1,-PLATFORM_DEPTH,0,-width,width,{ceiling:true});
  }
  const count=56, side=R*Math.sin(Math.PI/count)+.035;
  for (let i=0;i<count;i++) {
    const angle=(i+.5)*Math.PI*2/count;
    const x=Math.sin(angle)*(R-side), z=Math.cos(angle)*(R-side);
    if (z<0 && Math.abs(x)-side<doorHalf) continue;
    add('wall',x-side,x+side,F,-PLATFORM_DEPTH,z-side,z+side);
  }
  // A distinct door cuts the south wall; its jambs bound the clear opening.
  for (const sign of [-1,1]) {
    const x=sign*doorHalf;
    add('wall',Math.min(x,sign*(doorHalf+1.05)),Math.max(x,sign*(doorHalf+1.05)),F,-PLATFORM_DEPTH,-R,-R+.48);
  }
  add('wall',-doorHalf,doorHalf,F+3.25,-PLATFORM_DEPTH,-R,-R+.48);
  const far=stairZ-stairWidth/2, near=stairZ+stairWidth/2;
  add('landing',-doorHalf,0,F-.22,F,far,-R+.4,{stair:true});
  add('landing',0,doorHalf,F-.22,F,near,-R+.4,{stair:true});
  const run=bridgeX/steps, rise=(bridgeTop-F)/steps;
  for (let i=0;i<steps;i++) {
    const x=i*run, y=F+(i+1)*rise;
    add('step',x,x+run,y-.22,y,far,near,{stair:true});
    add('rail',x,x+run,y-.06,y+.86,far-.09,far);
    add('rail',x,x+run,y-.06,y+.86,near,near+.09);
  }
  // The return bridge crosses the round lip on the southeast. Stop just inside
  // the coping so the floor remains accessible from the bowl and from the mat.
  const outsideX=bridgeX+stairWidth;
  const inner=-Math.sqrt(STAGE_HALF*STAGE_HALF-outsideX*outsideX)+.15;
  add('bridge',bridgeX,bridgeX+stairWidth,bridgeTop-.22,bridgeTop,far,inner,{stair:true});
  add('rail',bridgeX+stairWidth-.08,bridgeX+stairWidth,bridgeTop,bridgeTop+.86,far,inner-.8);
  add('rail',bridgeX,bridgeX+stairWidth,bridgeTop,bridgeTop+.86,far-.09,far);
  add('rail',-doorHalf-.09,-doorHalf,F,F+.86,far,-R);
  add('rail',-doorHalf,0,F,F+.86,far-.09,far);
  list.push(...officeFurnitureBoxes(F));
  officeSolids = list;
  return officeSolids;
}
const officeRoofs = new Map();
function officeRoof(half) {
  const common=roofBoxes(half);
  if (!PLAIN_ROOF || half!==STAGE_HALF || BARE_STAGE) return common;
  if (!officeRoofs.has(half)) officeRoofs.set(half,
    [{...common[0],towerOffice:true}, ...common.slice(1), ...towerOfficeBoxes()]);
  return officeRoofs.get(half);
}
const trampolineRoofs = new Map(), trainingRoofs = new Map(), bareRoofs = new Map();
const roofs = new Map(), practiceRoofs = new Map(), combatRoofs = new Map();
let jungleRoof = null, fungusRoof = null;
export const stagePractice = (room, scheme) => isBowl(room) && (scheme == null || scheme === 'practice' || scheme === TRAINING);
export function roofBoxes(half = WORLD, room, practice = true, wave = 0, elapsedTicks) {
  if (room === COMPETITIVE) room = STAGE;
  if (room === GIB_ROOM) return shopWalls;
  const field = battlefield(room, wave);
  if (field) return field.boxes;
  if (room === STAGE && practice === ICE_BOWL) return iceBoxes;
  if (room === STAGE && BARE_STAGE) {
    // 🛤️ (the bare roof is its block and, round the bowl's lip, the walkway: bowl-walk.mjs; and on the court by the mat, the glass: glass.mjs)
    if (!bareRoofs.has(half)) {
      const floor = slabOf(half).round ? [slabOf(half), ...shipBoxes, ...walkBoxes(), ...glassBoxes()] : officeRoof(half);
      bareRoofs.set(half, [...floor, ...stageFurnitureBoxes(false, true)]);
    }
    return bareRoofs.get(half);
  }
  if (room === STAGE) {
    if (practice === 'tower-trampoline') {
      if (!trampolineRoofs.has(half)) trampolineRoofs.set(half,[...officeRoof(half), ...stageFurnitureBoxes(practice)]);
      return trampolineRoofs.get(half);
    }
    if (practice === TRAINING) {
      if (!trainingRoofs.has(half)) trainingRoofs.set(half,roofBoxes(half,room,'practice').filter(b=>b.fixture!=='schemeSwitch'));
      return trainingRoofs.get(half);
    }
    if (practice === true || practice === 'practice') {
      if (!practiceRoofs.has(half)) practiceRoofs.set(half, [...officeRoof(half), ...stageFurnitureBoxes()]);
      return practiceRoofs.get(half);
    }
    if (!combatRoofs.has(half)) combatRoofs.set(half, {
      base: [...officeRoof(half), ...stageFurnitureBoxes(false)],
      frames: new WeakMap(),
    });
    const { base, frames } = combatRoofs.get(half), decks = wavePlatforms(wave, elapsedTicks);
    if (!frames.has(decks)) frames.set(decks,[...base, ...decks]);
    return frames.get(decks);
  }
  if (room === JUNGLE_ROOM) return (jungleRoof ||= [{...slabOf(half), trail:true}, ...jungleBoxes()]); // 🌴 (the clearing: its block, and on it the thicket, trunks, stones and ruin)
  if (room === FUNGUS_ROOM) return (fungusRoof ||= [slabOf(half), ...fungusBoxes()]); // ✏️ (the drawing's floor: its block, its walls and what stands on it)
  if (room === DIVE_ROOM) return diveBoxes(); // 🤿 (the cliff over the basin: its ledge, face, walls, steps and water, and no block)
  if (PLAIN_ROOF && !roofs.has(half)) roofs.set(half, [slabOf(half), ...(half === STAGE_HALF ? labBoxes() : [])]); // (the block and, under the round one, the lab)
  if (!roofs.has(half)) {
    const out = half + ESCAPE_WIDE, top = -ESCAPE_DROP, list = [slabOf(half)];
    const landing = (xMin, xMax, zMin, zMax) => list.push({ ...box(xMin, xMax, top - 0.2, top, zMin, zMax), platform: true, escape: 'landing' });
    landing(half, out, -out, out); landing(-out, -half, -out, out); landing(-half, half, half, out); landing(-half, half, -out, -half);
    const rail = (xMin, xMax, zMin, zMax) => list.push({ ...box(xMin, xMax, top, top + ESCAPE_RAIL, zMin, zMax), escape: 'rail' });
const A = annexOf(half);
    rail(out - 0.1, out, -out, A.gate.z0); rail(out - 0.1, out, A.gate.z1, out); // (the east rail, with the annex's gate in it)
    rail(-out, -out + 0.1, -out, out); rail(-out, out, out - 0.1, out); rail(-out, out, -out, -out + 0.1);
    // 🌉 The annex. Its stairs: each a block from the hall's floor up to its own tread, lower the further east.
    for (let k = 0; k < A.stairs.steps; k++)
      list.push({ ...box(A.stairs.x0 + k * A.stairs.run, A.stairs.x0 + (k + 1) * A.stairs.run, A.hallY - 0.2, top - (k + 1) * A.stairs.rise, A.gate.z0, A.gate.z1), stair: true, annex: 'step' });
    // The hall's floor, and glass to either side of it and of the stairs (solid: nobody falls out of a hallway).
    list.push({ ...box(A.hall.x0, A.hall.x1, A.hallY - 0.2, A.hallY, A.gate.z0, A.gate.z1), platform: true, annex: 'hall' });
    for (const [z0, z1] of [[A.gate.z0 - 0.1, A.gate.z0], [A.gate.z1, A.gate.z1 + 0.1]]) {
      list.push({ ...box(A.stairs.x0, A.stairs.x1, A.hallY, top + ESCAPE_RAIL, z0, z1), annex: 'glass' });
      list.push({ ...box(A.hall.x0, A.hall.x1, A.hallY, A.hallY + A.hall.tall, z0, z1), annex: 'glass' });
    }
    // The second tower: a lobby at the hall's level (its floor, and four walls with the hall's doorway in the west one), and its roof round the lift's well.
    const T = A.tower, L = A.lift, wallTop = T.top - 0.3;
    list.push({ ...box(T.x0, T.x1, A.hallY - 0.2, A.hallY, T.z0, T.z1), platform: true, annex: 'lobby' });
    for (const [x0, x1, z0, z1] of [[T.x0, T.x0 + 0.3, T.z0, A.gate.z0], [T.x0, T.x0 + 0.3, A.gate.z1, T.z1], [T.x1 - 0.3, T.x1, T.z0, T.z1], [T.x0, T.x1, T.z0, T.z0 + 0.3], [T.x0, T.x1, T.z1 - 0.3, T.z1]])
      list.push({ ...box(x0, x1, A.hallY, wallTop, z0, z1), annex: 'wall' });
    for (const [x0, x1, z0, z1] of [[T.x0, L.x0, T.z0, T.z1], [L.x1, T.x1, T.z0, T.z1], [L.x0, L.x1, T.z0, L.z0], [L.x0, L.x1, L.z1, T.z1]])
      list.push({ ...box(x0, x1, wallTop, T.top, z0, z1), platform: true, annex: 'roof' });
    // The lift's pad: a floor that goes up and down (stepLifts), caught like a stair's tread so a body riding it is kept on it.
    list.push({ ...box(L.x0, L.x1, A.hallY - 0.2, A.hallY, L.z0, L.z1), platform: true, stair: true, lift: true, annex: 'lift' });
    // The steps: each a block from the landing up to its own tread, the last tread level with the roof beside it.
    const rise = ESCAPE_DROP / ESCAPE_STEPS, run = ESCAPE_RUN;
    for (const side of [1, -1]) for (let k = 0; k < ESCAPE_STEPS; k++) {
      const z0 = side * (-2 + k * run), z1 = side * (-2 + (k + 1) * run);
      list.push({ ...box(side > 0 ? half : -half - 1.3, side > 0 ? half + 1.3 : -half, top, top + (k + 1) * rise, Math.min(z0, z1), Math.max(z0, z1)), stair: true, escape: 'step' });
    }
    // 🏢 The office: the storey under the roof, its floor level with the fire escape's landing and its ceiling the roof's underside. Four walls just inside the roof's edge, with a door in the south one (OFFICE_DOOR to either side of the middle) on to the landing. Walked in to from the fire escape; no way up through the roof.
    list.push({ ...box(-half, half, top - 0.2, top, -half, half), platform: true, office: 'floor' });
    list.push({ ...box(-half, half, -PLATFORM_DEPTH, -PLATFORM_DEPTH + 0.05, -half, half), ceiling: true, office: 'ceiling' });
    const wall = (xMin, xMax, zMin, zMax) => list.push({ ...box(xMin, xMax, top, -PLATFORM_DEPTH, zMin, zMax), office: 'wall' });
    const thick = OFFICE_WALL;
    wall(-half, half, half - thick, half); wall(half - thick, half, -half, half); wall(-half, -half + thick, -half, half);
    wall(-half, -OFFICE_DOOR, -half, -half + thick); wall(OFFICE_DOOR, half, -half, -half + thick);
    roofs.set(half, list);
  }
  return roofs.get(half);
}
// 🦶 Whether the ground is gripped only while a foot is on it (2026-11-29, @jeffrey: "steps on ground actually produce the momentum"). OFF: the ground is as it was, to the last digit, and nothing below is run. On, the body's state counts its strides by the ground it covers (`stride`: a step is `step + perSpeed * speed` metres, a foot stands for `stance` metres of it, or `ratio` steps if that is less; gait.mjs has the same sums for the legs that are drawn, and test/gait.test.mjs holds the two together). Once a step is longer than a foot stands there is a flight between two footfalls (two thirds of a sprint's stride) in which the body neither brakes nor turns nor speeds up, and it does all three that much harder while a foot is down; and the speed asked for falls at each footfall and rises through the stand (`pulse`). Measured: a sprint is 9.5 to 10.1 m/s through each step (9.95 in the mean, where it is 10 now), and a stop from one is anything from 0.3 to 1.8 m (0.9 in the mean, where it is always 0.81 now) by where in the stride the key is let go. The count is in the state the server sends whole, so prediction replays it; but it has not been played, and what a pad's stick or a bot does with a ground that comes and goes is not known. The legs that are drawn do not need it (gait.mjs): they are put down where the body truly goes either way. (It is done here, in the config each step is given, and not in lib/pmove.mjs, which is one of the sources of AC's worker bundle.)
export const STEP_GRIP = false;
export const GRIP = Object.freeze({ step: 0.42, perSpeed: 0.18, stance: 0.74, ratio: 1.15, pulse: 0.03 });
// (What a config's ground is for a body at this point of its stride, and the body's count after a step.)
export function gripped(player, cfg, G = GRIP) {
  const step = G.step + G.perSpeed * Math.hypot(player.vx || 0, player.vz || 0), at = 2 * (player.stride || 0), h = at - Math.floor(at);
  const stood = Math.min(1, Math.min(G.stance, G.ratio * step) / step), grip = h < stood ? 1 / stood : 0, push = (1 + G.pulse * (h < stood ? (2 * h) / stood - 1 : 1)) / (1 + G.pulse * (1 - stood));
  return { ...cfg, groundFriction: cfg.groundFriction * grip, groundAccel: cfg.groundAccel * grip, runSpeed: cfg.runSpeed * push, walkSpeed: cfg.walkSpeed * push };
}
export function strode(player, next, G = GRIP) {
  const v = Math.hypot(next.vx || 0, next.vz || 0);
  return ((player.stride || 0) + (v * DT) / (2 * (G.step + G.perSpeed * v))) % 4096;
}
export const CFG = Object.freeze({
  ...DEFAULT_CFG,
  simHz: HZ,
  groundY: 0,
  eyeHeight: 1.7,
  runSpeed: 10,
  jumpVelocity: 10,
  gravity: 28,
  airAccel: 35,
  groundAccel: 14,
  airCapSpeed: 1.5,
  groundFriction: 8,
  playerRadius: 0.4,
  obstacles: WALLS,
  // 🐇 Promode air (2026-11-28, @jeffrey: "quake3 promode style bunny hop"; lib/pmove.mjs): in the air, strafe alone accelerates hard toward a small speed (1.2 m/s in Rax), so strafing while the look turns the same way curves the flight and gains speed; forward alone steers a jump without changing its speed; pressing against the way it goes stops it; a second jump within 0.4 s goes 3 m/s higher. Jump held, it hops again the moment it lands and keeps what it had. (Until this, any direction in the air accelerated at 35 toward 1.5 m/s.)
  promode: { airAccel: 1, airStop: 2.5, strafeAccel: 70, strafeWish: 1.2, airControl: 240, doubleJump: 3, doubleWindow: 0.4 },
});
const proneEye = 0.43;
const proneHeight = (height, amount = 0) => height + (proneEye - height) * amount;
export const eyeHeightOf = p => proneHeight(CFG.eyeHeight + (CFG.crouchEyeHeight - CFG.eyeHeight) * (p?.crouchT || 0), p?.proneT);

function posture(body, cmd, active, headroom, cfg) {
  if (!cmd.posturePress && !body.postureWindow && !body.layout && !body.prone && !body.layoutT && !body.proneT && !body.limp) return;
  const grounded = body.onGround;
  if (!active) {
    for (const k of ['layout','layoutT','prone','proneT','postureWindow','limp']) delete body[k];
    return;
  }
  const window = body.postureWindow || 0;
  if (window > 1) body.postureWindow = window - 1;
  else delete body.postureWindow;
  if (cmd.posturePress && !cmd.noInput) {
    // 🪢 Duck, lay, rag: three quick taps of crouch (2026-12-12, @jeffrey: "'duck' 'lay' 'rag' are the three steps").
    // A tap soon after the lay goes limp; any later tap stands back up.
    if ((body.layout || body.prone) && window && !body.limp) {
      body.limp = true;
      delete body.postureWindow;
    } else if (body.layout || body.prone || body.limp) {
      delete body.limp;
      if (!grounded || headroom()) {
        delete body.layout;
        delete body.prone;
      }
      delete body.postureWindow;
    } else if (window) {
      body.layout = true;
      if (grounded) body.prone = true;
      body.postureWindow = 17;
    } else body.postureWindow = 17;
  }
  if (body.prone && !body.limp && (cmd.buttons & 1) && headroom()) {
    delete body.prone;
    delete body.layout;
  }
  if (body.layout && grounded) body.prone = true;
  if (!grounded) delete body.prone;
  for (const [flag,key] of [['layout','layoutT'],['prone','proneT']]) {
    const level = Math.max(0,Math.min(1,(body[key] || 0) + (body[flag] ? 1 : -1) / 8));
    if (level) body[key] = level;
    else delete body[key];
  }
  if (body.proneT) {
    cfg.eyeHeight = proneHeight(cfg.eyeHeight, body.proneT);
    cfg.crouchEyeHeight = proneHeight(cfg.crouchEyeHeight, body.proneT);
    cfg.runSpeed = cfg.walkSpeed = 1.4;
    if (body.prone) cfg.jumpVelocity = 0;
  }
}
export const FIRE_COOLDOWN = 42;
const DIVE = 30; // extra fall, m/s², while ducking in the air
export const clamp = (n, lo, hi) => Math.min(hi, Math.max(lo, n));
// 🧗 How far over the feet a ledge's top may be to be climbed, and how near its side the body must be.
export const LEDGE_REACH = 1.5, LEDGE_NEAR = 0.85;

// The body follows the facade around the overhanging lip during the last arm's
// length of a climb. A round tower has a radial normal, a square one a face normal.
function climbFacade(slab, player, next, cmd, feet) {
  const lip = slab.round ? bowlHeight(slab.round, 0, slab.round) : 0;
  if (feet >= lip || player.y <= FALL_Y) return;
  if (slab.round && feet >= 0 && onSlab(slab, player.x, player.z)) return;
  const radius = slab.xMax - slab.shaftInset * clamp(-feet / LEDGE_REACH, 0, 1);
  const distance = slab.round ? Math.hypot(next.x, next.z) : Math.max(Math.abs(next.x), Math.abs(next.z));
  const gap = distance - radius;
  if (gap > CFG.playerRadius + 0.24) return;
  // The occupied storey has its own walls and a south doorway. Airborne
  // players inside it must stay in the room when they jump.
  if (slab.towerOffice && feet >= TOWER_OFFICE.floor-.1 && player.y < -PLATFORM_DEPTH &&
      (distance < TOWER_OFFICE.radius || (next.z<0 && Math.abs(next.x)<TOWER_OFFICE.doorHalf))) return;
  const xFace = Math.abs(next.x) >= Math.abs(next.z);
  const nx = slab.round && distance ? next.x / distance : xFace ? Math.sign(next.x) || 1 : 0;
  const nz = slab.round && distance ? next.z / distance : xFace ? 0 : Math.sign(next.z);

  // Keep the capsule outside the wall and preserve its velocity along it.
  if (gap < CFG.playerRadius) {
    next.x += nx * (CFG.playerRadius - gap);
    next.z += nz * (CFG.playerRadius - gap);
    const inward = Math.min(0, next.vx * nx + next.vz * nz);
    next.vx -= inward * nx;
    next.vz -= inward * nz;
  }
  const facing = direction(next.yaw), forward = cmd.fwd || 0, right = cmd.right || 0;
  const magnitude = Math.max(1, Math.hypot(forward, right));
  const wx = (forward * facing.x - right * facing.z) / magnitude;
  const wz = (forward * facing.z + right * facing.x) / magnitude;
  const pressure = -(wx * nx + wz * nz);
  if (pressure < 0.22 || player.frozen || (cmd.buttons & 2)) return;

  next.climbYaw = Math.atan2(-nx, -nz) * 180 / Math.PI;
  const traverse = 2.4 * (-nz * wx + nx * wz);
  next.vx = -nz * traverse;
  next.vz = nx * traverse;
  next.vy = 3.6 * pressure;
  next.y = player.y + next.vy * DT;
  next.onGround = false;
  if (next.y >= lip + eyeHeightOf(next)) {
    // Push over the lip so the normal ground step can catch the feet.
    next.vx -= 3 * nx;
    next.vz -= 3 * nz;
    next.vy = 3;
  }
}

// Stand back from the middle along the seat's yaw, so every spawn faces in.
// Seats past the first eight take an inner ring, turned half a step.
// 🤸 Round the mat, not on it (2026-12-06, @jeffrey: "yeah go ahead"): on the bare roof every arrival was the middle, which is now the cloth — a first jump was a trampoline's, the eye sat low, and two on one screen stood inside each other. A seat stands on the stone 1.8 m out from the mat's rim (a mat's width from the middle, when the mat was half as wide), facing in at the mat and whoever else has arrived; the second eight a step and a half further out, between them. Server and page both ask here, and a sky drop comes down on the same spot.
export const BOWL_SPAWN = Object.freeze({ near: BOWL_TRAMPOLINE.half + 1.8, far: BOWL_TRAMPOLINE.half + 3.2 });
export function spawnPoint(seat, half = WORLD) {
  const outer = seat < SPAWN_YAWS.length, bowl = BARE_STAGE && half === STAGE_HALF;
  const yaw = SPAWN_YAWS[seat % SPAWN_YAWS.length] + (outer ? 0 : 22.5);
  const r = bowl ? (outer ? BOWL_SPAWN.near : BOWL_SPAWN.far) : outer ? half - 3 : half - 5.5;
  const f = direction(yaw);
  return { x: Math.round(-f.x * r * 1000) / 1000 || 0, z: Math.round(-f.z * r * 1000) / 1000 || 0, yaw };
}

// A fall returns the new body to open air above its normal landing spot.
export const SKY_ENTRY_PITCH = -72;
export const SKY_ENTRY_HEIGHT = 30;
const DIVE_SPEED = 22;
export function skyEntry(landing, reborn = false) {
  const entry = { ...landing, y: landing.y + SKY_ENTRY_HEIGHT, vy: -3, pitch: SKY_ENTRY_PITCH, onGround: false, skyEntry: true };
  return reborn ? { ...entry, reborn:true, vy:-DIVE_SPEED } : entry;
}

export function spawn(seat, life = 1, half = WORLD) {
  return {
    ...newState({ ...spawnPoint(seat, half), cfg: CFG }),
    seat,
    life,
    health: 100,
    score: 0,
    cooldown: 0,
    respawnAt: 0,
  };
}

// `fixed` is the place's own solid boxes (a block's house walls).
// A `platform` among them is a ledge: stood on from above, never a wall.
// `flat` keeps the body on the z = 0 plane (a side-on arena).
// `open` names the sides that lead to a neighbour (['east', 'south']).
// `half` is the room's half-width (halfOf).
const CAR_DOOR = carDoor();
const NO_HUNG = [];
// 🧱 The solids of the last move, for asking whether a body stands by a wall (the HUD's hint, on the page; a server's last move is anyone's).
let lastObstacles = [];
export const besideWall = (p) => !!p && wallBeside(p, lastObstacles, CFG.playerRadius);
function wheelWall(next, free) {
  const lost = Math.hypot(free.vx - next.vx, free.vz - next.vz);
  if (lost < .05) return 0;
  const left = Math.hypot(next.vx, next.vz), meant = Math.hypot(free.vx, free.vz);
  const ride = next.monowheel;
  next.monowheel = { ...ride, speed: meant ? ride.speed * Math.min(1, left / meant) : 0, escape: .9 };
  delete next.monowheel.pipe;
  if (left > .5) next.yaw = (Math.atan2(next.vx, next.vz) * 180 / Math.PI + (ride.speed < 0 ? 180 : 0) + 360) % 360;
  return lost;
}

function wheelLand(before, next, half) {
  if (before.onGround || !next.onGround) return;
  const gx = wheelGrade(next.x, next.z, 90, half), gz = wheelGrade(next.x, next.z, 0, half);
  const f = direction(next.yaw), grade = gx * f.x + gz * f.z;
  const length = Math.hypot(1, grade), vy = before.vy - CFG.gravity * DT;
  // Resolve the incoming velocity along the tire, across it and into the bank.
  const rolls = (next.vx * f.x + next.vz * f.z + vy * grade) / length;
  const normal = (next.vx * gx + next.vz * gz - vy) / Math.hypot(1, gx, gz);
  const slide = Math.sqrt(Math.max(0, next.vx ** 2 + next.vz ** 2 + vy ** 2 - rolls ** 2 - normal ** 2));
  next.monowheel.speed = rolls;
  next.vx = f.x * rolls / length;
  next.vz = f.z * rolls / length;
  const mph = Math.hypot(Math.max(0, normal), slide) * 2.236936292;
  if (mph > 12) next.landingHit = { mph, up: 0 };
}

export const SWIM_TICKS = Math.round(.4 * HZ), SINK_TICKS = Math.round(1.25 * HZ);
export const sinkPhase = p => clamp(((p?.seaTicks || 0) - SWIM_TICKS) / SINK_TICKS, 0, 1);

// A swimmer can still leap out during the surface stroke. A falling
// player carries their speed until the downward pull catches up.
const easeDive = t => t*t*(3-2*t);
function plunge(player, next) {
  const seconds = next.seaTicks * DT;
  const incoming = clamp(player.vy ?? 0, -48, 0);
  const pull = 4 + (DIVE_SPEED - 4) * easeDive(Math.min(1, seconds / .8));
  const target = clamp(incoming, -DIVE_SPEED, -pull);
  const drag = incoming < -DIVE_SPEED ? 3 : 7.5;
  next.vy = target + (incoming - target) * Math.exp(-drag * DT);
  next.y = player.y + (incoming + next.vy) * .5 * DT;
  // Tilt into the light across the end of the surface stroke.
  if (seconds <= .2) return;
  next.sinkPitch ??= player.pitch ?? 0;
  // A leap can put us back in the sea with no surface time remaining.
  next.sinkLookTick ??= next.seaTicks - 1;
  const duration = Math.max(.3 * HZ, SWIM_TICKS + .3 * HZ - next.sinkLookTick);
  const turn = Math.min(1, (next.seaTicks - next.sinkLookTick) / duration);
  next.pitch = next.sinkPitch + (-87 - next.sinkPitch) * easeDive(turn);
}

function sink(player, cmd) {
  const next = clearFootwork({ ...player, seaTicks: player.seaTicks + 1, swimming: true, onGround: false });
  // The ring starts to show before flatline. Give the swimmer control
  // as soon as the surface stroke ends, while the body is still sinking.
  next.midlife = swim(player.midlife ?? descent(SINK_TICKS*DT), cmd, DT);
  delete next.leapt;
  delete next.poolJump;
  plunge(player, next);
  next.vx *= Math.exp(-2*DT);
  next.vz *= Math.exp(-2*DT);
  next.x += next.vx * DT;
  next.z += next.vz * DT;
  return next;
}

// The swimmer rests with eyes 48 cm above water. As the feet meet
// the bed, blend the horizontal pace into the last swimming stroke.
const swimDepth = CFG.eyeHeight - .48;
export function wadeWeight(depth) {
  const t = clamp(depth/swimDepth, 0, 1);
  return t*(2-t);
}

// The pool fits inside the hull. A swimmer can stay after the cloth
// returns and spring through it from below. The next cover or a change
// of court brings anyone still below back onto solid ground.
export function surfaceSwimmer(p) {
  if (!p.skylight) return;
  delete p.skylight;
  delete p.leapt;
  delete p.swimming;
  delete p.poolJump;
  if (p.onGround) return; // Already placed on a new surface.
  p.y = eyeHeightOf(p);
  p.vy = 0;
  p.onGround = true;
}

export const canExitSkylight = p => p.skylight && p.swimming &&
  Math.hypot(p.x,p.z) < SKYLIGHT.rim-CFG.playerRadius;

function swimSkylight(player, next, cmd, opening) {
  const {level, ceiling, rim, radius} = SKYLIGHT;
  const r = Math.hypot(next.x,next.z);
  const pressed = !!(cmd.buttons & 1);
  next.skylight = true;
  next.onGround = false;
  delete next.landingHit;
  if (!player.skylight) {
    delete next.skyEntry;
    delete next.reborn;
    delete next.leapt;
    clearFootwork(next);
  }
  // Fall freely until the head enters. The swimming spring then absorbs
  // the impact and a deep dive carries much further than a step off the rim.
  if (player.swimming || next.y <= level+.08) {
    // Rest at the level of the fish. Looking up on a forward stroke
    // reaches the surface, just as looking down dives to the tiles.
    const tread = cmd.fwd>.1 && cmd.pitch>25 ? level+.48 : level-1.65;
    floatInPool(player,next,{...cmd,buttons:cmd.buttons & ~1,bike:false},DT,SKYLIGHT,tread);
    // A missing input tick can interrupt a held trampoline jump.
    // Trust the press edge when supplied, as the mat does.
    if (pressed && (cmd.jumpPressed ?? !player.poolJump) && canExitSkylight(player)) {
      next.swimming = false;
      next.leapt = true;
      next.vy = Math.sqrt(2*CFG.gravity*(5-next.y));
      // A stroke towards the bank clears the opening in one jump.
      next.vx *= 2.4;
      next.vz *= 2.4;
      clearFootwork(next);
    }
  }
  next.poolJump = pressed;
  if (next.leapt && next.y >= eyeHeightOf(next)) {
    delete next.skylight;
    return next;
  }
  // The mouth narrows to a neck above the ceiling. Keep the lateral
  // component on contact so a swimmer slides along either round wall.
  const neck = rim-CFG.playerRadius;
  const limit = next.leapt || (!next.swimming && next.y>ceiling-.2) ? neck : radius-CFG.playerRadius;
  if (r > limit) {
    const nx=next.x/r, nz=next.z/r, out=Math.max(0,next.vx*nx+next.vz*nz);
    next.x=nx*limit;
    next.z=nz*limit;
    next.vx-=nx*out;
    next.vz-=nz*out;
  }
  if (next.swimming) {
    // Ease under the stone as the lip approaches or the iris closes.
    const headroom = easeDive(clamp(opening-r-CFG.playerRadius,0,1));
    const top = ceiling-.2 + (level+.48-ceiling+.2)*headroom;
    if (next.y>top) {
      next.y=top;
      next.vy=Math.min(0,next.vy);
    }
  }
  return next;
}

// Metres from an obby stone inside which the deck's motion is not felt in the air: the longest leap between two of them, and its run-up.
const OBBY_CALM = 7;

// A board can float in water too shallow to swim in. Allow for rounded
// snapshots and a tick of receding water when testing the deck height.
const deckAfloat = (sea, x, y, z) => sea &&
  Math.max(0, y - CFG.eyeHeight) <= boardWaterline(sea.wash, x, z) + .02;

// A broad box finds nearby ledges. A cut stone only catches a foot over
// one of its visible triangles, including on its points and petals.
export function overLedge(b,p) {
  const inBox = p.x>=b.xMin && p.x<=b.xMax && p.z>=b.zMin && p.z<=b.zMax;
  return inBox && (!b.outline || insideOutline(b.outline,p.x-b.x,p.z-b.z));
}

// Resolve the stone's sides and bottom before the usual foot landing.
// A centred foot coming down from above still gets the original landing,
// including the grip when it walks off. A head bump never grants a jump.
function blockStones(ledges,from,next,feet,low,radius=CFG.playerRadius,cap=.2) {
  const {x,z}=next;
  let previous, side;
  for(let pass=0;pass<4;pass++) {
    let moved=false;
    for(const b of ledges) {
      if(!b.obby) continue;
      const top=padTop(b,next), bottom=top-(b.yMax-b.yMin);
      if(low>=top-1e-8 || next.y+cap<=bottom+1e-8) continue;
      const was=padTop(b.prior || b,from);
      const above=feet>=was-.02 || from.obbyRide?.[0]===b.obby && from.onGround;
      const hit=padContact(b,next,radius);
      if(!hit || (above && hit.inside)) continue;
      if(from.y+cap<=was-(b.yMax-b.yMin)+1e-8) {
        next.y=bottom-cap;
        next.vy=Math.min(0,next.vy);
        continue;
      }
      const {nx,nz,depth}=hit;
      const into=Math.min(0,next.vx*nx+next.vz*nz);
      // A real approach works from any camera angle. Ignore passive
      // displacement by a moving pad, a pinch correction and a top landing.
      if(!pass && !moved && !hit.inside && !above && into < -1e-6) side=b;
      // Slide by removing only motion into the edge. At a petal notch
      // the same stone can meet the other shoulder on the next pass.
      next.x+=depth*nx;
      next.z+=depth*nz;
      next.vx-=into*nx;
      next.vz-=into*nz;
      if(previous && previous!==b && (padContact(previous,next,radius) || padContact(b,next,radius)))
        clearPinch(previous,b,next,radius,x,z);
      previous=b;
      moved=true;
    }
    if(!moved) break;
  }
  return side;
}

// Store the last displacement, so replaying or batching commands on the
// same moving pad carries its rider exactly once, without adding velocity.
export function carryPad(p, pad) {
  if (!pad || !p.onGround || !p.alive || p.obbyRide?.[0] !== pad.obby ||
      Math.abs(p.y-eyeHeightOf(p)-(p.obbyRide[2] ?? pad.restY ?? pad.yMax)) > .03) return p;
  const delta = pad.shift-p.obbyRide[1];
  if (pad.spring || p.obbyRide.length>2) {
    const [,,top,roll=0,pitch=0]=p.obbyRide;
    const moveX=delta*pad.nx, moveZ=delta*pad.nz;
    if (!delta && roll===pad.roll && pitch===pad.pitch && top===padTop(pad,p)) return p;
    const [dx,dz]=padOffset(p.obbyRide,pad,p.x+moveX-pad.x,p.z+moveZ-pad.z);
    const rider={...p,x:pad.x+dx,z:pad.z+dz};
    rider.y=padTop(pad,rider)+eyeHeightOf(p);
    rider.obbyRide=padRide(pad,rider);
    return rider;
  }
  return delta ? {...p,x:p.x+delta*pad.nx,z:p.z+delta*pad.nz,obbyRide:[pad.obby,pad.shift]} : p;
}

// The serve fixes which side of the glass each visit occupies.
// The torso breaks a tie at the rim. Below the glass the bank closes the
// court, including the small depression under a loaded trampoline.
const cap = bowlDome(STAGE_HALF);
export function insideRaxball(p) {
  if (!p?.alive || p.skyEntry || p.midlife || p.seaTicks || p.skylight) return false;
  const r = Math.hypot(p.x,p.z), eye = eyeHeightOf(p), middle = p.y-eye*.5;
  const ground = r < BOWL_TRAMPOLINE.half ? -BOWL_TRAMPOLINE.pit : bowlHeight(p.x,p.z,STAGE_HALF);
  return p.y-eye >= ground-.20 && r < cap.rim &&
    (middle < cap.lip || Math.hypot(r,middle-cap.y) < cap.radius);
}

// Resolve a vertical capsule against the spherical cap. Inside, test the
// head and stop at the coping. Outside, test the lowest part above the
// equator so an airborne spectator can land on top. Keep tangential speed.
export function domeContact(p, previous) {
  if (!p.alive || p.midlife || p.raxball == null) return p;
  const inside = p.raxball, radius = CFG.playerRadius;
  const feet = p.y-eyeHeightOf(p);
  if (!inside && (p.seaTicks || p.y<0)) return p;
  let dy = Math.max(0,(inside ? p.y+.2-radius : feet+radius)-cap.y);
  let limit = cap.radius + (inside ? -radius : radius);
  // The lower few courses flare out above the lip. A runner's feet
  // there meet the narrower ring before their head reaches the wall.
  if (inside && feet+radius<cap.y) {
    const lower=cap.y-Math.max(cap.lip,feet+radius);
    if (lower>dy) {
      limit=Math.sqrt(limit*limit-lower*lower);
      dy=0;
    }
  }
  const far = Math.hypot(p.x,dy,p.z);
  if (inside ? far <= limit : far >= limit) return p;
  const nx = far ? p.x/far : 1, ny = far ? dy/far : 0, nz = far ? p.z/far : 0;
  p.x = nx*limit;
  p.z = nz*limit;
  p.y += ny*(limit-far);
  const normal = p.vx*nx + p.vy*ny + p.vz*nz;
  if (inside ? normal > 0 : normal < 0) {
    p.vx -= nx*normal;
    p.vy -= ny*normal;
    p.vz -= nz*normal;
    if (!inside && ny > .6) {
      p.onGround = true;
      delete p.skyEntry;
      delete p.reborn;
    }
    // Placing a body when the dome closes isn't an impact. On a moving
    // step the glass has a curved wall and a ceiling or walkable top.
    if (previous && !previous.onGround && !previous.skyEntry && !p.rag && Math.abs(normal) > .5 && canSelfBop(p)) {
      const sign = inside ? -1 : 1;
      if (ny <= .6) selfBop(p, 'wall', sign * nx, sign * nz);
      else if (inside) selfBop(p, 'ceiling', -nx, -nz);
      else if (headUp(p) < .75) selfBop(p, 'floor', nx, nz);
    }
  }
  return p;
}

// A late spawn, a parked body or a spectator returning to a saved pose
// inside the glass gets a place on the walk, facing the court.
export function seatRaxball(p, playing) {
  p.raxball = playing;
  if (!p.alive) return;
  surfaceSwimmer(p);
  const r = Math.hypot(p.x,p.z), eye = eyeHeightOf(p);
  if (playing && r < BOWL_TRAMPOLINE.half && (p.trampoline || p.y < eye)) {
    Object.assign(p,{y:eye,vy:0,onGround:true});
  }
  if (!inTrampBowl(p.x,p.z)) {
    delete p.trampoline;
    delete p.trampolineBeat;
  }
  if (!playing && r < cap.rim && p.y>=0 && !p.midlife && !p.seaTicks &&
      (p.skyEntry || Math.hypot(r,Math.max(0,p.y-eye-cap.y)) < cap.radius)) {
    const yaw = r ? Math.atan2(-p.x,-p.z) : (p.seat || 0)*Math.PI/4;
    const walk = (WALK.inner+WALK.outer)/2;
    Object.assign(p,{x:-Math.sin(yaw)*walk,z:-Math.cos(yaw)*walk,y:WALK.y+eye,
      yaw:yaw*180/Math.PI,pitch:-12,vx:0,vy:0,vz:0,onGround:true});
    delete p.skyEntry;
    delete p.reborn;
    delete p.swimming;
  }
  domeContact(p);
}

export function move(player, cmd, objects = [], time = 0, fixed = [], flat = false, open = null, half = WORLD, board, trampoline, seaSeconds, trampBowl) {
  // Neither a pending steering command after Back nor a late footstep after
  // Fire can become an action of the other body. Swimming and gravity continue.
  if (player.rcDrive || cmd.rcDrive) cmd={yaw:player.yaw,pitch:player.pitch,buttons:0,fwd:0,right:0};
  const closed = player.raxball != null && half === STAGE_HALF;
  const next = moveBody(player,cmd,objects,time,fixed,flat,open,half,board,closed ? null : trampoline,seaSeconds,trampBowl);
  if (!player.highBar && !closed && (player.barJump || player.barReach || player.barCooldown ||
      (cmd.buttons&1) || (player.onGround && player.footBuffer)))
    catchHighBar(player,next,cmd,fixed,CFG);
  return closed ? domeContact(next, player) : next;
}

function moveBody(player, cmd, objects, time, fixed, flat, open, half, board, trampoline, seaSeconds, trampBowl) {
  if (cmd.rag && !flat && !player.bike && !player.boat && !player.balloon)
    cmd = { ...cmd, fwd: 0, right: 0, jumpPressed: false, buttons: player.swimming ? (cmd.buttons & 2) : 0 };
  const WALLS = wallsOf(half);
  const slab = fixed.find((b) => b.slab) || null;
  // (The sea's clock, or a pose of the bowl itself: the tests hold the deck level with one.)
  const sea = !slab?.ship ? null : Number.isFinite(seaSeconds) ? voyage(seaSeconds) : seaSeconds?.up ? seaSeconds : null;
  const reach = 1.6 + Math.hypot(player.vx || 0, player.vz || 0)*DT;
  const nearTramp = slab?.ship && !slab.ice && !sea?.wash.maypole && inTrampBowl(player.x,player.z,reach);
  const base = nearTramp ? trampFloor(sea) : 0;
  const aboveTramp = nearTramp && player.y-eyeHeightOf(player) >= base-TRAMP_BED.pit-.1;
  const onTrampBowl = p => aboveTramp && inTrampBowl(p.x,p.z);
  if (nearTramp) trampoline = aboveTramp ? trampBowl : null;
  // The closed counter supports feet at court height. Never carry a
  // pending bounce through a wave, even before the pool is deep enough to swim.
  const bowlMat = sea && trampoline?.geometry === BOWL_TRAMPOLINE;
  const covered = bowlMat && (sea.wash.pool || matOpening(sea.wash.age)<1);
  const opening = bowlMat && !covered ? skylightRadius(sea.wash) : 0;
  if (player.skylight && (!bowlMat || covered || player.onGround)) {
    player = {...player};
    surfaceSwimmer(player);
  }
  if (player.skylight && cmd.bike) cmd = {...cmd,bike:false};
  if (covered || opening || player.skylight)
    trampoline = null;
  if ((player.trampoline || player.trampolineBeat) && (!trampoline || !player.alive || player.bike || player.balloon || cmd.bike)) {
    player = {...player};
    delete player.trampoline;
    delete player.trampolineBeat;
  }
  if (!player.alive) return player.midlife
    ? { ...player, midlife:swim(player.midlife,cmd,DT) } : { ...player };
  if (player.highBar) return stepHighBar(player,cmd,fixed,CFG);
  if ((sea?.wash.pool || sea?.wash.maypole) && player.remote == null) {
    const gripping = stepPole(player,cmd,CFG,sea.wash);
    if (gripping) return gripping;
    if (sea.wash.maypole) {
      if (player.ribbonCooldown) {
        player = {...player};
        if (!--player.ribbonCooldown) delete player.ribbonCooldown;
      }
      const swinging = stepRibbon(player,cmd,CFG,sea.wash.pool ? (x,z) => bowlHeight(x,z,half) : undefined);
      if (swinging) return swinging;
    }
  }
  if (player.bell) {
    player = stepBell(player, cmd, direction);
    if (player.bell) return player;
  }
  if (player.obbyGrip) {
    const {n,floor} = player.obbyGrip;
    const pad = fixed.find(b=>b.obby===n);
    player = stepGrip(player,cmd,pad,CFG.eyeHeight);
    if (player.obbyGrip || player.onGround) return player;
    // A hand can let go while both feet are braced on the lower petal.
    // Start Duck on that surface so the crouch cannot slip between them.
    if (floor && Math.abs(player.y-CFG.eyeHeight-floor)<.02 &&
        fixed.some(b=>b.obby===n-1 && overLedge(b,player))) player.onGround=true;
  }
  if (player.obbyRide) {
    const pad=fixed.find(b=>b.obby===player.obbyRide[0]);
    player=carryPad(player,pad);
  }
  const freeWalk = cmd.freeWalk && !flat && !player.bike && !cmd.bike && !player.skyEntry &&
    !player.balloon && !player.swimming && !player.boat;
  if (player.freeWalk && !freeWalk) {
    player = { ...player };
    delete player.freeWalk;
  }
  // 🪐 The planets hung over this room (orbits.mjs hungFor) are balls among
  // its solids. Their tops are ground.
  const hung = fixed.some((b) => b.ball) ? fixed.filter((b) => b.ball) : NO_HUNG;
  if (hung.length) fixed = fixed.filter((b) => !b.ball);
  // 🌊 Water among the room's solids (the inner sea's POOL, or the cliff's basin: dive.mjs): a body in it swims.
  const water = fixed.find((b) => b.water) || null, poolRoom = !!water;
  if (slab?.ship && !player.leapt && player.seaTicks >= SWIM_TICKS) return sink(player,cmd);
  // 🪨 (Round the stones of a live obby run a jump is the jump its course was set for: deckFeel, below.)
  const byStones = !!sea && fixed.some((b) => b.obby && Math.hypot(Math.max(b.xMin - player.x, 0, player.x - b.xMax), Math.max(b.zMin - player.z, 0, player.z - b.zMax)) < OBBY_CALM);
  if (slab?.towerOffice) {
    // Keep distant office furniture out of the repeated per-body contact and
    // ledge passes. Include the reach of a climb and the full upcoming stride.
    fixed = fixed.filter(b => !b.slab && (!b.office ||
      (b.xMax >= player.x-reach && b.xMin <= player.x+reach && b.zMax >= player.z-reach && b.zMin <= player.z+reach)));
  } else if (slab?.trail) {
    // The terraced ground is continuous, even mid-jump. Keep the boxes
    // for shot and dropped items, without treating them as one-way ledges.
    fixed = fixed.filter(b => !b.slab && b.jungle !== 'terrace');
  } else if (slab) {
    // 🛤️ (Of the bowl's walkway, bowl-walk.mjs, only the cells within a stride of the body: there are hundreds round the ring.)
    fixed = fixed.filter((b) => !b.slab && !(b.obby && player.skyEntry) && (!(b.walk || b.ship || b.obby || b.field) ||
      (b.xMax >= player.x - reach && b.xMin <= player.x + reach && b.zMax >= player.z - reach && b.zMin <= player.z + reach)));
  }
  // 🤸 The bowl's sunk mat (trampoline.mjs BOWL_TRAMPOLINE): to a body on foot the floor under it is a pit, so the cloth is what the feet meet. A board and a body dropped in from the sky find the court's own floor there.
  const pit = trampoline?.geometry.pit && !player.skyEntry ? trampoline.geometry : null;
  const inPit = p => !!pit && !wheel && Math.hypot(p.x - pit.x, p.z - pit.z) < pit.half;
  const inHole = p => player.skylight || (opening > CFG.playerRadius && !wheel && !player.balloon &&
    !player.boat && !player.seaTicks && Math.hypot(p.x,p.z) < opening-CFG.playerRadius);
  const roofAt = p => {
    if (inHole(p)) return ABYSS;
    if (inPit(p)) return base-pit.pit;
    if (onTrampBowl(p)) return base+trampBank(p.x,p.z);
    if (slab?.trail) return trailY(p.z);
    return slab?.round ? bowlHeight(p.x, p.z, slab.round) : 0;
  };
  const onRoof = p => onTrampBowl(p) || onSlab(slab,p.x,p.z);
  // ✂️ (A cut through the floor is a hole in it: cuts.mjs.)
  const groundAt = p => poolRoom ? water.bottom : slab && (!onRoof(p) || (slab.holes && holeAt(slab, p.x, p.z, roofAt(p)))) ? ABYSS : roofAt(p);
  // pmove's +X strafe faces the other way from a +Z-looking Three camera.
  const feet = player.y - eyeHeightOf(player);
  let boxes = objectBoxes(objects, time);
  // Built boxes support stepping up, landing on top and hitting the underside.
  // A gallery must do all three, unlike a one-way platform.
  if (slab?.fieldKey) {
    boxes = boxes.concat(fixed.filter(b => b.field));
    fixed = fixed.filter(b => !b.field);
  }
  const under = overLedge;
  // 🦆 Ducking (flat rooms): ledges let the body through, a fall is faster,
  // and on the ground the head is lower (bop.mjs).
  const duck = flat && !!cmd.duck;
  const afloat = (poolRoom || slab?.ship) && (player.swimming || player.boat);
  // 🛹 On the bowl's deck a body feels the deck move (bowl-ship.mjs deckFeel; 2026-12-20, @jeffrey: "really simmed … using the skateboard and jumping etc very interesting"): in the air it falls toward the low side of a rolled deck, longer over one dropping away.
  // On foot and on a skateboard, over the court and inside the rail. Feet on the ground grip it and feel nothing. Left as they were: a swimmer and a skimboard (the water has them), a jump within a leap of an obby stone (its jumps are set to the centimetre, obby.mjs), a balloon, a body dropping in from the sky, the mat's bounce, a monowheel, and a board's air off the lip, which the bowl brings back round by itself (skateboard.mjs advanceBowl).
  const feel = sea && !poolRoom && !afloat && !flat && !player.balloon && !player.skyEntry && !player.trampoline && !player.trampolineBeat &&
    !player.leapt && !player.seaTicks && !player.frozen && !byStones && !(player.bike && player.monowheel?.type !== 'skateboard') && !player.monowheel?.pipe &&
    player.y >= 0 && Math.hypot(player.x, player.z) <= half ? deckFeel(sea, player.x, player.z) : null;
  if (feel && !player.onGround && (feel.x || feel.z))
    player = {...player, vx:(player.vx || 0) + feel.x*CFG.gravity*DT, vz:(player.vz || 0) + feel.z*CFG.gravity*DT};
  // On the ship the watercraft is a skimboard. Leave parked rides alone.
  const skimToggle = sea && !poolRoom && afloat && cmd.bike && !player.bike && !player.balloon;
  if (skimToggle) cmd = {...cmd, bike:false};
  const solid = fixed.some((b) => b.platform || b.stair || b.ceiling) ? fixed.filter((b) => !b.platform && !b.stair && !b.ceiling && !b.water) : fixed,
    ledges = duck ? [] : fixed.filter((b) => b.platform || b.stair);
  // A mount needs an actual board. A missing target can occur during replay.
  if (cmd.bike && !player.bike && boardType(board) === 'skateboard') {
    const [x,y,z] = Array.isArray(board) ? board.slice(1,4) : [board.x,board.y,board.z];
    if (player.swimming || deckAfloat(sea, x, y, z)) board = null;
  }
  const wheel = cmd.bike
    ? !player.bike && isRideBoard(board) && rideable(fixed, flat, player)
    : !!player.bike && !!player.monowheel && !flat && !poolRoom;
  if (wheel && !player.bike) {
    const [x,y,z,parkedYaw] = Array.isArray(board) ? board.slice(1,5) : [board.x,board.y,board.z,board.yaw];
    const yaw = boardType(board) === 'skateboard' ? (Number.isFinite(cmd.yaw) ? cmd.yaw : player.yaw) : parkedYaw;
    // 🏃 A skateboard got on at a run keeps the run (2026-12-13, @jeffrey: "can the skateboard be ridden byt just running over it"): it rolls off at the body's own speed along the way it is headed. (A monowheel is stood on where it is parked, at rest.)
    const rad = yaw * Math.PI / 180, speed = boardType(board) === 'skateboard' ? Math.max(-SKATE.top, Math.min(SKATE.top, (player.vx || 0) * Math.sin(rad) + (player.vz || 0) * Math.cos(rad))) : 0;
    return clearFootwork({...player, x,y,z,yaw, pitch:0, vx:0,vy:0,vz:0, sitting:false, bike:true, onGround:true,
      ...(player.swimming && {swimming:false, poolJump:false}),
      monowheel:{type:boardType(board), ...(isRollerSkates(board) ? {skates:true} : {}), speed, lean:0, charge:0, turbo:false, roll:0}});
  }
  if (wheel) {
    if (player.monowheel.type !== 'skateboard') {
      const ride = player.monowheel, pipe = ride.pipe;
      if (pipe && ![pipe.yaw, pipe.lane, pipe.air ?? 0].every(Number.isFinite))
        player = { ...player, monowheel: { ...ride, pipe: null, escape: .9 } };
      for (const key of ['speed', 'roll', 'slope', 'lean', 'charge', 'escape', 'h']) {
        if (ride[key] !== undefined && !Number.isFinite(ride[key]))
          player = { ...player, monowheel: { ...player.monowheel, [key]: 0 } };
      }
      for (const key of ['vx', 'vy', 'vz', 'yaw']) {
        if (!Number.isFinite(player[key])) player = { ...player, [key]: 0 };
      }
    }
    const grade = wheelGrade(player.x,player.z,player.yaw,slab?.round);
    const drive = (player.monowheel.type === 'skateboard' ? skateDrive : wheelDrive)(player, cmd, DT, grade, slab?.round, feet, sea?.up);
    if (player.monowheel.type !== 'skateboard' && player.monowheel.pipe?.air && !drive.state.pipe) {
      const f = direction(player.yaw);
      // Tip the vertical velocity out at 45 degrees when the rider releases the chord.
      const exit = Math.abs(player.vy) * Math.SQRT1_2 * Math.sign(player.monowheel.speed);
      drive.state.speed = exit;
      drive.cmd.fwd = exit / wheelMotion.runSpeed;
      player = {...player, vx:f.x*exit, vy:player.vy * Math.SQRT1_2, vz:f.z*exit};
    }
    if (drive.state.pipe && !player.monowheel.pipe) {
      const f=direction(drive.state.pipe.yaw), along=player.vx*f.x+player.vz*f.z;
      player={...player,vx:f.x*along,vz:f.z*along};
    }
    player = {...player, monowheel:drive.state};
    cmd = drive.cmd;
  } else if (player.bike) {
    // Jump from the wheels with normal foot physics and the board's momentum.
    const jumping = jumpsOffBoard(player, cmd);
    // Once off the deck, only a grounded launch counts as the first jump.
    if (jumping) cmd = { ...cmd, bike: false, jumpPressed: player.onGround };
    player = clearBikeTricks({ ...player, bike: false, onGround: jumping && player.onGround });
    delete player.monowheel;
  }
  // (🛗 A lift's pad moves under the feet between one tick and the next: it is still what the body stands on a little way off it, and it is asked before the floor it rises from.)
  const support = ledges.find((b) => b.lift && under(b, player) && Math.abs(feet - b.yMax) < LIFT_HOLD) || [...boxes, ...ledges].find((b) => under(b, player) && Math.abs(feet - padTop(b,player)) < 0.02);
  // 🪐 Standing on a planet: its top under the feet is the ground.
  let dome = null;
  if (player.onGround) for (const b of hung) { const top = topOf(b, player.x, player.z); if (top !== null && Math.abs(feet - top) < 0.06) dome = top; }
  const floorHere = groundAt(player);
  // (🤸 a body put down on the sunk mat, arriving in the middle, stands on its cloth before the cloth has met it)
  const onMat = inPit(player) && Math.abs(feet - base - trampolineHeight(trampoline, player.x, player.z)) < .015;
  const grounded = player.onGround && (!!player.trampoline || onMat || (feet < floorHere + .02 && (!slab?.round || feet >= slab.yMin)) || !!support || dome !== null);
  const step = (grounded || afloat) && !(cmd.buttons & 1) ? 0.32 : 0.001;
  const sitting = !cmd.posturePress && !player.prone && !player.layout && !flat && !afloat && grounded && !(cmd.buttons & 1) &&
    !cmd.fwd && !cmd.right && (player.sitting || (cmd.sit && (cmd.buttons & 2)));
  if (sitting) cmd = { ...cmd, buttons: (cmd.buttons || 0) | 2 };
  // 🛤️ (Beside the walkway's rail, bowl-walk.mjs: a body meets its circle, after the step, and not its posts.)
  const railed = fixed.some((b) => b.walk === 'rail'), shop = fixed.some(b => b.shop);
  const cfg = {
    ...CFG,
    // The entire aisle is shorter than a two-second sprint in Origin.
    // Keep the gallery's 5 m/s pace with the regular acceleration model.
    ...(shop ? {runSpeed:5,walkSpeed:2.5} : {}),
    ...(wheel ? {...wheelMotion, ...(player.monowheel.type === 'skateboard' ? {runSpeed: SKATE.top, walkSpeed: SKATE.top} : {}), jumpVelocity: wheelMotion.jumpVelocity + (player.monowheel.type === 'skateboard' ? skatePop(player.monowheel) : Math.max(-1.5, Math.min(4.5, Math.tan(player.monowheel.slope)*player.monowheel.speed*.7))), hVelDecay: player.onGround ? .55 : .997} : {}),
    airCapSpeed: poolRoom || fixed.some(b => b.window) || open === towerSides ? 4.3 : CFG.airCapSpeed,
    groundY: support ? padTop(support,player) : dome ?? ((slab?.shaftInset && feet < 0 || slab?.ship && feet < slab.yMin && !inPit(player)) ? ABYSS : floorHere),
    ...(afloat ? {runSpeed: player.boat ? 4.3 : 2.4, walkSpeed: 1.7, hVelDecay: player.boat ? 0.955 : 0.88, jumpVelocity: 0, airAccel: undefined} : {}),
    ...(sea && player.boat ? {runSpeed:8.6, walkSpeed:4, hVelDecay:.97} : {}),
    // (A platform has no walls; its block is solid from the side to a body that is down past its top.)
    obstacles: [...(slab ? (feet < slab.yMax - 0.32 && !slab.round && !slab.shaftInset && !inPit(player) ? [slab] : []) : open?.length ? WALLS.filter((_, i) => !open.includes(SIDES[i])) : WALLS), ...(railed ? solid.filter((b) => b.walk !== 'rail') : solid).filter((b) => !b.added || b.yMax > feet + step) /* (🧱 a box put in, cuts.mjs, is a wall only to a body below its top, as a built thing is) */, ...boxes.filter((b) => b.yMax > feet + step),
      ...(player.shut > 0 ? [CAR_DOOR] : [])], // 🛗 riding: the car's door is shut for this body (`shut` ticks to go)
  };
  if (slab?.ship && !afloat && !wheel && trampCrossing(player,feet)) cfg.airCapSpeed = CFG.runSpeed;
  lastObstacles = cfg.obstacles;
  if (feel) cfg.gravity *= feel.y;
  const body = { ...player, onGround: grounded };
  // A high rebound can last three seconds. Braking over the big bed on
  // stick release lets a rider settle into place without steering them.
  if (player.trampolineBeat?.letters && !grounded && !cmd.fwd && !cmd.right && !cmd.noInput) {
    const drag = Math.exp(-1.5*DT);
    body.vx *= drag;
    body.vz *= drag;
  }
  // Moss grips when you let go. A run-up and a jump keep their normal speed.
  if (support?.obby && !cmd.fwd && !cmd.right && !wheel && !afloat) cfg.groundFriction *= 1.3;
  if (support?.spring && grounded && !wheel && !afloat) {
    // Return the height spent compressing the pad. A jump timed with its
    // upstroke gets a little more lift. A still foot never loses contact.
    const dip=Math.max(0,support.restY-cfg.groundY);
    const rebound=Math.max(0,(cfg.groundY-padTop(support.prior,player))*HZ);
    cfg.jumpVelocity=Math.sqrt(cfg.jumpVelocity**2+2*cfg.gravity*dip)+Math.min(.65,.24*rebound);
  }
  // Ease toward terminal speed in the air. Contact with the deck ends
  // the descent, with no altitude-dependent braking above it.
  if (body.reborn && body.skyEntry && body.vy < 0 && slab?.ship) {
    cfg.gravity *= Math.max(0, 1 + body.vy / 32);
  }
  if (grounded && !afloat && !wheel && !body.frozen && !support?.campfire && (sea || poolRoom)) {
    const level = poolRoom ? water.level : deckWaterLevel(sea,body.x,body.z);
    const wet = wadeWeight(level - feet);
    if (wet) {
      cfg.runSpeed += (2.4 - cfg.runSpeed)*wet;
      cfg.walkSpeed += (1.7 - cfg.walkSpeed)*wet;
      cfg.groundAccel *= 1 - .18*wet;
      // Resist carried momentum too, including a fast sideways landing.
      const drag = Math.exp(-3*wet*DT);
      body.vx *= drag;
      body.vz *= drag;
    }
  }
  if (sea && afloat && !poolRoom && !player.skylight && !body.frozen) {
    // Apply drag relative to the water before pmove handles collisions.
    // Its velocity lerp multiplies the incoming velocity by hVelDecay.
    const inside = body.y >= 0 && Math.hypot(body.x,body.z) < half;
    const current = inside ? poolCurrent(sea.wash,body.x,body.z) : seaCurrent(sea,body.x,body.z);
    if (player.boat && !inside) {
      // Carve downhill on the swell. The breaking front carries the rider inward.
      const slope = {};
      const height = openWater(sea,body.x,body.z,slope);
      const lift = waterSurface(sea,body.x,body.z,body.y)-height;
      const pull = 6*clamp(lift/5,0,1)/Math.max(1,Math.hypot(body.x,body.z));
      current.x -= body.x*pull + 4*clamp(slope.dx,-1,1);
      current.z -= body.z*pull + 4*clamp(slope.dz,-1,1);
    }
    if (current) {
      const drag = (1/cfg.hVelDecay-1)*(inside && !sea.wash.pool ? .5 : 1);
      body.vx += current.x*drag;
      body.vz += current.z*drag;
    }
  }
  const footwork = !wheel && !flat && !afloat && !player.frozen && !sitting;
  delete body.landingHit;
  const headroom = () => ![...cfg.obstacles, ...ledges, ...fixed.filter(b => b.ceiling)].some(b =>
    b.obby ? b!==support && padTop(b,player)-(b.yMax-b.yMin)<feet+CFG.eyeHeight+.2 && padTop(b,player)>feet && padContact(b,player,CFG.playerRadius) :
    b.type === 'box' && b.yMin >= player.y - .02 && b.yMin < feet + CFG.eyeHeight + .18 &&
    player.x > b.xMin - CFG.playerRadius && player.x < b.xMax + CFG.playerRadius &&
    player.z > b.zMin - CFG.playerRadius && player.z < b.zMax + CFG.playerRadius);
  posture(body, cmd, footwork && !body.balloon && !body.skyEntry && !body.trampoline, headroom, cfg);
  // Apply this tick's pose so the third tap goes loose and the fourth releases it immediately.
  if (body.limp) cmd = { ...cmd, rag: true, fwd: 0, right: 0, jumpPressed: false, buttons: 0 };
  // The swimmer can turn, but the pool owns buoyancy and the jump button.
  const swimTurns = afloat && player.swimming && !player.boat && !wheel && !flat &&
    !player.frozen && !cmd.rag && !body.balloon && !player.seaTicks;
  const buttons = footwork || swimTurns ? prepareFootwork(body, cmd, cfg, DT, swimTurns) : cmd.buttons;
  clearSpin(body); // Legacy spins never turn a directional dodge.
  const skating = wheel && player.monowheel.type === 'skateboard';
  if (!footwork && !swimTurns) clearFootwork(body, skating);
  if (skating) boardWings(body, cmd, cfg); // 🛹🦋 (the bag flies on a board too: footwork.mjs)
  // Limit work from a stale powered-wheel snapshot. A full-scale motor command fits well within 256 strides.
  const parts = wheel ? Math.min(skating ? Infinity : 256, skateSteps(player)) : 1;
  const stepCfg = STEP_GRIP && grounded && !afloat && !wheel ? gripped(player, cfg) : cfg;
  const turning = footwork && !grounded && canSelfBop(body) && !shop && !sea?.wash.pool && !poolRoom && !cmd.rag;
  let next = body, struck = 0, side, free;
  for (let part = 0; part < parts; part++) {
    const from = next, stepCmd = { ...cmd, buttons, fwd: cmd.fwd || 0, right: -(cmd.right || 0), dt: DT / parts };
    const bank = footwork && grounded && slab?.round && !support && dome === null &&
      !body.trampoline && !body.balloon && !body.layout && !body.prone && !(buttons & 1) &&
      Math.abs(feet - roofAt(player)) < .03 ? onTrampBowl(player)
        ? footing(player.x-TRAMP_BOWL.x,player.z-TRAMP_BOWL.z,TRAMP_BOWL.half,sea?.up)
        : footing(player.x, player.z, slab.round, sea?.up) : null;
    let pace = stepCfg;
    if (bank) {
      const look = direction(stepCmd.yaw ?? from.yaw);
      const rate = strideScale(bank, look.x*stepCmd.fwd + look.z*stepCmd.right, look.z*stepCmd.fwd - look.x*stepCmd.right);
      pace = { ...stepCfg, runSpeed:stepCfg.runSpeed*rate, walkSpeed:stepCfg.walkSpeed*rate };
    }
    next = pmove(from, stepCmd, pace);
    if (bank && next.vy <= 0) limitBankStep(from, next, bank, stepCfg.runSpeed, DT);
    if (railed) railStop(parts > 1 ? from : player, next, next.y - eyeHeightOf(next), CFG.playerRadius);
    if (nearTramp && !afloat) stopAtTrampHull(from,next,next.y-eyeHeightOf(next),base,CFG.playerRadius);
    if (ledges.length) side=blockStones(ledges,from,next,from.y-eyeHeightOf(from),next.y-eyeHeightOf(next));
    if (!wheel && !turning) continue;
    free = pmove(from, stepCmd, { ...pace, obstacles: null });
    if (!wheel) continue;
    const took = (skating ? skateWall : wheelWall)(next, free);
    if (took) { struck += took; cmd = { ...cmd, yaw: next.yaw, fwd: cmd.fwd * (next.monowheel.speed / (from.monowheel.speed || 1)) }; }
  }
  if (struck) player = { ...player, monowheel: next.monowheel };
  if (sitting) next.sitting = true;
  else if (next.sitting) delete next.sitting;
  if (next.climbYaw !== undefined) delete next.climbYaw;
  if (slab?.shaftInset && !grounded && !flat && !afloat && !inPit(player)) // (🤸 feet under the court in the mat's pit are not beside the tower's wall)
    climbFacade(slab, player, next, cmd, feet);
  if (STEP_GRIP && !afloat) next.stride = strode(player, next);
  if (player.shut > 0) next.shut = player.shut - 1;
  // 🧗 A ledge is climbed (2026-11-28, asked for by @dreamdealer, who jumped down to the office and could not get back): in the air beside something whose top is above the feet and within an arm's reach (LEDGE_REACH), facing it with jump held or pressed again, the body goes up its side and over the top: a second hop off the wall, just enough to clear it, leaning in. So a jump (1.8 m) and a climb takes the roof from the fire escape, and nothing much higher.
  if (cmd.buttons & 1 && next.climbYaw === undefined && !grounded && !afloat && !flat && !duck) {
    const face = direction(cmd.yaw ?? player.yaw ?? 0), at = next.y - eyeHeightOf(next);
    for (const b of [...(slab ? [slab] : []), ...boxes, ...solid]) {
      const up = b.yMax - at;
      if (b.water || b.ceiling || up < 0.05 || up > LEDGE_REACH) continue;
      const [nx, nz] = b.slab ? slabNearest(b, next.x, next.z) : [clamp(next.x, b.xMin, b.xMax), clamp(next.z, b.zMin, b.zMax)], dx = nx - next.x, dz = nz - next.z, d = Math.hypot(dx, dz);
      if (d < 0.05 || d > LEDGE_NEAR || (dx * face.x + dz * face.z) / d < 0.3) continue; // (beside it, near, and facing it)
      next.vy = Math.max(next.vy, Math.min(7, Math.sqrt(2 * CFG.gravity * (up + 0.3))));
      next.vx += (dx / d) * 0.5; next.vz += (dz / d) * 0.5;
      break;
    }
  }
  // Shared step-up, landing and head collision; generated boxes are solid on all sides.
  const nextFeet = next.y - eyeHeightOf(next);
  let floor = groundAt(next);
  if (slab?.trail && nextFeet < floor && next.vy > 0) next.y = floor + eyeHeightOf(next);
  // (Off a platform's edge the top is ground only to a body that was above it: one fallen past is not lifted back.)
  if (slab && (slab.round || floor === 0) && feet < -0.32 && !inPit(next)) floor = ABYSS;
  for (const b of boxes) {
    if (!under(b, next)) continue;
    if (b.yMax <= feet + step && (nextFeet <= b.yMax || (grounded && nextFeet <= b.yMax + step)))
      floor = Math.max(floor, b.yMax);
    if (next.vy > 0 && player.y + 0.2 <= b.yMin && next.y + 0.2 >= b.yMin) {
      next.y = b.yMin - 0.2;
      next.vy = 0;
    }
  }
  // Top contact still requires a landing from above, including on solid stones.
  let missedRim, followsPad=false;
  for (const b of ledges) {
    const top=padTop(b,next), was=b.spring ? padTop(b.prior,player) : top;
    if (under(b, next)) {
      if (b.spring && b===support && grounded && next.vy<=0) {
        followsPad=true;
        floor=Math.max(floor,top);
      } else if (feet + (b.lift && grounded ? LIFT_HOLD : b.stair && (grounded || afloat) ? step : 0.02) >= was && nextFeet <= top + (b.lift && grounded ? LIFT_HOLD : b.stair && (grounded || afloat) ? step : 0.001)) floor = Math.max(floor, top);
    } else if (b.obby && !grounded && feet >= was && nextFeet < top &&
               padContact(b, next, CFG.playerRadius + .2)) {
      // Reach a hand past the shoulders only as the feet cross the actual rim.
      missedRim = b;
    }
  }
  // A grounded stride follows the bank downhill even when its vertical drop
  // exceeds stair tolerance. A jump or a step past the coping leaves the surface.
  const followsBank = slab?.round && grounded && !support && dome === null && next.vy <= 0 && !inHole(next) &&
    onRoof(next) && Math.abs(feet - roofAt(player)) < .03;
  if (next.vy <= 0 && (followsBank || followsPad || next.y - eyeHeightOf(next) <= floor + (grounded ? (support?.lift ? LIFT_HOLD : step) : 0.001))) {
    next.y = floor + eyeHeightOf(next);
    next.vy = 0;
    next.onGround = true;
  } else if (next.y - eyeHeightOf(next) > floor + 0.001) next.onGround = false;
  // 🪐 A planet's top is ground that rises and falls underfoot: a body on it
  // keeps to it, a body come down on it lands. Past where it can be stood on
  // its side is solid: the body is put out of it, and falls.
  for (const b of hung) {
    const top = topOf(b, next.x, next.z), f = next.y - eyeHeightOf(next);
    if (top !== null && next.vy <= 0 && (dome !== null ? f <= top + 0.6 : f <= top && feet >= top - 0.6)) {
      next.y = top + eyeHeightOf(next); next.vy = 0; next.onGround = true;
      continue;
    }
    const dx = next.x - b.x, dz = next.z - b.z, dy = next.y - 0.8 - b.y, need = b.r + 0.4;
    if (Math.abs(dy) >= need) continue;
    const want = Math.sqrt(need * need - dy * dy), flatly = Math.hypot(dx, dz);
    if (flatly >= want) continue;
    if (flatly < 1e-6) next.x = b.x + want; else { next.x = b.x + (dx * want) / flatly; next.z = b.z + (dz * want) / flatly; }
  }
  if (next.vy > 0) for (const b of fixed) {
    if (b.ceiling && under(b, next) && player.y + 0.15 <= b.yMin && next.y + 0.15 >= b.yMin) {
      next.y = b.yMin - 0.15;
      next.vy = 0;
    }
  }
  // Bound speed also bounds discrete collision steps.
  const speed = Math.hypot(next.vx, next.vz), most = player.monowheel?.type === 'skateboard' ? SKATE.top : wheel ? wheelMotion.runSpeed : 22; // (🛹 a skateboard has no top but its own: skateboard.mjs)
  if (speed > most) {
    next.vx *= most / speed;
    next.vz *= most / speed;
  }
  const past = (side) => (open?.includes(side) ? OVERRUN : 0);
  if (!slab) { // (a platform's edge holds nobody)
    next.x = clamp(next.x, -half + 0.4 - past('west'), half - 0.4 + past('east'));
    next.z = clamp(next.z, -half + 0.4 - past('south'), half - 0.4 + past('north'));
  }
  if (slab?.round && !onSlab(slab, player.x, player.z) && onSlab(slab, next.x, next.z) &&
      feet < bowlHeight(slab.round, 0, slab.round) - step && player.y > slab.yMin) {
    next.x = player.x; next.z = player.z; next.vx = next.vz = 0;
    next.y = player.y + (player.vy - CFG.gravity * DT) * DT;
    next.vy = player.vy - CFG.gravity * DT; next.onGround = false;
  }
  if (trampoline && !wheel && !(player.skyEntry && trampoline.geometry.flush)) {
    trampolineContact(trampoline, player, next, cmd, eyeHeightOf(player), eyeHeightOf(next), DT, Math.round(time*HZ), base);
    // Use the same release count as the numbered mat, even at the rim.
    const beat = next.trampolineBeat;
    if (trampoline === trampBowl && beat) beat.letters = beat.rebounds;
  }
  if (next.skyEntry && next.onGround) { delete next.skyEntry; delete next.reborn; }
  if (footwork && !grounded && next.onGround && !next.trampoline && !poolRoom && !player.skyEntry && !player.balloon) {
    const mph = Math.max(0, -player.vy + cfg.gravity * DT) * 2.236936292;
    const up = headUp(next);
    const ice = !!slab?.ice && Math.abs(next.y - eyeHeightOf(next)) < .05; // (the ice itself, not a thing standing on it)
    if (mph > 12 && (ice || up < .75)) next.landingHit = { mph, up, ...(ice && {ice}) };
    if (next.layout) next.prone = true;
  }
  if (turning && !next.trampoline && !next.trampolineBeat && !deckAfloat(sea, next.x, next.y, next.z)) {
    // Only a solid stop counts. Compare against the same input in free air
    // so steering, brushing along a wall and holding into it cannot score.
    if (next.onGround) {
      if (body.vy < -.5 && (next.landingHit?.up ?? headUp(next)) < .75 &&
          (!next.landingHit || landingDamage(next.landingHit) < next.health))
        selfBop(next, 'floor');
    } else if (next.vy === 0 && free.vy > .5) selfBop(next, 'ceiling');
    else if (next.x !== free.x || next.z !== free.z) {
      const dx = next.vx - free.vx, dz = next.vz - free.vz, lost = Math.hypot(dx, dz);
      if (lost > .5 && body.vx * dx + body.vz * dz < -.5 * lost)
        selfBop(next, 'wall', dx / lost, dz / lost);
    }
  }
  if (footwork) landFootwork(next, grounded, cmd.seq);
  // pmove uses the camera's heading to move. The body turns independently
  // toward the stick, so both simulation peers keep the same planted turn.
  if (wheel) {
    const distance = Math.hypot(next.x-player.x, next.z-player.z) * Math.sign(player.monowheel.speed);
    const skate = player.monowheel.type === 'skateboard';
    next.monowheel = {...player.monowheel, roll: (player.monowheel.roll + distance / (skate ? SKATE.wheel : WHEEL_RADIUS)) % (Math.PI * 2)};
    const bank = slab?.round && Math.abs(next.y - eyeHeightOf(next) - roofAt(next)) < .05 ? slab.round : 0;
    if (skate) {
      advanceBowl(player, next, slab?.round);
      skateLand(player, next, bank);
    } else {
      const returned = advancePipe(player, next, slab?.round, cfg.gravity);
      if (!returned) wheelLand(player, next, bank);
    }
    if (struck * 2.236936292 > 12 && !(next.landingHit?.mph > struck * 2.236936292)) next.landingHit = { mph: struck * 2.236936292, up: 0 };
  }
  if (freeWalk) {
    const moving = cmd.fwd || cmd.right;
    const heading = moving ? (cmd.yaw ?? player.yaw) + Math.atan2(-(cmd.right || 0), cmd.fwd || 0) * 180 / Math.PI : player.yaw;
    const turn = ((heading - player.yaw + 540) % 360 + 360) % 360 - 180;
    next.yaw = (player.yaw + clamp(turn, -600 * DT, 600 * DT) + 360) % 360;
    next.pitch = 0;
    next.freeWalk = true;
  }
  if (cmd.rag && !flat && !next.bike && !next.boat && !next.balloon) next.rag = true;
  else delete next.rag;
  const from = player.ragAmount ?? (player.rag ? 1 : 0);
  if (next.rag || from > 0) {
    next.ragAmount = clamp(from + (next.rag ? DT / .42 : -DT / .60), 0, 1);
    if (!next.ragAmount) delete next.ragAmount;
  }
  delete next.rope;
  delete next.climb;
  if (player.skylight || (inHole(next) && !next.onGround && next.y<=eyeHeightOf(next) && next.vy<=0))
    return swimSkylight(player,next,cmd,opening);
  // The deck separates a temporary swimming pool from the open sea.
  const radius = slab?.ship ? Math.hypot(next.x,next.z) : 0;
  const overWalk = !slab?.ice && radius>WALK.inner && radius<=WALK.outer && next.y-eyeHeightOf(next)>=WALK.y-.05;
  const outside = slab?.ice ? !onSlab(slab,next.x,next.z) : slab?.ship && !onTrampBowl(next) && !overWalk && (next.y < 0 || radius > (sea?.wash.pool ? WALK.outer : half));
  const washedOff = skating && !outside && deckAfloat(sea, next.x, next.y, next.z);
  const level = sea && !slab.ice && !outside && (!wheel || washedOff) && !next.balloon && !next.skyEntry
    ? (overWalk ? deckWaterLevel(sea,next.x,next.z) : bowlSurface(sea.wash,next.x,next.z)) : -Infinity;
  // The walkway stays underneath a jump. Its thin wash is too shallow
  // to turn a takeoff over the rail into a swim.
  let bed = level > 0 ? Math.max(floor,radius>slab.round
    ? WALK.y : bowlHeight(next.x,next.z,slab.round)) : 0;
  // A swimmer below a pad still swims. Above it, the fixed Campfire
  // steps keep their footing even when a crest covers the whole slab.
  let onStone=false;
  if (level > 0 && bed + swimDepth < level) {
    const petal=ledges.find(b=>(b.obby===1 || b.campfire) && under(b,next));
    if (petal) {
      const top=padTop(petal,next);
      if (next.y-eyeHeightOf(next)>=top-.03) {
        bed=Math.max(bed,top);
        onStone=petal.campfire;
      }
    }
  }
  // A wave can reach the south rail in the middle of a jump. As with a
  // surface leap, let the upward stroke finish before checking immersion.
  const takeoff = overWalk && !afloat && next.vy>0 && next.jumpAgo<.4 && trampCrossing(next,next.y-eyeHeightOf(next));
  const inBowl = !takeoff && !onStone && level > bed + swimDepth;
  // Catch the last few centimetres of buoyancy lag on the bank or
  // falling tide. A deliberate leap still follows its airborne arc.
  // (A hand's width: the pool also falls away as the bowl rolls.)
  if (player.swimming && level > 0 && !inBowl && next.vy <= 0 && next.y <= bed + eyeHeightOf(next) + .2) {
    next.y = bed + eyeHeightOf(next);
    next.vy = 0;
    next.onGround = true;
  }
  const surface = inBowl ? {level, bottom:bed} :
    outside && sea ? {...SHIP_SEA, level:waterSurface(sea,next.x,next.z,next.y)} : SHIP_SEA;
  // 🧊 In the holiday bowl the sea is ice (bowl-ship.mjs FROZEN): a body that
  // goes over the rail stands on it, and jumps from it as a swimmer leaps.
  if (outside && sea?.iced && !next.balloon && !next.skyEntry) {
    const foot = surface.level + eyeHeightOf(next);
    for (const key of ['swimming', 'boat', 'poolJump', 'seaTicks']) delete next[key];
    // (The step above knows no ground here, so the button is read here.)
    const pressed = !!(cmd.buttons & 1);
    if (pressed) next.poolJump = true;
    if (player.onGround && !player.leapt && pressed && (cmd.jumpPressed ?? !player.poolJump) && !wheel) {
      // Beside the raft it is a spring that clears the rail: the only way back up.
      next.vy = !slab.ice && Math.hypot(next.x, next.z) < half + 9 ? LEAP + 9 : LEAP;
      next.leapt = true; next.onGround = false;
    }
    else if (next.vy <= 0 && next.y <= foot + (player.onGround ? .4 : 0) || next.y < foot - .3) {
      // Past the edge of the block the ice is as hard as on it.
      const mph = -next.vy * 2.236936292;
      if (slab.ice && footwork && !player.onGround && mph > 12) next.landingHit = { mph, up:headUp(next), ice:true };
      next.y = foot; next.vy = 0; next.onGround = true;
      delete next.leapt;
      if (!cmd.fwd && !cmd.right) { next.vx *= .95; next.vz *= .95; } // (it slides, and not for ever)
    }
  } else if (sea && !poolRoom && (inBowl || outside) && !wheel && !next.balloon &&
      (player.boat || (skimToggle && player.swimming && player.y >= surface.level - .6))) {
    const pressed = !!(cmd.buttons & 1);
    const leap = player.boat && pressed && !player.poolJump;
    next.poolJump = pressed;
    next.onGround = false;
    next.boat = !(player.boat && skimToggle) && !leap;
    next.swimming = !next.boat && !leap;
    next.y = surface.level + (next.swimming ? .48 : CFG.eyeHeight + .085);
    next.vy = leap ? 7 : 0;
    if (leap) next.leapt = true;
  } else if (poolRoom || ((outside || inBowl) && (next.y < surface.level + 1.75 || player.swimming))) floatInPool(player, next, cmd, DT, water || surface);
  else { if (next.boat || next.swimming) { delete next.boat; delete next.swimming; delete next.poolJump; } if (next.leapt && next.onGround) delete next.leapt; } // (🐬 a leap out of the sea lasts until the body is down: basement.mjs)
  if (nearTramp && afloat) stopAtTrampHull(player,next,next.y-eyeHeightOf(next),base,CFG.playerRadius);
  if (swimTurns && (next.boat || next.onGround || outside)) clearFootwork(next);
  if (washedOff || (skating && next.swimming)) {
    next.bike = false;
    delete next.monowheel;
    clearBikeTricks(next);
  }
  // Keep counting through surface jumps and troughs, but let a wing flap fly free.
  const flewOut = next.leapt && !next.swimming && next.flaps > (player.flaps || 0);
  if (slab?.ship && !inBowl && !next.onGround && !next.boat && !flewOut && (next.swimming || player.seaTicks)) {
    // Finish a surface leap in the air. The plunge starts on reentry.
    next.seaTicks = Math.min(SWIM_TICKS, (player.seaTicks || 0) + 1);
    if (next.swimming && surface.level < 0) plunge(player, next);
  } else delete next.seaTicks;
  if (next.sinkPitch != null && (!next.swimming || !next.seaTicks || surface.level >= 0)) {
    delete next.sinkPitch;
    delete next.sinkLookTick;
  }
  if (flat) {
    next.z = next.vz = 0;
    next.duck = duck;
    if (duck && !next.onGround) next.vy -= DIVE * DT;
  }
  // Dropping or running out of grip must work even with the stick held
  // into the rim. Let that stone catch again once the body has cleared it.
  if (next.obbyDrop) {
    const b=ledges.find(b=>b.obby===next.obbyDrop);
    if (!b || next.y+.2<=padTop(b,next)-(b.yMax-b.yMin) || next.y-eyeHeightOf(next)>=padTop(b,next) ||
        !padContact(b,next,CFG.playerRadius+.25)) delete next.obbyDrop;
  }
  // Walk off, hit the side or just miss a landing. A solid landing wins.
  // Leave rising jumps free to clear the lip and Duck free to slip past.
  const walkedOff = support?.obby && grounded && !next.onGround && !under(support,next);
  const rim = walkedOff ? support : side || (!next.onGround && missedRim);
  if (rim && rim.obby!==next.obbyDrop && footwork && next.vy<=0 &&
      !(cmd.buttons&2) && !cmd.rag && !next.limp && !next.prone && !next.layout &&
      !next.balloon && !next.wings && !next.skyEntry && !next.trampoline) {
    clearFootwork(next);
    const below=ledges.find(b=>b.obby===rim.obby-1 && padContact(b,next,CFG.playerRadius));
    return catchRim(next,rim,CFG.eyeHeight,{side:!walkedOff,floor:below && padTop(below,next)});
  }
  const pad = next.onGround && ledges.find(b=>b.obby && under(b,next) && Math.abs(next.y-eyeHeightOf(next)-padTop(b,next))<.02);
  if (pad) next.obbyRide=padRide(pad,next);
  else if (next.obbyRide) delete next.obbyRide;
  if (sea?.wash.pool || sea?.wash.maypole) poleStop(player,next,CFG.playerRadius,next.y-eyeHeightOf(next),sea.wash.maypole);
  return next;
}

export function direction(yaw, pitch = 0) {
  const y = (yaw * Math.PI) / 180,
    p = (pitch * Math.PI) / 180;
  return { x: Math.sin(y) * Math.cos(p), y: Math.sin(p), z: Math.cos(y) * Math.cos(p) };
}

// Slab intersection: distance along a normalized ray, including an origin inside a box.
export function rayBox(origin, dir, box, max = 1000) {
  let near = 0,
    far = max;
  for (const axis of ['x', 'y', 'z']) {
    const lo = box[`${axis}Min`],
      hi = box[`${axis}Max`];
    // A water level has no side faces. Missing bounds would poison the nearest hit with NaN.
    if (!(lo <= hi)) return Infinity;
    if (Math.abs(dir[axis]) < 1e-8) {
      if (origin[axis] < lo || origin[axis] > hi) return Infinity;
    } else {
      const a = (lo - origin[axis]) / dir[axis],
        b = (hi - origin[axis]) / dir[axis];
      near = Math.max(near, Math.min(a, b));
      far = Math.min(far, Math.max(a, b));
      if (near > far) return Infinity;
    }
  }
  return near;
}

// Test the whole wind streak, including a thin obstacle between its endpoints.
// With velocity as the direction, the ray parameter is in seconds.
export function moteBlocked(x, y, z, wind, seconds, boxes) {
  const start = { x:x-wind.x*seconds, y:y-wind.y*seconds, z:z-wind.z*seconds };
  for (const b of boxes) {
    if ((x < b.xMin && start.x < b.xMin) || (x > b.xMax && start.x > b.xMax) ||
        (y < b.yMin && start.y < b.yMin) || (y > b.yMax && start.y > b.yMax) ||
        (z < b.zMin && start.z < b.zMin) || (z > b.zMax && start.z > b.zMax)) continue;
    if (rayBox(start, wind, b, seconds) <= seconds) return true;
  }
  return false;
}

// Stop the airborne mist at the first solid, without projecting it onto the floor.
// Both the local preview and the room clip the same segment.
export function airSprayPoint(origin, target, half, boxes) {
  const x=target.x-origin.x, y=target.y-origin.y, z=target.z-origin.z;
  const distance=Math.hypot(x,y,z);
  if (!(distance>=.01)) return null;
  const dir={x:x/distance,y:y/distance,z:z/distance};
  let end=Math.min(distance,SPRAY_REACH);
  end=bowlRay(origin,dir,end,half)?.t ?? end;
  for (const box of boxes) if (!box.slab) end=Math.min(end,rayBox(origin,dir,box,end));
  return end>=.01 ? {...along(origin,dir,end),air:true,pressure:target.pressure} : null;
}

// Sweep a drone with the same horizontal clearance as a body. Ignore solids
// it starts inside so a device restored against a wall can fly clear.
export function droneSolidHit(from, to, boxes, radius = CFG.playerRadius) {
  const dx = to.x - from.x, dy = to.y - from.y, dz = to.z - from.z;
  const len = Math.hypot(dx, dy, dz);
  if (len < 1e-6) return null;
  const dir = { x: dx / len, y: dy / len, z: dz / len };
  let first = Infinity;
  for (const b of boxes) {
    if (b.round && b.slab) {
      const hit = bowlRay({ ...from, y: from.y - .12 }, dir, len, b.round);
      if (hit && hit.t > 0) first = Math.min(first, hit.t);
    }
    if (b.ball || b.round) {
      const sphere = !!b.ball, x = from.x - (b.x || 0), y = sphere ? from.y - b.y : 0, z = from.z - (b.z || 0);
      const r = (sphere ? b.r : b.round) + radius;
      const a = dir.x**2 + dir.z**2 + (sphere ? dir.y**2 : 0);
      const projection = x*dir.x + y*dir.y + z*dir.z, c = x*x+y*y+z*z-r*r;
      const disc = projection**2 - a*c;
      if (disc < 0 || (!a && c > 0)) continue;
      let enter = a ? (-projection-Math.sqrt(disc))/a : -Infinity;
      let exit = a ? (-projection+Math.sqrt(disc))/a : Infinity;
      if (!sphere) {
        const lo=b.yMin-0.12, hi=b.yMax+0.12;
        if (!dir.y && (from.y<lo || from.y>hi)) continue;
        if (dir.y) {
          const t0=(lo-from.y)/dir.y, t1=(hi-from.y)/dir.y;
          enter=Math.max(enter,Math.min(t0,t1)); exit=Math.min(exit,Math.max(t0,t1));
        }
      }
      if (enter > 0 && enter <= len && enter <= exit) first = Math.min(first,enter);
      continue;
    }
    const t = rayBox(from, dir, { xMin: b.xMin-radius, xMax: b.xMax+radius, yMin: b.yMin-0.12,
      yMax: b.yMax+0.12, zMin: b.zMin-radius, zMax: b.zMax+radius }, len);
    if (t > 0 && t < first) first = t;
  }
  return Number.isFinite(first) ? along(from, dir, first) : null;
}
export const DRONE_RESPAWN_MS = 2000;

export function wallDistance(origin, dir, max = 1000, objects = [], time = 0, half = WORLD) {
  let hit = max;
  for (const wall of [...wallsOf(half), ...objectBoxes(objects, time)])
    hit = Math.min(hit, rayBox(origin, dir, wall, max));
  if (dir.y < 0 && origin.y >= 0) hit = Math.min(hit, -origin.y / dir.y);
  return hit;
}

// The first surface along a ray, with the face normal there: walls, solid
// objects and the floor. { t, normal } or null within max.
// `open`: the sides that lead on to a neighbour (east, west, north, south):
// no wall stands there, so a round flies on through (match.mjs hands it over).
// `slab`: the room is a platform (slabOf): no walls stand round it and the
// only floor is its block, which a round meets on any face.
export function surfaceHit(origin, dir, max = 1000, objects = [], time = 0, half = WORLD, open = null, slab = null, extraBoxes = [], secondFloor) {
  let best = null;
  // A partition's floor carries its identity into every ray test, including
  // the browser's sights and predicted rounds, without a second wall list.
  const walls = slab?.fieldKey ? battlefield(slab.fieldKey, slab.space).boxes :
    slab ? [slab] : open?.length ? wallsOf(half).filter((_, k) => !open.includes(SIDES[k])) : wallsOf(half);
  for (const b of [...walls, ...objectBoxes(objects, time), ...extraBoxes]) {
    if (b.round && b.slab) {
      const hit = bowlRay(origin, dir, best?.t ?? max, b.round);
      if (hit) best = hit;
    }
    let near = -Infinity, far = max, axis = null, sign = 0;
    let miss = false;
    for (const k of ['x', 'y', 'z']) {
      const lo = b[`${k}Min`], hi = b[`${k}Max`];
      if (Math.abs(dir[k]) < 1e-8) {
        if (origin[k] < lo || origin[k] > hi) { miss = true; break; }
        continue;
      }
      const a = (lo - origin[k]) / dir[k], c = (hi - origin[k]) / dir[k];
      const enter = Math.min(a, c);
      if (enter > near) {
        near = enter;
        axis = k;
        sign = dir[k] > 0 ? -1 : 1;
      }
      far = Math.min(far, Math.max(a, c));
      if (near > far) { miss = true; break; }
    }
    if (miss || near < 0 || near > max || !axis) continue;
    if (b.round && !onSlab(b, origin.x + dir.x * near, origin.z + dir.z * near)) continue; // ⭕ (a round roof: the corners of its square are air)
    if (!best || near < best.t)
      best = { t: near, normal: { x: axis === 'x' ? sign : 0, y: axis === 'y' ? sign : 0, z: axis === 'z' ? sign : 0 } };
  }
  if (slab?.ship && !slab.ice) best = trampRay(origin,dir,best?.t ?? max,secondFloor) ?? best;
  if (!slab && dir.y < 0 && origin.y >= 0) {
    const t = -origin.y / dir.y;
    if (t <= max && (!best || t < best.t)) best = { t, normal: { x: 0, y: 1, z: 0 } };
  }
  return best;
}

// 🔫 Where a held thing's barrel ends, in the thing's own metres: the face of
// its part that reaches furthest forward (+z, the way it points in the hand),
// as { y, z } from its origin. A round leaves from there (muzzleAt), not from
// the middle of the hand, so it comes out of the hole the model shows.
export function muzzleOf(geometry) {
  let best = null;
  for (const b of geometry?.boxes || []) {
    const z = b.z + b.d / 2;
    if (Number.isFinite(z) && Number.isFinite(b.y) && (!best || z > best.z)) best = { y: b.y, z };
  }
  return best;
}
// Start a shot or dropped weapon on the player's side of thin cover, even
// when the drawn barrel would go through it. Prediction uses the same ray.
export function clearHand(p, hand, slab) {
  if (!slab?.fieldKey) return hand;
  const x = hand.x - p.x, y = hand.y - p.y, z = hand.z - p.z;
  const d = Math.hypot(x,y,z);
  if (d < .01) return hand;
  const dir = {x:x/d, y:y/d, z:z/d};
  const hit = surfaceHit(p,dir,d,[],0,0,null,slab);
  return hit ? along(p,dir,Math.max(0,hit.t-.025)) : hand;
}

// The hand (match.mjs hand(), view.mjs draws the thing there), and from it the muzzle: up the thing's own up, out along the aim.
// Physics keeps the upright capsule. Attachments and action rays follow
// the same hip as the character inside it.
export const playerTurn = p => p && (p.footTrick || p.layoutT)
  ? backflipPose(p, p.y - CFG.eyeHeight + .61 * (p.proneT || 0)) : null;

// Keep the crawl view level. An aerial layout turns with the player.
export const eyeTurn = p => p && !p.proneT && !p.prone ? playerTurn(p) : null;

export function actionOrigin(p, drop = 0, turn = eyeTurn(p)) {
  if (!turn) return drop ? {...p, y:p.y-drop} : p;
  const [x,y,z] = turn.point(p.x,p.y-drop,p.z);
  return {...p,x,y,z};
}

export function actionRay(p, drop = 0, pitch = p.pitch) {
  const dir = direction(p.yaw, pitch), turn = eyeTurn(p);
  const origin = actionOrigin(p,drop,turn);
  if (!turn) return {origin,dir};
  const [dx,dy,dz] = turn.vector(dir.x,dir.y,dir.z);
  return { origin, dir:{x:dx,y:dy,z:dz} };
}

export function handPose(p) {
  const f = direction(p.yaw, p.pitch), r = direction(p.yaw - 90);
  return { x: p.x + r.x * .3 + f.x * .45, y: p.y - .55 + f.y * .45, z: p.z + r.z * .3 + f.z * .45,
    yaw:p.yaw*Math.PI/180, pitch:-(p.pitch || 0)*Math.PI/180 };
}

export function muzzleAt(p, muzzle = null, aim = null, slab = null) {
  const turn = playerTurn(p);
  const pose = heldPose(turn, handPose(p), turn && aim);
  if (!muzzle) return clearHand(p, {x:pose.x,y:pose.y,z:pose.z}, slab);
  const [x,y,z] = gripPoint(pose, [0,muzzle.y,muzzle.z]);
  return clearHand(p, {x,y,z}, slab);
}

// Reflect velocity v about normal n, keeping `bounce` of the normal part
// and `slide` of the tangential part.
export function reflect(v, n, bounce = 1, slide = 1) {
  const d = v.x * n.x + v.y * n.y + v.z * n.z;
  return {
    x: (v.x - d * n.x) * slide - d * n.x * bounce,
    y: (v.y - d * n.y) * slide - d * n.y * bounce,
    z: (v.z - d * n.z) * slide - d * n.z * bounce,
  };
}

export function bodyBox(p) {
  const extension = .56 * (p.proneT || 0), angle = (p.yaw || 0)*Math.PI/180;
  const width = .4 + Math.abs(Math.sin(angle))*extension, depth = .4 + Math.abs(Math.cos(angle))*extension;
  return { xMin:p.x-width, xMax:p.x+width, yMin:p.y-eyeHeightOf(p), yMax:p.y+.2, zMin:p.z-depth, zMax:p.z+depth };
}

export const along = (p, d, distance) => ({
  x: p.x + d.x * distance,
  y: p.y + d.y * distance,
  z: p.z + d.z * distance,
});
