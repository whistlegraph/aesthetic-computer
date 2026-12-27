// 🗺️ rax as a drawing: everything that stands in the world, as a short list
// of plain shapes in world metres, for anything that shows rax from outside
// (the desktop wallpaper's model, a map, a film's establishing shot).
//
// Every shape here is worked out from the measurements the server walks
// people against and the page draws from (geography.mjs, park.mjs,
// elevator.mjs), so a reader of GET /rax/map never keeps a copy of rax's
// geometry and is never out of step with it. Something new that stands in
// the world gets its shapes here, under a role; a reader draws a role it
// does not know in its plain ink.
//
// World metres: x east, z north, y up, the plaza's middle at the origin.
//   flat   an outline on the ground (or at `y`):    x0 z0 x1 z1 [y]
//   box    a standing box:                          x0 z0 x1 z1 y0 y1
//   stack  the same flat every `step` metres up:    x0 z0 x1 z1 y step count
//   panel  an upright rectangle, turned by `yaw`:   x z yaw w h y
//   ring   a circle of radius `r` about the middle, at y0 (to y1 when it stands): r y0 y1, and its square as x0 z0 x1 z1
// A shape may carry a `color` (0xrrggbb) and a `label`.
import { BLOCK, LOBBY, blockAt, parseBlock, toWorld } from './geography.mjs';
import { STOREY, ATRIUM, SLAB, LEG, CAR, CAR_HEIGHT, CAR_WALL, CAR_Z, altitude, storeyOf, roofOf, carWalls, lobbyWalls, ROOF, roofNumber, roofWalls } from './elevator.mjs';
import { TILE_COLORS, WORLD, STAGE, STAGE_RACK, STAGE_FLAG, STAGE_RADIO, CLOCK, TOWER_DROP, PLAIN_ROOF, BARE_STAGE, halfOf, roofBoxes, cityBoxes, bodyBox, seatColor, LAB, PLATFORM_DEPTH } from './world.mjs';
import { NADE_TABLE, GEAR_TABLE, schemeSwitchFor } from './stage-furniture.mjs';
import { BALLOON_NOZZLE } from './balloons.mjs';
import { ENEMIES } from './enemies.mjs';
import { BASEMENT, DEPTH } from './basement.mjs';
import { PLANET } from './planet.mjs';
import { HUNG } from './orbits.mjs';
import { DISPENSER_WALL } from './ball.mjs';
import { REACH, LAP, GROUNDS } from './park.mjs';
import { bowlRings, bowlHeight } from './skate-bowl.mjs';
import { WALK } from './bowl-walk.mjs';

export const MAP_VERSION = 2; // (2: `stage`, 2026-11-28)
const round = (n) => Math.round(n * 100) / 100;
const shape = (k, role, at, more = {}) => {
  const out = { k, role };
  for (const [name, v] of Object.entries(at)) out[name] = round(v);
  return Object.assign(out, more);
};
// A solid the server walks people against, as a box on the map.
const solid = (role, w) =>
  shape('box', role, { x0: w.xMin, z0: w.zMin, x1: w.xMax, z1: w.zMax, y0: w.yMin, y1: w.yMax, ...(w.round ? { round: w.round } : {}) }); // (⭕ `round`: a disc of that radius about the box's middle, world.mjs slabOf)

// The tower over the plaza, `top` floors tall: its legs, the lobby's glass
// and what stands in it, the courtyard's planters, the car and its shaft,
// and a slab for every storey plus the roof (a storey for every floor in the
// full tower; a few while it is short: elevator.mjs SHORT).
export function towerShapes(top) {
  if (!top) return [];
  const out = [], half = LEG.wide / 2, o = CAR + CAR_WALL;
  for (const x of [-LEG.at, LEG.at])
    for (const z of [-LEG.at, LEG.at])
      out.push(shape('box', 'leg', { x0: x - half, z0: z - half, x1: x + half, z1: z + half, y0: 0, y1: ATRIUM }));
  for (const w of lobbyWalls()) out.push(solid(w.yMax >= ATRIUM ? 'glass' : 'fixture', w));
  for (const w of carWalls()) out.push(solid('car', w));
  out.push(shape('box', 'shaft', { x0: -o, z0: CAR_Z - CAR, x1: o, z1: CAR_Z + o, y0: CAR_HEIGHT, y1: roofOf(top) }));
  out.push(shape('stack', 'floor', { x0: -SLAB, z0: -SLAB, x1: SLAB, z1: SLAB, y: ATRIUM, step: STOREY }, { count: storeyOf(top) + 1 }));
  // 🏙️ The roof's parapet, and the car's place up there, standing on the last slab.
  const roof = roofOf(top), lift = (w) => ({ ...w, yMin: w.yMin + roof, yMax: w.yMax + roof });
  for (const w of roofWalls()) out.push(solid('parapet', lift(w)));
  return out;
}

// The lattice: the plaza, every open block, and the blocks that open next.
export function landShapes(geography, ahead = 6) {
  const out = [], half = BLOCK / 2, census = geography.census();
  const square = (role, b) =>
    shape('flat', role, { x0: b.i * BLOCK - half, z0: b.j * BLOCK - half, x1: b.i * BLOCK + half, z1: b.j * BLOCK + half });
  // 🌳 The tower's yard (park.mjs): open field REACH blocks out on every side.
  const yard = (REACH + 0.5) * BLOCK;
  out.push(shape('flat', 'yard', { x0: -yard, z0: -yard, x1: yard, z1: yard }));
  const settled = new Set(census.blocks.map(b => `${b.i},${b.j}`));
  for (const [i, j] of GROUNDS) if (!settled.has(`${i},${j}`)) out.push(square('grounds', { i, j }));
  for (let k = 1; k <= ahead; k++) out.push(square('next', blockAt(census.opened + k)));
  for (const b of census.blocks) {
    out.push(Object.assign(square(b.n === 0 ? 'plaza' : 'block', b), { id: b.id }));
  }
  return out;
}

// What people have put in a block: painted squares, builds, $code screens.
// `room` is what the store holds for it: { tiles, objects, screens }.
export const BUILD = 1.6, SCREEN_WIDE = 4, SCREEN_TALL = 2.25, SCREEN_LIFT = 0.4;
export function contentShapes(block, room = {}) {
  const out = [], at = toWorld(block, { x: 0, z: 0 });
  for (const [key, c] of Object.entries(room.tiles || {})) {
    const [i, j] = key.split(',').map(Number);
    const x = at.x - 18 + i * 2, z = at.z - 18 + j * 2; // view.mjs: a 2 m square from this corner
    out.push(shape('flat', 'paint', { x0: x, z0: z, x1: x + 2, z1: z + 2 }, { color: TILE_COLORS[(c - 1) % TILE_COLORS.length] }));
  }
  for (const o of room.objects || []) {
    if (o.item) continue; // carried, not standing
    const s = BUILD / 2;
    out.push(shape('box', 'build', { x0: at.x + o.x - s, z0: at.z + o.z - s, x1: at.x + o.x + s, z1: at.z + o.z + s, y0: 0, y1: BUILD },
      o.code ? { label: `$${o.code}` } : {}));
  }
  for (const s of room.screens || [])
    out.push(shape('panel', 'screen', { x: at.x + s.x, z: at.z + s.z, yaw: s.yaw || 0, w: SCREEN_WIDE, h: SCREEN_TALL, y: SCREEN_LIFT },
      s.code ? { label: `$${s.code}` } : {}));
  return out;
}

// 🏙️ The stage (world.mjs STAGE): the one room everyone is in. Its shapes are
// the boxes bodies and heads are stopped by there (roofBoxes, cityBoxes),
// each under a role: the `roof` and what is round it (`escape`, `office`,
// `annex`: none on a plain roof), the `tower` under it, the `clock` tower
// with its `cap` and `spire`, any other `building`, and the `street`. The
// clock's `face` is a panel on the side that looks at the roof.
export function stageShapes(half = halfOf(STAGE), practice = true, wave = 0, elapsedTicks) {
  const c = CLOCK, over = (b, x, z) => b.xMin <= x && b.xMax >= x && b.zMin <= z && b.zMax >= z;
  const out = roofBoxes(half, STAGE, practice, wave, elapsedTicks).filter((b) => !b.lab && !b.walk && !b.ice && b.drawn !== false).map((b) => solid(b.slab ? 'roof' : b.glass ? 'glass' : b.fixture || (b.wavePlatform ? 'wavePlatform' : b.escape ? 'escape' : b.annex ? 'annex' : b.office ? 'office' : 'fixture'), b));
  // 🛹 The round roof is a skate bowl (skate-bowl.mjs): its court and banks as rings up to the coping, then the walkway's outer edge and its rail (bowl-walk.mjs). The walkway's own boxes and the solids nobody sees stay off the map.
  const roof = roofBoxes(half, STAGE, practice, wave, elapsedTicks);
  if (roof.find((b) => b.slab)?.round) {
    const ring = (role, r, y0, y1 = y0) => shape('ring', role, { x0: -r, z0: -r, x1: r, z1: r, y0, y1, r });
    const rings = bowlRings(half).slice(1);
    for (const [k, r] of rings.entries()) if (k % 2 === 0 || k === rings.length - 1) out.push(ring('bowl', r, bowlHeight(Math.min(r, half - 1e-6), 0, half)));
    if (roof.some((b) => b.walk)) out.push(ring('walk', WALK.outer, WALK.y), ring('rail', WALK.railAt, WALK.y, WALK.y + WALK.rail));
  }
  if (roofBoxes(half).some((b) => b.lab)) out.push(solid('lab', { type: 'box', xMin: -LAB.radius, xMax: LAB.radius, yMin: LAB.floor, yMax: -PLATFORM_DEPTH, zMin: -LAB.radius, zMax: LAB.radius })); // 🤖 (the penthouse, one shape: its floor, wall and stair are the room's to walk, not the map's to list)
  for (const b of cityBoxes(half)) {
    const role = b.rim ? 'spire' : b.yMax <= -TOWER_DROP ? 'street'
      : over(b, c.x, c.z) ? (b.yMin < c.top ? 'clock' : b.xMax - b.xMin > 2 * c.r ? 'cap' : 'spire')
      : over(b, 0, 0) && b.yMax <= 0 ? 'tower' : 'building';
    out.push(solid(role, b));
    if (role === 'clock' && !PLAIN_ROOF) out.push(shape('panel', 'face', { x: c.x, z: Math.abs(b.zMin) < Math.abs(b.zMax) ? b.zMin : b.zMax, yaw: 0, w: 2 * c.r, h: 2 * c.r, y: c.y - c.r }));
  }
  return out;
}
// The stage as it stands: its shapes, how far down the street is, and
// `extent`, the space everything but the street stands in (the street runs
// far past it; a reader frames by this).
export function stageMap(half = halfOf(STAGE), practice = true, wave = 0, elapsedTicks) {
  const shapes = stageShapes(half, practice, wave, elapsedTicks), stands = shapes.filter((s) => (s.k === 'box' || s.k === 'ring') && s.role !== 'street');
  const least = (k) => Math.min(...stands.map((s) => s[k])), most = (k) => Math.max(...stands.map((s) => s[k]));
  const fixtures = BARE_STAGE ? {} : { schemeSwitch: schemeSwitchFor('practice') };
  if (practice && !BARE_STAGE) Object.assign(fixtures, {
    nadeTable: { x: NADE_TABLE.x, y: NADE_TABLE.height, z: NADE_TABLE.z },
    gearTable: { x: GEAR_TABLE.x, y: GEAR_TABLE.height, z: GEAR_TABLE.z }, // 🎧
    flagpole: STAGE_FLAG,
    rack: { x: 0, y: STAGE_RACK.height, z: STAGE_RACK.z },
    dispenser: BALLOON_NOZZLE,
    radio: { x: STAGE_RADIO.x, z: STAGE_RADIO.z },
  });
  return { room: STAGE, scheme: practice ? 'balloons' : 'flying-heads', fixtures, half, drop: TOWER_DROP, extent: { x0: least('x0'), z0: least('z0'), y0: least('y0'), x1: most('x1'), z1: most('z1'), y1: most('y1') }, shapes };
}
// ⚡ The stage this instant, from its match: every body standing (`y` its
// feet, `tall` its height, `color` its seat's, `handle` if it has one:
// `names` is seat to handle), every head in the air (`r` its half-width; a
// boss says which, its stage and what it has left), and the wave they are.
export function stageNow(match, names = new Map()) {
  const bodies = [];
  (match?.seats || []).forEach((s, seat) => {
    const p = s?.player;
    if (!p || p.alive === false || ![p.x, p.y, p.z].every(Number.isFinite)) return;
    const b = bodyBox(p), handle = names.get(seat);
    bodies.push({ seat, ...(handle ? { handle: String(handle).toLowerCase() } : {}), x: round(p.x), y: round(b.yMin), z: round(p.z), tall: round(b.yMax - b.yMin), yaw: Math.round(p.yaw || 0), color: seatColor(seat) });
  });
  const heads = (match?.heads || []).filter((h) => [h.x, h.y, h.z].every(Number.isFinite)).map((h) => ({
    id: h.id, x: round(h.x), y: round(h.y), z: round(h.z), r: h.r || ENEMIES.head.r, yaw: Math.round(h.yaw || 0),
    ...(h.boss ? { boss: h.kind, stage: h.stage, hp: h.hp, max: h.max } : {}),
  }));
  const balloons = match?.stageScheme === 'flying-heads' ? [] : match?.balloons?.snapshot().map(({ id, x, y, z, r, tethered }) => ({ id, x, y, z, r, tethered }));
  return { ...(match?.stageScheme ? { stageScheme: match.stageScheme } : {}), ...(balloons ? { balloons } : {}), wave: match?.wave || 0, left: heads.length + (match?.headsOwed || 0) + (match?.bossOwed ? 1 : 0), bodies, heads };
}

// Where a body in `room` at its own (x, y, z) stands in the world, or null
// for a room that is not a place in it (a game, a studio). `floor` is the
// floor's number, 0 on the ground; on the roof it is one over the highest
// floor (roofNumber) and `roof` is true.
export function place(room, p, { geography, tower }) {
  if (room === BASEMENT) return { x: round(p.x), y: round((p.y || 0) - DEPTH), z: round(p.z), floor: -1 };
  if (room === ROOF) return tower?.top ? { x: round(p.x), y: round(roofOf(tower.top) + (p.y || 0)), z: round(p.z), floor: roofNumber(tower.top), roof: true } : null;
  const f = tower?.forRoom(room);
  if (f) return { x: round(p.x), y: round(altitude(f.number) + (p.y || 0)), z: round(p.z), floor: f.number };
  const block = room === LOBBY ? { i: 0, j: 0 } : parseBlock(room);
  if (!block) return null;
  const at = toWorld(block, { x: p.x, z: p.z });
  return { x: round(at.x), y: round(p.y || 0), z: round(at.z), floor: 0 };
}

// The whole map. `contents(id)` gives a block's { tiles, objects, screens };
// `seated` is everyone in rax now: [{ handle, room, x, y, z }]; `watching`
// is everyone looking on from the air: [{ name, room, x, y, z, yaw }], where
// x, y, z is their eye.
// `match` is the stage's (and `names` its seats' handles), or nothing when
// nobody has come yet.
export function worldMap({ geography, tower = null, contents = () => ({}), seated = [], watching = [], ball = null, match = null, names }) {
  const census = geography.census(), half = BLOCK / 2, top = tower?.top || 0;
  // The yard is part of what is open: people walk it, so the map holds it.
  const is = [...census.blocks.map((b) => b.i), -REACH, REACH], js = [...census.blocks.map((b) => b.j), -REACH, REACH];
  return {
    version: MAP_VERSION,
    revision: `${census.revision}.${tower?.revision || 0}`,
    block: BLOCK,
    planet: { radius: PLANET, lap: LAP * BLOCK },
    // 🪐 The planets hung over the land (orbits.mjs): balls, each its middle and radius.
    hung: HUNG.map((b) => ({ id: b.id, x: b.x, y: b.y, z: b.z, r: b.r, color: b.ink })),
    extent: {
      x0: Math.min(...is) * BLOCK - half, z0: Math.min(...js) * BLOCK - half,
      x1: Math.max(...is) * BLOCK + half, z1: Math.max(...js) * BLOCK + half,
    },
    census: { settled: census.settled, opened: census.opened, across: census.span.metres },
    tower: { floors: tower?.count || 0, top, atrium: ATRIUM, storey: STOREY, height: roofOf(top) },
    // 🏙️ Where everyone is now: the roof, its tower and the clock tower, and who and what is on and over it.
    stage: { ...stageMap(halfOf(STAGE), match?.stageScheme !== 'flying-heads', match?.wave, (match?.tick || 0) - (match?.waveChangedAt || 0)), ...stageNow(match, names) },
    structure: [...landShapes(geography), solid('dispenser', DISPENSER_WALL), ...towerShapes(top)],
    content: census.blocks.flatMap((b) => contentShapes(b, contents(b.id))),
    people: seated.flatMap((s) => {
      const at = s.handle ? place(s.room, s, { geography, tower }) : null;
      return at ? [{ handle: String(s.handle).toLowerCase(), ...at, ...(Number.isFinite(s.yaw) ? { yaw: Math.round(s.yaw) } : {}) }] : [];
    }),
    // ⚽ The park's ball, where it is in the world.
    ball: ball ? place(ball.room, ball, { geography, tower }) : null,
    // 👀 Eyes in the air: no body, so a reader draws them apart from people.
    watchers: watching.flatMap((s) => {
      const at = s.name ? place(s.room, s, { geography, tower }) : null;
      return at ? [{ name: String(s.name).toLowerCase(), ...at, ...(Number.isFinite(s.yaw) ? { yaw: Math.round(s.yaw) } : {}) }] : [];
    }),
  };
}

// ⚡ Only who is where, for a reader that already holds the map and wants
// them moving (GET /rax/people): small enough to ask for several times a
// second. `at` is the server's clock.
export function peopleNow({ geography, tower = null, seated = [], watching = [], ball = null, match = null, names, now = Date.now() }) {
  const at = (list, name) => list.flatMap((s) => {
    const p = s[name] ? place(s.room, s, { geography, tower }) : null;
    return p ? [{ [name]: String(s[name]).toLowerCase(), ...p, ...(Number.isFinite(s.yaw) ? { yaw: Math.round(s.yaw) } : {}) }] : [];
  });
  return { at: now, people: at(seated, 'handle'), watchers: at(watching, 'name'), ball: ball ? place(ball.room, ball, { geography, tower }) : null, stage: stageNow(match, names) };
}
