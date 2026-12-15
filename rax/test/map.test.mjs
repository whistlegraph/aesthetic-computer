import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { Geography, BLOCK } from '../geography.mjs';
import { Tower, floorRoom, carWalls, lobbyWalls, altitude, ATRIUM, STOREY, SLAB, LEG, SHORT, listFloors, storeyOf, roofOf } from '../tower.mjs';
import { execFileSync } from 'node:child_process';
import { WORLD, STAGE, STAGE_RACK, CLOCK, TOWER_DROP, roofBoxes, cityBoxes, slabOf, CFG, seatColor } from '../world.mjs';
import { BALLOON_NOZZLE } from '../balloons.mjs';
import { Match } from '../match.mjs';
import { ENEMIES } from '../enemies.mjs';
import { worldMap, peopleNow, towerShapes, place, stageMap, stageNow, MAP_VERSION } from '../map.mjs';
import { PLANET } from '../planet.mjs';
import { DISPENSER_WALL } from '../ball.mjs';
import { REACH, LAP } from '../park.mjs';
import { createRaxServer } from '../server.mjs';

const world = () => {
  const geography = new Geography(), tower = new Tower();
  for (const h of ['jeffrey', 'oskie', 'prutti']) geography.settle(h);
  tower.admit(['jeffrey', 'oskie', 'prutti', 'max']);
  return { geography, tower };
};
const holds = (s, w) => s.k === 'box' && s.x0 <= w.xMin + 1e-6 && s.x1 >= w.xMax - 1e-6
  && s.z0 <= w.zMin + 1e-6 && s.z1 >= w.zMax - 1e-6 && s.y0 <= w.yMin + 1e-6 && s.y1 >= w.yMax - 1e-6;

test('every solid the server walks people against is on the map', () => {
  const { geography, tower } = world();
  const map = worldMap({ geography, tower });
  assert.equal(map.version, MAP_VERSION);
  assert.deepEqual(place('basement', { x: 0, y: 1.7, z: 2 }, { geography, tower }), { x: 0, y: -2.3, z: 2, floor: -1 });
  assert.deepEqual(map.planet, { radius: PLANET, lap: LAP * BLOCK });
  for (const w of [...lobbyWalls(), ...carWalls(), DISPENSER_WALL])
    assert.ok(map.structure.some((s) => holds(s, w)), `missing ${JSON.stringify(w)}`);
});

test('the tower is as tall as its highest floor, a slab a storey', () => {
  const { geography, tower } = world();
  tower.arrive('max');
  tower.take('max', 89);
  listFloors(tower.listed()); // (as the server's ledger does on every change)
  const map = worldMap({ geography, tower });
  const floors = map.structure.find((s) => s.k === 'stack' && s.role === 'floor');
  // (2026-11-19: counted in storeys. The full tower has 89 and the roof; the
  // short one has @jeffrey's, one for the numbers between, 89's, and the roof.)
  assert.deepEqual(tower.listed(), [1, 89]);
  assert.equal(storeyOf(89), SHORT ? 3 : 89);
  assert.deepEqual([floors.y, floors.step, floors.count], [ATRIUM, STOREY, storeyOf(89) + 1]);
  assert.equal(floors.x1, SLAB);
  assert.equal(map.tower.height, roofOf(89));
  assert.deepEqual(map.tower, { floors: 4, top: 89, atrium: ATRIUM, storey: STOREY, height: SHORT ? 33 : 635 });
  const legs = map.structure.filter((s) => s.role === 'leg');
  assert.equal(legs.length, 4);
  assert.ok(legs.every((s) => s.y1 === ATRIUM && Math.abs(Math.abs(s.x0 + s.x1) / 2 - LEG.at) < 1e-6));
  // The frame stands outside the room every floor is.
  assert.ok(LEG.at > WORLD && SLAB > LEG.at);
  assert.deepEqual(towerShapes(0), []); // no handles yet, no tower
});

test('the lattice: the plaza, the open blocks and the blocks that open next; no lots or houses', () => {
  const { geography, tower } = world();
  const map = worldMap({ geography, tower });
  const count = (role) => map.structure.filter((s) => s.role === role).length;
  const census = geography.census();
  assert.equal(count('plaza'), 1);
  assert.equal(count('block'), census.opened);
  assert.deepEqual([count('home'), count('lot'), count('house')], [0, 0, 0]);
  assert.equal(count('next'), 6);
  assert.equal(map.extent.x1 - map.extent.x0 >= BLOCK, true);
  assert.equal(map.census.settled, 3);
});

test('what stands in a block is drawn where it stands', () => {
  const { geography, tower } = world();
  const map = worldMap({ geography, tower, contents: (id) => (id === 'e1n0'
    ? { tiles: { '9,9': 2 }, objects: [{ x: 1, z: -2, code: 'cow' }, { x: 0, z: 0, item: 'held' }], screens: [{ x: 3, z: 4, yaw: 1.5, code: 'roz' }] }
    : {}) });
  const paint = map.content.find((s) => s.role === 'paint');
  assert.deepEqual([paint.x0, paint.z0, paint.x1, paint.z1, paint.color], [BLOCK, 0, BLOCK + 2, 2, 0xe0b23a]);
  const builds = map.content.filter((s) => s.role === 'build');
  assert.equal(builds.length, 1); // the carried one does not stand
  assert.equal(builds[0].label, '$cow');
  assert.equal((builds[0].x0 + builds[0].x1) / 2, BLOCK + 1);
  const screen = map.content.find((s) => s.role === 'screen');
  assert.deepEqual([screen.x, screen.z, screen.yaw], [BLOCK + 3, 4, 1.5]);
});

test('people stand where they are: the plaza, a block, a floor at its height', () => {
  const { geography, tower } = world();
  const f = tower.forHandle('oskie');
  const at = (room, p) => place(room, p, { geography, tower });
  assert.deepEqual(at('lobby', { x: 1, y: 0, z: 2 }), { x: 1, y: 0, z: 2, floor: 0 });
  assert.deepEqual(at('e1n0', { x: -3, y: 0, z: 2 }), { x: BLOCK - 3, y: 0, z: 2, floor: 0 });
  assert.deepEqual(at(floorRoom(f.id), { x: 1, y: 0.5, z: 2 }), { x: 1, y: altitude(f.number) + 0.5, z: 2, floor: f.number });
  assert.equal(at(geography.home('jeffrey').pod, { x: 0, y: 0, z: 0 }), null); // a house is no longer a place
  assert.equal(at('botbop', { x: 0, y: 0, z: 0 }), null);
  const map = worldMap({ geography, tower, seated: [
    { handle: 'Oskie', room: floorRoom(f.id), x: 0, y: 0, z: 0 }, { handle: 'x', room: 'studio', x: 0, y: 0, z: 0 }] });
  assert.deepEqual(map.people, [{ handle: 'oskie', x: 0, y: altitude(f.number), z: 0, floor: f.number }]);
});

test('the yard is on the map, and who is where can be asked for alone', () => {
  const { geography, tower } = world();
  const map = worldMap({ geography, tower });
  const reach = (REACH + 0.5) * BLOCK;
  assert.deepEqual(map.structure.find((s) => s.role === 'yard'), { k: 'flat', role: 'yard', x0: -reach, z0: -reach, x1: reach, z1: reach });
  assert.ok(map.extent.x0 <= -reach && map.extent.x1 >= reach && map.extent.z0 <= -reach && map.extent.z1 >= reach, 'someone far out in the yard is still on the map');
  const now = peopleNow({ geography, tower, now: 5, seated: [{ handle: 'Jeffrey', room: 'w3s3', x: 1, y: 1.7, z: -2, yaw: 91.4 }] });
  assert.deepEqual(now.stage, { wave: 0, left: 0, bodies: [], heads: [] });
  delete now.stage;
  assert.deepEqual(now, { at: 5, ball: null, people: [{ handle: 'jeffrey', x: -3 * BLOCK + 1, y: 1.7, z: -3 * BLOCK - 2, floor: 0, yaw: 91 }], watchers: [] });
  const over = peopleNow({ geography, tower, now: 6, seated: [], watching: [
    { name: 'Opal-Otter', room: 'lobby', x: 2, y: 14, z: -3, yaw: 10, at: 1 }, { name: '@x', room: 'studio', x: 0, y: 3, z: 0 }] });
  assert.deepEqual(over.watchers, [{ name: 'opal-otter', x: 2, y: 14, z: -3, floor: 0, yaw: 10 }], 'an eye in the air is on the map where it is, apart from people');
  assert.deepEqual(over.people, []);
});

test('the rooftop atlas locates both fixtures and tracks balloon centres', () => {
  const { fixtures, scheme } = stageMap();
  assert.equal(scheme, 'balloons');
  assert.deepEqual(fixtures.dispenser, BALLOON_NOZZLE);
  assert.equal(fixtures.rack.z, STAGE_RACK.z);
  const b = { id: 4, x: 1, y: 3, z: 5, r: 1.2, tethered: false };
  const match = { balloons: { snapshot: () => [{ ...b, rope: [[0, 0, 0]] }] } };
  assert.deepEqual(stageNow(match).balloons, [b]);
});

test('GET /map serves the drawing', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-map-srv-'));
  const app = createRaxServer({ stateDir: dir, listHandles: async () => ['jeffrey', 'oskie'] });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  try {
    // Floors are handed out just after the server is ready.
    let r, map;
    for (let i = 0; i < 100; i++) {
      r = await fetch(`http://127.0.0.1:${app.server.address().port}/map`);
      map = await r.clone().json();
      if (map.tower.top) break;
      await delay(10);
    }
    assert.equal(r.status, 200);
    assert.equal(r.headers.get('access-control-allow-origin'), '*');
    assert.equal(map.version, MAP_VERSION);
    assert.equal(map.tower.top, 2);
    assert.ok(map.structure.some((s) => s.role === 'plaza'));
    assert.ok(map.structure.some((s) => s.role === 'floor' && s.count === 3));
    assert.deepEqual(map.people, []);
  } finally {
    await app.close();
  }
});

test('with the houses retired the map has no lots, homes or houses: only the plaza, the open blocks and the tower', () => {
  const { geography, tower } = world();
  const gone = geography.retire();
  assert.equal(gone.length, 3);
  assert.ok(gone.every((p) => p.id.startsWith('pod-') && p.handle));
  const map = worldMap({ geography, tower });
  const count = (role) => map.structure.filter((s) => s.role === role).length;
  assert.deepEqual([count('home'), count('lot'), count('house')], [0, 0, 0]);
  assert.equal(count('block'), geography.census().opened);
  assert.equal(geography.retire().length, 0);
});

test('the stage is on the map: every box a body or a head is stopped by there, under a role, and the clock\'s face', () => {
  const stage = stageMap();
  assert.equal(stage.room, STAGE);
  assert.equal(stage.drop, TOWER_DROP);
  for (const w of [...roofBoxes(), ...cityBoxes()])
    assert.ok(stage.shapes.some((s) => holds(s, w)), `missing ${JSON.stringify(w)}`);
  const one = (role) => { const all = stage.shapes.filter((s) => s.role === role); assert.equal(all.length, 1, role); return all[0]; };
  const roof = one('roof'), slab = slabOf();
  assert.deepEqual([roof.x0, roof.x1, roof.y0, roof.y1], [-WORLD, WORLD, slab.yMin, 0]);
  const shaft = one('tower'), clock = one('clock'), cap = one('cap'), spire = one('spire'), street = one('street'), face = one('face');
  assert.deepEqual([shaft.y0, street.y1], [-TOWER_DROP, -TOWER_DROP]);
  assert.ok(shaft.y1 < 0 && shaft.x1 < WORLD);
  assert.deepEqual([clock.y0, clock.y1, cap.y0], [-TOWER_DROP, CLOCK.top, CLOCK.top]);
  assert.ok(spire.y1 > cap.y1 && spire.x1 - spire.x0 < cap.x1 - cap.x0);
  // The face is on the side of the clock tower that looks at the roof, its middle at the clock's height.
  assert.deepEqual([face.k, face.x, face.z, face.w, face.y + face.h / 2], ['panel', CLOCK.x, clock.z0, 2 * CLOCK.r, CLOCK.y]);
  assert.ok(Math.abs(face.z) < Math.abs(CLOCK.z));
  // Framed by what stands, not by the street.
  assert.deepEqual([stage.extent.y0, stage.extent.z1], [-TOWER_DROP, cap.z1]);
  assert.ok(stage.extent.y1 >= spire.y1);
  assert.ok(street.x1 > stage.extent.x1 * 2);
  const { geography, tower } = world();
  assert.deepEqual(worldMap({ geography, tower }).stage, { ...stage, wave: 0, left: 0, bodies: [], heads: [] });
});

test('the bare Origin map has no wave switch; the furnished stage includes its fixtures', () => {
  const env = { ...process.env };
  delete env.NODE_TEST_CONTEXT; delete env.RAX_FULL_ROOF;
  const stageRoles = (full) => JSON.parse(execFileSync(process.execPath, ['--input-type=module', '-e',
    `import { stageMap } from ${JSON.stringify(new URL('../map.mjs', import.meta.url).href)}; console.log(JSON.stringify(stageMap().shapes.map((s) => s.role)))`],
    { env: { ...env, RAX_FULL_STAGE: full ? '1' : '0' }, encoding: 'utf8' }));
  const bare = stageRoles(false);
  assert.deepEqual([...new Set(bare)], ['roof', 'bowl', 'walk', 'rail']); // (🛹 the bowl as rings; its unseen hull is not drawn)
  assert.equal(bare.filter(role => role === 'schemeSwitch').length, 0);
  const roles = stageRoles(true);
  const fixtures = ['office', 'cleanPad', 'flagpole', 'rack', 'dispenser', 'radio', 'nadeTable', 'gearTable', 'schemeSwitch', 'trampolineStep', 'trampolinePost'];
  for (const feature of fixtures) assert.ok(roles.includes(feature), feature);
  assert.equal(roles.filter(role => role === 'trampolineStep').length, 10);
  assert.equal(roles.filter(role => role === 'trampolinePost').length, 4);
  assert.deepEqual([...new Set(roles.filter(role => !fixtures.includes(role)))], ['roof', 'bowl', 'tower', 'street']);
});

test('who is on the stage and what is over it: bodies by their feet, heads and a boss where they fly, the wave', () => {
  const m = new Match(), seat = m.join(), other = m.join();
  const p = m.seats[seat].player;
  Object.assign(p, { x: 1.234, y: CFG.eyeHeight, z: -2, yaw: 90.4 });
  m.seats[other].player.alive = false; // (bitten: lying, not standing)
  m.wave = 3; m.headsOwed = 2; m.bossOwed = 'brass-molar';
  m.heads = [{ id: 'head-1', head: true, x: 0.5, y: 17.006, z: 21, yaw: 12 },
    { id: 'head-2', head: true, boss: true, kind: 'brass-molar', stage: 1, hp: 5, max: 8, r: 1.2, x: 0, y: 30, z: 22, yaw: 0 },
    { id: 'head-3', head: true, x: NaN, y: 0, z: 0 }];
  const now = stageNow(m, new Map([[seat, 'Jeffrey']]));
  assert.deepEqual(now.bodies, [{ seat, handle: 'jeffrey', x: 1.23, y: 0, z: -2, tall: CFG.eyeHeight + 0.2, yaw: 90, color: seatColor(seat) }]);
  assert.deepEqual(now.heads, [{ id: 'head-1', x: 0.5, y: 17.01, z: 21, r: ENEMIES.head.r, yaw: 12 },
    { id: 'head-2', x: 0, y: 30, z: 22, r: 1.2, yaw: 0, boss: 'brass-molar', stage: 1, hp: 5, max: 8 }]);
  assert.deepEqual([now.wave, now.left], [3, 5]);
  assert.deepEqual(stageNow(m).bodies[0].handle, undefined); // a guest has no name on the map
  const { geography, tower } = world();
  assert.deepEqual(peopleNow({ geography, tower, match: m, names: new Map([[seat, 'jeffrey']]), now: 1 }).stage, now);
});

test('the shared combat atlas drops practice fixtures and clears previous balloons', () => {
  const combat = stageMap(undefined, false);
  assert.deepEqual(Object.keys(combat.fixtures), ['schemeSwitch']);
  assert.equal(combat.scheme, 'flying-heads');
  const fixtureRoles = new Set(['rack','radio','flagpole','dispenser','nadeTable','gearTable']);
  assert(!combat.shapes.some(s => fixtureRoles.has(s.role)));
  assert(combat.shapes.some(s => s.role === 'schemeSwitch'));
  assert.deepEqual(stageNow({stageScheme:'flying-heads'}).balloons, []);
});
