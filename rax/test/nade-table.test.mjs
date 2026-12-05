import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { nadesFor, rackFor } from '../armory.mjs';
import { BalloonDispenser } from '../balloons.mjs';
import { buildNadeTable, NADE_TABLE, NADE_SLOTS } from '../stage-furniture.mjs';
import { HZ, STAGE, STAGE_HALF, roofBoxes, spawn, move, CFG } from '../world.mjs';
import { stageMap } from '../map.mjs';

function stage() {
  const match = new Match();
  match.half = STAGE_HALF;
  match.setWalls(roofBoxes(STAGE_HALF, STAGE));
  match.balloons = new BalloonDispenser();
  match.setObjects([...rackFor(STAGE), ...nadesFor(STAGE)]);
  return { match, seat: match.join() };
}
function advance(match, count) {
  for (let tick = 0; tick < count; tick++) match.step();
}

test('the three grenade slots share one physical stage table with movement and the atlas', () => {
  const slots = nadesFor(STAGE), boxes = roofBoxes(STAGE_HALF, STAGE), t = NADE_TABLE;
  assert.deepEqual(slots.map(s => s.effect), ['smoke', 'flash', 'bang']);
  assert.equal(new Set(slots.map(s => s.id)).size, 3);
  assert.equal(new Set(slots.map(s => s.x)).size, 3);
  assert(slots.every(s => s.geometry.name === s.effect && s.geometry.boxes.length && s.shelf === t.height));
  assert.deepEqual(nadesFor('lobby'), []);
  const mesh = [];
  buildNadeTable((x,y,z,w,h,d) => mesh.push([t.x+x-w/2,y-h/2,t.z+z-d/2,t.x+x+w/2,y+h/2,t.z+z+d/2]));
  assert.deepEqual(boxes.filter(b => b.fixture === 'nadeTable').map(b => [b.xMin,b.yMin,b.zMin,b.xMax,b.yMax,b.zMax]), mesh);
  assert.deepEqual(stageMap().fixtures.nadeTable, { x:t.x, y:t.height, z:t.z });
  let body = { ...spawn(0, 1, STAGE_HALF), x:t.x, z:t.z+2 };
  for (let i=0; i<60; i++) body = move(body, { fwd:1, yaw:180 }, [], i/HZ, boxes, false, null, STAGE_HALF);
  assert(body.z >= t.z+t.depth/2+CFG.playerRadius-.01 && body.z < t.z+t.depth/2+CFG.playerRadius+.05);
});

for (const [i, slot] of NADE_SLOTS.entries()) test(slot.effect + ' reaches, throws, shares one effect and refills its own slot', () => {
  const {match, seat} = stage(), s = match.seats[seat], object = nadesFor(STAGE)[i], item = match.items.get(object.id);
  Object.assign(s.player, { x:item.x, z:item.z+1.65, yaw:180, pitch:-22 });
  match.useItem(s, { use:true });
  advance(match, 10);
  assert.equal(match.snapshot().items.find(o => o.id === item.id).grabber, seat);
  advance(match, 17);
  assert.equal(item.holder, seat);
  match.useItem(s, { use:true, repeatUse:true });
  assert.equal(item.holder, seat);
  // From the table, throw east along its open aisle. Straight ahead from
  // the flash slot, the raised scheme pedestal catches the grenade.
  Object.assign(s.player, { yaw:90, pitch:5 });
  match.useItem(s, { use:true, nadeThrow:true });
  const launchX = item.x;
  assert.equal(item.holder, -1);
  const fuse = item.fuseAt;
  assert(fuse > match.tick);
  advance(match, fuse-match.tick-1);
  assert.equal(match.snapshot().nadeEffects, undefined);
  advance(match, 1);
  const [effect] = match.snapshot().nadeEffects;
  assert.equal(effect.effect, slot.effect);
  assert.equal(effect.start, fuse);
  assert.equal(effect.end, fuse + Math.round(HZ * slot.seconds));
  assert(Object.values(effect.at).every(Number.isFinite));
  assert(effect.at.x - launchX > 2, 'the grenade travels down the aisle before its fuse expires');
  assert.equal(match.events.filter(e => e.type === 'nade' && e.item === item.id).length, 1);
  if (slot.effect !== 'bang') assert(!match.events.some(e => ['hit','explode','balloonpop'].includes(e.type)));
  assert.equal(item.y, -50);
  advance(match, HZ*3);
  assert.deepEqual([item.x,item.y,item.z], [object.x, object.shelf, object.z]);
  assert.equal(item.fuseAt, 0);
  advance(match, HZ*2);
  assert.equal(match.snapshot().nadeEffects, undefined);
});

test('a walk-up takes the near slot, and dropping it keeps its effect dormant', () => {
  const {match, seat} = stage(), s = match.seats[seat], item = match.items.get('house-nade-flash');
  Object.assign(s.player, { x:item.x, z:NADE_TABLE.z+NADE_TABLE.depth/2+CFG.playerRadius+.01 });
  advance(match, 10);
  assert.equal(item.holder, seat);
  match.useItem(s, {drop:true});
  assert.equal(item.fuseAt, 0);
  assert.equal(item.holder, -1);
  Object.assign(s.player, { x:0, z:0 });
  advance(match, 16*HZ);
  assert.deepEqual([item.x,item.y,item.z], [item.home.x,item.shelf,item.home.z]);
  assert(!match.events.some(e=>e.type==='nade'));
});
