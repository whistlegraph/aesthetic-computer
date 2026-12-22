import test from 'node:test';
import assert from 'node:assert/strict';
import { move, spawn, CFG } from '../world.mjs';
import { command, reconcile } from '../net.mjs';
import { boardable, mountTarget, rideable } from '../bike.mjs';
import { POOL } from '../basement.mjs';
import { edgeAt } from '../park.mjs';
const cmd = (over = {}) => ({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, buttons: 0, ...over });
const run = (p, c, n, ...rest) => { for (let i = 0; i < n; i++) p = move(p, c, ...rest); return p; };
const settled = () => run(spawn(0), cmd(), 30);

test('the wire carries B, and nothing else turns it on', () => {
  assert.equal(command(cmd({ bike: true })).bike, true);
  assert.equal(command(cmd({ bike: 'yes' })).bike, false);
});

test('missing and retired ride targets never start flight in movement or input replay', () => {
  const p = settled(), input = cmd({ bike:true });
  const cabin = { id:'bike-1', x:p.x, y:p.y+1, z:p.z, yaw:0, rider:-1 };
  const row = ['bike-@owner',p.x,p.y+1,p.z,0,-1,-1];
  for (const target of [undefined, null, cabin, row, {...cabin, id:'unknown'}]) {
    const next = move(p, input, [], 0, [], false, null, undefined, target);
    assert.ok(!next.bike && !next.monowheel && next.onGround);
    const replay = reconcile(p, [input], 0, [], 0, [], false, null, undefined, () => target);
    assert.deepEqual(replay.player, next);
  }
  const wheel = {...cabin, id:'monowheel-1', x:p.x+1};
  assert.equal(boardable([cabin, row, [123,p.x,p.y,p.z,0,-1]], p), null);
  assert.equal(mountTarget([cabin, row, wheel], p), wheel);
});

test('a legacy rider falls back to earth even with lift held', () => {
  const p = {...settled(), y:10, onGround:false, bike:true, bikeTurn:180};
  assert.equal(edgeAt({...p,x:9}), null);
  const landed = run(p, cmd({buttons:1, pitch:45}), 120);
  assert.ok(!landed.bike && !landed.monowheel && !landed.bikeTurn);
  assert.ok(landed.onGround);
  assert.ok(Math.abs(landed.y - CFG.eyeHeight) < .01);
});

test('no boarding in a side-on arena, the inner sea, or under a low roof', () => {
  const at = { x: 0, y: CFG.eyeHeight, z: 0 };
  assert.equal(rideable([], true, at), false);
  assert.equal(rideable([POOL], false, at), false);
  const low = { xMin: -4, xMax: 4, zMin: -4, zMax: 4, yMin: 3, yMax: 3.2, ceiling: true };
  assert.equal(rideable([low], false, at), false, 'a cellar\'s ceiling over the head');
  assert.equal(rideable([{ ...low, yMin: 12, yMax: 12.3 }], false, at), true, 'a twelve-metre hall is open enough');
  assert.equal(rideable([], false, at), true);
  assert.equal(move(settled(), cmd({ bike: true }), [], 0, [], true).bike || false, false);
});
