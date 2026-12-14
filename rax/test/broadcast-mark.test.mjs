import test from 'node:test';
import assert from 'node:assert/strict';
import { broadcastMark } from '../rax-mark.mjs';

test('the mark fades once between a live host death and respawn', () => {
  const opacity = broadcastMark(), dead = {alive:false}, playing = {alive:true};
  assert.equal(opacity(1, dead, 0), 0);
  assert.equal(opacity(1, playing, 100), 0);
  assert.equal(opacity(1, dead, 200), 0);
  assert.ok(Math.abs(opacity(1, dead, 600)-.5) < 1e-6);
  assert.equal(opacity(1, dead, 1000), 1);
  assert.ok(opacity(1, dead, 1500) < .5);
  assert.equal(opacity(1, dead, 1800), 0);
  assert.equal(opacity(1, playing, 2000), 0);
  opacity(1, dead, 2100);
  assert.equal(opacity(1, playing, 2400), 0);
  assert.equal(opacity(2, dead, 2500), 0);
  assert.equal(opacity(2, dead, 3000), 0);
  assert.equal(opacity(-1, null, 3100), 0);
});
