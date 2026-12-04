import test from 'node:test';
import assert from 'node:assert/strict';
import { ENEMIES, waveOf } from '../enemies.mjs';
import { Match } from '../match.mjs';
import { sourceGeometry, sourceFrame } from '../object-language.mjs';
import { profile } from '../profile.mjs';
import { HZ } from '../world.mjs';

test('kite and bell replace enemies of equal health on the wave ladder', () => {
  const lineup = wave => waveOf(wave, wave + 1, () => 0.5);
  assert.deepEqual(lineup(1), ['head', 'head']);
  assert.deepEqual(lineup(2), ['head', 'gnat', 'head']);
  assert.ok(lineup(3).includes('kite'));
  assert.ok(!lineup(3).includes('bell'));
  assert.ok(lineup(4).includes('bell'));
  for (let wave = 1; wave <= 24; wave++) {
    const enemies = lineup(wave).map(kind => ENEMIES[kind]);
    const tough = enemies.filter(e => e.tier === 'tough');
    assert.equal(tough.length, wave < 3 ? 0 : Math.min(4, Math.floor((wave + 1) / 4)));
    assert.ok(tough.every(e => e.hp === ENEMIES.anvil.hp));
    assert.ok(enemies.filter(e => e.tier === 'fodder').every(e => e.hp === ENEMIES.head.hp));
  }
});

function enemyAt(kind, time) {
  const enemy = ENEMIES[kind], room = new Match(), seat = room.join();
  room.walls = [];
  room.wave = 4;
  room.tick = Math.round(time * HZ);
  Object.assign(room.seats[seat].player, { x: 0, y: 2, z: 9 });
  const head = { ...room.skyArrival(), kind, r: enemy.r, move: enemy.move, pace: enemy.pace,
    x: 0, y: 2, z: 0, vx: 0, vy: 0, vz: 0 };
  room.heads = [head];
  room.aimHeads();
  room.stepHeads();
  return head;
}

test('Ribbon Kite climbs and whistles higher when its wings lift and dives as they fold', () => {
  const up = Math.PI / (2 * 4.2), down = up * 3;
  const { body, name, voice } = ENEMIES.kite, mesh = sourceGeometry({ source: body, name });
  const rightWing = t => sourceFrame(mesh, t).boxes[1].y;
  assert.ok(rightWing(up) > rightWing(down) + 0.3);
  assert.ok(enemyAt('kite', up).vy > 0 && enemyAt('kite', down).vy < 0);
  assert.ok(voice.frequency(up) > voice.frequency(down) + 150);
  assert.ok(voice.gain(up) > voice.gain(down));
});

test('Toll Bell surges and rings when the clapper reaches the right rim', () => {
  const strike = Math.PI / (2 * 2.8), returning = strike * 3;
  const { body, name, voice } = ENEMIES.bell, mesh = sourceGeometry({ source: body, name });
  const clapper = t => sourceFrame(mesh, t).boxes.at(-1).x;
  assert.ok(clapper(strike) > 0.27 && clapper(returning) < -0.27);
  assert.ok(enemyAt('bell', strike).vz > 2 * enemyAt('bell', returning).vz);
  assert.ok(voice.gain(strike) > 6 * voice.gain(returning));
  assert.notEqual(voice.wave, ENEMIES.kite.voice.wave);
});

test('the Ribbon Kite has a readable 10 by 10 HUD marker', () => {
  const mesh = sourceGeometry({ name: 'Ribbon Kite face', source: ENEMIES.kite.face });
  const pixels = profile(sourceFrame(mesh, 0).vertices, { cols: 10, rows: 10 }).pixels;
  const ink = Array.from(pixels).filter(c => c >= 0);
  assert.ok(ink.length > 40);
  assert.ok(new Set(ink).size >= 3);
});
