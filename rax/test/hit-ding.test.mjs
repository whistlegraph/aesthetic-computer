import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { dingNotes, DING_STEPS } from '../sfx.mjs';

// 🔔 The hit ding (sfx.mjs hitDing, client.mjs dealtBy): the room says whose hit it was and how hard.
const two = () => {
  const m = new Match(), a = m.join(), b = m.join();
  m.phase = 'playing';
  Object.assign(m.seats[a].player, { x: -6, z: 0 });
  Object.assign(m.seats[b].player, { x: 6, z: 0 });
  m.events = [];
  return { m, a, b };
};
const dir = { x: 0, y: 0, z: 1 };

test('a body hit says its shooter and its damage', () => {
  const { m, a, b } = two();
  m.hit(m.seats[b].player, a, 34, dir, 0, null);
  const hit = m.events.find((e) => e.type === 'hit');
  assert.equal(hit.attacker, a); assert.equal(hit.dmg, 34);
});

test('an elite and a boss taking a round say whose it was and its share of their count', () => {
  const { m, a } = two();
  const elite = { id: 'e', head: true, shots: 4, max: 4, x: 0, y: 3, z: 0 };
  m.zombies = [elite]; m.heads = [elite];
  assert.equal(m.hitCreature(elite, { x: 0, y: 3, z: 0, owner: a }, dir), true);
  assert.deepEqual((({ attacker, dmg, hp }) => ({ attacker, dmg, hp }))(m.events.find((e) => e.type === 'bosshit')), { attacker: a, dmg: 25, hp: 3 });
  m.events = [];
  const boss = { id: 'b', boss: true, hp: 10, max: 10, x: 0, y: 3, z: 0, guard: 0 };
  m.hurtBoss(boss, { x: 0, y: 3, z: 0, owner: a }, dir);
  const hit = m.events.find((e) => e.type === 'bosshit');
  assert.equal(hit.attacker, a); assert.equal(hit.dmg, 10);
});

test('a blast says what it dealt to another body, and nothing for its own', () => {
  const { m, a, b } = two();
  const q = m.seats[b].player;
  m.explode({ x: q.x, y: q.y - 0.7 + 1.5, z: q.z, owner: a }, -1);
  const dealt = m.events.filter((e) => e.type === 'dealt');
  assert.equal(dealt.length, 1); assert.equal(dealt[0].attacker, a);
  assert.ok(dealt[0].dmg > 0 && dealt[0].dmg <= 80);
  m.events = [];
  const p = m.seats[a].player;
  m.explode({ x: p.x, y: p.y - 0.7 + 1.5, z: p.z, owner: a }, -1);
  assert.equal(m.events.filter((e) => e.type === 'dealt').length, 0);
});

test('the ding falls as the damage rises, a kill is two lower notes, and only finite numbers come out', () => {
  const pitch = (d) => dingNotes(d)[0].f;
  assert.ok(pitch(10) > pitch(30) && pitch(30) > pitch(60) && pitch(60) > pitch(100));
  assert.equal(new Set([10, 30, 60, 100].map(pitch)).size, DING_STEPS.length);
  const kill = dingNotes(100, true);
  assert.equal(kill.length, 2);
  assert.ok(kill.every((n) => n.f < pitch(100)) && kill[1].at > 0);
  for (const d of [NaN, Infinity, -Infinity, undefined, null, 'x', -5, 1e300]) for (const k of [false, true])
    for (const n of dingNotes(d, k)) for (const v of [n.f, n.at, n.lasts]) assert.ok(Number.isFinite(v), `${d} ${k}`);
  for (const n of [...dingNotes(0), ...kill]) assert.ok(n.f >= 200 && n.f <= 600);
});
