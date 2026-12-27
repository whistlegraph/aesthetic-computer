import test from 'node:test';
import assert from 'node:assert/strict';
import { Gore } from '../gore.mjs';
import { ARM, LEG, LIMBS } from '../gore-body.mjs';
import { LEG as WALKING } from '../gait.mjs';

const seeded = n => () => (n = (n * 16807) % 2147483647) / 2147483647;
const body = { x: 0, base: 0, z: 0, yaw: 30, pitch: 0, vx: 0, vy: 0, vz: 0 };
const dist = (a, b) => Math.hypot(a.x - b.x, a.y - b.y, a.z - b.z);
const run = (gore, seconds, hz = 60, half = 30) => { for (let t = 0; t < seconds * hz; t++) gore.step(1 / hz, [], half); };
const make = (n = 5) => new Gore({ sticky: true, random: seeded(n) });
const shot = zone => ({ seat: 0, tick: 4, kind: 'shot', zone, dir: { x: 0, y: 0, z: 1 }, hit: { x: 0, y: 1, z: 0 } });
const whole = (d, slack = .035) => { for (const [a, b, rest] of d.rest) assert.ok(Math.abs(dist(d.points[a].at, d.points[b].at) - rest) < slack, `${a}–${b} ${dist(d.points[a].at, d.points[b].at).toFixed(3)} of ${rest.toFixed(3)}`); };

test('the bones are as long as a living body\'s, and the feet reach the ground', () => {
  assert.ok(Math.abs(LEG[0] - WALKING[0]) < .03 && Math.abs(LEG[1] - WALKING[1]) < .03, WALKING.join());
  assert.deepEqual([...ARM], [.3, .28]);
  const d = make().gib(shot('torso'), body);
  assert.ok(Math.abs(d.points.footL.at.y - .075) < .01);
});

test('it goes down, lies flat on its own thickness, and rests', () => {
  for (let n = 1; n < 9; n++) {
    const gore = make(n), d = gore.gib(shot('torso'), body);
    run(gore, 3.5);
    const at = d.points;
    whole(d);
    assert.ok(at.crown.at.y < .5 && at.neck.at.y < .45, `${n}: lying down`);
    assert.ok(at.pelvis.at.y > .1 && Object.values(at).every(p => p.at.y > .03), 'on the floor and not in it');
    assert.ok(at.pelvis.at.z > .05 && Math.hypot(at.pelvis.at.x, at.pelvis.at.z) < 3, 'knocked back, not across the room');
    for (const { root, on } of Object.values(LIMBS)) assert.ok(dist(at[root].at, at[on].at) < .04, root + ' holds');
    assert.ok(d.asleep, n + ': still');
  }
});

test('the same shot goes as far on a slow screen as on a fast one', () => {
  const far = hz => { const gore = make(3), d = gore.gib(shot('torso'), { ...body, vx: 6 }); run(gore, 1, hz); return d.points.pelvis.at; };
  const a = far(30), b = far(120);
  assert.ok(dist(a, b) < .35, dist(a, b).toFixed(2));
  assert.ok(a.x > .8 && a.x < 5, String(a.x));
});

test('nothing of a body goes missing when it dies, whole or torn', () => {
  const parts = ['face', 'forearm', 'forearm', 'hair', 'hand', 'hand', 'head', 'shin', 'shin', 'shoe', 'shoe', 'thigh', 'thigh', 'torso', 'upperArm', 'upperArm'];
  for (const e of [shot('torso'), shot('head'), shot('leg-left'), { ...shot(), kind: 'blast' }, { ...shot(), kind: 'blast', fell: 1, impactSpeed: 40 }]) {
    const gore = make(); gore.gib(e, body);
    for (let k = 0; k < 4; k++) {
      const drawn = gore.draws().filter(g => g.seat === 0 && !g.part.startsWith('gib-'));
      assert.deepEqual(drawn.map(g => g.part).sort(), parts, e.kind + ' ' + e.zone);
      assert.ok(drawn.every(g => [g.x, g.y, g.z, g.yaw, g.pitch, g.roll].every(Number.isFinite)));
      run(gore, .7);
    }
  }
});

test('a leg shot off leaves the other, falls as a leg does, and lies down', () => {
  const gore = make(), d = gore.gib(shot('leg-left'), body);
  run(gore, 3.5); whole(d);
  assert.deepEqual(d.gone, ['leg-left']);
  assert.ok(dist(d.points.legL.at, d.points.hipL.at) > .3, 'away from the hip');
  assert.ok(dist(d.points.legR.at, d.points.hipR.at) < .04);
  assert.ok(Math.max(...LIMBS['leg-left'].points.map(n => d.points[n].at.y)) < .3, 'not left standing on its end');
});

test('a fall bursts out along the ground and not up in a column', () => {
  for (let n = 1; n < 7; n++) {
    const gore = make(n), d = gore.gib({ ...shot(), kind: 'blast', fell: 1, impactSpeed: 40, dir: { x: 0, y: 1, z: 0 }, hit: { x: 0, y: .1, z: 0 } }, body); let top = 0;
    for (let k = 0; k < 90; k++) { gore.step(1 / 60, [], 30); top = Math.max(top, ...Object.values(d.points).map(p => p.at.y)); }
    const out = Object.values(LIMBS).map(l => Math.hypot(d.points[l.points[1]].at.x, d.points[l.points[1]].at.z));
    assert.ok(top < 4, 'top ' + top.toFixed(1)); assert.ok(Math.max(...out) > 1.5, out.map(x => x.toFixed(1)).join());
    run(gore, 3); whole(d);
    assert.ok(Object.values(d.points).every(p => p.at.y < .8 && p.at.y > .03));
    assert.ok(gore.cameraTargets().some(t => t.tick === 4), 'the replay can follow it');
  }
});

test('thrown at a wall it does not go through', () => {
  for (let n = 1; n < 7; n++) {
    const gore = make(n), d = gore.gib(shot('torso'), { ...body, z: 2, vz: 14 }); let past = 0;
    for (let k = 0; k < 180; k++) { gore.step(1 / 60, [], 4); past = Math.max(past, ...Object.values(d.points).map(p => p.at.z)); }
    assert.ok(past <= 4.01, String(past)); whole(d, .06);
  }
});
