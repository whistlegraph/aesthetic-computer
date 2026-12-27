import test from 'node:test';
import assert from 'node:assert/strict';
import { Gore } from '../gore.mjs';
import { GOO, gooFields, gooModel, gooShapes } from '../gore-goo.mjs';

const seeded = n => () => (n = (n * 16807) % 2147483647) / 2147483647;
const body = { x: 0, base: 0, z: 0, yaw: 0, pitch: 0, vx: 0, vy: 0, vz: 0 };
const blast = { seat: 2, kind: 'blast', dir: { x: 0, y: .3, z: 1 }, hit: { x: 0, y: .5, z: -.5 } };
const eye = { x: 0, y: 1.7, z: -5 };
const run = (gore, seconds, each, half = 4, bodies) => { for (let t = 0; t < seconds; t += 1 / 60) { gore.step(1 / 60, [], half, null, bodies); each?.(); } };
const finite = f => f.balls.every(b => b.center.every(Number.isFinite) && b.radius > 0 && b.color.length >= 3 && b.color.every(Number.isFinite));

test('a burst is strung together, sticks to walls and floor, slides and lets go', () => {
  const gore = new Gore({ sticky: true, random: seeded(5) }), heard = new Set(); let strings = 0, wall = 0, slid = 0, drawn = 0;
  gore.gib(blast, body);
  assert.ok(gore.sticky.strings.length > 8);
  for (let k = 0; k < 4; k++) gore.piece('meat', 2, { x: k * .4 - .6, y: 1.4, z: 0 }, { X: { x: 1, y: 0, z: 0 }, Y: { x: 0, y: 1, z: 0 }, Z: { x: 0, y: 0, z: 1 } }, { x: 0, y: 2, z: 8 }, 'meat');
  run(gore, 7, () => {
    for (const e of gore.takeEvents()) heard.add(e.kind);
    strings = Math.max(strings, gore.sticky.strings.length);
    for (const g of gore.gibs) if (g.stuck && Math.abs(g.stuck.n.y) < .5) { wall++; slid = Math.max(slid, g.stuck.slide || 0); }
    const { fields } = gooFields(gore, eye);
    drawn = Math.max(drawn, fields.length);
    assert.ok(fields.length <= GOO.fields + GOO.bubbles && fields.every(f => f.balls.length <= GOO.balls && finite(f)));
  }, 2);
  for (const kind of ['bonk', 'stick', 'snap']) assert.ok(heard.has(kind), kind);
  assert.ok(wall > 0 && slid > .02 && drawn > 20, [wall, slid, drawn].join());
  assert.ok(strings <= GOO.strings);
  assert.ok(gore.gibs.every(g => g.at.y > -.1 && Math.abs(g.at.x) <= 2.1 && Math.abs(g.at.z) <= 2.1));
});

test('a heavy piece comes off once on a string, and is pulled up short', () => {
  const far = sticky => {
    const gore = new Gore({ sticky, random: seeded(9) }); let most = 0, hit = false;
    const g = gore.piece('head', 0, { x: 0, y: 1.5, z: 3 }, { X: { x: 1, y: 0, z: 0 }, Y: { x: 0, y: 1, z: 0 }, Z: { x: 0, y: 0, z: 1 } }, { x: 0, y: 2, z: 12 }, 'head');
    run(gore, .8, () => { hit ||= g.bounces > 0; if (hit) most = Math.max(most, 4 - g.at.z); });
    return most;
  };
  assert.ok(far(true) < far(false) * .6);
});

test('meat lands on whoever stands there, rides with them and drops off', () => {
  const gore = new Gore({ sticky: true, random: seeded(3) }), who = { seat: 1, x: 0, base: 0, z: 2, yaw: 0 };
  const g = gore.piece('meat', 0, { x: 0, y: 1.2, z: 0 }, { X: { x: 1, y: 0, z: 0 }, Y: { x: 0, y: 1, z: 0 }, Z: { x: 0, y: 0, z: 1 } }, { x: 0, y: 1, z: 9 }, 'meat');
  run(gore, .4, null, 8, [who]);
  assert.equal(g.on?.seat, 1);
  who.x = 3; run(gore, .1, null, 8, [who]);
  assert.ok(Math.abs(g.at.x - 3) < .3);
  run(gore, .5, null, 8, []);
  assert.ok(!g.on && g.at.y < 1);
});

test('the printed gore is as it was: nothing sticks unless asked', () => {
  const gore = new Gore({ random: seeded(5) });
  gore.gib(blast, body); run(gore, 2);
  assert.equal(gore.sticky, null);
  assert.ok(gore.gibs.every(g => !g.stuck) && gore.takeEvents().every(e => !['bonk', 'stick', 'snap'].includes(e.kind)));
});

test('every ball has its plain shape in the model, in its own field\'s run', () => {
  const gore = new Gore({ sticky: true, random: seeded(5) });
  gore.gib(blast, body); run(gore, .5);
  const wet = gooFields(gore, eye), made = gooModel(wet.fields); let at = 0;
  for (const f of made.volumes) { assert.equal(f.start, at); assert.equal(f.end - f.start, f.balls.length * 144); at = f.end; }
  assert.equal(at, made.length);
  assert.ok(gore.draws(wet).every(d => d.part !== 'gib-meat'));
  assert.ok(gooFields(gore, { x: 500, y: 0, z: 0 }).fields.length === 0, 'far off it is plain');
});

test('blood bubbles swell, are seen through, and burst into drops', () => {
  const gore = new Gore({ sticky: true, random: seeded(7) }), pops = [], grown = new Map(); let most = 0, see = 0, last = null;
  gore.gib(blast, body);
  assert.ok(gore.sticky.bubbles.length >= 4, 'some are blown clear at once');
  run(gore, 7, () => {
    const { bubbles } = gore.sticky, events = gore.takeEvents();
    most = Math.max(most, bubbles.length);
    for (const b of bubbles) { if (grown.has(b)) assert.ok(b.r >= grown.get(b) - 1e-9, 'only ever larger'); grown.set(b, b.r); assert.ok(b.r < .55 && [b.at.x, b.at.y, b.at.z].every(Number.isFinite)); }
    pops.push(...events.filter(e => e.kind === 'pop'));
    const seen = gooFields(gore, eye).fields.filter(f => f.material === 'bubble');
    see = Math.max(see, seen.length);
    if (seen.length > 1) { const far = f => Math.hypot(...f.balls[0].center.map((x, k) => x - [eye.x, eye.y, eye.z][k])); last = seen; assert.ok(far(seen[0]) > far(seen.at(-1)) - .3, 'the far ones first'); }
  });
  assert.ok(most <= GOO.bubbles && see > 3 && last, String([most, see]));
  assert.ok(pops.length > 12, pops.length + ' burst');
  assert.ok(pops.every(e => e.size > 0));
});

test('every drop that lands is handed over to be heard, once', () => {
  const gore = new Gore({ sticky: true, random: seeded(3) }); let landed = 0, air = 0, stopped = 0;
  const step = gore.stepDrop.bind(gore);
  gore.stepDrop = (d, ...rest) => { step(d, ...rest); if (d.dead) stopped++; };
  gore.gib(blast, body);
  run(gore, 5, () => { const r = gore.takeRain(); landed += r.landed.length; air = Math.max(air, r.flying); assert.ok(Number.isFinite(r.middle.x)); });
  assert.ok(landed > 150 && landed === stopped, landed + ' of ' + stopped); assert.ok(air > 60);
  assert.equal(gore.takeRain().landed.length, 0);
});

test('what stands in for a field that did not fit is the colour of blood', () => {
  const color = [150, 14, 24], fields = [{ blend: .03, material: 'gore', balls: [{ center: [0, 1, 0], radius: .1, color }, { center: [1, 1, 0], radius: .02, color }] }];
  for (const made of [gooModel(fields), gooShapes(fields)]) {
    assert.ok(made.length % 18 === 0 && made.length > 0);
    for (let i = 3; i < made.length; i += 6) assert.ok(made[i] <= 1 && made[i] > made[i + 1] * 3 && made[i] > made[i + 2] * 3, `${made.slice(i, i + 3)}`);
  }
});
