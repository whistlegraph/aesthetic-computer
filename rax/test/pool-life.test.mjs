import test from 'node:test';
import assert from 'node:assert/strict';
import { POOL_LIFE, LIFE_IN, poolShape, poolCast, poolLife, lifePose, lifeMesh, RecordedSwimmer } from '../pool-life.mjs';
import { skinOf, SKIN_FLOATS, isLifeSurface, isObjectSurface, isPigmentSurface, isFlowerSurface, SCALE_SURFACE, SHELL_SURFACE, JELLY_SURFACE, HIDE_SURFACE, FIN_SURFACE, GLOSS_SURFACE } from '../skin.mjs';
import { lifeShader } from '../pool-shader.mjs';
import { sourceFrame } from '../object-language.mjs';
import { FULL_AT, DRAIN_AT, WASH_END, DRAIN_RADIUS, bowlSurface } from '../bowl-ship.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { WALK } from '../bowl-walk.mjs';
import { BOWL_TRAMPOLINE } from '../trampoline.mjs';

const waves = Array.from({length:15}, (_, cycle) => ({cycle, angle:cycle*-2.4}));
const at = (wash, age) => poolLife({...wash, age});

test('every animal is an object program the room compiles as written', () => {
  for (const [kind, {source, mid}] of Object.entries(POOL_LIFE)) {
    const shape = poolShape(kind);
    assert.equal(shape.source, source, kind+' needed no fitting');
    assert.ok(shape.animated, kind+' swims in place');
    assert.equal(poolShape(kind), shape);
    const {vertices} = sourceFrame(shape, 2.1);
    assert.ok(vertices.length/18 <= 512 && vertices.length > 0);
    // Its centre is inside its body's height, and its nose is to +z.
    let low = Infinity, high = -Infinity;
    for (let i=0; i<vertices.length; i+=6) { low = Math.min(low, vertices[i+1]); high = Math.max(high, vertices[i+1]); }
    assert.ok(low >= 0 && low <= mid && mid < high, kind);
  }
});

test('each wave brings a school and a larger visitor, the same on every screen', () => {
  const seen = new Set();
  for (const wash of waves) {
    const cast = poolCast(wash.cycle);
    assert.ok(cast.length >= 6 && cast.length <= 11);
    assert.equal(new Set(cast).size, 2);
    cast.forEach(kind => seen.add(kind));
    assert.deepEqual(poolCast(wash.cycle-15), cast);
    assert.equal(at(wash, LIFE_IN-.01).length, 0);
    assert.equal(at(wash, WASH_END).length, 0);
    for (const age of [FULL_AT+2, 20, 30, DRAIN_AT]) {
      assert.equal(at(wash, age).length, cast.length);
      assert.deepEqual(at(wash, age), at(wash, age));
    }
  }
  assert.deepEqual([...seen].sort(), Object.keys(POOL_LIFE).sort());
  assert.deepEqual(poolLife(null), []);
});

test('they come over the lip where the wave does, one after another', () => {
  for (const wash of waves) {
    const first = at(wash, LIFE_IN+.02);
    assert.equal(first.length, 1);
    const [{x, y, z}] = first, r = Math.hypot(x, z);
    assert.ok(r > WALK.inner-.5 && r < WALK.inner && y > WALK.y);
    assert.ok((x*Math.sin(wash.angle)+z*Math.cos(wash.angle))/r > Math.cos(.6));
    assert.ok(at(wash, LIFE_IN+1).length > 3 && at(wash, LIFE_IN+1).length < poolCast(wash.cycle).length);
  }
});

test('through the count each one keeps to the surface of the water it has', () => {
  const highest = new Map();
  for (const wash of waves) for (let age=FULL_AT+2; age<=DRAIN_AT; age+=.1) for (const a of at(wash, age)) {
    const top = bowlSurface(age, a.x, a.z), floor = bowlHeight(a.x, a.z, WALK.inner);
    assert.ok(Number.isFinite(top), a.kind+' is over water');
    assert.ok(Math.hypot(a.x, a.z) < WALK.inner);
    assert.equal(a.scale, POOL_LIFE[a.kind].big);
    if (age > FULL_AT+8) assert.ok(Math.hypot(a.x, a.z) > BOWL_TRAMPOLINE.half+1, a.kind+' is clear of the clock');
    assert.ok(a.y >= floor+.1, a.kind+' is off the stone');
    // The sheet hides what is deep in it: a centre is never a metre under, and is a hand under at its rest.
    assert.ok(a.y > top-.8 && a.y < top+3.2, a.kind+' is at the surface');
    highest.set(a.kind, Math.max(highest.get(a.kind) ?? -Infinity, a.y-top));
  }
  // Fish hop, a ray breaches and dolphins clear it. The rest stay down.
  for (const kind of ['goldfish','minnow','angelfish']) assert.ok(highest.get(kind) > .4 && highest.get(kind) < 1.2, kind);
  assert.ok(highest.get('ray') > 1.2);
  assert.ok(highest.get('dolphin') > 2 && highest.get('dolphin') < 3);
  for (const kind of ['turtle','jellyfish','duck']) assert.ok(highest.get(kind) < .1, kind);
});

test('a swimmer faces the way it goes, and nothing jumps from place to place', () => {
  const dt = .05;
  for (const wash of waves) for (let age=LIFE_IN+.1; age<DRAIN_AT+12; age+=dt) {
    const now = at(wash, age), next = at(wash, age+dt);
    for (const a of now) {
      const b = next.find(n => n.i === a.i);
      if (!b) { assert.ok(age > DRAIN_AT, 'only the drain takes one'); continue; }
      assert.ok(Math.hypot(b.x-a.x, b.y-a.y, b.z-a.z) < 16*dt, a.kind+' did not jump');
      if (a.kind === 'jellyfish' || a.kind === 'duck' || age < FULL_AT+6 || age > DRAIN_AT) continue;
      const dx = b.x-a.x, dz = b.z-a.z;
      if (Math.hypot(dx, dz) < .02) continue;
      assert.ok(Math.sin(a.yaw)*dx+Math.cos(a.yaw)*dz > .9*Math.hypot(dx, dz), a.kind+' faces its travel');
    }
  }
});

test('at the bell they go round and down the drain', () => {
  for (const wash of waves) {
    const cast = poolCast(wash.cycle);
    // None is gone at the bell itself. Each is last seen small, in the funnel round the grate.
    assert.equal(at(wash, DRAIN_AT+1.5).length, cast.length);
    const lastSeen = new Map();
    let count = Infinity;
    for (let age=DRAIN_AT; age<DRAIN_AT+11; age+=.05) {
      const now = at(wash, age);
      assert.ok(now.length <= count, 'none comes back');
      count = now.length;
      for (const a of now) {
        assert.ok(a.scale > 0 && a.scale <= POOL_LIFE[a.kind].big);
        lastSeen.set(a.i, a);
      }
    }
    assert.equal(lastSeen.size, cast.length);
    for (const a of lastSeen.values()) {
      assert.ok(Math.hypot(a.x, a.z) < DRAIN_RADIUS+2.2, a.kind+' went down the funnel');
      assert.ok(a.scale < .5*POOL_LIFE[a.kind].big, a.kind+' went small');
    }
    assert.equal(at(wash, DRAIN_AT+10.5).length, 0);
  }
});

test('the drawn pose turns a body about its own centre', () => {
  const pose = lifePose({x:1, y:2, z:3, yaw:0, pitch:0, scale:1, mid:.5});
  assert.deepEqual(pose, [1, 1.5, 3, 0, 0, 1]);
  // Nose straight down (view.mjs draw: a positive pitch lowers +z): the model's up is then +z of the world.
  const [x, y, z] = lifePose({x:0, y:2, z:0, yaw:0, pitch:Math.PI/2, scale:2, mid:.5});
  assert.ok(Math.abs(x) < 1e-9 && Math.abs(y-2) < 1e-9 && Math.abs(z+1) < 1e-9);
});

test('each is drawn smooth, in a skin of its own, and near life size', () => {
  const wears = { goldfish: [SCALE_SURFACE, FIN_SURFACE], angelfish: [SCALE_SURFACE, FIN_SURFACE], minnow: [SCALE_SURFACE, FIN_SURFACE],
    turtle: [SHELL_SURFACE, HIDE_SURFACE], jellyfish: [JELLY_SURFACE], dolphin: [HIDE_SURFACE], ray: [HIDE_SURFACE], duck: [GLOSS_SURFACE] };
  for (const kind of Object.keys(POOL_LIFE)) {
    const written = sourceFrame(poolShape(kind), 1.3).vertices.length / 18;
    const { vertices, skin } = lifeMesh(kind, 1.3), tris = vertices.length / 18;
    // Round parts are cut finer than they were written; nothing is lost.
    assert.ok(tris > written && tris <= 4096, kind + ' ' + tris);
    assert.equal(skin.length, tris * SKIN_FLOATS);
    assert.equal(skinOf(vertices), skin);
    assert.ok(vertices.every(Number.isFinite) && skin.every(Number.isFinite), kind);
    const tags = new Set();
    for (let i = 0; i < skin.length; i += SKIN_FLOATS) { tags.add(skin[i]); assert.ok(isObjectSurface(skin[i]), kind + ' ' + skin[i]); }
    for (const tag of wears[kind]) assert.ok(tags.has(tag), kind + ' wears ' + tag);
    // Light is laid on corner by corner: a round body has many shades, where a facet has one.
    let varied = 0;
    for (let i = 0; i < vertices.length; i += 18) if (Math.abs(vertices[i + 3] - vertices[i + 9]) + Math.abs(vertices[i + 4] - vertices[i + 10]) > 1e-4) varied++;
    assert.ok(varied > tris / 4, kind + ' is shaded across its faces');
    // It swims: the mesh moves with the clock, its skin stays where it was laid in the rest pose.
    const before = vertices.slice(), laid = skin.slice();
    assert.equal(lifeMesh(kind, 1.3).vertices, vertices);
    assert.deepEqual(vertices, before);
    assert.notDeepEqual(lifeMesh(kind, 1.9).vertices.slice(), before);
    assert.deepEqual(lifeMesh(kind, 1.9).skin, laid);
    assert.ok(POOL_LIFE[kind].big <= 1.1, kind + ' is no larger than written');
  }
});

test('film reconstructs every swimmer once without changing the live pose', () => {
  for (const kind of Object.keys(POOL_LIFE)) {
    const frame = new RecordedSwimmer(kind, 7.25);
    const recorded = lifeMesh(kind, 7.25).vertices.slice();
    const {vertices, skin} = lifeMesh(kind, 9.5);
    const live = vertices.slice();
    assert.equal(frame.vertices, undefined);
    const replay = frame.mesh();
    assert.deepEqual(replay, recorded);
    assert.equal(skinOf(replay), skin);
    assert.deepEqual(vertices, live);
    assert.equal(frame.mesh(), replay);
    lifeMesh(kind, 12);
    assert.deepEqual(replay, recorded);
  }
});

test('the pigments sit below the flowers and both hosts get the same shader', () => {
  for (const tag of [SCALE_SURFACE, HIDE_SURFACE, SHELL_SURFACE, JELLY_SURFACE, FIN_SURFACE]) {
    assert.ok(isLifeSurface(tag) && isPigmentSurface(tag) && isObjectSurface(tag) && !isFlowerSurface(tag));
  }
  assert.ok(!isLifeSurface(GLOSS_SURFACE) && !isLifeSurface(FIN_SURFACE - 1));
  const wgsl = lifeShader(true), glsl = lifeShader(false);
  assert.match(wgsl, /^fn lifeFinish\(/);
  assert.match(glsl, /^vec3 lifeFinish\(/);
  assert.ok(!/vec[23]f|\blet\b/.test(glsl) && !/\b(float|vec3|vec2) /.test(wgsl.replace(/^fn [^{]+/, '')));
  // The same arithmetic, line for line.
  const plain = text => text.replace(/^[^{]+/, '').replace(/\b(let|float|vec2|vec3) (?=\w+ =)/g, '').replaceAll('vec3f', 'vec3').replaceAll('vec2f', 'vec2');
  assert.equal(plain(wgsl), plain(glsl));
});
