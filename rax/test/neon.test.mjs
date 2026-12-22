import test from 'node:test';
import assert from 'node:assert/strict';
import { NEON, neonDrawer, signOf } from '../neon.mjs';
import { headsStone, flowerStone, rocketStone } from '../stone-plug.mjs';
import { obbyStones } from '../obby-stones.mjs';
import { saberRack } from '../saber-model.mjs';
import { stoneCover } from '../soccer-panels.mjs';
import { jungleStone } from '../jungle-door-paint.mjs';
import { drawingStone } from '../fungus-stone-paint.mjs';
import { browserModules } from '../browser-modules.mjs';

// The signs each stone's painter hangs on what it draws, ready or not.
function signs() {
  const found = new Map(), take = (name) => (mesh) => {
    const sign = signOf(mesh);
    if (sign && !found.has(sign)) found.set(sign, name);
  };
  headsStone(null)(take('flying-heads'), true, false, false);
  rocketStone(null)(take('rocket'), null, true, true);
  flowerStone(null)(take('flower'), null, 0, true);
  jungleStone(null)(take('jungle'), true, true, false);
  drawingStone(null)(take('drawing'), true, false);
  stoneCover(null)(take('soccer'), null, null, true);
  obbyStones(null,'fire')(take('campfire'), null, 0, true);
  obbyStones(null)(take('obby'), null, 0, true, null, null, null, null, null, true);
  saberRack(null)(take('saber'), null, true);
  return found;
}

test('every bank stone hangs a sign, and each sign has its colour', () => {
  const found = signs(), names = new Set(found.values());
  for (const name of ['flying-heads', 'rocket', 'flower', 'jungle', 'drawing', 'soccer', 'obby', 'campfire', 'saber']) {
    assert.ok(names.has(name), name);
    assert.ok(NEON[name].ring > 0, name);
  }
  for (const sign of found.keys()) assert.equal(sign.name, found.get(sign));
});

test('a sign stays dark by day, strikes after sunset and chases its bulbs', () => {
  let clock = 1;
  for (const sign of signs().keys()) {
    assert.equal(sign.frame(0, clock++, true, false), null);
    const held = sign.frame(1, clock += 5000, true, false);
    assert.ok(held?.length > 0 && held.length % 18 === 0, sign.name);
    assert.equal(sign.frame(1, clock++, true, false), held); // (made once)
    const far = sign.frame(1, clock++, true, true);
    assert.ok(far.length <= held.length, sign.name);
    // The faces are what a sign costs: a few hundred at most, coarse fewer.
    assert.ok(held.length / 18 < 500, `${sign.name} ${held.length / 18}`);
  }
});

test('only one sign mesh is made a frame, and a sign shows what it has meanwhile', () => {
  const [a, b] = signs().keys(), now = 9e9;
  assert.ok(a.frame(1, now, true, false));
  assert.equal(b.frame(1, now, true, false), null); // (nothing made yet: next frame)
  assert.ok(b.frame(1, now + 1, true, false));
  assert.ok(b.frame(1, now + 1, true, true)); // (the near one, until the far one is made)
});

test('the drawer draws the face, then its sign and tube only at night', () => {
  let face = null;
  headsStone(null)((mesh) => { if (signOf(mesh)) face ??= mesh; }, true, false, false);
  const drawn = [], lines = [], volumes = { quality: 0, line: (a, b, r, rgb) => lines.push([...a, ...b]) };
  const draw = (mesh, x, y, z) => drawn.push([mesh, x, y, z]);
  const glow = neonDrawer();
  glow.set(draw, 0, 1, true, volumes, { x: 0, y: 0, z: 0 })(face, 1, 2, 3);
  assert.deepEqual(drawn.map(([m]) => m), [face]);
  assert.equal(lines.length, 0);
  drawn.length = 0;
  for (let t = 2; drawn.length < 2 && t < 50; t++) { drawn.length = 0; glow.set(draw, 1, t * 2000, true, volumes, null)(face, 1, 2, 3); }
  assert.equal(drawn.length, 2);
  assert.equal(drawn[1][1], 1);
  assert.ok(lines.length > 0);
});

test('neon is served to the page', () => {
  assert.ok(browserModules.includes('neon'));
});
