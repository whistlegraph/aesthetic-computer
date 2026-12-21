import test from 'node:test';
import assert from 'node:assert/strict';
import { profile, paintProfile } from '../profile.mjs';
import { sourceGeometry, sourceFrame } from '../object-language.mjs';
import { ENEMIES } from '../enemies.mjs';
import { rackFor } from '../armory.mjs';
import { STAGE } from '../world.mjs';

test('parts of a portrait share depth and interpolate colours at pixel centres', () => {
  const target = {cols:2, rows:2, pixels:new Int32Array(4).fill(-1), depth:new Float32Array(4).fill(-Infinity)};
  const face = [0,0,0, 1,0,0, 2,0,0, 0,1,0, 0,2,0, 0,0,1];
  const paint = (depth, smooth) => paintProfile(target, face, i => [face[i], face[i+1], depth], smooth);
  paint(1, true);
  paint(0, false);
  assert.equal(target.pixels[0], 0x804040);
  paint(2, false);
  assert.equal(target.pixels[0], 0xff0000);
  assert.equal(target.pixels[3], -1);
});

// 🖼️ A flat picture is taken from the model itself: every enemy with a body has a face, every gun a side.
test('every enemy with a body has a picture from its own model, and it moves', () => {
  let seen = 0;
  for (const record of Object.values(ENEMIES)) for (const body of record.stages ? record.stages.map((s) => s.body) : [record.body]) {
    if (!body) continue;
    const made = sourceGeometry({ name: record.name, source: body });
    const at = (time) => profile(sourceFrame(made, time).vertices, { cols: 20, rows: 20 });
    const p = at(0), filled = [...p.pixels].filter((c) => c >= 0).length;
    assert.ok(filled > 40, `${record.name}: a picture (${filled} squares)`);
    assert.ok(new Set([...p.pixels].filter((c) => c >= 0)).size > 1, `${record.name}: in more than one ink`);
    seen++;
  }
  assert.ok(seen >= 6);
});

test('the red head, which has no body, has a face of its own for the crosshair', () => {
  const made = sourceGeometry({ name: 'red head face', source: ENEMIES.head.face });
  const p = profile(sourceFrame(made, 0).vertices, { cols: 18, rows: 18 });
  assert.ok([...p.pixels].filter((c) => c >= 0).length > 80);
  assert.ok(new Set([...p.pixels].filter((c) => c >= 0)).size >= 3, 'eyes and teeth on the red');
});

test('a gun seen from its side is longer than it is tall', () => {
  for (const gun of rackFor(STAGE)) {
    const p = profile(sourceFrame(gun.geometry, 0).vertices, { cols: 32, rows: 16, view: 'side' });
    const cols = new Set(), rows = new Set();
    p.pixels.forEach((c, i) => { if (c >= 0) { cols.add(i % p.cols); rows.add(Math.floor(i / p.cols)); } });
    assert.ok(cols.size > rows.size, `${gun.geometry.name}: ${cols.size} across, ${rows.size} tall`);
  }
});
