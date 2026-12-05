import assert from 'node:assert/strict';
import test from 'node:test';
import { chalkGeometry } from '../armory.mjs';
import { sourceFrame } from '../object-language.mjs';
import { gripPoint } from '../sights.mjs';
import {
  chalkForm,
  writingPose,
  chalkSprite,
  CHALK_BUTT,
  CHALK_GRIP,
  CHALK_TIP,
  CHALK_SCALE,
  CHALK_AXIS_Y,
  CHALK_CREAM,
  CHALK_THUMB,
} from '../chalk-tool.mjs';

const raw = sourceFrame(chalkGeometry(), 0).vertices;
const zs = (mesh) => Array.from(mesh).filter((v, i) => i % 6 === 2);

test('the full house stick is over 65 cm; grinding consumes one end and preserves the cap, sleeve stripe and grip', () => {
  let previous = Infinity;
  for (const amount of [1, 0.5, 0.015, 0]) {
    const form = chalkForm(raw, amount),
      z = zs(form.vertices);
    assert(Math.abs(Math.min(...z) - CHALK_BUTT) < 1e-6);
    assert(Math.abs(Math.max(...z) - form.nibZ) < 1e-6);
    assert(form.nibZ < previous);
    previous = form.nibZ;
    assert(CHALK_BUTT < CHALK_GRIP && CHALK_GRIP < form.nibZ);
    for (let i = 2; i < raw.length; i += 6)
      if (raw[i] <= -0.087) assert.equal(form.vertices[i], Math.fround(raw[i]));
    for (const [x, y, w] of chalkSprite(form))
      assert(x >= 0 && x + w <= CHALK_THUMB.width && y >= 0 && y < CHALK_THUMB.height);
  }
  assert(Math.abs(chalkForm(raw, 1).nibZ - CHALK_TIP) < 1e-6);
  assert((CHALK_TIP - CHALK_BUTT) * CHALK_SCALE > 0.65);
  assert.deepEqual(chalkForm(raw, 1).vertices, Float32Array.from(raw));
});
test('the selected pigment reaches the nib while the wrapper keeps its authored violet', () => {
  const red = chalkForm(raw, 0.4, 0xff2222),
    cream = chalkForm(raw, 0.4, CHALK_CREAM);
  assert.equal(cream, chalkForm(raw, 0.4));
  let pigment = 0,
    paper = 0;
  for (let i = 0; i < raw.length; i += 18) {
    const z = [raw[i + 2], raw[i + 8], raw[i + 14]];
    if (Math.max(...z) < 0.08 && Math.min(...z) > CHALK_BUTT + 0.0001) {
      assert.deepEqual(red.vertices.slice(i + 3, i + 6), cream.vertices.slice(i + 3, i + 6));
      paper++;
    } else {
      assert(red.vertices[i + 4] < cream.vertices[i + 4] * 0.5);
      pigment++;
    }
  }
  assert(paper > 0 && pigment > 0);
});
test('reachable contacts place the actual nib on the surface throughout wear while the hand keeps its purchase', () => {
  const player = { x: 0, y: 1.7, z: 0, yaw: 0 },
    tip = { x: -0.19, y: 0.018, z: 0.54 };
  for (const amount of [1, 0.5, 0.015]) {
    const form = chalkForm(raw, amount),
      { pose, nib } = writingPose(player, tip, 0, form);
    const physical = gripPoint(pose, [0, CHALK_AXIS_Y * CHALK_SCALE, form.nibZ * CHALK_SCALE]);
    assert(Math.hypot(physical[0] - nib[0], physical[1] - nib[1], physical[2] - nib[2]) < 1e-6);
    assert(Math.hypot(physical[0] - tip.x, physical[1] - tip.y, physical[2] - tip.z) < 0.06);
    const hand = gripPoint(pose, [0, CHALK_AXIS_Y * CHALK_SCALE, CHALK_GRIP * CHALK_SCALE]);
    assert(
      Math.abs(Math.hypot(...physical.map((v, i) => v - hand[i])) - (form.nibZ - CHALK_GRIP) * CHALK_SCALE) <
        1e-6,
    );
  }
});
