import test from 'node:test';
import assert from 'node:assert/strict';
import { MeshShadow, itemRenderer, revealHeight } from '../shadow.mjs';
import { wingModel } from '../wings.mjs';

const eye = {x: 0, z: 0};

function submit(mesh, x, y, z, yaw, pitch, scale, roll, staticShadow, recorded, submitted) {
  assert.equal(staticShadow, false);
  submitted?.(x, y, z, yaw, pitch, scale, roll);
}

function span(parts, axis) {
  const out = new MeshShadow().volume(parts, {x: 0, y: -1, z: 0}, .001);
  assert.ok(out.length && out.every(Number.isFinite));
  assert.equal(out.length % 18, 0);
  const values = out.filter((_, i) => i % 6 === axis);
  return Math.max(...values) - Math.min(...values);
}

function model(build) {
  const vertices = [];
  const tri = (a, b, c) => {
    for (const p of [a, b, c]) vertices.push(...p, 1, 1, 1);
  };
  build({tri, quad(a, b, c, d) { tri(a, b, c); tri(a, c, d); }});
  return Float32Array.from(vertices);
}

test('all four butterfly wings cast independently with the player pose', () => {
  function pose(pitch, yaw = 0, scale = 1) {
    const casters = [], parts = [];
    const wear = itemRenderer(submit, casters, eye, 1, 45, parts);
    for (const side of [-1, 1]) for (const part of ['upper', 'lower']) {
      wear(wingModel(model, part, side, 0), 3, 2, -4, yaw, pitch, scale);
    }
    assert.equal(parts.length, 4);
    assert.equal(casters.length, 0);
    return parts;
  }
  const spread = pose(Math.PI / 2);
  for (const part of spread) assert.ok(span([part], 0) > .5);
  assert.ok(span(spread, 0) > 1.65);
  assert.ok(span(spread, 2) > 1.3);
  assert.ok(span(pose(.2), 2) < .3);
  const turned = pose(Math.PI / 2, Math.PI / 2, .5);
  assert.ok(Math.abs(span(turned, 2) - span(spread, 0) / 2) < .001);
});

test('loose items follow skipped, falling and settled world draws', () => {
  const casters = [], camera = {x: 12, z: 12}, reveal = {...camera, r: 0};
  const mesh = wingModel(model, 'upper', 1, 0);
  let skip = false;
  const draw = (made, x, y, z, ...args) => {
    if (skip) return;
    const height = revealHeight(reveal, x, y, z);
    if (height !== null) submit(made, x, height, z, ...args);
  };
  const drawItem = itemRenderer(draw, casters, camera, 1, 45);
  const render = () => drawItem(mesh, 12, 2, 12, .3, .5, .7, -.1);
  render();
  assert.equal(casters.length, 0);
  reveal.r = 30;
  skip = true;
  render();
  assert.equal(casters.length, 0);
  skip = false;
  render();
  assert.equal(casters.length, 1);
  const part = casters[0].parts[0];
  assert.deepEqual([part.x, part.y, part.z, part.yaw, part.pitch, part.scale, part.roll], [12, 12, 12, .3, .5, .7, -.1]);
  reveal.r = 60;
  render();
  assert.equal(casters[1].parts[0].y, 2);
});

test('shadow reach uses the final translated pose and zoom', () => {
  const casters = [], mesh = wingModel(model, 'lower', 1, 0);
  const draw = (made, x, y, z, ...args) => submit(made, x + 50, y + 3, z - 4, ...args);
  const drawItem = itemRenderer(draw, casters, eye, 2, 3);
  drawItem(mesh, 0, 0, 0);
  assert.equal(casters.length, 0);
  drawItem(mesh, -47, 1, 0);
  assert.equal(casters.length, 1);
  assert.equal(casters[0].distance, 2.5);
  const {x, y, z} = casters[0].parts[0];
  assert.deepEqual([x, y, z], [3, 4, -4]);
});

test('held items retain their submitted animation frame and roll', () => {
  const mesh = model(({tri}) => tri([0, 0, 0], [0, 2, 0], [0, 0, 1]));
  const casters = [];
  const drawItem = itemRenderer(submit, casters, eye, 1, 45);
  const render = () => drawItem(mesh, 1, 2, 3, 0, 0, .5, Math.PI / 2, {animated: true});
  render();
  mesh[7] = 4;
  render();
  assert.equal(span(casters[0].parts, 0), 1);
  assert.equal(span(casters[1].parts, 0), 2);
});

test('world-space items use their center for reach without double translation', () => {
  const mesh = model(({tri}) => tri([80, 1, 0], [81, 1, 0], [80, 1, 1]));
  const casters = [], camera = {x: 80, z: 0};
  const drawItem = itemRenderer(submit, casters, camera, 1, 10);
  drawItem(mesh, 0, 0, 0, 0, 0, 1, 0, {animated: true, center: camera});
  assert.equal(casters.length, 1);
  assert.equal(casters[0].distance, 0);
  assert.equal(casters[0].parts[0].x, 0);
  assert.equal(span(casters[0].parts, 0), 1);
  itemRenderer(submit, null, camera, 1, 10)(mesh, 80, 0, 0);
  assert.equal(casters.length, 1);
});
