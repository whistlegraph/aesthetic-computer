import test from 'node:test';
import assert from 'node:assert/strict';
import { skyAt, STEPS } from '../sky.mjs';
import { bowlSkyFlares, skyDome } from '../sky-dome.mjs';

test('the bowl sun has a spherical surface and a round rim at the original size', () => {
  const step = STEPS / 2, { sun } = skyAt(.5);
  const ordinary = skyDome(step), bowl = skyDome(step, true);
  assert.equal(ordinary[2].length, 36);
  assert.equal(skyDome(step, true), bowl);
  const mesh = bowl[2], rim = new Set(), colors = new Set();
  let nearest = 0;
  for (let i = 0; i < mesh.length; i += 6) {
    const x = mesh[i] - 2350 * sun.x, y = mesh[i+1] - 2350 * sun.y, z = mesh[i+2] - 2350 * sun.z;
    assert.ok(Math.abs(Math.hypot(x,y,z) - 75) < .001);
    const depth = -(x * sun.x + y * sun.y + z * sun.z);
    assert.ok(depth >= -.001);
    nearest = Math.max(nearest, depth);
    if (Math.abs(depth) < .001) rim.add(`${x},${y},${z}`);
    colors.add(mesh[i+5]);
  }
  assert.ok(rim.size >= 24 && nearest > 74.99 && colors.size > 1);
  assert.deepEqual(skyDome(step)[2], ordinary[2]);
});

const camera = {
  eye: {x: 10, y: 3, z: -5}, forward: [0,0,1],
  project(x,y,z) {
    const depth = z - this.eye.z;
    return depth > 0 ? {x:(x-this.eye.x)/depth, y:(y-this.eye.y)/depth, depth} : null;
  }
};

function turnedSky(moon, offset) {
  const z = 1 / Math.hypot(1, offset), x = offset * z;
  const front = {x,y:0,z}, back = {x:-x,y:0,z:-z};
  return moon ? {sun:back, moon:front} : {sun:front, moon:back};
}

test('sun and moon flares follow the deck direction and fade at the screen edge', () => {
  for (const moon of [false,true]) {
    const height = moon ? -.8 : .8;
    const flare = offset => bowlSkyFlares(camera, turnedSky(moon, offset), height, 1);
    const visible = flare(.5);
    assert.equal(visible.length, 3);
    const positions = visible.map(([p]) => camera.project(...p).x);
    assert.ok(Math.abs(positions[0] - .5) < 1e-9);
    assert.ok(positions[1] > 0 && positions[1] < .5 && positions[2] < 0);
    assert.ok(visible.every(([p,r,c,power]) => p.every(Number.isFinite) && r > 0 && power > 0 && (moon ? c[2] >= c[0] : true)));
    assert.ok(flare(.95)[0][3] < visible[0][3]);
    assert.deepEqual(flare(1.2), []);
    assert.deepEqual(bowlSkyFlares(camera, turnedSky(moon,.5), -height, 1), []);
  }
});
