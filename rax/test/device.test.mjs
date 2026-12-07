// 🛸 The device (device.mjs): when it is out, how it gets there, and where it is on the way.
import assert from 'node:assert/strict';
import test from 'node:test';
import { readFile } from 'node:fs/promises';
import { DEVICE, deviceTarget, deviceStep, deviceCamera, deviceAlong, deviceUnfold, deviceFlight, drawDeviceRotors } from '../device.mjs';

test('the device is out behind the body and docked everywhere else', () => {
  assert.equal(deviceTarget({ third: true }), 1);
  assert.equal(deviceTarget({ third: false }), 0);
  assert.equal(deviceTarget({ third: true, wrist: true }), 0, 'the wrist is read with it on the arm');
  assert.equal(deviceTarget({ third: true, xr: true }), 0, 'no device in a headset');
  assert.equal(deviceTarget({ third: true, bike: true }), 0, 'nor on a bike');
  assert.equal(deviceTarget(), 0);
});

test('it goes by the time passed, arrives, and is there at once with motion reduced', () => {
  const whole = deviceStep(0, 1, 0.1), halves = deviceStep(deviceStep(0, 1, 0.05), 1, 0.05);
  assert.ok(Math.abs(whole - halves) < 1e-9, 'one long frame is two short ones');
  let out = 0, t = 0;
  while (out < 1 && t < 2) { out = deviceStep(out, 1, 1 / 60); t += 1 / 60; }
  assert.equal(out, 1);
  assert.ok(t > 0.7 && t < 0.85, `out in ${t.toFixed(2)} s`);
  for (t = 0; out > 0 && t < 2; t += 1 / 60) out = deviceStep(out, 0, 1 / 60, { rate: DEVICE.wristRate });
  assert.equal(out, 0);
  assert.ok(t > 0.4 && t < 0.5, `docked for the wrist in ${t.toFixed(2)} s`);
  assert.equal(deviceStep(0, 1, 1 / 60, { still: true }), 1);
  assert.equal(deviceStep(NaN, 1, 1 / 60), 1);
  assert.equal(deviceStep(0.5, 0, NaN), 0);
});

test('its flight starts on the arm, ends at the lens looking back at it, and bows past the body', () => {
  const docked = { x: -0.3, y: 1.1, z: 0.2, n: [-1, 0, 0] }, eye = { x: 0.4, y: 2.2, z: -4 }, forward = [0, -0.2, 0.98], left = [-1, 0, 0];
  const start = deviceFlight(docked, eye, forward, 0, left);
  assert.deepEqual(start.at, [docked.x, docked.y, docked.z]);
  assert.deepEqual(start.n, docked.n);
  assert.equal(start.hidden, false);
  assert.equal(start.unfold, 0);
  const end = deviceFlight(docked, eye, forward, 1, left);
  for (let k = 0; k < 3; k++) assert.ok(Math.abs(end.at[k] - [eye.x, eye.y, eye.z][k]) < 1e-9);
  for (let k = 0; k < 3; k++) assert.ok(Math.abs(end.n[k] + forward[k] / Math.hypot(...forward)) < 1e-9, 'its face is to the lens');
  assert.equal(end.hidden, true, 'behind the lens it is not drawn');
  const mid = deviceFlight(docked, eye, forward, Math.SQRT1_2, left);
  assert.ok(mid.at[0] < (docked.x + eye.x) / 2 && mid.at[1] > (docked.y + eye.y) / 2, 'up and out to the left of the straight line');
  assert.equal(mid.unfold, 1);
  for (let out = 0; out <= 1; out += 0.05) {
    const f = deviceFlight(docked, eye, forward, out, left);
    assert.ok(f.at.every(Number.isFinite) && Math.abs(Math.hypot(...f.n) - 1) < 1e-9);
    assert.ok(f.hidden || Math.hypot(f.at[0] - eye.x, f.at[1] - eye.y, f.at[2] - eye.z) >= DEVICE.lens);
  }
  assert.equal(deviceFlight({ ...docked, x: eye.x, y: eye.y - 0.1, z: eye.z }, eye, forward, 0.2, left).hidden, false, 'a wrist up at the eye is still drawn as it docks');
  assert.ok(deviceAlong(0.5) < 0.5, 'it trails the camera out and leads it in');
  assert.equal(deviceUnfold(0.25), 1);
  assert.equal(deviceCamera(1), 1);
  assert.equal(deviceCamera(DEVICE.bare), 0, 'the camera is in the head where the picture becomes the eye again');
});

test('its rotors are four crosses at the corners, and nothing folded', () => {
  const made = (unfold, frame) => { const boxes = [], quads = []; drawDeviceRotors({ box: (...a) => boxes.push(a), quad: (...a) => quads.push(a) }, unfold, frame); return { boxes, quads }; };
  assert.deepEqual(made(0, 0), { boxes: [], quads: [] });
  const open = made(1, 0);
  assert.equal(open.quads.length, 16, 'two blades a rotor, both faces');
  assert.equal(open.boxes.length, 9, 'an arm and a hub a corner, and the eye');
  const xs = open.quads.flatMap((q) => q.slice(0, 4).map((p) => p[0])), ys = open.quads.flatMap((q) => q.slice(0, 4).map((p) => p[1]));
  assert.ok(Math.max(...xs) < 0.18 && Math.max(...ys) < 0.15, 'a small thing: a third of a metre across');
  assert.notDeepEqual(made(1, 1).quads[0], open.quads[0], 'the blades turn between the frames');
});

test('the page is served device.mjs, and the view and the sound know it', async () => {
  const read = (file) => readFile(new URL(`../${file}`, import.meta.url), 'utf8');
  assert.match(await read('server.mjs'), /'device',/);
  const view = await read('view.mjs');
  assert.match(view, /from '\.\/device\.mjs'/);
  assert.match(view, /if \(deviceOut > DEVICE\.bare\) third = true;/, 'the picture stays behind the body until the device has docked');
  assert.match(view, /deviceOut < DEVICE\.dockFirst/, 'the arm waits for it');
  assert.match(await read('sfx.mjs'), /\n  device\(out = true\) \{/);
  assert.match(await read('client.mjs'), /onDevice: \(out\) => sfx\.device\(out\)/);
});
