// 🛸 The device (device.mjs): when it is out, how it gets there, and where it is on the way.
import assert from 'node:assert/strict';
import test from 'node:test';
import { browserModules } from '../browser-modules.mjs';
import { Sfx } from '../sfx.mjs';
import { readFile } from 'node:fs/promises';
import { DEVICE, BEATS, paxPullPose, soundPaxPull, tabFitPose, soundTabFit, droneBearing, wristDistance, beat, deviceTarget, deviceStep, deviceArm, deviceLens, deviceUnfold, deviceFlight, drawDeviceRotors, stringView } from '../device.mjs';

test('the device is out behind the body and docked everywhere else', () => {
  assert.equal(deviceTarget({ third: true }), 1);
  assert.equal(deviceTarget({ third: false }), 0);
  assert.equal(deviceTarget({ third: true, wrist: true }), 0, 'the wrist is read with it on the arm');
  assert.equal(deviceTarget({ third: true, xr: true }), 0, 'no device in a headset');
  assert.equal(deviceTarget({ third: true, bike: true }), 0, 'nor on a bike');
  assert.equal(deviceTarget(), 0);
});

test('it goes by the time passed, at a steady pace, arrives, and is there at once with motion reduced', () => {
  const whole = deviceStep(0, 1, 0.1), halves = deviceStep(deviceStep(0, 1, 0.05), 1, 0.05);
  assert.ok(Math.abs(whole - halves) < 1e-9, 'one long frame is two short ones');
  let out = 0, t = 0;
  while (out < 1 && t < 2) { out = deviceStep(out, 1, 1 / 60); t += 1 / 60; }
  assert.equal(out, 1);
  assert.ok(Math.abs(t - DEVICE.time) < 0.02, `out in ${t.toFixed(2)} s`);
  for (t = 0; out > 0 && t < 2; t += 1 / 60) out = deviceStep(out, 0, 1 / 60, { rate: DEVICE.wristRate });
  assert.equal(out, 0);
  assert.ok(t > 0.5 && t < 0.6, `docked for the wrist in ${t.toFixed(2)} s`);
  assert.equal(deviceStep(0, 1, 1 / 60, { still: true }), 1);
  assert.equal(deviceStep(NaN, 1, 1 / 60), 1);
  assert.equal(deviceStep(0.5, 0, NaN), 0);
});

test('its beats follow one another: the arm up, the lift off the band, the rise, the glide', () => {
  const stretches = [BEATS.raise, BEATS.lift, BEATS.rise, BEATS.glide];
  assert.equal(stretches[0][0], 0);
  assert.equal(stretches.at(-1)[1], 1);
  for (let k = 1; k < stretches.length; k++) assert.equal(stretches[k][0], stretches[k - 1][1], 'each beat starts where the last ends');
  assert.equal(BEATS.raise[1], DEVICE.bare, 'the band is bare as it lifts');
  assert.equal(BEATS.rise[0], DEVICE.eye, 'the picture leaves the eye as it rises');
  assert.ok(BEATS.climb[0] === BEATS.rise[0] && BEATS.climb[1] < BEATS.rise[1], 'the device is up ahead of the picture');
  for (const s of stretches) assert.ok(beat(s[0], s) === 0 && beat(s[1], s) === 1 && Math.abs(beat((s[0] + s[1]) / 2, s) - 0.5) < 1e-9);
  assert.equal(deviceArm(0), 0);
  assert.equal(deviceArm(BEATS.raise[1]), 1, 'up before it lifts off');
  assert.equal(deviceArm(BEATS.lift[1]), 1, 'held through the lift');
  assert.equal(deviceArm(BEATS.rise[1]), 0, 'down by the time the picture is over the head');
  assert.deepEqual(deviceLens(DEVICE.eye), { rise: 0, glide: 0 }, 'in the eye until the rise');
  assert.deepEqual(deviceLens(BEATS.glide[0]), { rise: 1, glide: 0 }, 'over the head, still, before the glide');
  assert.deepEqual(deviceLens(1), { rise: 1, glide: 1 });
  assert.equal(deviceUnfold(BEATS.lift[0]), 0);
  assert.equal(deviceUnfold(BEATS.lift[1]), 1, 'its rotors open as it lifts');
});

test('its flight leaves the arm, climbs past the left of the head, meets the lens over it and glides out', () => {
  const docked = { x: -0.2, y: 1.25, z: 0.3, n: [0, 0.6, -0.8] }, head = { x: 0, y: 1.6, z: 0 }, over = { x: 0, y: 1.6 + DEVICE.over, z: 0 };
  const forward = [0, -0.34, 0.94], left = [-1, 0, 0], boom = { x: 0.6, y: 2.4, z: -2.6 };
  const lensAt = (out) => { const { rise, glide } = deviceLens(out), from = ['x', 'y', 'z'].map((k) => head[k] + (over[k] - head[k]) * rise); return { x: from[0] + (boom.x - from[0]) * glide, y: from[1] + (boom.y - from[1]) * glide, z: from[2] + (boom.z - from[2]) * glide }; };
  const at = (out) => deviceFlight(docked, lensAt(out), forward, out, left, null, over);
  const start = at(DEVICE.bare);
  assert.deepEqual(start.at, [docked.x, docked.y, docked.z]);
  assert.deepEqual(start.n, docked.n);
  assert.equal(start.unfold, 0);
  const balanced = at(BEATS.spring[0]);
  assert.equal(balanced.legs, 1);
  assert.equal(balanced.unfold, 0);
  assert.ok(balanced.at[1] > start.at[1]);
  assert.equal(at(DEVICE.bare).flutter, 0);
  assert.ok(at(.43).flutter < .5 && at(.57).flutter > .5);
  assert.equal(at(1).flutter, 1);
  const lifted = at(BEATS.lift[1]);
  assert.equal(lifted.legs, 0);
  assert.ok(lifted.at[1] > docked.y + 0.08 && !lifted.hidden && lifted.unfold === 1, 'off the band and open, in front of the eye');
  assert.ok(lifted.n[1] > 0.99, 'level, as a thing that flies by rotors is');
  for (let out = BEATS.rise[0]; out <= BEATS.climb[1]; out += 0.01) {
    const f = at(out), x = f.at[0] - head.x, y = f.at[1] - head.y, z = f.at[2] - head.z;
    assert.ok(Math.hypot(x, z) > 0.16 || y > 0.16, `never through the head (${out.toFixed(2)}: ${f.at.map((v) => v.toFixed(2))})`);
  }
  const mid = at((BEATS.climb[0] + BEATS.climb[1]) / 2);
  assert.ok(mid.at[0] < Math.min(docked.x, over.x) - 0.1, 'out past the left of the head');
  const met = at(BEATS.rise[1]);
  for (let k = 0; k < 3; k++) assert.ok(Math.abs(met.at[k] - [over.x, over.y, over.z][k]) < 1e-9, 'it is over the head as the picture gets there');
  assert.equal(met.hidden, true, 'and is the lens');
  const lensUp = lensAt(BEATS.climb[1]);
  assert.ok(at(BEATS.climb[1]).at[1] > lensUp.y, 'up ahead of the picture, over it, so it leaves the top of the picture and the lens comes up under it');
  const out = at(1);
  assert.deepEqual(out.at, [boom.x, boom.y, boom.z]);
  assert.equal(out.hidden, true, 'behind the lens it is not drawn');
  for (let k = 0; k < 3; k++) assert.ok(Math.abs(out.n[k] + forward[k] / Math.hypot(...forward)) < 1e-9, 'its face is to the lens');
  for (let o = DEVICE.bare; o <= 1; o += 0.02) {
    const f = at(o);
    assert.ok(f.at.every(Number.isFinite) && Math.abs(Math.hypot(...f.n) - 1) < 1e-9);
  }
  // Someone else's: it is never hidden, and goes from over that head to the place told, lifting a little on the way.
  const told = { x: 0.6, y: 2.4, z: -2.6 }, face = [0, 1, 0];
  const theirs = (o) => deviceFlight(docked, told, forward, o, left, face, over);
  assert.ok([0.2, 0.4, 0.6, 0.8, 1].every((o) => !theirs(o).hidden));
  assert.deepEqual(theirs(1).at, [told.x, told.y, told.z]);
  const half = theirs((BEATS.glide[0] + BEATS.glide[1]) / 2);
  assert.ok(half.at[1] > (over.y + told.y) / 2, 'lifting a little over the straight way');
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
  assert.ok(browserModules.includes('device'));
  const view = await read('view.mjs');
  assert.match(view, /from '\.\/device\.mjs'/);
  assert.match(view, /if \(deviceFlies\) third = deviceOut > DEVICE\.eye;/, 'the picture is the eye until the device rises, and behind the body until it has come back down');
  assert.match(view, /deviceOut < DEVICE\.bare \?/, 'the wrist is read once it is on the band');
  assert.match(view, /deviceArm\(deviceOut\)/, 'the arm comes up for it');
  assert.match(await read('sfx.mjs'), /\n  device\(cue, at = null, delay = 0\) \{/);
  assert.match(await read('client.mjs'), /onDevice: \(cue,delay\) => sfx\.device\(cue, view\.deviceAt\?\.\(\),delay\)/);
});

test('the wrist blip follows the wearer and preserves elevation and range', () => {
  const band = { x: 2, y: 1, z: 3 };
  assert.deepEqual(droneBearing(band, [2, 2, 3], 0), { distance: 1, right: 0, forward: 0, up: 1 });
  assert.equal(droneBearing(band, [1, 1, 3], 0).right, 1);
  assert.equal(droneBearing(band, [2, 1, 4], 90).right, 1);
  assert.equal(droneBearing(band, [2, 0, 3], 0).up, -1);
  assert.equal(wristDistance(.0254), '1 in');
  assert.equal(wristDistance(.3048), '1 ft');
  assert.equal(wristDistance(.6096 + .0254), '2 ft 1 in');
});

test('rapidly reversing the drawings and docking starts each sound on its contact frame', () => {
  const hits = [];
  const sound = { ready: true, audio: { currentTime: 1 }, voice: (pitch, duration, options) => hits.push(options.at ?? 0),
    noise: (duration, options) => hits.push(options.at ?? 0) };
  for (const cue of ['clasp', 'brace', 'rotors', 'lift', 'rotors', 'brace', 'clasp', 'dock']) Sfx.prototype.device.call(sound, cue);
  assert.equal(hits.length, 11);
  assert.ok(hits.every(delay => delay === 0));
});

test('on the string the picture is taken from the drone over the rim, and never straight down', () => {
  const rope = { x: 0, y: 8.6, z: -15.075 }, sea = { x: 0, y: 0, z: -21 }, v = stringView(rope, sea);
  assert.deepEqual(v.eye, rope);
  assert.ok(v.aim.y < sea.y, 'it looks down at the chest');
  const under = stringView(rope, { x: rope.x, y: rope.y - 1.1, z: rope.z });
  assert.ok(Math.hypot(under.aim.x - under.eye.x, under.aim.z - under.eye.z) > 0.3, 'a body hanging under it is still looked at from a slant');
  assert.ok(Math.hypot(under.aim.x, under.aim.z) > Math.hypot(under.eye.x, under.eye.z), 'outward, so the picture does not turn over as the body comes in');
});

test('the glove closes before pulling and plays each descending note once',()=>{
  assert.equal(paxPullPose(.5).grasp,true);
  assert.equal(paxPullPose(.5).pull,0);
  assert.equal(paxPullPose(.8).pull,1);
  assert.equal(paxPullPose(1).grasp,false);
  const cues=[];
  soundPaxPull(0,.5,c=>cues.push(c));
  soundPaxPull(.5,1,c=>cues.push(c));
  assert.deepEqual(cues,['lift','rotors','brace','clasp']);
});

test('pickup carries the tab to the wrist and releases it on an ascending arpeggio',()=>{
  const notes=[];
  soundTabFit((cue,delay)=>notes.push([cue,delay]),.9);
  assert.deepEqual(notes.map(n=>n[0]),['clasp','brace','rotors','lift']);
  assert.ok(notes.every((n,i)=>!i || n[1]>notes[i-1][1]+.09));
  assert.equal(tabFitPose(.1).pull,1);
  assert.equal(tabFitPose(.46).pull,0);
  assert.ok(tabFitPose(.46).grasp);
  assert.equal(tabFitPose(.6).grasp,false);
  assert.equal(tabFitPose(1).raise,0);
});
