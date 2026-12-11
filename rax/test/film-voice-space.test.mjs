// 🗣️ A voice in a take comes from the front of a face, goes the way the face looks, and reaches the lens's near ear first (sound.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';
import { timeline, place, talker, earLag, mouth, facing } from '../film/sound.mjs';

const SR = 48000, n = SR / 2;
const burst = () => { const x = new Float32Array(SR / 10); let s = 1; for (let i = 0; i < x.length; i++) { s = (s * 16807) % 2147483647; x[i] = s / 2147483647 - 0.5; } return x; };
const rms = (x) => Math.sqrt(x.reduce((a, v) => a + v * v, 0) / x.length);
const first = (x) => x.findIndex((v) => Math.abs(v) > 1e-4);
const VOICE = { ref: 1.2, power: 0.6, level: 1 };
const lens = () => [0, 0, 0, 0, 0]; // (at the origin, looking down +z; its left is +x)
const hear = (at, aim) => { const out = [new Float32Array(n), new Float32Array(n)]; place(out, burst(), 0, () => at, VOICE, lens, undefined, aim && (() => aim)); return out; };

test('a talker turned away is about 6.5 dB quieter than one facing the lens, and duller', () => {
  const [Lf] = hear([0, 0, 3], [0, 0, -1]), [Lb] = hear([0, 0, 3], [0, 0, 1]), [Ls] = hear([0, 0, 3], [1, 0, 0]);
  const dB = (a, b) => 20 * Math.log10(rms(a) / rms(b));
  assert.ok(dB(Lf, Lb) > 6.5 && dB(Lf, Lb) < 11, `behind ${dB(Lf, Lb)} dB`); // (more than the broadband 6.5: the top goes too, and white noise has more top than speech)
  assert.ok(dB(Lf, Ls) > 1.5 && dB(Lf, Ls) < dB(Lf, Lb), `side ${dB(Lf, Ls)} dB`);
  assert.equal(talker(1).gain, 1);
  assert.ok(talker(0).corner < 4000 && talker(1).corner > 15000);
});

test('a voice to the lens\'s left is louder in the left ear and gets there first, by at most two-thirds of a millisecond', () => {
  const [L, R] = hear([2, 0, 2], [0, 0, -1]);
  assert.ok(rms(L) > 1.5 * rms(R), `left ${rms(L)} right ${rms(R)}`);
  const lag = first(R) - first(L);
  assert.ok(lag > 0 && lag <= Math.ceil(0.00066 * SR) + 1, `lag ${lag} samples`);
  assert.ok(Math.abs(earLag(1) - 0.000656) < 2e-5 && earLag(0) === 0 && earLag(-0.5) === -earLag(0.5));
});

test('the mouth is under the eyes and out in front of them, turned with the look', () => {
  const m = mouth([0, 1.6, 0, 90, 0]); // (looking down +x)
  assert.ok(Math.abs(m[0] - 0.09) < 1e-9 && Math.abs(m[1] - 1.52) < 1e-9 && Math.abs(m[2]) < 1e-9);
  const down = facing([0, 0, 0, 0, -60]);
  assert.ok(down[1] < -0.8 && down[2] > 0.4, 'looking down sends it down');
  assert.deepEqual(facing([0, 0, 0, 0]).map((v) => Math.round(v * 1e6) / 1e6), [0, 0, 1]); // (an older blocking, with no pitch)
});

test('out of a body\'s own eyes its own voice is heard as from the side of the head, not muffled as from behind it', () => {
  const eye = [0, 1.7, 0, 0, 0], at = mouth(eye), f = facing(eye);
  const out = [new Float32Array(n), new Float32Array(n)];
  place(out, burst(), 0, () => at, VOICE, () => [0, 1.7, 0, 0, 0], undefined, () => f);
  const [front] = hear([0, 0, 1.2], [0, 0, -1]);
  const dB = 20 * Math.log10(rms(front) / rms(out[0]));
  assert.ok(dB < 5, `own voice ${dB} dB under a talker facing the lens`);
});

test('the eye shot stands in a body\'s eyes, turns with its look eased, and bobs only as it walks', async () => {
  const { pose } = await import('../film/camera.mjs');
  const body = { x: 1, y: 1.7, z: 2, yaw: 90, pitch: -20, vx: 0, vz: 0 };
  const shot = { kind: 'eye', who: 'p' }, find = () => body;
  const still = pose(shot, 0, find);
  assert.ok(Math.abs(still.x - 1) < 1e-6 && Math.abs(still.z - 2) < 1e-6 && Math.abs(still.yaw - 90) < 1e-6 && Math.abs(still.pitch + 20) < 1e-6);
  body.yaw = 180;
  const eased = pose(shot, 1 / 60, find, still, 1 / 60);
  assert.ok(eased.yaw > 90 && eased.yaw < 110, `eased toward the new look: ${eased.yaw}`);
  let last = eased, ys = [];
  Object.assign(body, { vz: 1.4, yaw: 180 });
  for (let i = 0; i < 120; i++) { last = pose(shot, i / 60, find, last, 1 / 60); ys.push(last.y); }
  const bob = Math.max(...ys) - Math.min(...ys);
  assert.ok(bob > 0.01 && bob < 0.04, `a step's bob ${bob}`);
});

test('a cut changes ears in one frame without generating wind; the raised wrist moves with the hand', () => {
  const row = (t, cut, x) => ({t, cut, camera:[x,1,0,0,0], at:{p:[x,1,0,0]}, wrists:{p:[x+.1,1.2,.3]}});
  const take = timeline([row(0,1,0), row(.1,1,.5), row(.2,2,-4), row(.3,2,-4)]);
  assert.equal(take.cameraSpeed(.05), 5);
  assert.equal(take.cameraSpeed(.15), 0);
  assert.equal(take.camera(.15)[0], .5);
  assert.equal(take.camera(.2)[0], -4);
  assert.deepEqual(take.wrist('p',.05), [.35,1.2,.3]);
});
