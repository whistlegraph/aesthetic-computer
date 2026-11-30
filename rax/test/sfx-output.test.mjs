import test from 'node:test';
import assert from 'node:assert/strict';
import { Sfx, StereoLimiter } from '../sfx.mjs';

const stereo = n => [new Float32Array(n), new Float32Array(n)];

test('quiet stereo survives the one-block delay exactly, including mono and the final tail', () => {
  const limiter = new StereoLimiter(48000), input = stereo(128), out = stereo(128);
  input[0][0] = 0.375; input[1][127] = -0.5;
  limiter.process(input, out);
  assert.deepEqual(out, stereo(128));
  limiter.process([input[0]], out);
  assert.deepEqual(out, input);
  limiter.process([], out);
  assert.deepEqual(out, [input[0], input[0]]);
  limiter.process([], out);
  assert.deepEqual(out, stereo(128));
});

test('overlapping peaks share one gain across both ears, including at consecutive block edges', () => {
  for (const size of [128, 512]) {
    const limiter = new StereoLimiter(44100), input = stereo(size), out = stereo(size);
    let heard = 0;
    for (let block = 0; block < 160; block++) {
      for (let i = 0; i < size; i++) {
        const level = block % 3 === 0 ? 0.01 : i === 0 || i === size - 1 ? 3.4e38 : 23;
        input[0][i] = level * Math.cos(i); input[1][i] = -input[0][i] / 2;
      }
      limiter.process(input, out);
      for (let i = 0; i < size; i++) {
        assert.ok(Math.abs(out[0][i]) <= Math.fround(0.8));
        assert.ok(Math.abs(out[1][i] + out[0][i] / 2) < 1e-7);
        heard = Math.max(heard, Math.abs(out[0][i]));
      }
    }
    assert.ok(heard > 0.79);
  }
});

test('a nonfinite sample is silent without poisoning its other ear or the following frames', () => {
  const limiter = new StereoLimiter(48000), input = stereo(128), out = stereo(128);
  input[0].set([NaN, Infinity, -Infinity, 0.25]);
  input[1].fill(0.125);
  assert.equal(limiter.process(input, out), 3);
  limiter.process([], out);
  assert.deepEqual([...out[0].slice(0, 4)], [0, 0, 0, 0.25]);
  assert.deepEqual(out[1], input[1]);
});

test('the audio clock fades stalled simulation frames to zero and parking prevents a fresh wake', async () => {
  let open = true;
  const sfx = new Sfx({ audible: () => open }), events = [];
  sfx.audio = { state: 'running', currentTime: 3, resume() { assert.fail('parked context resumed'); } };
  sfx.output = { gain: {
    cancelAndHoldAtTime: t => events.push(['hold', t]),
    setValueAtTime: (v, t) => events.push(['set', v, t]),
    linearRampToValueAtTime: (v, t) => events.push(['ramp', v, t]),
  } };
  sfx.frame();
  assert.deepEqual(events.at(-1), ['ramp', 0, 3.52]);
  sfx.audio.currentTime = 3.05; sfx.frame();
  assert.equal(events.length, 4);
  sfx.audio.currentTime = 3.2; sfx.frame();
  assert.deepEqual(events.at(-1), ['ramp', 0, 3.72]);
  open = false;
  sfx.quiet();
  assert.deepEqual(events.at(-1), ['ramp', 0, 3.22]);
  sfx.audio.state = 'suspended';
  await sfx.wake();
  assert.equal(sfx.ready, false);
});
