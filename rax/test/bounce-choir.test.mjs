import test from 'node:test';
import assert from 'node:assert/strict';
import { bounceChoir, bounceClip } from '../trampoline-clock.mjs';

const rate = 8000;
function buffer(channels = 1, length = rate, sampleRate = rate) {
  const data = Array.from({ length: channels }, () => new Float32Array(length));
  return { numberOfChannels: channels, length, sampleRate, duration: length / sampleRate, getChannelData: c => data[c] };
}

test('a bounce builds from a solo into staggered harmonies with changing timing and bounded peaks', () => {
  const pulse = new Float32Array(rate);
  pulse[0] = 1;
  const attacks = n => [...bounceChoir(pulse, rate, n)].flatMap((x, i) => x ? [i] : []);
  assert.deepEqual(attacks(1), [0]);
  assert.equal(attacks(2).length, 2);
  assert.equal(attacks(5).length, 3);
  assert.equal(attacks(9).length, 4);
  assert.notDeepEqual(attacks(16), attacks(17));
  const wave = Float32Array.from(pulse, (_, i) => Math.sin(2 * Math.PI * 220 * i / rate));
  const original = wave.slice();
  const distance = n => bounceChoir(wave, rate, n).reduce((sum, x, i) => sum + Math.abs(x - wave[i]), 0);
  assert.ok(distance(2) < distance(6));
  assert.ok(distance(6) < distance(16));
  const high = bounceChoir(wave, rate, 999);
  assert.ok(high.every(x => Number.isFinite(x) && Math.abs(x) <= 1));
  assert.deepEqual(high, bounceChoir(wave, rate, 999));
  assert.deepEqual(wave, original);
});

test('only the current bounce number gets a choir, including delayed and fallback takes', () => {
  const sfx = { audio: { createBuffer: buffer } };
  const call = { kind: 'count', game: 'bounce', count: 12 };
  const clip = { decoded: buffer(), ready: Promise.resolve() };
  clip.decoded.getChannelData(0)[0] = 1;
  for (const other of [{ ...call, game: 'flip' }, { ...call, kind: 'end' }, { ...call, count: 1 }]) {
    assert.equal(bounceClip(other, 'n-' + other.count, clip, sfx), clip);
  }
  assert.equal(bounceClip(call, 'n-13', clip, sfx), clip);
  const take = bounceClip(call, 'n-12', clip, sfx);
  assert.equal(take.ready, clip.ready);
  assert.equal(take.buffer, undefined);
  const plain = take.decoded;
  assert.notEqual(plain, clip.decoded);
  assert.equal(take.decoded, plain);
  assert.equal(clip.decoded.getChannelData(0)[0], 1);
  clip.buffer = buffer(2);
  clip.buffer.getChannelData(1)[0] = .8;
  const sung = take.buffer;
  assert.notEqual(sung, plain);
  assert.notEqual(sung, clip.buffer);
  assert.equal(sung.duration, clip.buffer.duration);
  assert.equal(sung.numberOfChannels, 2);
  assert.deepEqual(sung.getChannelData(1), bounceChoir(clip.buffer.getChannelData(1), rate, 12));
  assert.equal(take.buffer, sung);
  assert.equal(bounceClip({ ...call, game: 'flip' }, 'n-12', clip, sfx).buffer, clip.buffer);
});
