import assert from 'node:assert/strict';
import test from 'node:test';
import { mixTimedMP3, timedMP3Blocks } from '../../system/public/ac-radio/stream.mjs';
import { radioTiming } from '../sfx.mjs';

test('a late radio listener gets the same frames, reservoir and speaker time', async () => {
  const utc = 1800000000000, encode = timedMP3Blocks(() => utc);
  const frames = Array.from({ length: 48 }, (_, index) => {
    const frame = Buffer.alloc(384, index);
    frame.set([0xff, 0xfb, 0x94, 0]); // 128 kbps, 48 kHz, 1152 samples
    return frame;
  });
  const bytes = Buffer.concat(frames);
  const packets = [];
  for (let i = 0; i < bytes.length; i += 151) packets.push(...encode(bytes.subarray(i, i + 151)));
  assert.equal(packets.length, 3);
  const read = async packets => {
    const seen = [], stop = new AbortController();
    const decoder = { decodeAudioData: async buffer => Buffer.from(buffer) };
    const url = 'data:application/octet-stream;base64,' + Buffer.concat(packets).toString('base64');
    await mixTimedMP3(decoder, url, stop.signal, (bytes, offset, duration, utc) => {
      seen.push({ bytes, offset, duration, utc });
      if (seen.length === packets.length) stop.abort();
    });
    return seen;
  };
  const all = await read(packets), late = await read(packets.slice(1));
  assert.deepEqual(all.slice(1), late);
  assert.equal(late[0].utc, utc + 800 + 384);
  assert.deepEqual(late[0].bytes, Buffer.concat(frames.slice(12, 32)));
  assert.ok(Math.abs(late[0].offset - .096) < 1e-7);
  assert.ok(Math.abs(late[0].duration - .384) < 1e-7);
});

test('radio schedules a shared output instant and skips overdue audio after a stall', () => {
  const epoch = 1800000000000, utc = epoch + 500;
  for (const [arrival, latency] of [[0, .01], [120, .05], [200, .12]]) {
    const rendered = 20 + arrival / 1000 - latency;
    const audio = { currentTime: 20 + arrival / 1000, sampleRate: 48000,
      getOutputTimestamp: () => ({ performanceTime: 1000 + arrival, contextTime: rendered }) };
    const t = radioTiming(audio, utc, epoch + arrival, 0, .384, 128, 1000 + arrival);
    assert.ok(Math.abs(t.start + latency + 128 / 48000 - 20.5) < 1e-8);
    assert.equal(t.skip, 0);
  }
  const audio = { currentTime: 20, sampleRate: 48000 };
  const late = radioTiming(audio, epoch - 100, epoch, 0, .384, 0);
  assert.ok(Math.abs(late.skip - .105) < 1e-8);
  assert.equal(radioTiming(audio, epoch - 500, epoch, 0, .384, 0), null);
});
