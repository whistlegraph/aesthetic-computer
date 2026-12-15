// 🎙️ The recording of a spoken ask (voice-tape.mjs): from just before "aesel" to the pause, and nothing older.
import assert from 'node:assert/strict';
import test from 'node:test';
import { VoiceTape, encodeWav, RATE, LEAD_S, KEEP_S } from '../voice-tape.mjs';
import { wavSeconds } from '../ask-audio.mjs';

test('the take runs from a moment before the mark to now, at 16 kHz, as a WAV', () => {
  const tape = new VoiceTape();
  assert.equal(tape.take(), null);
  tape.write(new Float32Array(48000 * 5), 48000); // (five seconds before the name)
  tape.mark();
  tape.write(new Float32Array(48000 * 2).fill(0.5), 48000);
  const { wav, seconds } = tape.take();
  assert.equal(seconds, LEAD_S + 2);
  assert.equal(wavSeconds(Buffer.from(wav)), LEAD_S + 2);
  assert.equal(new DataView(wav.buffer).getInt16(44 + (LEAD_S * RATE + 10) * 2, true), 16383);
  assert.equal(tape.take(), null); // (a take is had once)
});

test('only the last stretch is held, and a moment is not worth keeping', () => {
  const tape = new VoiceTape();
  tape.mark();
  tape.write(new Float32Array(RATE * (KEEP_S + 10)), RATE);
  assert.equal(tape.take().seconds, KEEP_S);
  tape.mark();
  tape.write(new Float32Array(RATE / 10), RATE);
  assert.equal(tape.take().seconds, LEAD_S + 0.1);
  const short = new VoiceTape();
  short.mark();
  short.write(new Float32Array(RATE / 4), RATE);
  assert.equal(short.take(), null);
});

test('a WAV never carries more than full scale, nor anything not a number', () => {
  const wav = new DataView(encodeWav(new Float32Array([2, -2, NaN, Infinity])).buffer);
  assert.deepEqual([0, 1, 2, 3].map(i => wav.getInt16(44 + i * 2, true)), [32767, -32768, 0, 0]);
});

test('the tape reads the meter\'s level from what it keeps, and none while shut', () => {
  const tape = new VoiceTape();
  assert.equal(tape.level, null);
  tape.session = { context: { close: async () => {} } }; // (as if open)
  tape.write(new Float32Array(48000 / 5), 48000);
  assert.equal(tape.level, 0);
  const tone = new Float32Array(48000 / 5).map((_, i) => 0.5 * Math.sin(i / 10));
  tape.write(tone, 48000);
  assert(tape.level >= 6, `level ${tape.level}`);
  tape.write(new Float32Array(48000 / 5), 48000);
  assert.equal(tape.level, 0);
  tape.close();
  assert.equal(tape.level, null);
});

test('closing the mic erases audio that could precede the next session’s wake word', () => {
  const tape = new VoiceTape();
  tape.write(new Float32Array(48001).fill(.7), 48000);
  tape.close();
  assert(tape.ring.every(x => x === 0));
  tape.mark();
  tape.write(new Float32Array(48000), 48000);
  const take = tape.take();
  assert.equal(take.seconds, 1);
  assert(take.wav.slice(44).every(x => x === 0));
});
