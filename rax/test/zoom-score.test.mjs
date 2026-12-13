import test from 'node:test';
import assert from 'node:assert/strict';
import { NOTE_INK, SCORE, noteInk, hzOf, scoreNote, fadedInk } from '../device.mjs';

test('a note is the colour of its pitch, whatever its octave', () => {
  assert.equal(noteInk(130.81), NOTE_INK[0], 'C3');
  assert.equal(noteInk(261.63), NOTE_INK[0], 'C4');
  assert.equal(noteInk(hzOf(67)), NOTE_INK[7], 'G');
  assert.equal(noteInk(hzOf(76)), NOTE_INK[4], 'E');
  assert.notEqual(noteInk(410), noteInk(870), 'the lens closing changes colour as it rises');
});

test('the score keeps the last notes and each fades into the line', () => {
  const notes = [];
  for (let k = 0; k < SCORE.most + 5; k++) scoreNote(notes, hzOf(60 + k), k);
  assert.equal(notes.length, SCORE.most);
  assert.equal(notes.at(-1).at, SCORE.most + 4);
  scoreNote(notes, 0, 99); scoreNote(notes, NaN, 99);
  assert.equal(notes.length, SCORE.most, 'what has no pitch is not scored');
  assert.equal(fadedInk(0xff0000, 0x2c3040, 0), 0xff0000);
  assert.equal(fadedInk(0xff0000, 0x2c3040, SCORE.life), 0x2c3040);
  assert.equal(fadedInk(0xff0000, 0x2c3040, SCORE.life * 9), 0x2c3040);
});
