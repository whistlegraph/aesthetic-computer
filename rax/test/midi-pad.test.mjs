import test from 'node:test';
import assert from 'node:assert/strict';
import { midiPadPiece, KEYS, keyAt } from '../pieces/midi-pad.mjs';
import { createPanel } from '../panel.mjs';
import { GM_PROGRAM_NAMES, gmDigitSelection } from '../../system/public/aesthetic.computer/lib/notepat-programs.mjs';

const mount = (program = null) => {
  const picks = [];
  const midi = { names: GM_PROGRAM_NAMES, select: gmDigitSelection, program: () => program, pick: (p) => { picks.push(p); program = p; }, tick() {} };
  const panel = createPanel({ id: 'pad', piece: midiPadPiece(), cols: 64, rows: 96, host: { midi } });
  const tap = (label) => { const k = KEYS.find((k) => k.label === label); panel.act('touch', k.x + 2, k.y + 2); panel.step(); panel.act('lift', k.x + 2, k.y + 2); panel.step(); };
  return { picks, tap };
};

test('the MIDI pad: twelve keys, each found under a pointer', () => {
  assert.equal(KEYS.length, 12);
  for (const k of KEYS) assert.equal(keyAt(k.x + k.w - 1, k.y + k.h - 1), k);
  assert.equal(keyAt(0, 0), null);
});

test('the MIDI pad types a General MIDI number as Notepat takes it', () => {
  const { picks, tap } = mount();
  for (const label of ['4', '1']) tap(label);
  assert.deepEqual(picks, [3, 40], 'each digit is a voice at once: 4, then 41 (the violin)');
  for (const label of ['9']) tap(label);
  assert.equal(picks.at(-1), 127, 'a number past 128 is the last voice');
});

test('a 0 typed first picks nothing, and - and + step round the 128 voices', () => {
  const { picks, tap } = mount(0);
  tap('0');
  assert.deepEqual(picks, [], 'a lone 0 is Notepat\'s own word, not a voice');
  tap('7');
  assert.deepEqual(picks, [6]);
  tap('+'); tap('-'); tap('-');
  assert.deepEqual(picks.slice(1), [7, 6, 5]);
  const wrap = mount(0);
  wrap.tap('-');
  assert.deepEqual(wrap.picks, [127]);
});
