// 🎚️ An 8BitDo Ultimate 2 on Linux reads a trigger as 0 until it is first touched,
// and 0 is half pulled: the FF1's drone thrust forward on its own (2026-11-30).
import test from 'node:test';
import assert from 'node:assert/strict';
import { readGamepads } from '../controller.mjs';

const pad = (index, rt, lt = -1) => ({
  id: '8BitDo Ultimate 2 Wireless (Vendor: 2dc8 Product: 6012)', index, connected: true, mapping: '', timestamp: 1,
  axes: [0, 0, 0, 0, rt, lt, 0, 0],
  buttons: Array.from({ length: 24 }, () => ({ value: 0, pressed: false, touched: false })),
});
const read = (p) => readGamepads({ getGamepads: () => [p] })[0].buttons;

test('a trigger never touched is let go, not half pulled', () => {
  const b = read(pad(7, 0, 0));
  assert.equal(b[6].value, 0);
  assert.equal(b[7].value, 0);
});

test('once a trigger has moved, its whole travel reads', () => {
  assert.equal(read(pad(8, 1))[7].value, 1);
  assert.equal(read(pad(8, -1))[7].value, 0);
  assert.equal(read(pad(8, 0))[7].value, 0.5);
});
