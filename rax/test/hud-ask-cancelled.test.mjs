import test from 'node:test';
import assert from 'node:assert/strict';
import { askRows } from '../hud-strips.mjs';

test('cancelled asks use stopped ink and retain compact and wide labels', () => {
  const board = { asks: [{ id: 'abc123', project: 'rax', prox: 'rif', status: 'cancelled' }] };
  const measure = text => text.length * 5;
  for (const [width, label] of [[110, 'stop'], [400, 'cancelled']]) {
    const [row] = askRows(board, width, measure);
    assert.deepEqual(row.parts.map(part => part.t), ['RAX rif', 'abc123', label]);
    assert.equal(row.parts.at(-1).c, 0xff997a);
  }
});
