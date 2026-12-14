import test from 'node:test';
import assert from 'node:assert/strict';
import { overheadChat, speechRows } from '../hud.mjs';

const member = { seat: 0, handle: 'amy' };
const line = { ...member, room: 'origin', at: 100, text: 'hello' };
const read = (lines, now = 200, player = member) =>
  overheadChat({ lines, draft: 'private draft' }, 'origin', player, now);

test('only the newest confirmed speech from this player in this room appears', () => {
  assert.equal(read([]), null);
  assert.equal(read([{ ...line, room: undefined }]), null);
  assert.equal(read([{ ...line, room: 'studio' }]), null);
  assert.equal(read([{ ...line, seat: 1 }]), null);
  assert.equal(read([{ ...line, seat: -1 }], 200, { ...member, seat: -1 }), null);
  assert.equal(read([line, { ...line, text: 'second' }, { ...line, seat: 1 }]), 'second');
});

test('a new occupant does not inherit the previous speech', () => {
  assert.equal(read([line], 200, { seat: 0, handle: 'sam' }), null);
  const guest = { seat: 0, handle: null, name: 'fern' };
  const said = { ...line, ...guest };
  assert.equal(read([said], 200, guest), 'hello');
  assert.equal(read([said], 200, { ...guest, name: 'ash' }), null);
  assert.equal(read([line], 200, null), null);
});

test('speech expires with reading time and never lasts beyond twelve seconds', () => {
  assert.equal(read([line], 99), null);
  assert.equal(read([line], 4100), 'hello');
  assert.equal(read([line], 4500), null);
  const long = { ...line, text: 'x'.repeat(140) };
  assert.equal(read([long], 12099), long.text);
  assert.equal(read([long], 12100), null);
});

test('speech wraps by word and keeps long unbroken messages within the screen', () => {
  assert.deepEqual(speechRows('a few short words', 6), ['a few', 'short', 'words']);
  const text = 'abcdefghij'.repeat(14);
  for (const width of [0, 1, 15, 34]) {
    const rows = speechRows(text, width);
    assert.ok(rows.every(row => row.length <= Math.max(1, width)));
    assert.equal(rows.join(''), text);
  }
});
