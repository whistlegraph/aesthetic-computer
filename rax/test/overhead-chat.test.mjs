import test from 'node:test';
import assert from 'node:assert/strict';
import { overheadChat, speechRows } from '../hud.mjs';
import { voxWordAt } from '../../system/public/aesthetic.computer/lib/vox.mjs';
import { paintOverlay } from '../film/overlay.mjs';

const member = { seat: 0, handle: 'amy' };
const words = [{ w: 'hello', s: .1, e: .4 }, { w: 'there!', s: .65, e: 1 }];
const line = { ...member, room: 'origin', text: '[softly] hello there!', vox: { words } };
const playing = (seconds, source = line) => ({
  line: source, seconds, word: voxWordAt(words, seconds), loading: false,
});
const read = (vox, lines = [line], player = member) =>
  overheadChat({ lines, draft: 'private draft', vox }, 'origin', player);

test('only the spoken word appears, with silence before, between and after words', () => {
  assert.equal(read(null), null);
  assert.equal(read({ ...playing(.2), loading: true }), null);
  assert.equal(read(playing(.05)), null);
  assert.equal(read(playing(.1))?.text, 'hello');
  assert.equal(read(playing(.4)), null);
  assert.equal(read(playing(.6)), null);
  assert.equal(read(playing(.65))?.text, 'there!');
  assert.equal(read(playing(1)), null);
  assert.equal(read(playing(2)), null);
});

test('replay follows the room-confirmed recording even with newer silent chat', () => {
  const quiet = { ...member, room: 'origin', text: 'silent' };
  assert.equal(read(null, [quiet]), null);
  assert.equal(read(playing(.2), [line, quiet])?.text, 'hello');
  assert.equal(read(playing(.2), [quiet]), null);
  assert.equal(read(playing(.2, quiet), [quiet]), null);
  for (const change of [{ room: undefined }, { room: 'studio' }, { seat: 1 }]) {
    const other = { ...line, ...change };
    assert.equal(read(playing(.2, other), [other]), null);
  }
});

test('a new occupant does not inherit the previous speech', () => {
  assert.equal(read(playing(.2), [line], { seat: 0, handle: 'sam' }), null);
  const guest = { seat: 0, handle: null, name: 'fern' };
  const said = { ...line, ...guest };
  assert.equal(read(playing(.2, said), [said], guest)?.text, 'hello');
  assert.equal(read(playing(.2, said), [said], { ...guest, name: 'ash' }), null);
  assert.equal(read(playing(.2), [line], null), null);
  const gone = { ...line, seat: -1 };
  assert.equal(read(playing(.2, gone), [gone], gone), null);
});

test('overhead background and shadow match the film caption palette', () => {
  const colors = [{ r: 207, g: 230, b: 255 }, { r: 47, g: 110, b: 196 }];
  const colored = { ...line, colors };
  const { back, shade } = read(playing(.2, colored), [colored]);
  const bars = [];
  paintOverlay((x, y, w, h, c) => bars.push((c[0] << 16) | (c[1] << 8) | c[2]), 1080, 1920, {
    caption: 'hello', captionInks: colors.map(({ r, g, b }) => [r, g, b]), captionSaid: 5, captionMode: 'words',
  });
  assert.deepEqual([shade, back], bars.slice(0, 2));
  assert.equal(read(playing(.2), [line], { ...member, colors }).back, back);
  assert.equal(read(playing(.2)).back, 0x406d80);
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
