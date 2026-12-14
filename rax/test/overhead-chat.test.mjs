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

test('highlight follows speech and holds through pauses until the reading time expires', () => {
  assert.equal(read(null), null);
  assert.equal(read({ ...playing(.2), loading: true }), null);
  assert.equal(read(playing(.05)), null);
  assert.equal(read(playing(.1))?.text, 'hello');
  assert.equal(read(playing(.4)).letter, -1);
  assert.equal(read(playing(.6)).text, 'hello');
  assert.equal(read(playing(.65))?.text, 'there!');
  assert.equal(read(playing(1.9)).text, 'there!');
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
  assert.deepEqual(read(playing(.2), [line], { ...member, colors }).inks, read(playing(.2, colored), [colored]).inks);
  assert.notEqual(read(playing(.2)).back, back);
  for (const c of [0xffffff, 0x000000, 0xffff00, 0x0000ff]) {
    const { back, inks } = read(playing(.2), [line], { ...member, colors: [c] });
    const lum = rgb => [16,8,0].reduce((sum, shift, i) => {
      const v = ((rgb >> shift) & 255) / 255;
      return sum + [.2126,.7152,.0722][i] * (v <= .04045 ? v / 12.92 : ((v + .055) / 1.055) ** 2.4);
    }, 0);
    assert.ok((lum(inks[0]) + .05) / (lum(back) + .05) >= 4.5);
  }
});

test('the same phrase stays visible while the active word and letter advance', () => {
  const phrase = t => speechRows(read(playing(t)), 100).flat();
  const letters = t => phrase(t).filter(g => g.current).map(g => g.ch).join('');
  assert.equal(letters(.2), 'hello');
  assert.equal(letters(.9), 'there!');
  assert.equal(phrase(.2).find(g => g.lit).ch, 'e');
  assert.equal(phrase(.6).some(g => g.lit), false);
  assert.equal(phrase(.2).map(g => g.ch).join(''), 'hellothere!');
  const timed = { ...line, vox: { words: [{...words[0], starts: [.1,.31,.32,.33,.34]}] } };
  assert.equal(read(playing(.3, timed), [timed]).letter, 0);
  assert.equal(read(playing(.34, timed), [timed]).letter, 4);
});

test('long words page to the highlighted letter and keep the palette', () => {
  const source = { ...line, colors: [0xcc3322, 0x44cc22], vox: { words: [{w:'abcdefghij'.repeat(14),s:0,e:1}] } };
  const speech = read({line:source,word:0,seconds:.99}, [source]);
  for (const width of [12, 34, 78]) {
    const rows = speechRows(speech, width);
    assert.ok(rows.length <= 2 && rows.flat().every(g => g.x + g.w <= width));
    assert.equal(rows.flat().find(g => g.lit).ch, 'i');
    assert.equal(new Set(rows.flat().map(g => g.ink)).size, 2);
  }
});
