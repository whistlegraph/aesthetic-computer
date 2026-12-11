// 💬 A film's subtitles are in the speaker's handle colours, and the voice lights their letters as it says them (film/overlay.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';
import { paintOverlay, spokenLetters } from '../film/overlay.mjs';

test('the letters light along the mouth: none before it opens, all once it closes, and a held vowel takes its time', () => {
  const text = 'ok. ok ok ok.'; // (10 letters)
  assert.equal(spokenLetters('0044400000', 0, text), 0);
  assert.equal(spokenLetters('0044400000', 0.08, text), 0); // (the jaw has not opened yet)
  assert.equal(spokenLetters('0044400000', 0.4, text), 10);
  assert.ok(Math.abs(spokenLetters('0044400000', 0.14, text) - 5) < 1e-9); // (halfway through the open frames, halfway through the letters)
  assert.equal(spokenLetters('0000', 0.1, text), 10); // (a clip without a mouth shows the whole line)
});

test('a said letter is in its handle colour, one not yet said is dim, and the one being said rises', () => {
  const W = 1080, H = 1920, marks = [];
  const rect = (x, y, w, h, color, alpha) => marks.push({ y, color: color.join(','), alpha });
  const inks = [[207, 230, 255], [47, 110, 196]];
  paintOverlay(rect, W, H, { caption: 'ab', captionInks: inks, captionSaid: 1.5 });
  const glyphs = marks.filter((m) => m.alpha !== 0.72);
  assert.ok(glyphs.some((m) => m.color === '207,230,255' && m.alpha === 1), 'the said letter keeps the first ink');
  assert.ok(!glyphs.some((m) => m.color === '47,110,196'), 'the letter being said is flashing toward white, not yet its own ink');
  const top = Math.min(...glyphs.map((m) => m.y)), said = Math.min(...glyphs.filter((m) => m.color === '207,230,255').map((m) => m.y));
  assert.ok(top < said, 'the letter being said is drawn higher');
  marks.length = 0;
  paintOverlay(rect, W, H, { caption: 'ab', captionInks: inks, captionSaid: 0 });
  assert.ok(marks.filter((m) => m.alpha !== 0.72).every((m) => m.alpha === 0.38), 'before the voice, every letter is dim');
});
