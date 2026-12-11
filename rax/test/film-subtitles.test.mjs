// 💬 A film's subtitles are in the speaker's handle colours, and the voice lights their letters as it says them (film/overlay.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';
import { paintOverlay, spokenLetters, captionChunks } from '../film/overlay.mjs';
import { timesOf } from '../film/voices.mjs';

const W = 1080, H = 1920, inks = [[207, 230, 255], [47, 110, 196]];
// Everything a caption paints; a letter's pixels are the small squares (the bars are wide).
const paint = (options) => {
  const marks = [];
  paintOverlay((x, y, w, h, color, alpha) => marks.push({ x, y, w, h, color: color.join(','), alpha }), W, H, options);
  const square = Math.min(...marks.map((m) => m.w));
  return { marks, bars: marks.filter((m) => m.w > square), letters: marks.filter((m) => m.w === square && m.h === square) };
};

test('the letters light along the mouth: none before it opens, all once it closes, and a held vowel takes its time', () => {
  const text = 'ok. ok ok ok.'; // (10 letters)
  assert.equal(spokenLetters('0044400000', 0, text), 0);
  assert.equal(spokenLetters('0044400000', 0.08, text), 0); // (the jaw has not opened yet)
  assert.equal(spokenLetters('0044400000', 0.4, text), 10);
  assert.ok(Math.abs(spokenLetters('0044400000', 0.14, text) - 5) < 1e-9); // (halfway through the open frames, halfway through the letters)
  assert.equal(spokenLetters('0000', 0.1, text), 10); // (a clip without a mouth shows the whole line)
});

test('a said letter is in its handle colour, one not yet said is dim, and the one being said rises', () => {
  const { letters } = paint({ caption: 'ab', captionInks: inks, captionSaid: 1.5 });
  assert.ok(letters.some((m) => m.color === '207,230,255' && m.alpha === 1), 'the said letter keeps the first ink');
  assert.ok(!letters.some((m) => m.color === '47,110,196'), 'the letter being said is flashing toward white, not yet its own ink');
  const lit = letters.filter((m) => m.color === '207,230,255'), rising = letters.filter((m) => m.alpha === 1 && m.color !== '207,230,255' && !m.color.startsWith('7,'));
  assert.ok(Math.min(...rising.map((m) => m.y)) < Math.min(...lit.map((m) => m.y)), 'the letter being said is drawn higher');
  const before = paint({ caption: 'ab', captionInks: inks, captionSaid: 0 }).letters;
  assert.ok(before.every((m) => m.alpha === 0.38), 'before the voice, every letter (and its shadow) is dim');
});

test('the bar behind is the speaker\'s deepest colour halved, on a hard shadow, not black', () => {
  const { bars } = paint({ caption: 'ab', captionInks: inks, captionSaid: 2 });
  assert.equal(bars.length, 2);
  assert.equal(bars[1].color, '24,55,98'); // (47,110,196 halved)
  assert.ok(bars[0].x > bars[1].x && bars[0].y > bars[1].y, 'the shadow sits down and right of the bar');
  assert.equal(paint({ caption: 'ab' }).bars.at(-1).color, '11,13,18'); // (a line with no colours keeps the ink bar)
});

test('in words mode only the word being said is up: none before the voice, the last held after it', () => {
  const caption = 'three. two. one!'; // (letters: three. = 0–5, two. = 6–9, one! = 10–13)
  const widthOf = (said) => paint({ caption, captionInks: inks, captionSaid: said, captionMode: 'words' }).bars.at(-1)?.w ?? 0;
  assert.equal(widthOf(0), 0);
  const three = widthOf(2), two = widthOf(7.5), one = widthOf(14);
  assert.ok(three > two && two === one, 'three. is wider than two. and one!, which match');
  assert.equal(widthOf(14), widthOf(13.2));
  const whole = paint({ caption, captionMode: 'words' }).bars.at(-1).w; // (no voice under it: the whole line)
  assert.ok(whole > three);
});

test('a word lights in its own time: a pause holds the letters, and the last word waits for its voice', () => {
  const text = "bro. that's like forty meters.", words = [[0.08, 0.52], [0.84, 1.08], [1.08, 1.44], [1.44, 1.88], [1.88, 2.2]];
  assert.equal(spokenLetters('', 0.6, text, words), 4); // ("bro." said, the breath after it holds)
  assert.equal(spokenLetters('', 0.84, text, words), 4);
  assert.ok(Math.abs(spokenLetters('', 0.96, text, words) - 7) < 1e-9); // (halfway through "that's")
  assert.equal(spokenLetters('', 1.88, text, words), 19); // ("meters." not begun until its voice does)
  assert.equal(spokenLetters('', 2.4, text, words), 26);
});

test('word times come from heard starts moved onto the mouth: out of a trailing breath, and off the end of a quick clip', () => {
  // ("bro." trails off before a third of a second of silence; whisper heard "that's" in the trail)
  assert.deepEqual(timesOf([0.08, 0.45, 1.08, 1.44, 1.89], "bro. that's like forty meters.", '0134444421111000000002112442011100134221223443443301231'),
    [[0.08, 0.52], [0.84, 1.08], [1.08, 1.44], [1.44, 1.88], [1.88, 2.2]]);
  // (whisper put "it!" after the voice had stopped: it is split off "send" at its pause)
  assert.deepEqual(timesOf([0.07, 1.03], 'send it!', '000014444344210010'), [[0.16, 0.56], [0.64, 0.68]]);
  assert.equal(timesOf([0.1], 'send it!', '000014444344210010'), null); // (a different count of words: the mouth times it)
});

test('with word times, words under 0.4 s apart go up together; a word with time of its own stands alone', () => {
  const groups = captionChunks("you're not gonna do it.", '', { times: [[0.12, 0.44], [0.44, 0.68], [0.68, 1.04], [1.04, 1.16], [1.16, 1.32]] });
  assert.deepEqual(groups.map((g) => g.text), ["you're not", 'gonna do', 'it.']); // ("it." comes 0.48 s after "gonna": up on its own)
  const slow = captionChunks('three. two. one!', '', { times: [[0.12, 0.44], [0.96, 1.8], [1.8, 2.2]] });
  assert.deepEqual(slow.map((g) => g.text), ['three.', 'two.', 'one!']);
  const quick = captionChunks('send it now!', '', { times: [[0.16, 0.56], [0.64, 0.68], [0.7, 0.75]] });
  assert.deepEqual(quick.map((g) => g.text), ['send it now!']); // ("it now!" would be up 0.36 s with the line's tail: too quick, so it joins "send")
});
