import test from 'node:test';
import assert from 'node:assert/strict';
import { voiceFrom, voiceLine } from '../vox-line.mjs';
import { voxWordAt, voxTokenize, voxWords } from '../../system/public/aesthetic.computer/lib/vox.mjs';
import { episodeInk } from '../episode-hud.mjs';
import { captionShape } from '../film/overlay.mjs';

const text = 'hello there rax';
const alignment = {
  characters: [...text],
  character_start_times_seconds: [...text].map((_, i) => i * 0.1),
  character_end_times_seconds: [...text].map((_, i) => i * 0.1 + 0.1),
};
const reply = { url: 'https://art.aesthetic.computer/tts-cache/jeffrey/x.mp3', alignment };

test('a voiced line carries one timed word for each shown word', () => {
  const voice = voiceFrom(reply);
  assert.equal(voice.words.length, voxTokenize(text).length);
  assert.equal(voice.duration, 1.5);
  assert.deepEqual(voice.words[1].starts, [.6,.7,.8,.9,1]);
  assert.equal(voxWordAt(voice.words, 0.7), 1);
  assert.equal(voxWordAt(voice.words, -1), -1);
});

test('a delivery tag is not a word', () => {
  const tagged = '[shouts] hi';
  const words = voxWords({ characters: [...tagged], character_start_times_seconds: [...tagged].map((_, i) => i), character_end_times_seconds: [...tagged].map((_, i) => i + 1) });
  assert.deepEqual(words.map(w => w.w), ['hi']);
  const voice = voiceFrom({ ...reply, alignment: { ...alignment, characters: [...tagged] } });
  assert.deepEqual(voice.words[0].starts, [.9,1]);
});

test('audio from anywhere but AC is refused', () => {
  assert.equal(voiceFrom({ url: 'https://example.com/x.mp3', alignment }), null);
  assert.equal(voiceFrom({ url: reply.url, alignment: null }), null);
});

test('the same line is asked of the voice once', async () => {
  let calls = 0;
  const ask = async () => (calls++, { ok: true, json: async () => reply });
  await voiceLine('said twice', ask);
  await voiceLine('said twice', ask);
  assert.equal(calls, 1);
});

test('a sung subtitle plates the word being said and greys the words to come', () => {
  const inks = new Set();
  episodeInk(1280, 720, { text, speaker: '@jeffrey', said: 1 }, (x, y, w, h, color) => {
    assert.ok(w > 0 && h > 0 && x >= 0 && y >= 0 && y + h <= 720);
    inks.add(color);
  });
  for (const ink of [0xff9a76, 0xfffdf4, 0x8d8798, 0x4d431f]) assert.ok(inks.has(ink));
});

test('spoken chat uses half the reel line scale without resizing episode dialogue', () => {
  for (const [width, height] of [[1080, 1920], [1280, 720], [390, 800], [320, 180]]) {
    const letterSize = (graphics) => {
      const strokes = [];
      episodeInk(width, height, { text: 'watch this.', ...graphics }, (x, y, w, h, color) => {
        assert(x >= 0 && x + w <= width && y >= 0 && y + h <= height);
        if (color !== 0x16101c) strokes.push(h);
      });
      return Math.min(...strokes);
    };
    const reel = captionShape('watch this.', width, height).size;
    for (const said of [-1, 0, 1]) assert.equal(letterSize({ said }), reel / 2);
    assert.equal(letterSize({}), Math.min(height / 75, width / 92));
  }
});

test('long live captions stay on one narrow line and follow the active word', () => {
  const words = Array(18).fill('hello');
  for (const [width, height] of [[320, 180], [390, 800], [1280, 720], [1080, 1920]]) {
    const unit = Math.max(1, Math.round(Math.min(width, height) / 360));
    for (const said of [0, 8, 17]) {
      const inks = new Set();
      episodeInk(width, height, { text: words.join(' '), said }, (x, y, w, h, color) => {
        assert(x >= width * .26 - 2 * unit && x + w <= width * .74 + 2 * unit);
        assert(y >= height * .86 - 7 * unit && y + h <= height * .86 + 7 * unit);
        inks.add(color);
      });
      assert.ok(inks.has(0xfffdf4), 'current word remains visible');
      assert.equal(inks.has(0x8d8798), said !== 17);
    }
  }
});
