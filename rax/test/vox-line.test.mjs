import test from 'node:test';
import assert from 'node:assert/strict';
import { voiceFrom, voiceLine, releaseRecording } from '../vox-line.mjs';
import { voxWordAt, voxTokenize, voxWords } from '../../system/public/aesthetic.computer/lib/vox.mjs';
import { episodeInk } from '../episode-hud.mjs';
import { glyphRows } from '../handle-font.mjs';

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

test('spoken chat doubles the pixel scale and keeps episode dialogue unchanged', () => {
  for (const [width, height] of [[1080, 1920], [1280, 720], [390, 800], [320, 180]]) {
    const letterSize = (graphics) => {
      const strokes = [];
      episodeInk(width, height, { text: 'watch this.', ...graphics }, (x, y, w, h, color) => {
        assert(x >= 0 && x + w <= width && y >= 0 && y + h <= height);
        if (color !== 0x16101c) strokes.push(h);
      });
      return Math.min(...strokes);
    };
    const unit = Math.max(1, Math.round(Math.min(width, height) / 180));
    for (const said of [-1, 0, 1]) assert.equal(letterSize({ said }), unit);
    assert.equal(letterSize({}), Math.min(height / 75, width / 92));
  }
});

test('an update keeps the song title together and preserves global word colors across phrases', () => {
  const text = 'Now you can play Butterfly Cosplayer on twenty stones.';
  for (const [width,height] of [[480,270],[390,844],[240,360]]) {
    const inksAt = said => {
      const inks = new Set();
      episodeInk(width,height,{ text, said, release:true },(x,y,w,h,color) => {
        assert.ok(x >= 0 && x+w <= width && y >= 0 && y+h <= height);
        inks.add(color);
      });
      assert.ok(inks.has(0xfffdf4));
      return inks;
    };
    assert.ok(inksAt(4).has(0x8d8798), 'Cosplayer is visible while Butterfly is sung');
    assert.ok(inksAt(5).has(0xc9a7ff), 'Butterfly keeps its fifth-word ink');
    assert.ok(inksAt(8).has(0xff9a76), 'on twenty stones stays together');
  }
});

test('long live captions stay on one line and follow the active word', () => {
  const words = Array(18).fill('hello');
  for (const [width, height] of [[320, 180], [390, 800], [1280, 720], [1080, 1920]]) {
    const unit = Math.max(1, Math.round(Math.min(width, height) / 180));
    for (const said of [0, 6, 8, 17]) {
      const inks = new Set();
      episodeInk(width, height, { text: words.join(' '), said }, (x, y, w, h, color) => {
        assert(x >= width * .12 - 2 * unit && x + w <= width * .88 + 2 * unit);
        assert(y >= height * .86 - 7 * unit && y + h <= height * .86 + 7 * unit);
        inks.add(color);
      });
      assert.ok(inks.has(0xfffdf4), 'current word remains visible');
      // The last word on each page has no following grey word.
      const perPage = Math.floor((width * .76 / unit + 6) / 36);
      assert.equal(inks.has(0x8d8798), said !== 17 && (said + 1) % perPage !== 0);
    }
  }
});

test('spoken text paints the handle font in its native bit order', () => {
  const rows = Array(10).fill(0);
  episodeInk(640, 360, { text: 'f', said: 0 }, (x, y, w, h, color) => {
    if (color !== 0xfffdf4) return;
    const row = Math.round((y - (360 * .86 - 10)) / 2);
    rows[row] |= ((1 << (w / 2)) - 1) << ((x - 314) / 2);
  });
  assert.deepEqual(rows, glyphRows.f);
});

test('arriving screens share one timed release recording, including a failed request', async () => {
  let calls = 0;
  const text = 'Now you can hear the news.';
  const record = releaseRecording(async (_, init) => {
    calls++;
    if (calls > 1) return Response.json({});
    assert.deepEqual(JSON.parse(init.body), { from:text, provider:'jeffrey', withTimestamps:true });
    return Response.json({ ...reply, audio:'YWJj' });
  });
  const [a, b] = await Promise.all([record(text), record(text)]);
  assert.deepEqual(a, { text, audio:reply.url, mp3:'YWJj', starts:[0,.6,1.2] });
  assert.equal(a, b);
  assert.equal(calls, 1);
  assert.equal(await record('Now you can jump.'), null);
  assert.equal(await record('Now you can jump.'), null);
  assert.equal(calls, 2);
});
