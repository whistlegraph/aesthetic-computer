import test from 'node:test';
import assert from 'node:assert/strict';
import { chatVoice, createChatVoices, voiceFrom, voiceLine, releaseRecording } from '../vox-line.mjs';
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

test('a handle or guest name keeps its stock voice when the seat changes', () => {
  assert.deepEqual(chatVoice({ handle: 'JeFfReY' }), { provider: 'jeffrey', speed:.92, style:.08, stability:.75 });
  for (const [handle, seat] of [['Cheese', 0], ['CHEESE', 3]]) {
    assert.deepEqual(chatVoice({ handle, name: 'cat', seat }), { provider: 'eleven', voice: 'female:2', format: 'room' });
  }
  assert.equal(chatVoice({ name: 'cheese', seat: 1 }).voice, 'neutral:1');
  assert.equal(chatVoice({ handle: 'cheese2' }).voice, 'male:3');
  assert.equal(chatVoice({ name: 'jeffrey' }).provider, 'eleven');
  assert.equal(chatVoice({ handle: 'prutti' }).provider, 'eleven');
  assert.deepEqual(chatVoice({ handle: 'NOVA', name: 'cat', seat: 0 }), chatVoice({ handle: 'nova', seat: 3 }));
  assert.deepEqual(chatVoice({ name: 'cat', seat: 1 }), chatVoice({ name: 'cat', seat: 5 }));
  assert.notEqual(chatVoice({ seat: 0 }).voice, chatVoice({ seat: 1 }).voice);
  const pool = new Set(Array.from({ length: 200 }, (_, i) => chatVoice({ handle: 'player' + i }).voice));
  assert.equal(pool.size, 10);
  for (const voice of pool) assert.match(voice, /^(male:[0-3]|(neutral|female):[0-2])$/);
});

test('identical words share one render per voice, including while loading', async () => {
  const calls = [], methods = [];
  const voices = createChatVoices(async (_, options) => {
    const call = JSON.parse(options.body);
    calls.push(call);
    methods.push(options.method);
    return { ok: true, json: async () => call.provider === 'jeffrey' ? reply :
      { audio: Buffer.from(call.voice).toString('base64'), alignment } };
  });
  const say = handle => voices.request({ handle, text }).line;
  const [a, b, c, d] = await Promise.all(['jeffrey', 'nova', 'NOVA', 'kip'].map(say));
  assert.equal(a.audio, reply.url);
  assert.equal(b, c);
  assert.equal(await say('nova'), b);
  assert.notEqual(b.audio, d.audio);
  assert.deepEqual(b.words, a.words);
  assert.deepEqual(calls[0], { from: text, provider: 'jeffrey', withTimestamps: true, speed:.92, style:.08, stability:.75 });
  assert.deepEqual(methods, ['POST', 'PUT', 'PUT']);
  for (const [i, line] of [[1, b], [2, d]]) {
    assert.equal(calls[i].provider, 'eleven');
    assert.equal(calls[i].withTimestamps, true);
    assert.equal(calls[i].format, 'room');
    assert.equal((await voices.clip(line.audio.slice(4))).toString(), calls[i].voice);
  }
});

test('unplayable lines can be tried again and temporary clips expire', async t => {
  t.mock.timers.enable({ apis: ['setTimeout'] });
  const responses = [null, { audio: 'YWJj', alignment: null }, { audio: 'YWJj', alignment }];
  const voices = createChatVoices(async () => {
    const result = responses.shift();
    return { ok: !!result, json: async () => result };
  });
  const line = { name: 'pico', text };
  assert.equal(await voices.request(line).line, null);
  assert.equal(await voices.request(line).line, null);
  const played = await voices.request(line).line;
  assert.equal((await voices.clip(played.audio.slice(4))).toString(), 'abc');
  t.mock.timers.tick(300001);
  assert.equal((await voices.clip(played.audio.slice(4))), null);
});

test('the voice cache bounds concurrent renders and releases audio on eviction and shutdown', async () => {
  const gate = Promise.withResolvers();
  let calls = 0;
  const voices = createChatVoices(async () => {
    calls++;
    await gate.promise;
    return { ok: true, json: async () => ({ audio: 'YWJj', alignment }) };
  });
  const say = i => voices.request({ seat: 0, text: 'line ' + i }).line;
  const pending = Array.from({ length: 64 }, (_, i) => say(i));
  assert.equal(await say(64), null);
  assert.equal(say(0), pending[0]);
  assert.equal(calls, 64);
  gate.resolve();
  const [first, second] = await Promise.all(pending);
  const last = await say(64);
  assert.equal((await voices.clip(first.audio.slice(4))), null);
  assert.ok((await voices.clip(second.audio.slice(4))));
  assert.ok((await voices.clip(last.audio.slice(4))));
  voices.close();
  assert.equal((await voices.clip(last.audio.slice(4))), null);
});

test('only the verified seated @alexf can use his configured chat voice', async t => {
  const saved=process.env;
  process.env={...saved};
  t.after(()=>{process.env=saved;});
  const calls=[];
  const chat=createChatVoices(async (url,options)=>{
    calls.push({url,...options});
    return Response.json({audio:'c3RvY2s=',audio_base64:'dm9pY2U=',alignment});
  });
  t.after(()=>chat.close());
  const message={seat:0,handle:'alexf',text};
  process.env.ELEVENLABS_API_KEY='test-key';
  delete process.env.ALEXF_ELEVENLABS_VOICE_ID;
  delete process.env.ALEXF_ACCOUNT_ID;
  const say=async (m,id)=>{
    const line=await chat.request(m,undefined,id).line;
    assert.deepEqual(line.words,voiceFrom(reply).words);
    assert.match(line.audio,/^vox\//);
    return (await chat.clip(line.audio.slice(4))).toString();
  };
  assert.equal(await say(message,'account-a'),'stock');
  process.env.ALEXF_ELEVENLABS_VOICE_ID='test-voice';
  assert.equal(await say(message,'account-a'),'stock');
  process.env.ALEXF_ACCOUNT_ID='account-a';
  assert.equal(await say(message,'alexf'),'stock');
  assert.equal(await say({...message,handle:'newname'},'account-a'),'stock');
  assert.equal(await say(message),'stock');
  assert.equal(await say({...message,name:'AlexF',handle:null},'account-a'),'stock');
  assert.equal(await say({...message,seat:-1},'account-a'),'stock');
  assert.equal(await say({...message,source:'tiktok-host'},'account-a'),'stock');
  assert.equal(await say(message,'other'),'stock');
  assert.equal(await say(message,'account-a'),'voice');
  assert.equal(await say(message,'account-a'),'voice');
  const direct=calls.filter(c=>c.url.includes('api.elevenlabs.io'));
  assert.equal(direct.length,1);
  assert.ok(direct[0].url.endsWith('/test-voice/with-timestamps'));
  assert.equal(direct[0].headers['xi-api-key'],'test-key');
  assert.equal(JSON.parse(direct[0].body).text,text);
});
