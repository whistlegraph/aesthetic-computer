// 🎙️ Hands-free Aesel (voice-ask.mjs): the wake word, the pause, and what becomes an ask.
import assert from 'node:assert/strict';
import test from 'node:test';
import { WakeListener, VoiceAsk, PAUSE_MS, WAKE_WAIT_MS, IDLE_MS, WORDS_MS, WORDS_CHARS } from '../voice-ask.mjs';

function setup() {
  const timers = [], got = [];
  const listener = new WakeListener({
    onWake: () => got.push('wake'), onAsk: ask => got.push('ask: ' + ask), onCancel: () => got.push('cancel'),
    timers: {
      setTimeout: (fn, ms) => { const t = { fn, ms, live: true }; timers.push(t); return t; },
      clearTimeout: t => { if (t) t.live = false; },
    },
  });
  const pause = () => timers.filter(t => t.live).forEach(t => { t.live = false; t.fn(); });
  const waits = () => timers.filter(t => t.live).map(t => t.ms);
  return { listener, got, pause, waits };
}

test('speech without the wake word asks nothing', () => {
  const { listener, got, waits } = setup();
  listener.hear('so the frame rate looks fine today');
  listener.hear('so the frame rate looks fine today', true);
  assert.deepEqual(got, []);
  assert.deepEqual(waits(), []);
});

test('the wake word chimes once, and the words after it go after the pause', () => {
  const { listener, got, pause, waits } = setup();
  listener.hear('okay Aesel');
  assert.deepEqual(got, ['wake']);
  assert.deepEqual(waits(), [WAKE_WAIT_MS]);
  listener.hear('okay Aesel make the');
  listener.hear('okay Aesel, make the sky pink');
  assert.deepEqual(got, ['wake']);
  assert.deepEqual(waits(), [PAUSE_MS]);
  pause();
  assert.deepEqual(got, ['wake', 'ask: make the sky pink']);
  // The same stretch goes on: only what follows is new.
  listener.hear('okay Aesel, make the sky pink thanks');
  assert.deepEqual(got, ['wake', 'ask: make the sky pink']);
  listener.hear('okay Aesel, make the sky pink thanks easel add rain');
  pause();
  assert.deepEqual(got.slice(2), ['wake', 'ask: add rain']);
});

test('mishearings of the name wake it too', () => {
  for (const said of ['easel fix it', 'Esel fix it', 'a sel fix it', "Aesel's fix it", 'a cell fix it']) {
    const { listener, got, pause } = setup();
    listener.hear(said);
    pause();
    assert.deepEqual(got, ['wake', 'ask: fix it'], said);
  }
});

test('a final result sends at once; nothing after the name, or "never mind", lets go', () => {
  const { listener, got } = setup();
  listener.hear('aesel open the door', true);
  assert.deepEqual(got, ['wake', 'ask: open the door']);
  const s = setup();
  s.listener.hear('aesel');
  s.pause();
  assert.deepEqual(s.got, ['wake', 'cancel']);
  const n = setup();
  n.listener.hear('aesel never mind');
  n.pause();
  assert.deepEqual(n.got, ['wake', 'cancel']);
});

test('a recogniser that ends mid-ask still sends it', () => {
  const { listener, got, waits } = setup();
  listener.hear('aesel spawn a balloon');
  listener.end();
  assert.deepEqual(got, ['wake', 'ask: spawn a balloon']);
  assert.deepEqual(waits(), []);
});

test('only printable words, and no more than a chat line', () => {
  const { listener, got, pause } = setup();
  listener.hear('aesel ' + 'café '.repeat(60));
  pause();
  const ask = got[1].slice(5);
  assert.match(ask, /^[ -~]+$/);
  assert(ask.length <= 130);
});

function voiceFixture() {
  const { listener, got, pause } = setup();
  const calls = [], timers = [], words = [], written = [];
  const mic = {
    open(samples, ended) {
      calls.push('open');
      Object.assign(this, { samples, ended });
      return { track: {}, rate: 48000 };
    },
    close() { calls.push('closed'); },
  };
  const heard = [];
  const voice = new VoiceAsk({
    listener, mic,
    recognize(options) { heard.push(options); options.onReady(); },
    onWords: line => words.push(line),
    onSamples: data => written.push(data),
    onIdle: () => calls.push('idle'),
    timers: {
      setTimeout(fn, ms) { const timer = { fn, ms, live: true }; timers.push(timer); return timer; },
      clearTimeout(timer) { if (timer) timer.live = false; },
    },
  });
  const toggle = async () => { voice.toggle(); await Promise.resolve(); };
  return { voice, toggle, got, pause, calls, mic, words, written, heard, live: () => timers.filter(t => t.live) };
}

test('identity, chat commands and visibility never open the mic', async () => {
  const { voice, toggle, calls } = voiceFixture();
  assert.match(voice.command('cloud'), /keeper/);
  await toggle();
  voice.allow(true);
  for (const mode of ['', 'on', 'cloud', 'captions', 'local', 'off']) voice.command(mode);
  voice.show(false);
  await toggle();
  voice.show(true);
  assert.equal(voice.on, false);
  assert.deepEqual(calls, []);
  await toggle();
  assert.equal(voice.on, true);
  await toggle();
  assert.deepEqual(calls, ['open', 'closed']);
});

test('the toggle captions privately, without the wake listener, cloud service or tape', async () => {
  const { voice, toggle, got, mic, words, written, heard, pause } = voiceFixture();
  voice.allow(true);
  await toggle();
  const first = heard[0];
  assert.equal(first.cloud, false);
  first.onWords('  Aesel add   rain ', true);
  mic.samples('sound');
  pause();
  assert.deepEqual(words, ['Aesel add rain']);
  assert.equal(voice.interim(voice.wordsAt), 'Aesel add rain');
  assert.equal(voice.interim(voice.wordsAt + WORDS_MS), '');
  first.onWords('word '.repeat(30), false);
  assert.equal(voice.interim(voice.wordsAt).length, WORDS_CHARS + 1);
  assert.deepEqual(got, []);
  assert.deepEqual(written, []);
  await toggle();
  assert(first.signal.aborted);
  first.onWords('late words', true);
  assert.equal(words.length, 2);
  assert.equal(voice.interim(voice.wordsAt), '');
});

test('switching modes discards unfinished requests and requires a fresh press', async () => {
  const { voice, toggle, got, mic, heard, written, pause } = voiceFixture();
  voice.allow(true);
  voice.command('cloud');
  await toggle();
  assert(heard[0].cloud);
  mic.samples('audio');
  assert.deepEqual(written, ['audio']);
  heard[0].onWords('Easel make the', false);
  voice.command('captions');
  assert.equal(voice.on, false);
  await toggle();
  heard[0].onWords('Easel make the sky pink', true);
  heard[1].onWords('Aesel add rain', true);
  pause();
  assert.equal(heard[1].cloud, false);
  assert.deepEqual(got, ['wake']);
  assert.equal(voice.command('off'), 'Voice off');
});

test('grant loss, track loss, hiding and speech errors stop capture without resuming', async () => {
  for (const stop of [
    ({ voice }) => voice.allow(false),
    ({ mic }) => mic.ended(),
    ({ voice }) => voice.show(false),
    ({ heard }) => heard[0].onError('denied'),
  ]) {
    const f = voiceFixture();
    const { voice, toggle, got, pause, heard, calls, live } = f;
    voice.allow(true);
    voice.command('on');
    await toggle();
    heard[0].onWords('Aesel turn the', false);
    stop(f);
    voice.allow(true);
    voice.show(true);
    heard[0].onWords('Aesel turn the sky blue', true);
    pause();
    assert.equal(voice.on, false);
    assert.equal(voice.captionsOnly, true);
    assert.deepEqual(got, ['wake']);
    assert.deepEqual(calls, ['open', 'closed']);
    assert.deepEqual(live(), []);
  }
});

test('the mic stops after ten idle minutes and a fresh press defaults to captions', async () => {
  const { voice, toggle, calls, live } = voiceFixture();
  voice.allow(true);
  voice.command('on');
  await toggle();
  assert.equal(IDLE_MS, 600000);
  voice.heard();
  assert.deepEqual(live().map(t => t.ms), [IDLE_MS]);
  live()[0].fn();
  assert.deepEqual(calls, ['open', 'closed', 'idle']);
  assert.equal(voice.on, false);
  await toggle();
  assert(voice.captionsOnly);
  assert.equal(live().length, 1);
});
