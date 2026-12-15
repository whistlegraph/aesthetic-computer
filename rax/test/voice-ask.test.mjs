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

test('voice stays off until asked, is the keeper\'s alone, and listens through the Mac app where it can', () => {
  const store = new Map(), always = [];
  const storage = { getItem: k => store.get(k) ?? null, setItem: (k, v) => store.set(k, v), removeItem: k => store.delete(k) };
  const native = { hearAlways: on => always.push(on) };
  const voice = new VoiceAsk({ listener: new WakeListener(), native, storage });
  assert.equal(voice.on, false);
  assert.match(voice.command(''), /keeper/);
  assert.equal(voice.on, false);
  assert.match(voice.command('cloud'), /keeper/);
  assert.equal(store.size, 0);
  voice.allow(true);
  assert.equal(voice.on, false);
  voice.command('on');
  assert.equal(voice.on, true);
  assert.equal(store.get('rax:voice'), 'on');
  assert.equal(always.at(-1), true);
  voice.show(false);
  assert.equal(always.at(-1), false);
  voice.show(true);
  assert.equal(voice.command('off'), 'Voice off');
  assert.equal(always.at(-1), false);
  assert.equal(store.has('rax:voice'), false);
});

test('a browser that cannot hear on the device waits for /voice cloud', async () => {
  const started = [];
  class Recognition { start() { started.push(this); } abort() {} }
  globalThis.SpeechRecognition = Recognition;
  try {
    const voice = new VoiceAsk({ listener: new WakeListener(), storage: null });
    voice.allow(true);
    voice.command('on');
    await new Promise(r => setImmediate(r));
    assert.equal(started.length, 0);
    assert.match(voice.hint, /cloud/);
    voice.command('cloud');
    await new Promise(r => setImmediate(r));
    assert.equal(started.length, 1);
    assert.equal(started[0].continuous, true);
    voice.command('off');
  } finally { delete globalThis.SpeechRecognition; }
});

test('an on-device recogniser is asked to hear on the device', async () => {
  const started = [];
  class Recognition {
    processLocally = false;
    static available = async ({ processLocally }) => processLocally ? 'available' : 'unavailable';
    start() { started.push(this); }
    abort() {}
  }
  globalThis.SpeechRecognition = Recognition;
  try {
    const voice = new VoiceAsk({ listener: new WakeListener(), storage: null });
    voice.allow(true);
    voice.command('on');
    await new Promise(r => setImmediate(r));
    assert.equal(started.length, 1);
    assert.equal(started[0].processLocally, true);
    voice.command('off');
  } finally { delete globalThis.SpeechRecognition; }
});

test('listening ends by itself after IDLE_MS without the name, and /voice brings it back', () => {
  const timers = [], always = [], idle = [];
  const fake = { setTimeout: (fn, ms) => { const t = { fn, ms, live: true }; timers.push(t); return t; }, clearTimeout: t => { if (t) t.live = false; } };
  const live = () => timers.filter(t => t.live);
  const voice = new VoiceAsk({ listener: new WakeListener(), native: { hearAlways: on => always.push(on) }, storage: null, timers: fake, onIdle: () => idle.push('idle') });
  assert.equal(IDLE_MS, 10 * 60 * 1000);
  voice.allow(true);
  voice.command('on');
  assert.deepEqual(live().map(t => t.ms), [IDLE_MS]);
  voice.heard(); // ("aesel", or an ask sent: the wait starts again)
  assert.equal(live().length, 1);
  voice.show(false); // (hidden: nothing listens, nothing counts)
  assert.equal(live().length, 0);
  voice.show(true);
  const [due] = live();
  due.live = false;
  due.fn();
  assert.deepEqual(idle, ['idle']);
  assert.equal(voice.on, false);
  assert.equal(always.at(-1), false);
  assert.equal(live().length, 0);
  assert.match(voice.command(''), /^Voice on/);
  assert.equal(voice.on, true);
  assert.equal(live().length, 1);
});

test('the words being heard are kept for the HUD while fresh, tail only, and only while listening', () => {
  const store = new Map([['rax:voice', 'on']]);
  const storage = { getItem: k => store.get(k) ?? null, setItem: (k, v) => store.set(k, v), removeItem: k => store.delete(k) };
  const voice = new VoiceAsk({ listener: new WakeListener(), native: { hearAlways() {} }, storage });
  voice.caption({ text: 'not yet listening' });
  assert.equal(voice.interim(performance.now()), '');
  voice.allow(true);
  voice.caption({ text: '  so   what about  ' });
  const at = voice.wordsAt;
  assert.equal(voice.interim(at), 'so what about');
  assert.equal(voice.interim(at + WORDS_MS), '');
  voice.caption({ text: 'word '.repeat(30) });
  assert.equal(voice.interim(voice.wordsAt).length, WORDS_CHARS + 1);
  voice.command('off');
  assert.equal(voice.interim(voice.wordsAt), '');
});

test('grant loss discards a partial request and its words before another session starts', () => {
  const { listener, got, pause } = setup();
  const voice = new VoiceAsk({ listener, native: { hearAlways() {} }, storage: null });
  voice.allow(true);
  voice.command('on');
  voice.caption({ text: 'easel open the' });
  voice.allow(false);
  voice.caption({ text: 'easel open the door', final: true });
  pause();
  voice.allow(true);
  assert.equal(voice.interim(performance.now()), '');
  assert.deepEqual(got, ['wake']);
  voice.command('off');
});

test('an aborted browser recogniser cannot deliver or finish speech after revocation', async () => {
  const { listener, got, pause } = setup();
  class Recognition { start() {} abort() { this.onend(); } }
  globalThis.SpeechRecognition = Recognition;
  const voice = new VoiceAsk({ listener, storage: null });
  try {
    voice.allow(true);
    voice.command('cloud');
    const old = voice.rec;
    old.onresult({ results: [[{ transcript: 'easel turn the' }]] });
    voice.allow(false);
    voice.allow(true);
    old.onresult({ results: [[{ transcript: 'easel turn the sky pink' }]] });
    old.onend();
    pause();
    assert.equal(voice.interim(performance.now()), '');
    assert.deepEqual(got, ['wake']);
  } finally { voice.command('off'); delete globalThis.SpeechRecognition; }
});

test('captions show spoken requests without arming the listener or saving the mode', () => {
  const { listener, got, pause } = setup();
  const words = [], recording = [], stored = new Map();
  const storage = { getItem: k => stored.get(k), setItem: (k, v) => stored.set(k, v), removeItem: k => stored.delete(k) };
  const voice = new VoiceAsk({ listener, native: { hearAlways() {} }, storage,
    onWords: w => words.push(w), onChange: (on, captions) => recording.push(on && !captions) });
  voice.allow(true);
  voice.command('captions');
  voice.caption({text:'Aesel add rain', final:true});
  pause();
  assert.deepEqual(words, ['Aesel add rain']);
  assert.deepEqual(got, []);
  assert(!recording.some(Boolean));
  assert(!stored.has('rax:voice'));
  voice.command('on');
  assert.equal(recording.at(-1), true);
  voice.caption({text:'Aesel make the'});
  voice.command('captions');
  pause();
  assert.deepEqual(got, ['wake']);
  assert.equal(recording.at(-1), false);
  voice.command('');
  assert.equal(voice.on, false);
});

test('an old cloud preference cannot start a remote recogniser for captions', async () => {
  class Recognition { start() { assert.fail('cloud started'); } }
  globalThis.SpeechRecognition = Recognition;
  const voice = new VoiceAsk({ listener: new WakeListener(), storage: {getItem:k=>k==='rax:voice-cloud'?'1':null} });
  try {
    voice.allow(true);
    voice.command('captions');
    await new Promise(resolve=>setImmediate(resolve));
    assert.equal(voice.rec,null);
    assert.equal(voice.hint,'no local captions');
  } finally { voice.command('off'); delete globalThis.SpeechRecognition; }
});
