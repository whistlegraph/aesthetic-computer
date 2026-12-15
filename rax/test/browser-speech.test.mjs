import assert from 'node:assert/strict';
import test from 'node:test';
import { setImmediate } from 'node:timers/promises';
import { recognizeSpeech } from '../browser-speech.mjs';

function setup(t, globals) {
  for (const [key, value] of Object.entries(globals)) {
    const old = Object.getOwnPropertyDescriptor(globalThis, key);
    Object.defineProperty(globalThis, key, { value, configurable: true });
    t.after(() => { if (old) Object.defineProperty(globalThis, key, old); else delete globalThis[key]; });
  }
  const controller = new AbortController();
  t.after(() => controller.abort());
  const events = [];
  const options = {
    track: {}, rate: 48000, signal: controller.signal, cloud: false,
    onReady: feed => events.push(feed || 'ready'),
    onWords: (line, final) => events.push([line, final]),
    onLoading: () => events.push('loading'),
    onError: reason => { events.push(reason); controller.abort(); },
  };
  return { events, options, controller };
}

test('installed speech runs locally on the existing track and emits only changed results', async t => {
  let active;
  class SpeechRecognition {
    static async available(options) {
      assert.deepEqual(options, { langs:['en-US'], processLocally:true });
      return 'available';
    }
    processLocally = false;
    start(track) { active = this; this.track = track; this.onstart(); }
    abort() { this.stopped = true; this.onend(); }
  }
  const { options, events, controller } = setup(t, { SpeechRecognition });
  await recognizeSpeech(options);
  assert.equal(active.track, options.track);
  assert.equal(active.processLocally, true);
  const result = (transcript, isFinal) => Object.assign([{ transcript }], { isFinal });
  const first = result('hello', true);
  active.onresult({ resultIndex:0, results:[first] });
  active.onresult({ resultIndex:1, results:[first, result('there', false)] });
  active.onresult({ resultIndex:1, results:[first, result('there', true)] });
  controller.abort();
  assert.equal(active.stopped, true);
  active.onresult({ resultIndex:0, results:[first] });
  assert.deepEqual(events, ['ready', ['hello', true], ['there', false], ['there', true]]);
});

test('stopping during a speech pack check prevents a late start', async t => {
  let resolve;
  class SpeechRecognition {
    static available() { return new Promise(yes => { resolve = yes; }); }
    constructor() { assert.fail('late start'); }
  }
  const { options, events, controller } = setup(t, { SpeechRecognition });
  const checking = recognizeSpeech(options);
  controller.abort();
  resolve('available');
  await checking;
  assert.deepEqual(events, []);
});

test('a prefixed browser service can start with explicit cloud selection and stops on denial', async t => {
  let active;
  class Service {
    start(track) { active = this; this.track = track; this.onstart(); }
    abort() { this.stopped = true; this.onend(); }
  }
  const { options, events } = setup(t, { webkitSpeechRecognition: Service });
  await recognizeSpeech({ ...options, cloud:true });
  assert.equal(active.track, options.track);
  active.onerror({ error:'not-allowed' });
  assert.equal(active.stopped, true);
  assert.deepEqual(events, ['ready', 'denied']);
});

test('without an installed pack, retry the local model only on demand and discard it on stop', async t => {
  let scripts = 0, serviceStarts = 0, model, rec;
  class Service {
    static available = async () => 'downloadable';
    start() { serviceStarts++; }
  }
  class Events extends EventTarget {
    on(type, fn) { this.addEventListener(type, e => fn(e.detail)); }
    emit(type, result) { this.dispatchEvent(new CustomEvent(type, { detail:{ result } })); }
  }
  class Model extends Events {
    constructor() { super(); model = this; }
    worker = Object.assign(new EventTarget(), { terminate() { this.ended = true; } });
    KaldiRecognizer = class extends Events {
      constructor(rate) { super(); rec = this; this.rate = rate; }
      acceptWaveformFloat(samples, rate) { this.input = { samples, rate }; }
    };
  }
  const document = {
    createElement: () => ({ remove() {} }),
    head: { append(script) {
      assert.match(script.integrity, /^sha384-/);
      if (++scripts === 1) script.onerror();
      else script.onload();
    } },
  };
  const { events, options } = setup(t, { SpeechRecognition:Service, document, Vosk:{ Model } });
  assert.equal(scripts, 0);
  await recognizeSpeech(options);
  await setImmediate();
  assert.deepEqual(events, ['loading', 'speech failed']);
  assert.equal(scripts, 1);
  const next = setup(t, {});
  await recognizeSpeech(next.options);
  await setImmediate();
  assert.equal(scripts, 2);
  assert.equal(serviceStarts, 0);
  model.emit('load', true);
  assert.equal(rec.rate, 48000);
  const [loading, feed] = next.events;
  assert.equal(loading, 'loading');
  const samples = new Float32Array([.25, -.25]);
  feed(samples);
  assert.deepEqual(rec.input, { samples, rate:48000 });
  rec.emit('partialresult', { partial:'hello' });
  rec.emit('partialresult', { partial:'hello' });
  rec.emit('result', { text:'hello there' });
  next.controller.abort();
  assert.equal(model.worker.ended, true);
  rec.emit('result', { text:'late' });
  assert.deepEqual(next.events.slice(2), [['hello', false], ['hello there', true]]);
});
