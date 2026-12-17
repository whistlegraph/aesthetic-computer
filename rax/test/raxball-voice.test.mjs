import { test } from 'node:test';
import assert from 'node:assert/strict';
import { ballBuffer, ballCalls, ballHarmony } from '../ball-calls.mjs';
import { raxballVoice } from '../raxball-voice.mjs';

test('only fixed calls and actual winners render, once across concurrent listeners', async () => {
  const texts = [];
  const bank = raxballVoice(async text => { texts.push(text); return { mp3: text }; });
  for (const key of ['win-nofo', 'constructor', 'other']) assert.equal(bank.get(key), undefined);
  for (const handle of [null, '', 'make a call', 'a/b', '1'.repeat(17)]) assert.equal(bank.winner(handle), undefined);
  const key = bank.winner('the.cat_1');
  assert.equal(bank.winner('the.cat_1'), key);
  const clips = await Promise.all([bank.get(key), bank.get(key), bank.get('goal'), bank.get('goal')]);
  assert.equal(clips[0], clips[1]);
  assert.equal(clips[2], clips[3]);
  assert.deepEqual(texts, ['the cat 1 wins.', 'Goal!']);
});

function match() {
  const heard = [];
  let done = true;
  const sfx = { audio: {}, ready: true, limiter: {}, masterVolume: {gain: {value: 1}},
    speech(buffer, at, options) {
      assert.equal(done, true);
      assert.equal(options.spatial, false);
      heard.push(buffer);
      done = false;
      return { time: () => done ? -1 : 0 };
    } };
  const send = ballCalls(sfx, key => ({buffer: key}));
  return { heard, sfx, finish: () => { done = true; }, send };
}

test('short countdown and score, no overlap even with a fast goal or delayed winner', () => {
  const {send, finish, heard} = match();
  send({phase:'ready'}, 0);
  assert.deepEqual(heard, []);
  send({phase:'countdown',cue:'open'}, 100);
  finish();
  send({phase:'countdown'}, 1599);
  assert.deepEqual(heard, ['ready']);
  send({phase:'countdown'}, 1600);
  finish();
  send({phase:'pop', cue:'pop'}, 3100);
  send({phase:'play',cue:'kick'}, 3300);
  send({phase:'drop',cue:'net',winnerCall:'win-nofo'}, 3400);
  finish();
  send({phase:'close'}, 3800);
  send({phase:'scored',cue:'goal',winnerCall:'win-nofo'}, 4020);
  finish();
  send({phase:'scored'}, 4300);
  send({phase:'ready'}, 6420);
  finish();
  send({phase:'ready'}, 6920);
  send({phase:'ready'}, 7420);
  assert.deepEqual(heard, ['ready','set','go','goal','win-nofo','reset']);
});

test('no stale countdown after mute, replay, late arrival or a new socket', () => {
  const {send, sfx, heard, finish} = match();
  sfx.masterVolume.gain.value = 0;
  send({phase:'countdown',cue:'open'}, 0);
  sfx.masterVolume.gain.value = 1;
  send({phase:'pop',cue:'pop'}, 3000);
  finish();
  send({phase:'drop',cue:'net'}, 4000, true);
  send(null);
  send({phase:'ready'}, 6000);
  send({phase:'play'}, 10000);
  send({phase:'drop',cue:'net'}, 11000);
  finish();
  send({phase:'scored',cue:'goal'}, 11620);
  send({phase:'ready'}, 12200);
  assert.deepEqual(heard, ['go','goal','reset']);
});

test('the low triad follows the words and keeps their last 50 milliseconds intact', () => {
  const rate = 24000;
  const original = Float32Array.from({length:rate}, (_,i) => .25 * Math.sin(2*Math.PI*117*i/rate));
  const pitches = [146.83,185,220,293.66];
  for (const [key, expected] of Object.entries({ready:[0], set:[1], go:[2], goal:[3], 'win-nofo':[2,1], reset:[0]})) {
    const samples = original.slice();
    ballHarmony(key, samples, expected.map((_,i) => i/expected.length), rate);
    expected.forEach((note, i) => {
      const start = i*rate/expected.length, end = start + rate/expected.length;
      const vowel = samples.subarray(start+480,end-1680);
      const levels = pitches.map(hz => {
        const amp = f => vowel.reduce((sum,x,j) => sum + x*f(2*Math.PI*hz*j/rate), 0);
        return Math.hypot(amp(Math.sin),amp(Math.cos));
      });
      assert.equal(levels.indexOf(Math.max(...levels)), note, key);
      assert.deepEqual(samples.subarray(end-1200,end), original.subarray(end-1200,end));
    });
  }
});

test('AesthetiVox sings bright short vowels and preserves attacks, endings and the original on worker failure', async () => {
  const rate = 24000, starts = [0, .25];
  const source = Float32Array.from({length: 12000}, (_, i) => {
    const t = i / rate;
    // Bright harmonics obscure the voiced part until filtered for detection.
    return .032 * Math.sin(2*Math.PI*180*t) + .04 * Math.sin(2*Math.PI*4100*t);
  });
  const original = { Worker: globalThis.Worker, OfflineAudioContext: globalThis.OfflineAudioContext };
  const pitches = [];
  let fail = false;
  globalThis.OfflineAudioContext = class {
    createBuffer() {
      const pcm = new Float32Array(source.length);
      return { copyToChannel: take => pcm.set(take), getChannelData: () => pcm };
    }
    async decodeAudioData() {
      const pcm = source.slice();
      return { getChannelData: () => pcm };
    }
  };
  globalThis.Worker = class {
    constructor(url) { assert.ok(url.pathname.endsWith('/aesthetivox-worker.mjs')); }
    postMessage({midi,id}) {
      pitches.push(midi);
      this.onmessage({data: fail && id === 1 ? {error:'no note'} : {samples:new Float32Array(6000).fill(.04)}});
    }
    terminate() {}
  };
  try {
    let decoded;
    const play = async () => (await ballBuffer('win-nofo', {mp3:'MQ==',starts},
      new AbortController().signal, audio => { decoded = audio.getChannelData(0); })).getChannelData(0);
    const sung = await play();
    assert.deepEqual(pitches, [57,54]);
    assert.deepEqual(decoded, source);
    for (const i of [0,6000]) {
      assert.deepEqual(sung.slice(i,i+240), source.slice(i,i+240));
      assert.notDeepEqual(sung.slice(i+240,i+4800), source.slice(i+240,i+4800));
      assert.deepEqual(sung.slice(i+4800,i+6000), source.slice(i+4800,i+6000));
    }
    fail = true;
    const expected = source.slice();
    ballHarmony('win-nofo', expected, starts, rate);
    assert.deepEqual(await play(), expected);
  } finally {
    for (const [key,value] of Object.entries(original)) {
      if (value === undefined) delete globalThis[key];
      else globalThis[key] = value;
    }
  }
});

test('a stalled client finishes a started countdown when game packets arrive together', () => {
  const {send, finish, heard} = match();
  send({phase:'countdown',cue:'open'}, 0);
  send({phase:'pop',cue:'pop'}, 180);
  finish();
  send({phase:'drop',cue:'net'}, 4800);
  send({phase:'scored',cue:'goal',winnerCall:'win-nofo'}, 4900);
  for (const t of [5800,6800,7800,9300]) {
    finish();
    send({phase:'ready'}, t);
  }
  assert.deepEqual(heard, ['ready','set','go','goal','win-nofo','reset']);
});
