import { test } from 'node:test';
import assert from 'node:assert/strict';
import { ballCalls, ballHarmony } from '../ball-calls.mjs';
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
