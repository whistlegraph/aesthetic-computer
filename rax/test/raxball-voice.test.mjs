import { test } from 'node:test';
import assert from 'node:assert/strict';
import { SERVE } from '../bowl-soccer.mjs';
import { ballBuffer, ballCalls, ballHarmony } from '../ball-calls.mjs';
import { ballCommentary, raxballVoice } from '../raxball-voice.mjs';

test('only fixed calls and verified players render, once across concurrent listeners', async () => {
  const texts = [];
  const bank = raxballVoice(async text => { texts.push(text); return { mp3: text }; });
  for (const key of ['win-nofo', 'has-nofo', 'constructor', 'other']) assert.equal(bank.get(key), undefined);
  for (const handle of [null, '', 'make a call', 'a/b', '1'.repeat(17)]) assert.equal(bank.winner(handle), undefined);
  const key = bank.winner('the.cat_1');
  assert.equal(bank.winner('the.cat_1'), key);
  const clips = await Promise.all([bank.get(key), bank.get(key), bank.get('goal'), bank.get('goal')]);
  assert.equal(clips[0], clips[1]);
  assert.equal(clips[2], clips[3]);
  assert.deepEqual(texts, ['the cat 1 wins.', 'Goal!']);
});

function match({ latency = 0, clips = {} } = {}) {
  const slots = [];
  let busy = false;
  const sfx = { audio: {currentTime:0}, ready: true, limiter: {}, masterVolume: {gain: {value: 1}},
    clock: () => 100000 + sfx.audio.currentTime * 1000,
    speakerTime: () => sfx.audio.currentTime - latency,
    speech({key, duration}, at, {spatial, when, volume, refDistance}) {
      assert.equal(spatial, true);
      assert.equal(at, SERVE);
      assert.equal(refDistance, 6);
      assert.ok(volume > 0 && volume < .4);
      assert.ok(when >= sfx.audio.currentTime);
      const slot = {key, when, end:when + duration};
      assert.ok(slots.every(s => s.end <= when));
      slots.push(slot);
      // Simulate a delayed onended callback, even after the audio has finished.
      return { time: () => 0, stop: () => {
        assert.ok(when > sfx.audio.currentTime);
        slots.splice(slots.indexOf(slot), 1);
      }};
    } };
  const calls = ballCalls(sfx, key => clips[key] ?? {buffer: {key, duration: key.startsWith('has-') ? 1.6 : .8}}, () => !busy);
  function send(panels, now = 0, blocked = false, tick = null, rate = 1) {
    busy = blocked;
    sfx.audio.currentTime = now / 1000;
    calls(panels, now, tick, rate);
  }
  return { slots, sfx, send, heard: () => slots.map(s => s.key) };
}

test('serve follows room ticks and speaker latency even without another packet', () => {
  for (const latency of [.01, .12]) {
    const {send, slots, heard} = match({latency});
    send({phase:'ready'}, 0);
    send({phase:'countdown',cue:'open',startedAt:600}, 1200, false, 612);
    assert.deepEqual(heard(), ['ready','set','go']);
    assert.ok(Math.abs(slots[1].when + latency - 2.5) < 1e-6);
    assert.ok(Math.abs(slots[2].when + latency - 4) < 1e-6);
    send({phase:'pop',cue:'pop'}, 4300);
    send({phase:'drop',cue:'net',winnerCall:'win-nofo'}, 4500);
    send({phase:'scored',cue:'goal',winnerCall:'win-nofo'}, 5120);
    send({phase:'ready'}, 7520);
    assert.deepEqual(heard(), ['ready','set','go','goal','win-nofo','reset']);
  }
});

test('a queued open uses server UTC even when old snapshots hide the delay', () => {
  const {send, heard, slots} = match({latency:.05});
  send({phase:'countdown', cue:'open', startedAt:60, cueAt:100000}, 900, false, 61);
  assert.deepEqual(heard(), ['set','go']);
  assert.ok(Math.abs(slots[1].when + .05 - (3 - 1/60)) < .001);
  send({phase:'pop', cue:'pop', cueAt:102983}, 4100);
  send({phase:'play',lastTouch:1,possessionCall:'has-nofo',cueAt:104100}, 8100);
  assert.deepEqual(heard(), ['set','go']);
});

test('chat starting during the count releases future slots, leaving Go on launch', () => {
  const {send, heard} = match();
  send({phase:'countdown',cue:'open'}, 0);
  send({phase:'countdown'}, 1100, true);
  send({phase:'pop',cue:'pop'}, 3000);
  assert.deepEqual(heard(), ['ready','go']);
});

test('no stale countdown after mute, replay, late arrival or a new socket', () => {
  const {send, sfx, heard} = match();
  sfx.masterVolume.gain.value = 0;
  send({phase:'countdown',cue:'open'}, 0);
  sfx.masterVolume.gain.value = 1;
  send({phase:'pop',cue:'pop'}, 3000);
  send({phase:'drop',cue:'net'}, 4000, true);
  send(null, 4100);
  send({phase:'ready'}, 6000);
  send({phase:'countdown',cue:'open'}, 7000);
  send(null, 7400);
  send({phase:'play'}, 10000);
  send({phase:'drop',cue:'net'}, 11000);
  send({phase:'scored',cue:'goal'}, 11620);
  send({phase:'ready'}, 12200);
  assert.deepEqual(heard(), ['go','ready','goal','reset']);
});

test('the bright arpeggio follows the words and keeps their last 50 milliseconds intact', () => {
  const rate = 24000;
  const original = Float32Array.from({length:rate}, (_,i) => .25 * Math.sin(2*Math.PI*117*i/rate));
  const pitches = [220,277.18,329.63,440,369.99];
  for (const [key, expected] of Object.entries({'bop-nofo-jeffrey':[1,2,3], ready:[0], set:[1], go:[2], goal:[3], 'win-nofo':[2,3], 'has-nofo':[2,4,1,2], reset:[0]})) {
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
    assert.deepEqual(pitches, [64,69]);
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

test('a stalled client skips missed beats and corrects an early launch without chopping Ready', () => {
  const {send, heard, slots} = match();
  send({phase:'countdown',cue:'open'}, 0);
  send({phase:'pop',cue:'pop'}, 180);
  assert.deepEqual(heard(), ['ready','go']);
  assert.ok(slots[1].when < 1);
  send({phase:'countdown',cue:'open',startedAt:100}, 5800, false, 268);
  assert.deepEqual(heard(), ['ready','go','go']);
  assert.equal(slots[2].when, 6);
});

test('a short Ready fits after Reset without moving Set or Go on a fast re-serve', () => {
  const {send,heard,slots} = match({latency:.075,clips:{
    reset:{buffer:{key:'reset',duration:.51}}, ready:{buffer:{key:'ready',duration:.51}},
  }});
  send({phase:'scored'},0);
  send({phase:'ready'},100);
  send({phase:'countdown',cue:'open'},135);
  assert.deepEqual(heard(),['reset','ready','set','go']);
  assert.ok(Math.abs(slots[2].when-1.56)<.001);
  assert.ok(Math.abs(slots[3].when-3.06)<.001);
});

test('a late winner cannot stall reset or start after a new serve', () => {
  const {send, heard} = match({clips:{'win-nofo':{}}});
  send({phase:'drop',cue:'net',winnerCall:'win-nofo'}, 1000);
  send({phase:'scored',cue:'goal',winnerCall:'win-nofo'}, 1620);
  send({phase:'ready'}, 4020);
  send({phase:'countdown',cue:'open'}, 4200);
  assert.deepEqual(heard(), ['goal','reset','set','go']);
});

test('one cached call per holder, ignoring deflections, repeat kicks, guests and rapid changes', async () => {
  const lines = [];
  const bank = raxballVoice(async text => { lines.push(text); return { mp3:text }; });
  const call = ballCommentary(bank, 60);
  function touch(tick, handle, seat = 0, kick = false) {
    const panels = { phase:'play', lastTouch:seat, cue:kick ? 'kick' : null };
    call(panels, {[seat]:{handle}}, tick);
    return panels.possessionCall;
  }
  assert.equal(bank.possession('some sentence'), undefined);
  assert.equal(touch(0,'nofo',1,true), undefined);
  assert.equal(touch(12,'jeffrey',0,true), undefined);
  assert.equal(touch(35,'jeffrey'), undefined);
  assert.equal(touch(36,'jeffrey'), 'has-jeffrey');
  assert.equal(touch(60,'nofo',1,true), undefined);
  assert.equal(touch(84,'nofo',1), undefined);
  assert.equal(touch(420,null,1,true), undefined);
  assert.equal(touch(445,null,1), undefined);
  assert.equal(touch(450,'jeffrey',0,true), undefined);
  assert.equal(touch(474,'jeffrey'), 'has-jeffrey');
  assert.equal(touch(900,'jeffrey',0,true), undefined);
  assert.equal(touch(924,'jeffrey'), undefined);
  assert.equal((await bank.get('has-jeffrey')).mp3,'jeffrey has the ball!');
  assert.deepEqual(lines, ['jeffrey has the ball!']);
});

test('commentary waits its turn, expires on a pass, and never queues behind a goal', () => {
  const {send,heard} = match();
  const has = {phase:'play',lastTouch:0,possessionCall:'has-nofo'};
  send(has, 0);
  send({phase:'play',lastTouch:0,cue:'kick'}, 500);
  send(has, 6000, true);
  send({phase:'play',lastTouch:1}, 6100);
  send(has, 12000, true);
  send({phase:'play',lastTouch:0}, 15100);
  send(has, 24000, true);
  send({phase:'drop',cue:'net',winnerCall:'win-nofo'}, 24200);
  send({phase:'scored',cue:'goal',winnerCall:'win-nofo'}, 24820);
  assert.deepEqual(heard(), ['has-nofo','goal','win-nofo']);
});

test('one sung bop per burst, cached by both handles, with no stale calls after a goal', async () => {
  const lines = [];
  const voice = raxballVoice(async text => { lines.push(text); return {mp3:text}; });
  const call = ballCommentary(voice,60);
  const members = [{handle:'nofo'},{handle:'jeffrey'}];
  const {send, heard} = match();
  const hit = tick => {
    const p = {phase:'play',bop:{attacker:1,target:0},lastTouch:1};
    call(p,members,tick);
    send(p,tick*1000/60);
    return p.bopCall;
  };
  assert.equal(voice.get('bop-jeffrey-nofo'),undefined);
  assert.equal(hit(0),'bop-jeffrey-nofo');
  assert.equal(hit(52),undefined);
  assert.equal(hit(104),undefined);
  assert.equal(hit(180),'bop-jeffrey-nofo');
  assert.equal((await voice.get('bop-jeffrey-nofo')).mp3,'jeffrey bopped nofo!');
  assert.deepEqual(lines,['jeffrey bopped nofo!']);
  assert.equal(voice.bop('nofo',null),'bop');
  assert.equal(voice.bop('a/b','jeffrey'),'bop');
  send({phase:'play',bopCall:'bop',cueAt:100000},4100);
  send({phase:'drop',cue:'net'},4300);
  assert.deepEqual(heard(),['bop-jeffrey-nofo','bop-jeffrey-nofo','goal']);
});
