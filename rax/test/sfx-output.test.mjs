import test from 'node:test';
import assert from 'node:assert/strict';
import { Sfx, StereoLimiter } from '../sfx.mjs';

const stereo = n => [new Float32Array(n), new Float32Array(n)];

test('quiet stereo survives the one-block delay exactly, including mono and the final tail', () => {
  const limiter = new StereoLimiter(48000), input = stereo(128), out = stereo(128);
  input[0][0] = 0.375; input[1][127] = -0.5;
  limiter.process(input, out);
  assert.deepEqual(out, stereo(128));
  limiter.process([input[0]], out);
  assert.deepEqual(out, input);
  limiter.process([], out);
  assert.deepEqual(out, [input[0], input[0]]);
  limiter.process([], out);
  assert.deepEqual(out, stereo(128));
});

test('overlapping peaks share one gain across both ears, including at consecutive block edges', () => {
  for (const size of [128, 512]) {
    const limiter = new StereoLimiter(44100), input = stereo(size), out = stereo(size);
    let heard = 0;
    for (let block = 0; block < 160; block++) {
      for (let i = 0; i < size; i++) {
        const level = block % 3 === 0 ? 0.01 : i === 0 || i === size - 1 ? 3.4e38 : 23;
        input[0][i] = level * Math.cos(i); input[1][i] = -input[0][i] / 2;
      }
      limiter.process(input, out);
      for (let i = 0; i < size; i++) {
        assert.ok(Math.abs(out[0][i]) <= Math.fround(0.8));
        assert.ok(Math.abs(out[1][i] + out[0][i] / 2) < 1e-7);
        heard = Math.max(heard, Math.abs(out[0][i]));
      }
    }
    assert.ok(heard > 0.79);
  }
});

test('a nonfinite sample is silent without poisoning its other ear or the following frames', () => {
  const limiter = new StereoLimiter(48000), input = stereo(128), out = stereo(128);
  input[0].set([NaN, Infinity, -Infinity, 0.25]);
  input[1].fill(0.125);
  assert.equal(limiter.process(input, out), 3);
  limiter.process([], out);
  assert.deepEqual([...out[0].slice(0, 4)], [0, 0, 0, 0.25]);
  assert.deepEqual(out[1], input[1]);
});

test('the audio clock fades stalled simulation frames to zero and parking prevents a fresh wake', async () => {
  let open = true;
  const sfx = new Sfx({ audible: () => open }), events = [];
  sfx.audio = { state: 'running', currentTime: 3, resume() { assert.fail('parked context resumed'); } };
  sfx.output = { gain: {
    cancelAndHoldAtTime: t => events.push(['hold', t]),
    setValueAtTime: (v, t) => events.push(['set', v, t]),
    linearRampToValueAtTime: (v, t) => events.push(['ramp', v, t]),
  } };
  sfx.frame();
  assert.deepEqual(events.at(-1), ['ramp', 0, 3.52]);
  sfx.audio.currentTime = 3.05; sfx.frame();
  assert.equal(events.length, 4);
  sfx.audio.currentTime = 3.2; sfx.frame();
  assert.deepEqual(events.at(-1), ['ramp', 0, 3.72]);
  open = false;
  sfx.quiet();
  assert.deepEqual(events.at(-1), ['ramp', 0, 3.22]);
  sfx.audio.state = 'suspended';
  await sfx.wake();
  assert.equal(sfx.ready, false);
});

test('reconnecting plays one quiet sine, with no overlap or repeated notes during retries', () => {
  const sfx = new Sfx(), notes = [];
  sfx.audio = { state: 'running', currentTime: 0 };
  sfx.voice = (hz, duration, options) => notes.push({ hz, duration, ...options });
  for (const age of [0, .01, .02, 0]) sfx.down(age);
  assert.equal(notes.length, 0, 'brief dropout');
  sfx.down(.04);
  assert.equal(notes.length, 1);
  const note = notes[0];
  assert.equal(note.type, 'sine');
  assert.ok(!note.slide && note.volume <= .01 && note.attack >= .1 && note.duration < 1.5);
  sfx.down(0);
  sfx.audio.currentTime = .4;
  sfx.down(.05);
  assert.equal(notes.length, 1, 'the previous note is still fading');
  sfx.audio.currentTime = 30;
  sfx.down(1);
  assert.equal(notes.length, 1, 'still offline');
  sfx.down(0);
  sfx.down(.04);
  assert.equal(notes.length, 2, 'a later outage can sound again');
});

test('the audible heartbeat ducks radio and air on the same two strokes and returns both to unity', () => {
  const room = new Sfx(), tones = [];
  room.audio = {state:'running', currentTime:3};
  function bus() {
    const events = [];
    return {events, gain:{cancelAndHoldAtTime(){}, linearRampToValueAtTime:(v,t)=>events.push([v,t])}};
  }
  room.pulseMusic = bus(); room.pulseAir = bus();
  room.voice = (hz, duration, envelope) => tones.push(envelope);
  room.vitals(true,false,68);
  assert.equal(tones.length,3);
  assert(tones[2].at > .09);
  const {events} = room.pulseMusic;
  assert(events[0][0] < room.pulseAir.events[0][0]);
  assert(events[2][0] < events[1][0]);
  assert(Math.abs(events[2][1] - (3 + tones[2].at + .012)) < 1e-6);
  for (const bus of [room.pulseMusic,room.pulseAir]) assert.equal(bus.events.at(-1)[0],1);
  room.audio.state = 'suspended';
  room.vitals(true,false,120);
  assert.equal(tones.length,3);
});

test('each faster heartbeat has a sharper attack, faster pitch sweep and shorter tail', () => {
  const room = new Sfx(), tones = [];
  room.audio = {state:'running', currentTime:0};
  room.pulseMusic = room.pulseAir = {gain:{cancelAndHoldAtTime(){}, linearRampToValueAtTime(){}}};
  room.voice = (hz, duration, envelope) => tones.push({hz, duration, ...envelope});
  let last;
  for (const bpm of [66, 105, 150, 204]) {
    room.vitals(true, false, bpm);
    const [lub, edge, dub] = tones.splice(0);
    if (last) {
      assert.ok(lub.attack < last.lub.attack && lub.duration < last.lub.duration);
      assert.ok(lub.hz > last.lub.hz && lub.sweep < last.lub.sweep && lub.slide < last.lub.slide);
      assert.ok(edge.volume > last.edge.volume && dub.at < last.dub.at);
    }
    assert.ok(dub.at + dub.duration < 60/bpm);
    last = {lub, edge, dub};
  }
  room.vitals(true, true, 0);
  assert.equal(tones.length, 0);
});

test('the three falling notes at death rise back up on landing', () => {
  const sfx = new Sfx(), notes = [];
  sfx.audio = {state:'running', currentTime:0};
  sfx.voice = (hz, duration, cue) => notes.push({hz, ...cue});
  sfx.vitals(false, false, 0, null, 'flatline');
  const down = notes.splice(0);
  sfx.landingBoom(null);
  const up = notes.slice(1); // The bounce precedes the three notes.
  assert.equal(down.length, 3);
  assert.ok(down[0].hz > down[1].hz && down[1].hz > down[2].hz);
  assert.deepEqual(up.map(n => Math.round(n.hz * n.slide)), down.map(n => n.hz).reverse());
  for (const cue of [...down, ...notes]) assert.ok(cue.type === 'sine' && cue.attack >= .02);
});

test('the bead sounds twice per shake and stays quiet at rest',()=>{
  const sfx=new Sfx(), taps=[];
  sfx.audio={state:'running',currentTime:1};
  sfx.wet=(_,time)=>taps.push(time);
  sfx.canRattle(0);
  assert.deepEqual(taps,[]);
  sfx.canRattle(.8);
  sfx.canRattle(.8);
  assert.deepEqual(taps,[1,1.043]);
  sfx.audio.currentTime=1.25;
  sfx.canRattle(.8);
  assert.equal(taps.length,4);
});
