import test from 'node:test';
import assert from 'node:assert/strict';
import { chatSong } from '../vox-song.mjs';
import { Sfx } from '../sfx.mjs';
import { voxWordAt } from '../../system/public/aesthetic.computer/lib/vox.mjs';

const rate = 24000;
const words = [
  { w:'fly', s:.04, e:.24, starts:[.04, .08, .15] },
  { w:'over', s:.28, e:.60 },
  { w:'here!', s:.66, e:.90 },
];
const close = (a,b) => assert.ok(Math.abs(a - b) < 1e-6, a + ' vs ' + b);

function recording(t, fail) {
  const original = { Worker:globalThis.Worker, OfflineAudioContext:globalThis.OfflineAudioContext };
  t.after(() => {
    for (const [key,value] of Object.entries(original)) {
      if (value === undefined) delete globalThis[key];
      else globalThis[key] = value;
    }
  });
  const source = Float32Array.from({length:rate}, (_, i) => .1 * Math.sin(2 * Math.PI * 175 * i / rate));
  const calls = [], stopped = [];
  globalThis.Worker = class {
    constructor(url) { assert.ok(url.pathname.endsWith('/aesthetivox-worker.mjs')); }
    postMessage({id,midi,pcm,milliseconds}) {
      calls.push({id,midi,pcm,milliseconds});
      if (id === fail) return this.onmessage({data:{error:'note failed'}});
      const samples = new Float32Array(milliseconds * 24).fill(.08);
      this.onmessage({data:{samples}});
    }
    terminate() { stopped.push(this); }
  };
  globalThis.OfflineAudioContext = class {
    constructor(channels, length, hz) { assert.deepEqual([channels,length,hz], [1,1,rate]); }
    async decodeAudioData() { return { getChannelData:() => source, duration:1 }; }
    createBuffer(channels,length,hz) {
      const pcm = new Float32Array(length);
      return { getChannelData:() => pcm, duration:length / hz };
    }
  };
  const sing = singer => chatSong(null, {words}, () => new ArrayBuffer(1), singer);
  return { calls, stopped, source, sing };
}

test('both registers sing the bowl scale and retime only vowels, including the letter clock', async t => {
  const { calls, stopped, source, sing } = recording(t);
  const original = source.slice();
  for (const singer of ['cheese','jeffrey']) {
    const { buffer, sourceTime } = await sing(singer);
    const pcm = buffer.getChannelData(0);
    assert.deepEqual(calls.splice(0).map(c => c.midi), singer === 'cheese' ? [59,64,67] : [47,52,55]);
    // Word attacks at 0, 2 and 5 sixteenths after the pickup.
    for (const [i, at] of [.04, .29, .665].entries()) {
      close(sourceTime(at), words[i].s);
      assert.equal(voxWordAt(words, sourceTime(at - .001)), i - 1);
      assert.equal(voxWordAt(words, sourceTime(at + .001)), i);
      const inAt = Math.round(words[i].s * rate), outAt = Math.round(at * rate);
      assert.deepEqual(pcm.slice(outAt, outAt + 240), original.slice(inAt, inAt + 240));
      assert.notDeepEqual(pcm.slice(outAt + 240, outAt + 960), original.slice(inAt + 240, inAt + 960));
    }
    // The first vowel grew from 140 to 150 ms. Its consonants and the
    // pause before “over” keep their exact samples.
    close(sourceTime(.05 + .1 * 150/140), words[0].starts[2]);
    assert.deepEqual(pcm.slice(4800, 6960), original.slice(4560, 6720));
    assert.deepEqual(pcm.slice(-3600), original.slice(-3600));
    close(sourceTime(buffer.duration), 1);
    assert.deepEqual(source, original);
  }
  assert.equal(stopped.length, 2);
});

test('a failed second note returns the entire unmodified take and its original timings', async t => {
  const { sing, source, calls, stopped } = recording(t, 1);
  const original = source.slice();
  const take = await sing('cheese');
  assert.equal(take.sourceTime, undefined);
  assert.deepEqual(take.buffer.getChannelData(0), original);
  assert.equal(calls.length, 2);
  assert.equal(stopped.length, 1);
  source.fill(0);
  assert.equal((await sing('jeffrey')).sourceTime, undefined);
  assert.equal(calls.length, 2, 'silence never starts a note');
});

test('a stalled singer releases its worker and plays the decoded speech without another fetch', async t => {
  const { sing, source, stopped } = recording(t);
  const deadline = new AbortController();
  t.mock.method(AbortSignal, 'timeout', ms => {
    assert.ok(ms > 0 && ms <= 1500);
    return deadline.signal;
  });
  t.mock.method(Worker.prototype, 'postMessage', () => deadline.abort());
  const take = await sing('jeffrey');
  assert.equal(take.buffer.getChannelData(0), source);
  assert.equal(take.sourceTime, undefined);
  assert.equal(stopped.length, 1);
});

test('the first word lands on the bowl clock at the speakers, including device latency', () => {
  const clock = 100047, sfx = new Sfx({musicClock:() => clock});
  let began;
  sfx.output = {};
  sfx.audio = {
    state:'running', currentTime:5,
    createBufferSource:() => ({ connect() {}, start(t) { began = t; }, stop() {} }),
    createGain:() => ({ gain:{}, connect(target) { assert.equal(target, sfx.output); } }),
  };
  for (const latency of [.012, .13]) {
    sfx.speakerTime = () => sfx.audio.currentTime - latency;
    for (const stress of [0, .04, .12]) {
      const voice = sfx.speech({}, null, { stress });
      close(began, voice.began);
      assert.ok(began >= 5.02 && began < 5.145);
      const at = clock + 1000 * (began + stress - sfx.speakerTime());
      close(at, Math.round(at / 125) * 125);
      voice.stop();
      assert.equal(voice.time(), -1);
    }
  }
  close(sfx.speech({}).began, 5.03);
});
