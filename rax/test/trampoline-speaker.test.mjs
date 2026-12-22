import test from 'node:test';
import assert from 'node:assert/strict';
import { trampolineSpeaker } from '../trampoline-clock.mjs';
import { BOWL_TRAMPOLINE, TRAMPOLINE } from '../trampoline.mjs';
import { trickVoice } from '../trick-voice.mjs';
import { bounceCounter } from '../trampoline-combo.mjs';

test('the rim speaks the displayed rebound and lesson through a broken streak and respects mute', () => {
  const heard = [];
  const sfx = { ready: true, limiter: {}, audio: { currentTime: 0 },
    speech(buffer, at) {
      const line = { key: buffer.key, at, stopped: false };
      heard.push(line);
      return { time: () => 0, at: () => {}, stop: () => { line.stopped = true; } };
    } };
  const voice = trickVoice(sfx, { localSeat: () => 1,
    prepare: key => ({ buffer: { key, duration: .4 } }) });
  const speaker = trampolineSpeaker(voice);
  speaker.setMat(BOWL_TRAMPOLINE);
  const ride = (ms, rebounds, streak) => {
    const p = { alive: true, life: 1, trampolineBeat: { phase: 'rise', progress: .2, launch: 38, rebounds, streak } };
    sfx.audio.currentTime = ms / 1000;
    speaker.bounce(ms, p, bounceCounter(rebounds, 640, 360, 4).sides[1], 1);
  };
  ride(0, 2, 2);
  ride(3000, 3, 0);
  ride(6000, 4, 1);
  ride(6500, 4, 1);
  assert.deepEqual(heard.map(v => v.key), ['n-2', 'n-3', 'n-4', 'math-square-2']);
  assert.ok(heard.every(v => v.at === speaker.at));
  speaker.toggle();
  assert.ok(heard.at(-1).stopped);
  ride(9000, 5, 2);
  speaker.toggle();
  ride(12000, 6, 3);
  assert.deepEqual(heard.slice(4).map(v => v.key), ['n-6']);
});

test('the rim speaker stops current and queued calls while leaving off-mat tricks alone', () => {
  const heard = [];
  const sfx = {
    ready: true, limiter: {}, audio: { currentTime: 0 },
    speech(buffer, at, options) {
      assert.equal(options.spatial, true);
      const line = { key: buffer.key, at, stopped: false };
      heard.push(line);
      return { time: () => 0, at: p => { line.at = p; }, stop: () => { line.stopped = true; } };
    },
  };
  const voice = trickVoice(sfx, { prepare: key => ({ buffer: { key, duration: .4 } }) });
  const speaker = trampolineSpeaker(voice);
  speaker.setMat(BOWL_TRAMPOLINE);
  const rider = { alive: true, x: 0, y: 12, z: 0, trampolineBeat: { phase: 'rise' } };
  const count = { seat: 1, game: 'bounce', kind: 'count', count: 1, keys: ['n-1'] };
  const flip = { ...count, game: 'flip', count: 2, keys: ['n-2'] };
  assert.equal(speaker.enabled, true);
  assert.equal(speaker.near(rider), true);
  assert.equal(speaker.near({ alive: true, ...speaker.at }), true);
  assert.equal(speaker.near({ alive: false, ...speaker.at }), false);
  assert.equal(speaker.near({ alive: true, x: 30, y: 1, z: 30 }), false);
  assert.equal(speaker.hear(count, 0, rider), true);
  assert.equal(heard[0].at, speaker.at);
  assert.ok(heard[0].at.z < -BOWL_TRAMPOLINE.half);
  speaker.setMat(BOWL_TRAMPOLINE);
  assert.equal(heard[0].stopped, false);
  assert.equal(speaker.hear(flip, 20, rider), true);
  assert.equal(heard.length, 1);
  speaker.toggle();
  assert.equal(speaker.enabled, false);
  assert.equal(heard[0].stopped, true);
  assert.equal(speaker.hear({ ...count, kind: 'end', seat: 2, keys: ['e-bounce-3'] }, 30, null), true);
  assert.equal(speaker.hear(flip, 35, {}), false);
  assert.equal(speaker.hear({ kind: 'trick' }, 36, {}), false);
  assert.equal(speaker.hear({ kind: 'trick' }, 37, rider), true);
  speaker.toggle();
  sfx.audio.currentTime = .5;
  speaker.frame(500);
  assert.equal(heard.length, 1);
  speaker.hear(count, 510, rider);
  assert.equal(heard.length, 2);
  speaker.setMat(TRAMPOLINE);
  assert.equal(heard[1].stopped, true);
  assert.equal(speaker.at.x, TRAMPOLINE.x);
  speaker.setMat(null);
  assert.equal(speaker.near(rider), false);
  assert.equal(speaker.at, null);
});

test('the Bowl announcer follows the closest part of the rim, including during a call',()=>{
  let where;
  const ear={x:7,z:0};
  const speaker=trampolineSpeaker({clear(){},hear(call,now,source){where=source;}},true,()=>ear);
  const mat=BOWL_TRAMPOLINE, r=mat.half+mat.ring/2;
  speaker.setMat(mat);
  speaker.hear({game:'bounce'},0);
  for (const [x,z] of [[1,0],[0,1],[-1,0],[0,-1]]) {
    Object.assign(ear,{x:7*x,z:7*z});
    const p=where();
    assert.ok(Math.hypot(p.x-r*x,p.z-r*z)<1e-9);
    assert.ok(p.y<.02);
    assert.ok(speaker.near({...p,y:1.7,alive:true}));
  }
  ear.x=ear.z=0;
  assert.equal(Math.hypot(where().x,where().z),0);
});
