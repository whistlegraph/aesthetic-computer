import test from 'node:test';
import assert from 'node:assert/strict';
import { ObbySpeakers, coneLevels } from '../obby-speakers.mjs';
import { STONES, stoneAt } from '../obby.mjs';
import { Sfx } from '../sfx.mjs';

const run={startedAt:0}, n=18;
const place=stoneAt(STONES[n-1],run,400);

function bank() {
  const sampleRate=6000, duration=STONES.length;
  const pcm=new Float32Array(duration*sampleRate);
  for (let i=0;i<duration;i++) pcm.fill(.25,i*sampleRate,(i+1)*sampleRate-100);
  return {duration,sampleRate,numberOfChannels:1,getChannelData:()=>pcm};
}

function instrument() {
  const param=()=>({
    value:0,
    cancelScheduledValues(t){this.cleared=t;},
    setTargetAtTime(v,t,tau){this.target=[v,t,tau];},
  });
  const node=()=>({
    connect(dest){this.dest=dest;return dest;},
    disconnect(){this.dest=null;},
  });
  const audio={
    currentTime:11,createGain:()=>({...node(),gain:param()}),
    createBufferSource:()=>({...node(),start(...when){this.began=when;},stop(at){this.stopped=at;}}),
    decodeAudioData:async()=>bank(),
  };
  const sfx={audio,ready:true,speakerTime:()=>audio.currentTime-.05,
    positionedOutput:()=>({...node(),positionX:param(),positionZ:param()})};
  const speakers=new ObbySpeakers(sfx);
  speakers.bank=bank();
  speakers.levels=coneLevels(speakers.bank);
  return speakers;
}

test('the level meter decays smoothly but never bleeds between syllables',()=>{
  const b=bank();
  b.getChannelData().fill(0,b.sampleRate,2*b.sampleRate);
  const levels=coneLevels(b);
  assert.equal(levels.length,60*STONES.length);
  assert.equal(levels[58],1);
  assert.ok(Math.abs(levels[59]-.74)<.001);
  assert.equal(levels[60],0);
  assert.equal(levels[120],1);
});

test('the moving sound and visible excursion follow the first landing and the audible sample clock',()=>{
  const s=instrument(), a=s.sfx.audio;
  assert.ok(s.strike(n,place,.38,.5));
  const v=s.voices.get(n);
  assert.deepEqual(v.src.began,[11.003,n-1,.99]);
  assert.equal(v.gain.gain.value,.19);
  assert.equal(s.frame(run,400).get(n).level,0);
  a.currentTime+=.25;
  const showing=s.frame(run,415).get(n), at=stoneAt(STONES[n-1],run,415);
  assert.equal(showing.level,.38);
  assert.ok(Math.abs(showing.age-.197)<.0001);
  assert.equal(v.pan.positionX.target[0],at.x);
  assert.equal(v.pan.positionZ.target[0],at.z);
  assert.equal(v.pan.positionX.cleared,a.currentTime);
  s.frame(null,416);
  assert.equal(s.voices.size,0);
  assert.equal(v.gain.gain.target[0],0);
  assert.ok(v.src.stopped-a.currentTime<.025);
});

test('re-striking a plate fades the old voice and its cleanup cannot cut the new one',()=>{
  const s=instrument();
  s.strike(n,place,.6,.5);
  const old=s.voices.get(n);
  s.strike(n,place,1,.5);
  const latest=s.voices.get(n);
  old.src.onended();
  assert.equal(s.voices.get(n),latest);
  assert.equal(old.src.dest,null);
  assert.equal(old.gain.dest,null);
  assert.equal(old.pan.dest,null);
  for (let i=0;i<9;i++) s.strike(i+1,STONES[i],1,.5);
  assert.equal(s.voices.size,8);
  assert.ok(latest.src.stopped);
  s.sfx.ready=false;
  assert.equal(s.frame(run,417),null);
  assert.equal(s.voices.size,0);
});

test('a cached bank from the longer climb cannot shift the syllables',async t=>{
  const s=instrument();
  s.bank=null;
  t.mock.method(globalThis,'fetch',async()=>({ok:true,arrayBuffer:async()=>new ArrayBuffer(1)}));
  s.sfx.audio.decodeAudioData=async()=>({...bank(),duration:25});
  await s.prepare();
  assert.equal(s.bank,null);
  assert.equal(s.strike(n,place,1,.5),false);
});

test('loading is shared, a missed attack is never replayed, and failed requests back off',async t=>{
  const s=instrument();
  s.bank=null;
  const fetch=t.mock.method(globalThis,'fetch',async()=>({ok:true,arrayBuffer:async()=>new ArrayBuffer(1)}));
  const loading=s.prepare();
  assert.equal(s.prepare(),loading);
  assert.equal(s.strike(n,place,1,.5),false);
  await loading;
  assert.ok(s.bank);
  assert.equal(s.voices.size,0);
  assert.equal(fetch.mock.callCount(),1);
  s.bank=null;
  fetch.mock.mockImplementation(async()=>({ok:false}));
  await s.prepare();
  await s.prepare();
  assert.equal(fetch.mock.callCount(),2);
  assert.equal(s.strike(n,place,1,.5),false);
});

test('an AesthetiVox syllable plays without a second synthetic attack',()=>{
  const synth={voice:assert.fail,noise:assert.fail,obbySpeakers:{strike:()=>true}};
  Sfx.prototype.obby.call(synth,'land',place,n);
});

test('the fallback plays a pitched attack at the landing gain and rising stones never sing',()=>{
  const voices=[],strikes=[];
  const synth={voice:(hz,len,{volume})=>voices.push(volume),noise(){},
    obbySpeakers:{strike:(...args)=>{strikes.push(args);return false;}}};
  Sfx.prototype.obby.call(synth,'rise',place,n);
  assert.deepEqual(strikes,[]);
  Sfx.prototype.obby.call(synth,'land',place,n,.28);
  Sfx.prototype.obby.call(synth,'land',place,n,1);
  assert.equal(voices[1],.28*voices[3]);
  assert.equal(voices[2],.28*voices[4]);
  assert.equal(strikes[0][2],.28);
});
