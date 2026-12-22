import test from 'node:test';
import assert from 'node:assert/strict';
import { ObbySpeakers, coneLevels } from '../obby-speakers.mjs';
import { MELODY, padHz, STONES, stonesFor, stoneAt } from '../obby.mjs';
import { strokeDuration } from '../stone-glyphs.mjs';
import { Sfx, obbyTones } from '../sfx.mjs';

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
    setValueAtTime(v,t){this.at=[v,t];},
    setTargetAtTime(v,t,tau){this.target=[v,t,tau];},
  });
  const node=()=>({
    connect(dest){this.dest=dest;return dest;},
    disconnect(){this.dest=null;},
  });
  const audio={
    currentTime:11,sampleRate:48000,createGain:()=>({...node(),gain:param()}),
    createBiquadFilter:()=>({...node(),frequency:param(),Q:param()}),
    createBuffer(channels,length,sampleRate) {
      const pcm=new Float32Array(length);
      return {sampleRate,duration:length/sampleRate,getChannelData:()=>pcm};
    },
    createBufferSource:()=>({...node(),playbackRate:param(),start(...when){this.began=when;},stop(at){this.stopped=at;}}),
    decodeAudioData:async()=>bank(),
  };
  const sfx={audio,ready:true,speakerTime:()=>audio.currentTime-.05,
    positionedOutput:()=>({...node(),positionX:param(),positionY:param(),positionZ:param()})};
  const speakers=new ObbySpeakers(sfx,.5);
  speakers.bank=bank();
  const rate=speakers.bank.sampleRate;
  for (const {n} of STONES) {
    const pcm=speakers.bank.getChannelData(0);
    for (let j=Math.round(.956*rate);j<rate;j++)
      pcm[(n-1)*rate+j]=.45*Math.sin(2*Math.PI*padHz(n)*j/rate);
  }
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
  assert.ok(s.strike(n,place,.38));
  const v=s.voices.get(n);
  assert.deepEqual(v.src.began,[11.003,0]);
  assert.equal(v.src.buffer.duration,1);
  assert.ok(v.src.loop && v.src.loopStart>0 && v.src.loopEnd>v.src.loopStart && v.src.loopEnd<1);
  assert.equal(v.gain.gain.value,.19);
  assert.equal(s.frame(run,400).get(n).level,0);
  a.currentTime+=.25;
  const loaded={...run,springs:{[n]:[400,1,0,0,0,0,0,18,0,0]}};
  const showing=s.frame(loaded,415).get(n), at=stoneAt(STONES[n-1],loaded,415);
  assert.equal(showing.level,.38);
  assert.ok(Math.abs(showing.age-.197)<.0001);
  assert.equal(v.pan.positionX.target[0],at.x);
  assert.ok(at.y<place.y);
  assert.equal(v.pan.positionY.target[0],at.y);
  assert.equal(v.pan.positionZ.target[0],at.z);
  assert.equal(v.pan.positionX.cleared,a.currentTime);
  s.frame(null,416);
  assert.equal(s.voices.size,0);
  assert.equal(v.gain.gain.target[0],0);
  assert.ok(v.src.stopped-a.currentTime<.025);
});

test('the pen finishes every stroke even if the loop starts sooner or a listener joins late',()=>{
  for (const stone of STONES) {
    const s=instrument(), {n}=stone;
    const duration=strokeDuration(n), a=s.sfx.audio;
    s.strike(n,stone,1);
    const key=s.notes[n-1];
    assert.ok(key.end<=duration+1/s.bank.sampleRate);
    assert.ok(key.loopEnd<1);
    a.currentTime=s.voices.get(n).start+duration+.06;
    assert.equal(s.frame(run,500).get(n).position,duration);
    s.clear();
    s.sync({...run,steps:[[0,n,300,1]]},500);
    assert.equal(s.frame(run,500).get(n).position,duration);
  }
});

test('a steady vowel does not flicker between two meter readings',()=>{
  const s=instrument(), a=s.sfx.audio;
  s.strike(n,place,.5);
  const {start,src}=s.voices.get(n);
  // The raw note's meter can change inside the held section.
  s.levels.fill(.3);
  s.levels[(n-1)*60+Math.floor(src.loopStart*60)]=.6;
  const span=src.loopEnd-src.loopStart;
  for (let i=0;i<20;i++) {
    a.currentTime=start+.05+src.loopStart+span*(50+i/20);
    assert.equal(s.frame(run,400).get(n).level,s.notes[n-1].level*.5);
  }
  s.sync({...run,steps:[]});
  a.currentTime+=.15;
  assert.equal(s.frame(run,410).size,0);
});

test('the first cone, strike and harmony go under together and brighten without retriggering',()=>{
  const s=instrument(), heard=[], t=1200;
  const wet={...run,floodAt:0,steps:[[0,1,900],[1,2,900]],springs:{1:[900,2,0,0,0,0,0,0,0,0]}};
  const dry={...wet,floodAt:undefined};
  const synth={ready:true,obbySpeakers:s,padStrike:Sfx.prototype.padStrike,
    noise:(_,out)=>heard.push(out.bus),voice:(_,len,out)=>heard.push(out.bus)};
  Sfx.prototype.obby.call(synth,'land',stoneAt(STONES[0],dry,t),1,1,.94);
  s.sync(dry,t);
  const first=s.voices.get(1), second=s.voices.get(2), {filter,level,pan}=s.flower;
  assert.equal(heard.length,5);
  assert.ok(heard.every(bus=>bus===filter));
  assert.equal(first.gain.dest,filter);
  assert.equal(first.blend.dest,first.gain);
  assert.equal(filter.dest,level);
  assert.equal(level.dest,pan);
  assert.equal(filter.frequency.value,s.sfx.audio.sampleRate/2);
  assert.equal(second.gain.dest,second.pan);
  s.frame(wet,t);
  assert.ok(filter.frequency.target[0]<400 && level.gain.target[0]<.45);
  assert.equal(pan.positionY.target[0],stoneAt(STONES[0],wet,t).y);
  assert.equal(s.voices.get(1),first);
  assert.equal(s.voices.get(2),second);
  for (const tone of obbyTones(wet,t)) {
    const clear=obbyTones(dry,t).find(v=>v.key===tone.key).gain();
    if (tone.key==='pad:1') assert.ok(tone.gain()<clear*.45);
    else assert.equal(tone.gain(),clear);
  }
  // The last sliver of water is smaller than the usual update threshold.
  s.dampen({water:1,y:1.4997});
  assert.ok(filter.frequency.target[0]<s.sfx.audio.sampleRate/2);
  s.frame(dry,t+1);
  assert.equal(filter.frequency.target[0],s.sfx.audio.sampleRate/2);
  assert.equal(level.gain.target[0],1);
  assert.equal(s.voices.get(1),first);
  s.clear();
  assert.ok(!s.flower && !filter.dest && !level.dest);
});

test('one vowel follows the strongest foot and releases its ending once after the last lift',()=>{
  const s=instrument(), a=s.sfx.audio;
  const chord={...run,steps:[[0,n,400,.38],[1,n,408,1],[2,1,408,.5]]};
  s.strike(n,place,.38);
  const v=s.voices.get(n);
  a.currentTime+=3;
  s.sync(chord,580);
  assert.equal(v.gain.gain.target[0],.5);
  assert.deepEqual(obbyTones(chord,580,s),[]);
  const joining=s.voices.get(1);
  assert.equal(joining.src.began[1],joining.src.loopStart);
  assert.equal(joining.src.playbackRate.value,s.notes[0].speed);
  assert.equal(joining.harmony.began[0],joining.start);
  assert.equal(joining.gain.gain.value,0);
  assert.equal(joining.gain.gain.target[0],.25);
  const level=s.notes[n-1].level;
  assert.ok(level>.5 && level<=1);
  assert.equal(s.frame(chord,580).get(n).level,level);
  chord.steps[1][2]=null;
  s.sync(chord,580);
  assert.equal(v.gain.gain.target[0],.19);
  assert.equal(s.frame(chord,581).get(n).level,level*.38);
  assert.ok(s.holding(n));
  chord.steps=[];
  s.sync(chord,580);
  assert.ok(v.released && joining.released);
  for (const voice of [v,joining]) {
    assert.equal(voice.src.loop,false);
    assert.equal(voice.src.playbackRate.target[0],1);
    assert.equal(voice.harmony.stopped,a.currentTime+.084);
    assert.ok(voice.src.stopped>voice.harmony.stopped);
  }
  assert.equal(s.frame(chord,582).size,0);
  a.currentTime+=.5;
  s.sync(chord,580);
  assert.equal(s.voices.get(n),v);
  assert.ok(v.src.stopped<a.currentTime);
  v.src.onended();
  joining.src.onended();
  assert.equal(s.voices.size,0);
});

test('joining mid-word keeps the recording at its original speed until the first repeat',()=>{
  const s=instrument(), a=s.sfx.audio;
  s.play(n,place,1,.1);
  const v=s.voices.get(n), key=s.notes[n-1];
  assert.ok(v.offset<key.loopStart);
  assert.equal(v.src.playbackRate.value,1);
  assert.equal(v.src.playbackRate.target[1],v.start+key.loopEnd-v.offset);
  a.currentTime=v.start+.012;
  s.sync({...run,steps:[]},430);
  assert.equal(v.src.loop,false);
  assert.equal(v.src.playbackRate.cleared,a.currentTime);
  assert.ok(Math.abs(v.src.stopped-(v.start+key.end-v.offset))<1e-9);
});

test('lifting during a pitch change releases the original playhead and cancels the queued chord',()=>{
  const s=instrument(), a=s.sfx.audio;
  s.strike(n,place,1);
  const v=s.voices.get(n), key=s.notes[n-1];
  assert.equal(v.src.dest,v.gain);
  a.currentTime=v.start+key.loopEnd+.035;
  assert.ok(v.src.playbackRate.target[1]<a.currentTime && v.blend.gain.target[1]>a.currentTime);
  s.sync({...run,steps:[]},441);
  assert.equal(s.voices.get(n).src,v.src);
  assert.equal(v.src.loop,false);
  assert.equal(v.src.playbackRate.cleared,a.currentTime);
  assert.deepEqual(v.src.playbackRate.target.slice(0,2),[1,a.currentTime]);
  assert.deepEqual(v.blend.gain.target.slice(0,2),[0,a.currentTime]);
  assert.ok(v.src.stopped>=a.currentTime+key.end-key.loopStart);
});

test('a corrected lift reopens the vowel immediately without repeating the attack',()=>{
  const s=instrument();
  s.strike(n,place,1);
  const first=s.voices.get(n);
  s.sfx.audio.currentTime+=.5;
  s.sync({...run,steps:[[0,n,null]]},430);
  assert.equal(s.holding(n),false);
  s.sync({...run,steps:[[0,n,400,.6]]},431);
  const restored=s.voices.get(n);
  assert.ok(s.holding(n));
  assert.equal(restored.src.began[1],restored.src.loopStart);
  assert.equal(restored.strength,.6);
  first.src.onended();
  assert.equal(s.voices.get(n),restored);
});

test('the sung vowel holds the melody and both softer parts stay in tune',()=>{
  const s=instrument(), rate=s.bank.sampleRate;
  const expected={60:[3/4,5/4],62:[2/3,5/6],64:[4/5,6/5],65:[3/4,5/4],67:[2/3,5/6],72:[5/8,3/4]};
  for (const stone of STONES) {
    const {n}=stone, pcm=s.bank.getChannelData();
    // A pure sung note isolates the two upper fundamentals.
    const volume=.25;
    for (let j=0;j<rate;j++) pcm[(n-1)*rate+j]=volume*Math.sin(2*Math.PI*padHz(n)*j/rate);
    s.strike(n,stone,1);
    const {src,harmony}=s.voices.get(n);
    const hz=padHz(n), dry=1/(src.loopEnd-src.loopStart);
    const [under,over]=expected[MELODY[n-1]];
    const [speed]=src.playbackRate.target;
    // The loop holds whole cycles of the melody note, and the playhead only trims the rounding.
    const cycles=Math.round(hz/dry);
    assert.ok(cycles>=1 && Math.abs(dry*cycles*speed-hz)<.001);
    // Only the rounding of the loop to whole samples is left to trim (this bank is 6 kHz).
    assert.ok(Math.abs(Math.log2(speed))<=Math.log2(1+.6*hz/(cycles*rate)),'the held vowel leaves its note on pad '+n);
    const samples=harmony.buffer.getChannelData();
    const amplitude=ratio=>{
      const cycles=hz*ratio*harmony.buffer.duration/harmony.playbackRate.value;
      assert.ok(Math.abs(cycles-Math.round(cycles))<1e-9);
      let sin=0,cos=0;
      for (let j=0;j<samples.length;j++) {
        const phase=2*Math.PI*cycles*j/samples.length;
        sin+=samples[j]*Math.sin(phase);
        cos+=samples[j]*Math.cos(phase);
      }
      return 2*Math.hypot(sin,cos)/samples.length/volume;
    };
    assert.ok(Math.abs(amplitude(under)-.17)<.025 && Math.abs(amplitude(over)-.15)<.025);
    assert.ok(amplitude(1)<.005,'no doubled lead');
    s.clear();
  }
});

test('a tap before the attack sings once without swelling and a reset silences all looping voices',()=>{
  const s=instrument(), a=s.sfx.audio;
  s.strike(11,place,1);
  const tap=s.voices.get(11);
  assert.equal(tap.harmony.began[0],tap.start+s.notes[10].loopEnd);
  assert.ok(tap.blend.gain.target[1]>tap.harmony.began[0]);
  s.sync({...run,steps:[]});
  assert.equal(tap.blend.gain.cleared,a.currentTime);
  assert.equal(tap.blend.gain.target[0],0);
  assert.ok(tap.harmony.stopped<tap.harmony.began[0]);
  assert.equal(tap.src.stopped,tap.start+s.notes[10].end);
  assert.equal(s.holding(11),false);
  a.currentTime+=.3;
  assert.equal(s.frame(run,412).size,0);
  s.strike(11,place,1);
  const again=s.voices.get(11);
  assert.equal(tap.src.buffer,again.src.buffer);
  assert.equal(tap.harmony.buffer,again.harmony.buffer);
  assert.equal(again.src.loop,true);
  s.sync(null);
  assert.equal(s.voices.size,0);
  assert.ok(again.src.stopped);
  assert.ok(again.harmony.stopped);
  s.sync(false,420); // No active course while watching a replay.
  assert.equal(s.voices.size,0);
});

test('all twenty short taps finish their own word once and restart cleanly',()=>{
  const s=instrument(), a=s.sfx.audio;
  const pcm=s.bank.getChannelData(0), rate=s.bank.sampleRate;
  for (let j=0;j<pcm.length;j++) pcm[j]=j/pcm.length;
  for (const stone of STONES) {
    const {n}=stone;
    s.strike(n,stone,1);
    const voice=s.voices.get(n), key=s.notes[n-1];
    a.currentTime=voice.start+.05;
    const off={...run,steps:[[0,n,null]]};
    s.sync(off,419);
    const forward=voice.src.buffer.getChannelData(0), count=Math.round(key.end*rate);
    assert.deepEqual(forward.subarray(0,count),pcm.subarray((n-1)*rate,(n-1)*rate+count));
    assert.equal(voice.src.stopped,voice.start+key.end);
    assert.ok(key.loopStart>.05 && key.loopEnd<key.end-.07);
    // The chord waits for the first repeat. A tap silences it before it can swell.
    assert.ok(!voice.src.loop && voice.blend.gain.target[0]===0 && voice.harmony.stopped<=a.currentTime+.085);
    assert.equal(voice.src.playbackRate.cleared,a.currentTime);
    assert.equal(voice.src.playbackRate.target[0],1);
    assert.equal(s.holding(n),false);
    assert.equal(s.frame(off,419).size,0);
    a.currentTime+=.12;
    s.sync(off,426);
    assert.equal(s.voices.get(n),voice);
    assert.equal(voice.src.stopped,voice.start+key.end);
    s.strike(n,stone,.7);
    const next=s.voices.get(n);
    assert.equal(next.offset,0);
    assert.equal(next.src.buffer,voice.src.buffer);
    voice.src.onended();
    assert.equal(s.voices.get(n),next);
    s.clear();
  }
});

test('re-striking a plate fades the old voice and its cleanup cannot cut the new one',()=>{
  const s=instrument();
  s.strike(n,place,.6);
  const old=s.voices.get(n);
  s.strike(n,place,1);
  const latest=s.voices.get(n);
  old.src.onended();
  assert.equal(s.voices.get(n),latest);
  assert.equal(old.src.dest,null);
  assert.equal(old.harmony.dest,null);
  assert.equal(old.blend.dest,null);
  assert.equal(old.gain.dest,null);
  assert.equal(old.pan.dest,null);
  for (let i=0;i<9;i++) s.strike(i+1,STONES[i],1);
  assert.equal(s.voices.size,8);
  assert.ok(latest.src.stopped);
  s.sfx.ready=false;
  assert.equal(s.frame(run,417),null);
  assert.equal(s.voices.size,0);
});

test('a revoiced chord keeps a held key when a released tail can give up its place',()=>{
  const s=instrument();
  const steps=STONES.slice(0,8).map(({n})=>[n,n,300,1]); // Already sustaining all eight vowels.
  s.sync({...run,steps},401);
  const first=s.voices.get(1), last=s.voices.get(8);
  assert.equal(first.harmony.dest,first.blend);
  assert.equal(first.blend.dest,first.gain);
  assert.equal(first.harmony.began[0],first.start);
  s.sync({...run,steps:steps.slice(0,-1)},405);
  assert.ok(last.harmony.stopped);
  s.strike(9,STONES[8],1);
  assert.equal(s.voices.get(1),first);
  assert.equal(first.harmony.stopped,undefined);
  assert.equal(s.voices.has(8),false);
  s.clear();
  assert.ok(first.harmony.stopped);
});

test('a cached bank from the longer climb cannot shift the syllables',async t=>{
  const s=instrument();
  s.bank=null;
  t.mock.method(globalThis,'fetch',async()=>({ok:true,arrayBuffer:async()=>new ArrayBuffer(1)}));
  s.sfx.audio.decodeAudioData=async()=>({...bank(),duration:25});
  await s.prepare();
  assert.equal(s.bank,null);
  assert.equal(s.strike(n,place,1),false);
});

test('late downloads cannot replace a new climb or block it with a retry',async t=>{
  const s=instrument(), pending=[];
  s.bank=null;
  t.mock.method(globalThis,'fetch',url=>new Promise(resolve=>pending.push({url,resolve})));
  const first=s.prepare(), fire=s.prepare('fire'), next=s.prepare();
  assert.ok(pending[1].url.pathname.endsWith('/sounds/fire.mp3'));
  const ok={ok:true,arrayBuffer:async()=>new ArrayBuffer(1)};
  pending[0].resolve(ok);
  pending[1].resolve({ok:false});
  await Promise.all([first,fire]);
  assert.equal(s.bank,null);
  assert.equal(s.prepare(),next);
  pending[2].resolve(ok);
  await next;
  assert.equal(s.notes.length,STONES.length);
  assert.equal(s.retryAt,0);
});

test('loading is shared, a missed attack is never replayed, and failed requests back off',async t=>{
  const s=instrument();
  s.bank=null;
  const fetch=t.mock.method(globalThis,'fetch',async()=>({ok:true,arrayBuffer:async()=>new ArrayBuffer(1)}));
  const loading=s.prepare();
  assert.equal(s.prepare(),loading);
  assert.equal(s.strike(n,place,1),false);
  const down={...run,steps:[[0,n,400,.5]]};
  s.sync(down,404);
  assert.deepEqual(obbyTones(down,404,s).map(t=>t.key),['pad:'+n]);
  await loading;
  assert.ok(s.bank);
  assert.equal(s.voices.size,0);
  assert.equal(fetch.mock.callCount(),1);
  s.sync(down,408);
  const resumed=s.voices.get(n);
  assert.equal(resumed.src.began[1],8/60,'join the in-progress word without replaying or skipping ahead');
  assert.ok(resumed.harmony.began[0]>=resumed.start);
  assert.deepEqual(obbyTones(down,410,s),[]);
  s.clear();
  s.bank=null;
  fetch.mock.mockImplementation(async()=>({ok:false}));
  await s.prepare();
  await s.prepare();
  assert.equal(fetch.mock.callCount(),2);
  assert.equal(s.strike(n,place,1),false);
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

test('Campfire moves one sustained voice with the driven lift and releases it at the next pad',()=>{
  const s=instrument(), fire={song:'fire',startedAt:0,seaAt:Date.UTC(2026,11,13)/1000};
  s.song='fire';
  s.sync({...fire,steps:[[1,6,400]]},400);
  const voice=s.voices.get(6);
  assert.ok(voice);
  const ride={...fire,steps:[[1,6,400]],lifts:{6:{n:6,at:400,along:.5,side:.4}}};
  s.sync(ride,450);
  assert.equal(s.voices.get(6),voice);
  assert.ok(s.holding(6));
  const [tone]=obbyTones(ride,450);
  const at=stoneAt(stonesFor(ride)[5],ride,450);
  assert.deepEqual([tone.x,tone.y,tone.z],[at.x,at.y,at.z]);
  s.frame(ride,450);
  assert.equal(voice.pan.positionX.target[0],tone.x);
  assert.equal(voice.pan.positionZ.target[0],tone.z);
  s.sync({...fire,steps:[[1,7,482]]},482);
  assert.ok(!s.holding(6) && s.holding(7));
});
