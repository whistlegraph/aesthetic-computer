import test from 'node:test';
import assert from 'node:assert/strict';
import { BubbleBank, WaterSynth, bubbleImpulse, cloudFrequency } from '../water-sfx.mjs';

const rate = 48000;
function randomSource(seed = 738) {
  return ()=>((seed=Math.imul(seed,1664525)+1013904223)>>>0)/2**32;
}
function bankAt(hz) {
  return new BubbleBank(hz,randomSource());
}
const rms = samples => Math.sqrt(samples.reduce((s,v)=>s+v*v,0)/samples.length);
const crossings = x => x.reduce((n,v,i)=>n+(v>0 && x[i-1]<=0),0);

test('a 1 mm bubble rings near 3 kHz and loses 20 dB in 6.4 ms',()=>{
  const small = bubbleImpulse(rate,1), large = bubbleImpulse(rate,2);
  assert.equal(crossings(small.slice(0,480)),30);
  assert.equal(crossings(large.slice(0,480)),15);
  // Compare whole cycles after the onset ramp.
  const after = (wave,n) => rms(wave.slice(n,n+32));
  const ratio = after(small,352)/after(small,48);
  assert.ok(ratio>.095 && ratio<.11);
  assert.ok(after(large,352)/after(large,48)>.35);
  assert.ok(crossings(bubbleImpulse(rate,1,.036))>crossings(small));
});

test('dense air at the drain deepens the sound and increases low frequency energy',()=>{
  assert.ok(cloudFrequency(.8)<cloudFrequency(.1));
  function bass(density) {
    const bank = bankAt(rate);
    let low = 0, energy = 0;
    for (let n=0;n<12;n++) {
      const samples = bank.render({kind:'drain',density,power:.8,duration:.055});
      let a=0,b=0;
      for(const v of samples) {
        a+=.025*(v-a);
        b+=.025*(a-b);
        low+=b*b;
        energy+=v*v;
      }
    }
    return low/energy;
  }
  assert.ok(bass(.85)>5*bass(.1));
});

test('impacts vary at the same force, fall silent and stay below the recorded contact level',()=>{
  for(const hz of [24000,44100,48000]) {
    const bank = bankAt(hz);
    assert.equal(bank.render({kind:'step',power:0}),undefined);
    for (const kind of ['entry','jump','stroke','step','wade','drops','drain']) {
      const hit = {kind,depth:.42,power:.78,density:.8};
      const a = bank.render(hit), b = bank.render(hit);
      assert.notDeepEqual(a,b);
      assert.ok(a.every(x=>Math.abs(x)<.09));
      const level = rms(a);
      assert.ok(level>.00005 && level<.01,kind+' '+level);
      assert.ok(rms(a.slice(-hz*.01))<level*.002);
    }
  }
});

test('water textures vary with pressure, depth and the gesture',()=>{
  const synth = new WaterSynth(randomSource());
  for(const [kind,depth] of [['step',.04],['step',.21],['step',.6],['stroke',.4],['jump',.3],['entry',.8]]) {
    const play = power=>synth.render({kind,depth,power});
    const soft = play(.12), hard = play(.94), next = play(.94);
    assert.ok(rms(hard)>rms(soft)*1.5,kind);
    assert.ok(hard.every(x=>Number.isFinite(x) && Math.abs(x)<.3));
    assert.ok(hard.some((x,i)=>i<next.length && Math.abs(x-next[i])>.005));
    assert.equal(Math.abs(hard.at(-1)),0);
  }
  assert.equal(synth.sheets.size,5);
  const step = depth=>synth.render({kind:'step',power:.7,depth});
  assert.ok(step(.05).length<step(.6).length);
  assert.equal(synth.sheets.size,5);
});

test('a plunge starts with heavy displacement and sheds lighter spray',()=>{
  const synth = new WaterSynth(randomSource());
  const x = synth.render({kind:'entry',depth:.8,power:1});
  function energy(start) {
    const part = x.subarray(start*synth.rate,(start+.38)*synth.rate);
    const delta = part.slice(1).map((v,i)=>v-part[i]);
    return {level:rms(part), brightness:rms(delta)/rms(part)};
  }
  const early = energy(.08), spray = energy(.89);
  assert.ok(early.level>spray.level);
  assert.ok(spray.brightness>early.brightness*1.4);
});

test('the looping breaker and drain use short, continuous noise beds',()=>{
  const synth = new WaterSynth(randomSource());
  for (const name of ['wave','drain']) {
    const x = synth.bed(name);
    const level = rms(x);
    assert.ok(level>.03 && level<.12);
    assert.ok(x.every(v=>Math.abs(v)<.8));
    assert.ok(Math.abs(x.at(-1)-x[0])<level*2);
    assert.ok(rms(x.subarray(0,1200))>level*.4);
  }
});

test('swimming has two low gulps with a dip between them, even at paddling speed',()=>{
  const synth = new WaterSynth(randomSource());
  for (const power of [.14,.4]) {
    let pull=0, dip=0, release=0, tail=0, energy=0, treble=0;
    for (let i=0;i<20;i++) {
      const x = synth.render({kind:'stroke',power});
      const level = (a,b)=>rms(x.subarray(a*synth.rate,b*synth.rate));
      pull += level(.01,.07);
      dip += level(.10,.14);
      release += level(.15,.255);
      tail += level(.32,.4);
      for (let j=1;j<x.length;j++) {
        energy += x[j]**2;
        treble += (x[j]-x[j-1])**2;
      }
    }
    assert.ok(pull>dip*1.5 && release>dip*1.15 && release>tail*1.4,
      JSON.stringify({power,pull,dip,release,tail}));
    // The first difference weights high frequencies. Catch a return to spray.
    assert.ok(Math.sqrt(treble/energy)<.22);
  }
});
