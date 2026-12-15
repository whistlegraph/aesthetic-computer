import test from 'node:test';
import assert from 'node:assert/strict';
import { BubbleBank, bubbleImpulse, cloudFrequency } from '../water-sfx.mjs';

const rate = 48000;
function bankAt(hz) {
  let seed = 738;
  return new BubbleBank(hz,()=>((seed=Math.imul(seed,1664525)+1013904223)>>>0)/2**32);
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
