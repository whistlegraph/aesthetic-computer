import test from 'node:test';
import assert from 'node:assert/strict';
import { setImmediate } from 'node:timers/promises';
import { createPairVoice, PAIR_ALPHABET, PAIR_SLOT } from '../pair-voice.mjs';
import { pairCard } from '../pair-card.mjs';
import { createPack } from '../hud-pack.mjs';

const sampleRate = 1000, stride = PAIR_SLOT * sampleRate;
function createBuffer(channels, length, rate) {
  assert.equal(channels,1);
  const data = new Float32Array(length);
  return {sampleRate:rate,duration:length/rate,getChannelData:()=>data};
}
const bank = createBuffer(1,stride * PAIR_ALPHABET.length,sampleRate);
for (let i=0; i<PAIR_ALPHABET.length; i++) bank.getChannelData(0).fill(i+1,i*stride,(i+1)*stride);

function fixture(prepare=async()=>bank) {
  const audio = {currentTime:0,createBuffer}, calls = [], scheduledSpeech = new Set();
  const sfx = {
    ready:true, limiter:{}, audio, scheduledSpeech, masterVolume:{gain:{value:1}},
    speech(buffer, at, {spatial,volume,when}) {
      assert.equal(at,null);
      assert.equal(spatial,false);
      assert.ok(volume>0 && volume<.3);
      const voice = {
        buffer, began:when,
        stop() { scheduledSpeech.delete(voice); },
        time() { return scheduledSpeech.has(voice) ? Math.max(0,audio.currentTime-when) : -1; },
      };
      calls.push(voice);
      scheduledSpeech.add(voice);
      return voice;
    },
  };
  const reader = createPairVoice(sfx,prepare);
  const read = (t,letters='AAQZ-0129',until=90000,tv,seat)=>{
    audio.currentTime=t;
    for (const v of calls) if (t>=v.began+v.buffer.duration) v.stop();
    return reader.read(letters,until,1000*t,tv,seat);
  };
  return {sfx,reader,read,calls};
}

test('the recording and lit cells follow one clock, with a rest between groups and passes', async()=>{
  const {read,calls}=fixture();
  assert.equal(read(0),-1);
  await setImmediate();
  assert.equal(read(.2),-1);
  assert.equal(calls.length,0);
  assert.equal(read(.4),-1);
  const [{began,buffer}]=calls;
  const letters='AAQZ-0129';
  assert.equal(buffer.duration,letters.length*PAIR_SLOT);
  for (const [i,ch] of [...letters].entries()) {
    const t=began+i*PAIR_SLOT;
    assert.equal(buffer.getChannelData(0)[i*stride],PAIR_ALPHABET.indexOf(ch)+1);
    assert.equal(read(t+.1),ch==='-'?-1:i);
    assert.equal(read(t+.69),-1);
  }
  const end=began+buffer.duration;
  assert.equal(read(end+3.99),-1);
  assert.equal(calls.length,1);
  assert.equal(read(end+4.1),-1);
  assert.equal(calls.length,2);
  assert.equal(calls[1].buffer,buffer);
  assert.equal(read(calls[1].began+2.33),3,'a dropped frame skips ahead to the correct cell');
});

test('two confirmations alternate complete passes with a shared pause and no shared codes', async()=>{
  const a=fixture(), b=fixture(), tv={raxLocalSlots:[0,1],raxHudSeats:[{},{}]};
  function frame(t) {
    // The renderer refreshes one HUD row at a time. Poll the second first.
    tv.raxHudSeats[1]={};
    const right=b.read(t,'EFGH-5678',90000,tv,1);
    tv.raxHudSeats[0]={};
    const left=a.read(t,'1234',90000,tv,0);
    return [left,right];
  }
  frame(0);
  await setImmediate();
  frame(.4);
  assert.deepEqual(frame(.6),[0,-1]);
  assert.deepEqual(frame(3.5),[-1,-1]);
  frame(7.3);
  assert.deepEqual([a.calls.length,b.calls.length],[1,0]);
  frame(7.5);
  assert.deepEqual(frame(7.7),[-1,0]);
  assert.deepEqual(frame(14.5),[-1,-1]);
  frame(18.4);
  assert.deepEqual(frame(18.6),[0,-1]);
  assert.deepEqual([a.calls.length,b.calls.length],[2,1]);
  for (const row of tv.raxHudSeats) assert.deepEqual(Object.values(row).map(v=>typeof v),['number']);
});

test('replacement, mute, removal and expiry stop the old voice and discard its place', async()=>{
  const {read,calls,reader,sfx}=fixture();
  read(0);
  await setImmediate();
  read(.4);
  assert.equal(read(.5),0);
  assert.equal(read(.6,'0041'),-1);
  assert.equal(calls[0].time(),-1);
  read(1,'0041');
  assert.equal(calls[1].buffer.duration,4*PAIR_SLOT);
  assert.equal(calls[1].buffer.getChannelData(0)[0],PAIR_ALPHABET.indexOf('0')+1);
  sfx.masterVolume.gain.value=.00001;
  assert.equal(read(1.3,'0041'),-1);
  assert.equal(calls[1].time(),-1);
  sfx.masterVolume.gain.value=1;
  read(1.5,'0041');
  read(2,'0041');
  assert.equal(read(2.2,'0041'),0);
  reader.clear();
  assert.equal(calls[2].time(),-1);
  read(3,'0041',6000);
  read(3.6,'0041',6000);
  assert.equal(calls.length,3,'no partial pass near expiry');
  read(4,'0041');
  assert.equal(read(4.2,'0041',4200),-1);
  assert.equal(calls[3].time(),-1);
});

test('a late asset cannot speak a hidden code or interrupt another announcement', async()=>{
  let resolve, loads=0;
  const {read,reader,sfx,calls}=fixture(()=>new Promise(done=>{loads++;resolve=done;}));
  read(0,'https://rax.ac/pair#');
  read(.1,'steam');
  assert.equal(loads,0);
  read(.2);
  reader.clear();
  resolve(bank);
  await setImmediate();
  assert.equal(calls.length,0);
  sfx.scheduledSpeech.add('announcement');
  read(1,'1234 ABCD');
  read(2,'1234 ABCD');
  assert.equal(calls.length,0);
  sfx.scheduledSpeech.clear();
  read(2.2,'1234 ABCD');
  assert.equal(read(2.32,'1234 ABCD'),0);
  assert.equal(read(5.32,'1234 ABCD'),-1);
  assert.equal(loads,1);
});

test('a failed recording is silent and retried without blocking the card', async()=>{
  let count=0;
  const {read,calls}=fixture(async()=>{ if (++count===1) throw Error('offline'); return bank; });
  read(0);
  await setImmediate();
  read(1);
  assert.equal(count,1);
  read(31);
  await setImmediate();
  read(31.1);
  assert.equal(calls.length,1);
});

test('only active confirmations use a card, with room for four digits or two groups in a split',()=>{
  const hud={unit:1,safeX:8,safeY:8};
  const idle={address:'1234',number:'0042',until:120000};
  for (const [w,h] of [[640,360],[320,360],[320,180],[180,320]]) {
    const pack=createPack(w,h,hud);
    assert.equal(pairCard(pack,w,h,hud,idle,0),null);
    assert.equal(pairCard(pack,w,h,hud,{...idle,checking:true},idle.until),null);
    assert.deepEqual(pack.taken,[]);
    for (const [fields,expected] of [[{checking:true},'0042'],[{userCode:'QQQQ0000'},'QQQQ 0000'],[{userCode:'ABCD-1234'},'ABCD-1234']]) {
      const p=createPack(w,h,hud);
      p.claim('clock',{x:w-72,y:8,w:64,h:16});
      const card=pairCard(p,w,h,hud,{...idle,...fields},0);
      assert.equal(card?.letters,expected);
      assert.ok(card.draw(0));
      assert.deepEqual(p.overlaps(),[]);
      assert.ok(p.taken.some(r=>r.id==='pair-code' && r.x>=8 && r.x+r.w<=w-8 && r.y+r.h<=h-8));
    }
  }
});
