import assert from 'node:assert/strict';
import test from 'node:test';
import { HZ } from '../world.mjs';
import { STONES, Obby, RISE_MS, padImpact, riseTick, settledStones, stoneAt, visitedPads } from '../obby.mjs';
import { PadPlayback } from '../obby-playback.mjs';
import { harmonyTime } from '../obby-speakers.mjs';
import { obbyObjective } from '../scheme-line.mjs';
import { Sfx } from '../sfx.mjs';

const seat=1, life=3;
function rig() {
  const cues=[], releases=[], states=[], pulses=[];
  const sound={ready:true, audio:{currentTime:5}, speakerTime:()=>4.965, musicClock:()=>0,
    obby:(cue,p,n,level,impact,at)=>cues.push({cue,n,level,impact,at}),
    obbySpeakers:{prepare(){}, clear(){}, release:n=>releases.push(n), sync:run=>states.push(run.steps)}};
  const pads=new PadPlayback(sound,(...args)=>pulses.push(args));
  const run=new Obby(0).snapshot([]);
  const receive=(tick,ack,steps=[],hits,extra={},behind=0)=>
    pads.receive({...run,steps,hits,...extra},{tick,seat,ack,life,now:100,roomTick:tick+behind});
  function move(n,seq,tick=400+seq,vy=-7) {
    const p={alive:true,life,onGround:!!n,obbyRide:n?[n]:null};
    if (n) Object.assign(p,stoneAt(STONES[n-1],run,tick));
    pads.predict({vy},p,seq,tick);
  }
  return {cues,releases,states,pulses,sound,pads,run,receive,move};
}

test('the local foot plays and lifts before either copy arrives, without a second attack',()=>{
  const {pads,cues,states,pulses,receive,move}=rig();
  receive(400,0);
  move(1,1); move(1,2);
  assert.deepEqual(states.at(-1),[[seat,1,401,1]]);
  assert.deepEqual(cues.map(c=>[c.cue,c.impact]),[['land',.5]]);
  receive(401,0);
  assert.equal(states.at(-1)[0][2],401);
  receive(402,1,[[seat,1,402]],[[seat,1,1,.5]]);
  receive(402,1,[[seat,1,402]],[[seat,1,1,.5]]);
  assert.equal(pads.pending,null);
  move(0,3);
  assert.deepEqual(states.at(-1),[[seat,1,null]]);
  receive(403,2,[[seat,1,402]]);
  assert.deepEqual(states.at(-1),[[seat,1,null]]);
  move(1,4);
  receive(404,3,[[seat,1,null]]);
  assert.equal(states.at(-1)[0][2],404);
  receive(405,4,[[seat,1,405]],[[seat,1,1,.4]]);
  assert.deepEqual(cues.map(c=>c.cue),['land','land']);
  assert.deepEqual(pulses,[[1,.5],[1,.5]]);
});

test('predicted summit waits for the award, corrections fade the wrong note, seat changes reset prediction',()=>{
  const {pads,cues,releases,receive,move,run}=rig();
  const n=STONES.length;
  receive(400,0);
  move(n,1);
  assert.equal(visitedPads(pads.run),1<<(n-1),'the local foot reaches the map immediately');
  assert.equal(obbyObjective(pads.run,seat,{alive:true},401).won,false);
  receive(401,1);
  assert.equal(visitedPads(pads.run),0,'a rejected landing leaves no mark');
  assert.deepEqual(releases,[n]);
  assert.equal(pads.run.steps.length,0);
  move(n,2,411);
  receive(402,2,[[seat,n,402]],[[seat,n,1,.4]],{winner:seat,summitAt:402});
  assert.equal(obbyObjective(pads.run,seat,{alive:true},402).won,true);
  assert.deepEqual(cues.map(c=>c.cue),['land','land','crown']);
  move(0,3);
  pads.receive(run,{tick:403,seat,ack:0,life:life+1});
  assert.equal(pads.pending,null);
  pads.receive(null,{tick:404,seat,ack:0,life});
  assert.equal(pads.run,null);
});

test('nearby feet strike once per edge over both lanes and share one vowel',()=>{
  const {cues,states,pulses,receive,move}=rig();
  receive(400,0,[[0,2,385]]);
  move(2,1);
  receive(401,1,[[0,2,385],[seat,2,401]],[[seat,2,1,.6]]);
  move(0,2);
  receive(402,2,[[0,2,385],[seat,2,null]]);
  assert.deepEqual(states.at(-1)[0],[0,2,385]);
  for (const t of [404,403,404]) receive(t,2,[[0,2,t]],[[0,2,.4,.8]]);
  receive(405,2,[[0,2,null],[2,2,null]],[[2,2,1,.3]]);
  receive(406,2,[[0,2,null],[2,2,null]]);
  receive(409,2,[[0,1,408]]);
  assert.deepEqual(cues.map(c=>[c.cue,c.n]),[['foot',2],['land',2],['foot',2],['land',1]]);
  assert.deepEqual(pulses,[[1,.5]]);
});

test('a local landing and lift move one shared spring immediately, even across a stale copy',()=>{
  const {pads,receive,move,cues}=rig(), stone=STONES[1];
  const other=[0,2,370], held={2:[370,1,.5,0,1,.5,0,0,0,0]};
  receive(400,0,[other],null,{springs:held});
  move(2,1);
  const down=pads.run.springs[2];
  assert.deepEqual(down.slice(0,4),[401,2,.5,0]);
  assert.equal(held[2][1],1,'original room packet is untouched');
  assert.ok(stoneAt(stone,pads.run,407).dip>.17);
  receive(401,0,[other],null,{springs:held});
  assert.equal(pads.run.springs[2],down);
  const confirmed=[402,...down.slice(1)];
  receive(402,1,[other,[seat,2,402]],[[seat,2,1,.5]],{springs:{2:confirmed}});
  assert.equal(pads.run.springs[2],confirmed);
  assert.deepEqual(cues.map(c=>c.cue),['foot']);
  const from=stoneAt(stone,pads.run,407);
  pads.predict(from,{alive:true,life,onGround:false},2,407);
  const lifted=pads.run.springs[2];
  assert.deepEqual(lifted.slice(0,4),[407,1,.5,0]);
  assert.ok(Math.abs(stoneAt(stone,pads.run,407).y-from.y)<1e-6,'no jump in position on release');
  receive(408,1,[other,[seat,2,402]],null,{springs:{2:confirmed}});
  assert.equal(pads.run.springs[2],lifted);
  assert.deepEqual(pads.run.steps,[other,[seat,2,null]]);
});

test('a catch and pull-up transfer the same predicted weight between hands and feet',()=>{
  const {pads,receive,move,cues}=rig(), stone=STONES[0];
  receive(400,0);
  move(1,1);
  const hand={alive:true,life,onGround:false,obbyGrip:{n:1,u:0}};
  const foot=tick=>({...stoneAt(stone,pads.run,tick),alive:true,life,onGround:true,obbyRide:[1]});
  pads.predict(foot(403),hand,2,403);
  const held=pads.run.springs[1];
  assert.equal(held[1],1);
  assert.ok(Math.hypot(held[2],held[3])>.9);
  assert.deepEqual(cues.map(c=>c.cue),['land']);
  pads.predict(hand,foot(462),3,462);
  assert.deepEqual(pads.run.springs[1].slice(1,4),[1,0,0]);
  assert.deepEqual(cues.map(c=>c.cue),['land','land']);
});

test('a batched touch survives a lift, but old room history does not sound',()=>{
  const {receive,cues}=rig();
  receive(400,0,[[0,1,400]],[[0,1,1,1]]);
  receive(401,0,[[0,1,null]]);
  receive(402,0,[[0,1,null]],[[0,1,.4,.7]]);
  receive(403,0,[[0,1,403]],[[0,1,1,.6]],{},HZ);
  receive(470,0,[[0,1,403],[2,2,410]]);
  assert.deepEqual(cues.map(c=>[c.n,c.impact]),[[1,.7]]);
});

test('the next syllable starts once when an unconfirmed takeoff hid the landing',()=>{
  const {receive,move,cues}=rig();
  receive(400,0,[[seat,1,390]]);
  move(0,1);
  receive(410,0,[[seat,2,410]],[[seat,2,1,.6]]);
  assert.equal(cues.length,0);
  receive(418,1,[[seat,2,410]]);
  receive(419,1,[[seat,2,410]]);
  assert.deepEqual(cues.map(c=>[c.cue,c.n]),[['land',2]]);
  move(0,2,420);
  receive(421,1,[[seat,2,410]]);
  receive(422,2,[[seat,2,410]]);
  assert.equal(cues.length,1,'correcting the same foot does not strike twice');
});

test('the rise uses the AC triplet grid and compensates for device delay',()=>{
  const epoch=Date.UTC(2026,11,17,2,9,1,93);
  const run=new Obby(0,epoch).snapshot([]);
  const {sound,pads,cues}=rig();
  assert.ok(Math.abs(run.riseAt/RISE_MS-Math.round(run.riseAt/RISE_MS))<.003);
  assert.ok(run.delay>=0 && run.delay<=10);
  pads.press(0);
  for (let tick=1;tick<=5*HZ;tick++) {
    const now=epoch+tick*1000/HZ;
    sound.musicClock=()=>now;
    // Leave a full two-second hole in the snapshots during the ascent.
    if (tick<60 || tick>180) pads.receive(run,{tick,seat,ack:tick,life,now:tick*1000/HZ});
    pads.schedule(tick*1000/HZ);
    for (const cue of cues.slice(1)) if (!cue.target) cue.target=now+1000*(.035+cue.at);
  }
  assert.equal(cues[0].cue,'press');
  assert.equal(cues.length,STONES.length+1);
  for (const [i,cue] of cues.slice(1).entries()) {
    assert.equal(cue.n,i+1);
    assert.ok(cue.at>=0 && cue.at<=.18);
    assert.ok(Math.abs(cue.target-(run.riseAt+i*RISE_MS))<.01);
    const at=riseTick(run,i);
    assert.equal(settledStones(run,at-1),i);
    assert.equal(settledStones(run,at),i+1);
    assert.ok(Math.abs(epoch+at*1000/HZ-cue.target)<=500/HZ+.01);
  }
});

test('a late join skips past beats and does not play a catch-up burst',()=>{
  const {sound,pads,cues}=rig();
  const run=new Obby(0,0).snapshot([]);
  sound.musicClock=()=>run.riseAt+9*RISE_MS;
  pads.receive(run,{tick:riseTick(run,9),seat,ack:0,life});
  assert.deepEqual(cues.map(c=>c.n),[11]);
  sound.musicClock=()=>run.riseAt+16*RISE_MS;
  pads.receive(run,{tick:riseTick(run,16),seat,ack:0,life});
  assert.deepEqual(cues.map(c=>c.n),[11,18]);
});

test('the backing harmony joins the next sixteenth after the lead vowel',()=>{
  const {sound}=rig();
  for (const ms of [1,59,124,126,912,Date.UTC(2026,11,17,2,9,1,93)]) {
    sound.musicClock=()=>ms;
    const at=harmonyTime(sound,5.168);
    assert.ok(at>=5.188-1e-6 && at<5.313+1e-6);
    const beat=(ms+(at-sound.speakerTime())*1000)/125;
    assert.ok(Math.abs(beat-Math.round(beat))<1e-5);
  }
});

test('jump and hop leave room for the local key, including its release',()=>{
  const sfx=new Sfx(), keys=sfx.obbySpeakers.voices;
  assert.equal(sfx.takeoffLevel(3),1);
  keys.set(3,{strength:1});
  assert.equal(sfx.takeoffLevel(3),.2);
  keys.set(3,{strength:.25,released:true});
  assert.equal(sfx.takeoffLevel(3),.05);
  assert.equal(sfx.takeoffLevel(4),1);
  assert.equal(sfx.takeoffLevel(),1);
});

test('harder falls excite the plate and edge hits ring brighter at the point of contact',()=>{
  assert.deepEqual([4,0,-7,-25].map(vy=>padImpact({vy})),[0,0,.5,1]);
  function strike(level,speed,sung=false) {
    const calls=[],bus={};
    Sfx.prototype.padStrike.call({ready:true,audio:{currentTime:0},obbySpeakers:{bank:sung},
      effectOutput:p=>{assert.equal(p,STONES[0]);return bus;},
      voice:(hz,d,opts)=>calls.push({...opts,hz,d}), noise:(d,opts)=>calls.push({...opts,d})},
      STONES[0],261,level,speed);
    assert.ok(calls.every(c=>c.bus===bus && !c.at));
    return calls;
  }
  const hard=strike(1,1),soft=strike(1,0),edge=strike(.28,1);
  assert.ok(hard.every(({volume},i)=>volume>soft[i].volume));
  assert.ok(hard[1].volume>edge[1].volume && hard[3].volume<edge[3].volume);
  const centerMix=strike(1,1,true), rimMix=strike(.28,1,true);
  // The rim still sounds brighter, but no transient should stay loud
  // enough to bury a voice playing at only 28 percent pressure.
  assert.ok(centerMix.every(({volume},i)=>volume>0 && volume<hard[i].volume));
  assert.ok(rimMix.every(({volume},i)=>volume>0 && volume<centerMix[i].volume));
  assert.ok(rimMix[3].volume/rimMix[1].volume>centerMix[3].volume/centerMix[1].volume);
});

test('predicting Campfire steering keeps the original stroke, note and load until docking',async()=>{
  const {heldPads,predictedLifts,stonesFor}=await import('../obby.mjs');
  const {pads,receive,cues}=rig();
  const fire={song:'fire',seaAt:Date.UTC(2026,11,13)/1000,springs:{6:[400,1,0,0,1,0,0,0,0,0]}};
  receive(410,0,[[seat,6,400,.8]],null,fire);
  const stones=stonesFor(fire), p={alive:true,seat,life,onGround:true,obbyRide:[6]};
  p.fireLift={n:6,at:400,pilot:seat,along:.5,side:1};
  pads.predict(p,p,1,438);
  const run=predictedLifts(pads.run,p), at=stoneAt(stones[5],run,438);
  assert.equal(pads.run.lifts,undefined,'leave the received snapshot intact');
  assert.deepEqual(run.steps,[[seat,6,400,.8]]);
  assert.equal(heldPads(run).get(6),400);
  assert.equal(obbyObjective(run,seat,p,438).butterfly.phase,1);
  assert.ok(Math.hypot(at.x-stoneAt(stones[5],fire,438).x,at.z-stoneAt(stones[5],fire,438).z)>6);
  assert.equal(cues.length,0);
  pads.predict(p,{...p,...stoneAt(stones[6],fire,439),obbyRide:[7],fireLift:{n:7,at:439,pilot:seat}},2,439);
  assert.equal(heldPads(pads.run).get(7),439);
  assert.equal(pads.run.lifts[6].back,439);
  assert.equal(pads.run.springs[6][1],0);
  assert.equal(fire.springs[6][1],1);
  assert.deepEqual(cues.map(c=>[c.cue,c.n]),[['land',7]]);
  receive(440,1,[[seat,6,400,.8]],null,fire);
  assert.equal(heldPads(pads.run).get(7),439);
  assert.equal(pads.run.lifts[6].back,439);
  assert.equal(pads.run.springs[6][1],0);
  receive(441,2,[[seat,7,441]],[[seat,7,1,0]],fire);
  assert.equal(cues.length,1);
});
