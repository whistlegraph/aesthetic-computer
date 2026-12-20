import test from 'node:test';
import assert from 'node:assert/strict';
import { MOVES } from '../raxette.mjs';
import { DuelPlayback, canPlayDuel } from '../raxette-playback.mjs';
import { duelPreview, saberLines, timingLabel } from '../raxette-preview.mjs';
import { CFG, HZ, SCHEME_LEAD, STAGE_HALF, slabOf, spawn } from '../world.mjs';

const dt=1000/HZ;
const fight={startedAt:0,holders:[0,1]};
const body={...spawn(0),x:0,y:CFG.eyeHeight,z:0,yaw:0,onGround:true};
const press={seq:41,use:true,fwd:0,buttons:0};
const start={seat:0,life:body.life,tick:SCHEME_LEAD,now:0,ack:40};
const state=(move,other=null)=>({...fight,moves:[move,other]});
function begin() {
  const playback=new DuelPlayback();
  playback.receive(fight,start);
  return playback;
}

test('the local hand and sound start once and stay on the input clock through either confirmation',()=>{
  for (const [name,p,c] of [
    ['slash',body,press],['air',{...body,onGround:false},press],
    ['thrust',body,{...press,fwd:1}],['parry',body,{...press,buttons:2}],
  ]) for (const delay of [15,110,230,350,520]) {
    const v=begin();
    assert.equal(v.predict(p,c,0),name);
    const move={name,at:start.tick+2,seq:c.seq}, packet=state(move), saved=structuredClone(packet);
    assert.equal(v.predict(p,{...c,seq:42},dt),undefined);
    v.receive(fight,{...start,tick:start.tick+1,now:delay/2});
    const early=v.frame(fight,delay/2).moves[0];
    assert.ok(early.pending && early.name===name);
    const echo={...start,tick:move.at,now:delay,ack:c.seq};
    assert.equal(v.receive(packet,echo),true);
    assert.equal(v.receive(packet,{...echo,now:delay+400}),false);
    const heard={id:5,type:'saberMove',seat:0,tick:move.at,seq:c.seq};
    assert.equal(v.audible(heard),false);
    assert.equal(v.audible(heard),false);
    const frame=v.frame(packet,delay).moves[0];
    if (delay>=MOVES[name].ticks*dt) assert.equal(frame,null);
    else assert.ok(!frame.pending && Math.abs(frame.age-delay/dt)<1e-6);
    assert.deepEqual(packet,saved);
    assert.equal(v.frame(packet,620).moves[0],null);
    assert.equal(v.predict(p,{...c,seq:42},620),name);
  }
});

test('blocked commands, a rejected attack, an interruption and a new life cannot leave a phantom swing',()=>{
  const v=begin();
  for (const field of ['frozen','seaTicks','limp','obbyGrip'])
    assert.equal(v.predict({...body,[field]:true},press,0),undefined);
  for (const field of ['repeatUse','drop','stageScheme'])
    assert.equal(v.predict(body,{...press,[field]:true},0),undefined);
  assert.equal(v.predict(body,press,0),'slash');
  v.receive(fight,{...start,tick:start.tick+1,ack:41,now:30});
  assert.equal(v.frame(fight,31).moves[0],null);
  assert.ok(v.audible({id:1,type:'saberMove',seat:0,seq:42}),'a different input can still sound');
  v.predict(body,{...press,seq:43},40);
  const hurt={name:'hurt',at:start.tick+2};
  v.receive(state(hurt),{...start,tick:hurt.at,ack:42,now:60});
  assert.equal(v.frame(fight,80).moves[0].name,'hurt');
  assert.equal(v.predict(body,press,80),undefined);
  v.receive(fight,{...start,tick:hurt.at+1,life:body.life+1,now:90});
  assert.equal(v.frame(fight,100).moves[0],null);
  assert.equal(v.predict(body,press,100),undefined);
  v.receive({...fight,startedAt:hurt.at+2},{...start,tick:hurt.at+2,now:120});
  assert.equal(v.predict(body,press,120),undefined,'countdown');
  v.receive(null,{...start,now:150});
  assert.equal(v.frame(null,150),null);
});

test('a lost first swing is picked up mid-windup, and ordered copies cannot rewind a clash',()=>{
  const v=begin(), at=start.tick+1;
  const attack=state(null,{name:'slash',at,seq:88});
  const retry={...start,tick:at+2,now:80};
  v.receive(attack,retry);
  const shown=v.frame(attack,80+dt).moves[1];
  assert.ok(Math.abs(shown.age-3)<1e-6 && shown.sample===2);
  const swing={type:'saberMove',seat:1,seq:88,id:5};
  assert.equal(v.audible(swing),true);
  const recoil={name:'recoil',at:at+6}, clash=state(recoil,recoil);
  v.receive(clash,{...start,tick:at+6,now:160});
  assert.equal(v.audible({type:'saberClash',seat:null,id:6}),true);
  assert.equal(v.audible(swing),false);
  assert.equal(v.receive(attack,{...retry,now:230}),false);
  assert.deepEqual(v.frame(attack,230).moves.map(m=>m.name),['recoil','recoil']);
  assert.equal(v.frame(attack,600).moves[1],null);
});

test('a burst of ordered snapshots leaves a short follow-through without replaying the windup',()=>{
  for (const name of ['slash','thrust','air']) {
    const v=begin(), at=start.tick+1, {contact,ticks}=MOVES[name];
    const move={name,at,seq:13}, attack=state(null,move);
    const beforeEnd=ticks-2;
    v.receive(attack,{...start,tick:at+contact+2,now:200});
    const first=v.frame(attack,200).moves[1];
    assert.ok(Math.abs(first.age-contact)<1e-6);
    v.receive(attack,{...start,tick:at+beforeEnd,now:204});
    const middle=v.frame(attack,205).moves[1];
    assert.ok(middle.age>=first.age && middle.age<=beforeEnd);
    v.receive(fight,{...start,tick:at+ticks,now:210});
    const last=v.frame(fight,245).moves[1];
    assert.ok(last.age>=middle.age && last.age>contact);
    assert.equal(v.frame(fight,210+151).moves[1],null,'at most 150 ms more');
    const next=state(null,{name:'parry',at:at+ticks+1});
    v.receive(next,{...start,tick:at+ticks+1,now:250});
    assert.equal(v.frame(next,250).moves[1].name,'parry','a new action takes priority');
  }
});

test('fast saber poses are scoped to the same fighters, round, seat, life and input stream',()=>{
  const snapshot={tick:200,duel:fight,players:[body]};
  const p={...start,tick:203,duel:fight,blades:[]};
  assert.ok(canPlayDuel(p,snapshot,0,40));
  for (const mod of [{tick:200},{tick:NaN},{life:3},{seat:1},{ack:-1},{ack:41},{blades:true},
    {duel:state({name:'unknown',at:200})},{duel:state({name:'slash',at:210})},
    {duel:{...fight,startedAt:1}},{duel:{...fight,holders:[1,0]}}])
    assert.equal(canPlayDuel({...p,...mod},snapshot,0,40),false);
  assert.equal(canPlayDuel(p,{...snapshot,duel:null},0,40),false);
});

test('debug sectors use real reach, height, facing, cover and the one-tick contact window',()=>{
  const foe={...body,seat:1,z:2,yaw:180};
  const scene={duel:fight,players:[body,foe],seat:0,me:body,trainingTick:start.tick,
    hitboxes:{fixed:[slabOf(STAGE_HALF)]},half:STAGE_HALF,worldTime:3};
  const show=(name,age,changes={})=>duelPreview({...scene,duel:state({name,age}),...changes},'slash',[]);
  const saved=structuredClone(scene);
  for (const name of ['slash','thrust','air']) {
    const {contact,ticks}=MOVES[name];
    const before=show(name,contact-.1);
    assert.equal(timingLabel(before.rows[0]),'in 1t');
    assert.ok(saberLines(before).every(l=>l.length===7 && l.every(Number.isFinite)));
    const check=show(name,contact).rows[0];
    assert.equal(check.phase,'contact');
    assert.ok(check.inRange);
    assert.equal(show(name,contact+1).rows[0].left,ticks-contact-1);
    for (const p of [{yaw:180},{y:body.y+2},{z:-1}])
      assert.equal(show(name,contact,{me:{...body,...p}}).rows[0].inRange,false);
    const wall={xMin:-1,xMax:1,yMin:0,yMax:3,zMin:1,zMax:1.25};
    assert.equal(show(name,contact,{hitboxes:{fixed:[...scene.hitboxes.fixed,wall]}}).rows[0].inRange,false);
  }
  assert.equal(show('parry',11.9).rows[0].phase,'guard');
  assert.equal(show('parry',12).rows[0].phase,'recovery');
  assert.equal(show('slash',1,{trainingTick:1}),null);
  assert.equal(show('slash',1,{seat:2}),null);
  assert.deepEqual(scene,saved);
});
