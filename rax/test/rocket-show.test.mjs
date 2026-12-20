import test from 'node:test';
import assert from 'node:assert/strict';
import {HZ} from '../world.mjs';
import {ROCKET_BUTTON,ROCKET_SPEED,launchers} from '../raxette.mjs';
import {rocketHit,rocketReport} from '../rocket-calls.mjs';
import {rocketCloud,FIRE,EXHAUST,SOOT,GLARE,ROCKET_PHASE} from '../rocket-fire.mjs';
import {cloudPixel} from '../smoke.mjs';
import {bowlLights,stoneGlow} from '../bowl-light.mjs';
import {AFTERGLOW,drawRocketFight,replayRocketBursts,rocketLights,rocketPlume,
  rocketWake,rocketSparks,rocketHighlight} from '../rocket-show.mjs';

const at={x:2,y:1,z:6}, dir={x:1,y:0,z:0};
const camera={forward:[0,0,1],project:()=>({x:0,y:0})};
const shot={id:80,dir,born:0,weaponId:launchers[0],...at};
const rival={seat:1,dmg:57}, recoil={seat:0,dmg:28};
const burst=(age,hits=[rival])=>({type:'blast',tick:HZ/2,id:81,at,seat:0,age,
  rocket:{id:80,dir,born:0,hits}});
const duel={kind:'rocket',startedAt:0,holders:[0,1]};

test('the room confirms one call per impact and a different finish for each player',()=>{
  const call=(...hits)=>rocketHit(burst(0,hits))?.call;
  assert.equal(call(),undefined);
  assert.equal(call(recoil),'jump');
  assert.equal(call(rival,recoil),'splash');
  assert.equal(call(rival,{...recoil,ko:true}),'own');
  assert.equal(call({...rival,ko:true}),'ko');
  const hit={...rival,ko:true,direct:true};
  assert.equal(call(hit),'direct');
  assert.equal(call({...hit,air:true}),'air');
  const result={...duel,holders:[null,null],result:{endedAt:30,winner:0,loser:1}};
  const events=[burst(0,[hit]),{type:'duelWon',seat:0,tick:30}];
  assert.deepEqual(rocketReport(events,result,0),{call:'direct',finish:'win'});
  assert.deepEqual(rocketReport(events,result,1),{call:'direct',finish:'loss'});
  assert.equal(rocketReport(events,result,-1).call,'direct');
  assert.equal(rocketReport(events,result,2),undefined);
  assert.equal(rocketReport(events,{...result,kind:'saber'},0),undefined);
  assert.equal(rocketReport([burst(0,[])],duel,0),null);
  assert.equal(rocketReport([burst(0,[recoil])],duel,1),null);
  assert.equal(rocketReport([burst(0,[{...recoil,dmg:1}])],duel,0),null);
});

test('duplicate room snapshots and backwards seeks preserve just the visible bursts',()=>{
  const hit=burst(0), next={...hit,id:92,tick:78};
  const log=[{tick:30,events:[hit]},{tick:33,events:[hit,{type:'blast'}]},
    {tick:78,events:[next,hit]},{tick:79,events:[next]}];
  const read=t=>replayRocketBursts(log,t).map(b=>[b.id,b.age]);
  assert.deepEqual(read(78),[[81,.8],[92,0]]);
  assert.deepEqual(read(29),[]);
  assert.deepEqual(read(36),[[81,.1]]);
  assert.deepEqual(read(78+AFTERGLOW*HZ),[]);
  const gap=[{tick:5,events:[]},{tick:57,events:[hit]},{tick:80,events:[next]}];
  assert.equal(replayRocketBursts(gap,30)[0].age,0);
  assert.deepEqual(replayRocketBursts(gap,29),[]);
});

test('the engine, spreading combustion front and falling sparks are bounded in time and space',()=>{
  const plume=(age,cheap=false,still=false)=>{
    const out=[];
    rocketPlume(burst(age),(...p)=>out.push(p),cheap,still);
    return out;
  };
  assert.ok(plume(.05).some(([k])=>k===GLARE));
  assert.ok(!plume(.05,false,true).some(([k])=>k===GLARE));
  const early=plume(.25), late=plume(.92);
  assert.ok(early.some(([k])=>k===FIRE));
  assert.ok(early.length>plume(.25,true).length);
  assert.ok(late.length && late.every(([k])=>k===SOOT));
  assert.ok(late[0][4]>early[0][4]);
  assert.deepEqual(plume(AFTERGLOW),[]);
  const hot=rocketSparks(burst(.23),camera,false);
  assert.ok(hot.length>0 && hot.length<=56*18 && hot.every(Number.isFinite));
  assert.deepEqual(hot,rocketSparks(burst(.23),camera,false));
  assert.ok(hot.length>rocketSparks(burst(.23),camera,true).length);
  const trails=[],lights=[];
  const trace=(cheap,age)=>rocketSparks(burst(age),camera,cheap,
    (...args)=>trails.push(args),{line:(...args)=>lights.push(args)});
  trace(true,.31);
  trace(false,.91);
  assert.equal(trails.length+lights.length,0);
  trace(false,.31);
  assert.ok(trails.length && trails.every(([k])=>k===SOOT));
  assert.ok(lights.length && lights.length<=12);
  assert.equal(rocketSparks(burst(1.2),camera),null);
  const draw=(rockets,bursts,still=false)=>{
    const clouds=[],meshes=[];
    drawRocketFight({rockets,bursts,eye:{x:0,y:1,z:0},camera,clouds,
      tick:30,still,draw:mesh=>meshes.push(mesh)});
    return {clouds,meshes};
  };
  assert.equal(draw([shot],[]).meshes.length,2);
  assert.deepEqual(draw([{...shot,weaponId:'rox'}],[]),{clouds:[],meshes:[]});
  assert.equal(draw([],[burst(.1)],true).meshes.length,0);
  assert.ok(draw([],[burst(.1)]).clouds.length>10);
});

test('after dropped snapshots the exhaust still comes from the same track and then clears',()=>{
  const trail=(flight,age)=>{
    const points=[];
    rocketWake({...at,x:ROCKET_SPEED*flight},dir,flight,age,80,(...args)=>points.push(args));
    return points;
  };
  const before=trail(.25,0), later=trail(.5,0), after=trail(.5,.1);
  assert.ok(before.length>=10 && later.length>before.length);
  for (const [i,p] of before.entries()) {
    assert.equal(p[0],EXHAUST);
    assert.ok(Math.abs(p[3]-later[i][3])<.1);
    assert.ok(after[i][1]>later[i][1] && after[i][2]<later[i][2]);
  }
  assert.deepEqual(trail(.5,.7),[]);
  assert.ok(trail(99,0).length<=72);
});

test('cloud phase, temperature and transparency survive float32 packing for all four materials',()=>{
  const pixel=(kind,t,x=0,y=0,density=1)=>{
    const mesh=rocketCloud(kind,t,density);
    assert.equal(mesh,rocketCloud(kind,t,density));
    const code=-mesh[3]-8, phase=Math.floor(code)/24, weight=(code%1-.125)/.75;
    assert.equal(Math.floor((phase-ROCKET_PHASE)/4),kind);
    assert.ok(Math.abs(weight-density)<.017);
    return cloudPixel(phase,weight,x,y,10,20,[0,0,0,0]);
  };
  for (const k of [FIRE,EXHAUST,SOOT,GLARE]) {
    assert.equal(pixel(k,1,1,0)[3],0);
    assert.equal(pixel(k,.5,0,0,0)[3],0);
    assert.ok(pixel(k,.2,.1,-.16,.7).every(v=>v>=0 && v<=1));
  }
  const fire=pixel(FIRE,.07), soot=pixel(SOOT,.95);
  assert.ok(fire[0]>.96 && fire[1]>.8 && fire[3]>.95);
  assert.ok(soot[0]<.55 && soot[1]<.55 && soot[3]>.6);
});

test('a moving lamp becomes a heat pulse around the blast and leaves no persistent light',()=>{
  const lights=(shots,blasts,still=false)=>rocketLights(duel,180,shots,blasts,still);
  assert.equal(rocketLights(null,180,[shot],[],false),null);
  const solo={kind:'rocket',holders:[0,null],startedAt:null};
  assert.equal(rocketLights(solo,0,[],[],false,0).open,0);
  const door=rocketLights(solo,HZ/2,[],[],false,0);
  assert.equal(door.rocket,ROCKET_BUTTON);
  assert.ok(door.heat>0);
  assert.equal(rocketLights(solo,HZ/2,[shot],[],false,0).rocket,shot);
  assert.equal(rocketLights(solo,HZ/2,[],[],true,0).heat,0);
  assert.equal(rocketLights(solo,HZ,[],[],false,0).heat,0);
  assert.equal(rocketLights({...duel,startedAt:HZ},HZ,[],[],false,0).open,1,'a second player keeps the lights on');
  const moving=lights([shot],[]);
  assert.equal(moving.rocket,shot);
  const flash=lights([],[burst(.09)]);
  assert.ok(flash.heat>moving.heat && flash.wave>1);
  assert.equal(lights([],[burst(.87)]).heat,0);
  assert.equal(lights([],[burst(.09)],true).heat,0);
  const glow=light=>{
    const out=[];
    stoneGlow(out,at.x,at.z,bowlLights(0,null,light));
    return out;
  };
  assert.ok(glow(flash)[0]>glow(moving)[0]);
  const won={...duel,result:{endedAt:180}};
  assert.equal(rocketLights(won,180+HZ*2.4,[],[],false).open,0);
});

test('hit markers only appear for a confirmed hit and leave space around the reticle',()=>{
  const marker=(age,seat=0,hits=[rival])=>rocketHighlight([burst(age,hits)],seat,camera,390,744,
    {unit:2,safeX:8},false);
  assert.ok(marker(.2).mark.length>0);
  assert.ok(!marker(.7).mark);
  assert.ok(!marker(.2,1).mark);
  assert.ok(!marker(1.3));
  assert.ok(!marker(.2,0,[]));
  assert.ok(!marker(.2,2));
  for (const hit of [rival,{...rival,direct:true,dmg:100},{...recoil,dmg:41}]) {
    const label=marker(.2,0,[hit]).label;
    for(let i=0;i<label.length;i+=6) assert.ok(label[i+1]>=60 && Math.abs(label[i])<=187);
    const wide=rocketHighlight([burst(.2,[hit])],0,camera,844,390,{unit:2,safeX:8},false);
    for(let i=0;i<wide.label.length;i+=6) assert.ok(Math.abs(wide.label[i])>100);
  }
});
