import assert from 'node:assert/strict';
import test from 'node:test';
import { BALL, bowlAt, createBowlBall } from '../ball.mjs';
import { BowlPlayback, visibleBall } from '../raxball-playback.mjs';
import { raxballFrame, matchPointers, burstMesh } from '../raxball-effects.mjs';
import { createPack } from '../hud-pack.mjs';
import { Projector } from '../project.mjs';
import { tide } from '../bowl-ship.mjs';
import { CFG, HZ } from '../world.mjs';
import { Sfx } from '../sfx.mjs';

const dry = Date.UTC(2026,11,13);
const sample = (props={},panels={}) => ({id:0,x:1,y:BALL.r,z:0,vx:0,vy:0,vz:0,at:0,roomTick:300,
  panels:{scheme:'soccer',startedAt:0,phase:'play',lastTouch:null,...panels},...props});
const runner = {alive:true,x:.45,z:0,y:CFG.eyeHeight,vx:6,vz:0};

test('the picture follows the room over the bank, a bounce and rising water', () => {
  for (const [wash,x,y,vx,vy] of [[0,12.9,3,16,2],[0,1,.45,-1,-7],[13,3,.41,5,0]]) {
    let time=dry+wash*1000;
    const sim = createBowlBall({now:()=>time,ballBodies:()=>[]});
    Object.assign(sim.ball,{x,y,z:0,vx,vy,vz:0});
    const start = {...sim.ball,wash:tide(time/1000).age};
    for(let i=1;i<=15;i++) {
      time+=1000/HZ;
      sim.step();
      const shown=bowlAt(start,i/HZ);
      for (const key of ['x','y','z','vx','vy','vz'])
        assert.ok(Math.abs(sim.ball[key]-shown[key])<1e-5,key+' at step '+i);
    }
    assert.deepEqual(bowlAt(start,10),bowlAt(start,.25),'a long silence holds one position');
  }
});

test('a kick is immediate, survives older samples and confirms once without changing the score', () => {
  const view = new BowlPlayback(), b=sample();
  view.receive(null,b,0,300,0);
  const hit = view.touch(b,runner,0,0,300,150);
  assert.equal(hit.vx,9);
  assert.equal(view.touch(b,runner,0,10,301,150),undefined);
  const early = view.frame(b,20,301);
  assert.ok(early.x>b.x && early.contacts.kick);
  assert.equal(early.panels.lastTouch,null);
  assert.equal(b.vx,0,'prediction leaves the packet alone');
  const late=sample({at:20,roomTick:301});
  view.receive(b,late,90,305,0);
  const moving=view.frame(late,100,306);
  assert.ok(moving.x>early.x);
  const echo=sample({...bowlAt(hit,1/HZ),at:115,roomTick:307},{cue:'kick',lastTouch:0});
  assert.equal(view.receive(late,echo,140,308,0),false);
  const shown=view.frame(echo,140,308);
  assert.equal(shown.contacts.kick.tick,early.contacts.kick.tick);
  assert.equal(shown.panels.lastTouch,0);
  const other=sample({at:145,roomTick:309},{cue:'kick',lastTouch:1});
  assert.equal(view.receive(echo,other,150,309,0),true);
  assert.equal(view.frame(other,150,309).contacts.kick.tick,309);
});

test('two-way delay slows a confirmed shot briefly without reversing it or keeping a lead', () => {
  const view=new BowlPlayback(),b=sample();
  view.receive(null,b,0,300,0);
  const hit=view.touch(b,{...runner,vx:10},0,0,300,200);
  // The room first sees the input six ticks later. Its samples take
  // another six ticks to reach the client, including the kick itself.
  let prior=b, x=0;
  for (let i=0;i<=50;i++) {
    const now=i*1000/HZ, tick=300+i;
    if (i>=12) {
      const state=sample({...(i===12 ? hit : bowlAt(prior,1/HZ)),at:now,roomTick:tick-6},
        {lastTouch:0,...(i===12 && {cue:'kick'})});
      assert.equal(view.receive(prior,state,now,tick,0),i!==12);
      prior=state;
    }
    const shown=view.frame(prior,now,tick);
    assert.ok(shown.x>x,'still rolling forward at step '+i);
    x=shown.x;
  }
  assert.ok(Math.abs(x-bowlAt(prior,6/HZ).x)<.001,'back on the room clock');
});

test('a new ping cannot pull back a confirmation that started ahead of the preview', () => {
  const view=new BowlPlayback(), b=sample();
  view.receive(null,b,0,300,0);
  const hit=view.touch(b,{...runner,vx:10},0,0,300,360,25);
  view.frame(b,275,316.5);
  const echo=sample({...bowlAt(hit,1/HZ),at:265,roomTick:306},{cue:'kick',lastTouch:0});
  assert.equal(view.receive(b,echo,300,318,0),false);
  const first=view.frame(echo,300,318);
  // A new estimate puts the room clock six ticks further back. The kick
  // still has the same velocity and no new contact has occurred.
  const next=view.frame(echo,317,313);
  assert.ok(next.x>=first.x);
  const moving=sample({...bowlAt(echo,.2),at:465,roomTick:318},{lastTouch:0});
  view.receive(echo,moving,500,324,0);
  assert.ok(view.frame(moving,500,324).x>next.x);
});

test('losing the fast kick holds the preview at the physics limit until the ordered echo', () => {
  const view=new BowlPlayback(), b=sample({at:-175,roomTick:294});
  view.receive(null,b,0,300,0);
  const hit=view.touch(b,{...runner,vx:10},0,0,300,76);
  const early=view.frame(b,0,300);
  const cap=view.frame(b,250,315);
  assert.equal(cap.x,bowlAt(hit,.25).x);
  const stalled=view.frame(b,267,316);
  assert.equal(stalled.x,cap.x,'no slide back to the pre-kick packet');
  assert.equal(stalled.panels.lastTouch,null,'the preview cannot award possession');
  assert.equal(view.touch(b,runner,0,267,316,76),undefined);
  // The authoritative contact was one tick into the shot. The delayed
  // copy arrives 278 ms after the client started moving the ball.
  const echo=sample({...bowlAt(hit,1/HZ),at:78,roomTick:305},{cue:'kick',lastTouch:0});
  assert.equal(view.receive(b,echo,278,317,0),false);
  // An animation callback can carry the start time of a frame which
  // began just before this packet was dispatched.
  const shown=view.frame(echo,270,316);
  assert.ok(shown.x>=stalled.x-.001);
  assert.equal(shown.contacts.kick.tick,early.contacts.kick.tick);
  assert.equal(shown.panels.lastTouch,0);
  assert.equal(view.pending,null);
});

test('a sudden ping spike cannot turn a pre-input snapshot into a miss and replay the kick', () => {
  const view=new BowlPlayback(), b=sample();
  view.receive(null,b,0,300,0);
  const hit=view.touch(b,{...runner,vx:10},0,0,300,75,55);
  const capped=view.frame(b,250,315);
  view.acknowledge(54,325);
  const early=sample({at:275,roomTick:325});
  view.receive(b,early,455,327,0);
  assert.equal(view.frame(early,455,327).x,capped.x);
  view.acknowledge(55,330);
  view.acknowledge(57,332);
  const late=sample({at:330,roomTick:329});
  view.receive(early,late,510,331,0);
  assert.equal(view.frame(late,510,331).x,capped.x);
  const approach=sample({at:345,roomTick:331});
  view.receive(late,approach,525,332,0);
  assert.equal(view.frame(approach,525,332).x,capped.x,'the delayed runner is still approaching');
  const echo=sample({...bowlAt(hit,1/HZ),at:360,roomTick:332},{cue:'kick',lastTouch:0});
  assert.equal(view.receive(approach,echo,540,341,0),false);
  const shown=view.frame(echo,540,341);
  assert.equal(shown.contacts.kick.tick,capped.contacts.kick.tick);
  assert.ok(shown.x>=capped.x-.001);
  assert.equal(view.pending,null);
});

test('a delayed stride can accelerate a slower shot without a rewind or a second impact', () => {
  const view=new BowlPlayback(), b=sample();
  view.receive(null,b,0,300,0);
  view.touch(b,{...runner,vx:10},0,0,300,150,51);
  const capped=view.frame(b,400,324);
  view.acknowledge(51,317);
  const first=sample({x:1.15,vx:6.75,at:240,roomTick:317},{cue:'kick',lastTouch:0});
  assert.equal(view.receive(b,first,420,327,0),false);
  const slow=view.frame(first,425,327);
  assert.equal(slow.x,capped.x);
  const faster=sample({x:2.1,vx:11.625,at:350,roomTick:323},{cue:'kick',lastTouch:0});
  assert.equal(view.receive(first,faster,520,333,0),false);
  const next=view.frame(faster,520,333);
  assert.ok(next.x>=slow.x && next.vx>slow.vx);
  assert.equal(next.contacts.kick.tick,capped.contacts.kick.tick);
  const rebound=sample({x:4.8,vx:-8,at:560,roomTick:336},{lastTouch:0});
  view.receive(faster,rebound,730,346,0);
  assert.ok(view.frame(rebound,730,346).x<next.x,'a real rebound still reverses the shot');
  const again=sample({at:580,roomTick:337},{cue:'kick',lastTouch:0});
  assert.equal(view.receive(rebound,again,750,347,0),true,'a fresh strike makes its own sound');
});

test('a second impulse from the same foot stays quiet after its local flash has faded', () => {
  const view=new BowlPlayback(), b=sample();
  view.receive(null,b,0,300,0);
  const hit=view.touch(b,{...runner,vx:10},0,0,300,97,37);
  view.acknowledge(37,319);
  const first=sample({...hit,vx:8.75,at:405,roomTick:330},{cue:'kick',lastTouch:0});
  assert.equal(view.receive(b,first,580,335,0),false);
  const coast=sample({...bowlAt(first,.1),at:515,roomTick:336},{lastTouch:0});
  view.receive(first,coast,690,342,0);
  assert.equal(coast.contacts,undefined);
  const push=sample({...bowlAt(coast,1/HZ),vx:10.16,at:525,roomTick:337},{cue:'kick',lastTouch:0});
  assert.equal(view.receive(coast,push,716,345,0),false);
  assert.equal(push.contacts,undefined);
  const steal=sample({at:540,roomTick:338},{cue:'kick',lastTouch:1});
  assert.equal(view.receive(push,steal,730,346,0),true);
  assert.equal(steal.contacts.kick.tick,346);
});

test('local misses ease back, stale balls hold, new phases and visits clear previews', () => {
  const view=new BowlPlayback(),b=sample();
  view.receive(null,b,0,300,0);
  assert.ok(!view.touch(b,{...runner,alive:false},0,0,300,10));
  assert.ok(!view.touch(b,runner,-1,0,300,10));
  assert.ok(!view.touch(b,runner,0,850,351,10));
  assert.ok(view.touch(b,runner,0,0,300,15,21));
  const pending=view.frame(b,65,304);
  view.acknowledge(21,304);
  const miss=sample({at:100,roomTick:306});
  view.receive(b,miss,100,306,0);
  const correction=view.frame(miss,100,306);
  assert.ok(correction.x>1 && correction.x<pending.x);
  for(let i=7;i<=30;i++) view.frame(miss,i*1000/HZ,300+i);
  assert.ok(Math.abs(view.frame(miss,510,331).x-1)<.001);
  assert.ok(visibleBall(miss,5500));
  assert.ok(!visibleBall({at:100},5500),'the courtyard has its own expiry');
  assert.ok(view.touch(miss,runner,0,600,336,15));
  const drop=sample({x:-12.7,y:.2},{phase:'drop',endedAt:336});
  view.receive(miss,drop,605,336,0);
  assert.equal(view.frame(drop,605,336).y,.2);
  assert.equal(view.pending,null);
  view.reset();
  assert.equal(view.frame(b,700,342).contacts,undefined);
});

test('a rejected preview cannot swallow a different strike from the same seat', () => {
  const view = new BowlPlayback(), b = sample();
  view.receive(null,b,0,300,0);
  assert.ok(view.touch(b,runner,0,0,300,15,21));
  view.acknowledge(22,306);
  view.acknowledge(23,307);
  const miss = sample({at:100,roomTick:306});
  view.receive(b,miss,100,306,0);
  const kick = sample({at:200,roomTick:312},{cue:'kick',lastTouch:0});
  assert.equal(view.receive(miss,kick,200,312,0),true);
  assert.equal(kick.contacts.kick.tick,312);
});

test('single-sample flashes and bops expire on the room clock, without false celebrations', () => {
  const view=new BowlPlayback();
  const kick=sample({}, {cue:'kick',lastTouch:0,bop:{target:1}});
  const b=sample();
  view.receive(null,kick,0,300,1);
  view.receive(kick,b,15,301,1);
  const play=raxballFrame(b,304,false);
  assert.ok(play.kick>.5 && burstMesh(play,[runner,runner]).length>0);
  const still=raxballFrame(b,304,true);
  assert.equal(still.kick,0);
  assert.equal(burstMesh(still,[runner,runner]),undefined);
  assert.equal(raxballFrame(b,340,false).kick,0);
  assert.equal(raxballFrame(sample({},{phase:'ready'}),300,false),null);
  const finish=winner=>raxballFrame(sample({},{phase:'drop',winner,endedAt:300}),310,false);
  assert.equal(finish(null).wave,0);
  assert.ok(finish(0).wave>0 && burstMesh(finish(0),[]).length>0);
});

test('pointers track the lens and avoid the scoreboard, own seat and inactive rivals', () => {
  const w=320,h=200, camera=new Projector({});
  camera.camera({x:0,y:1.7,z:0},{x:0,y:1.7,z:1},w/h);
  const hud={safeX:4,safeY:4,unit:1}, pack=createPack(w,h,hud);
  pack.claim('score',{x:0,y:0,w:110,h:50});
  const players=[runner,{...runner,x:-2,z:6},{...runner,midlife:true},{...runner,alive:false}];
  const draw = (x,z) => matchPointers(raxballFrame(sample({x,z}),320,false),camera,players,0,w,h,hud,pack,[]);
  const on=draw(0,6);
  assert.equal(on.spots.filter(s=>s.id==='raxball-ball').length,2);
  assert.equal(on.spots.filter(s=>s.id==='raxball-rival').length,1);
  const off=draw(2,-4);
  assert.ok(off.spots.some(s=>s.id==='raxball-ball-edge' && s.x<20));
  const below = sample({x:0,z:.25,contacts:{kick:{tick:318}}});
  const flash = matchPointers(raxballFrame(below,320,false),camera,players,0,w,h,hud,pack,[]);
  assert.ok(flash.spots.some(s=>s.id==='raxball-kick'));
  const still = matchPointers(raxballFrame(below,320,true),camera,players,0,w,h,hud,pack,[]);
  assert.ok(!still.spots.some(s=>s.id==='raxball-kick'));
  for (const {spots} of [on,off,draw(-2,-4),flash,still]) {
    for (const box of spots) {
      assert.ok(pack.clear(box));
      assert.ok(box.x>=4 && box.y>=4 && box.x+box.w<=w-4 && box.y+box.h<=h-4);
    }
  }
});

test('the kick shares one spatial source and a hard shot has a stronger attack and ring', () => {
  const strike = vx => {
    const parts=[], sources=[], bus={};
    Sfx.prototype.soccer.call({
      ready:true, positionedOutput(place) { sources.push(place); return bus; },
      voice(hz,d,opts) { parts.push({hz,d,...opts}); },
      noise(d,opts) { parts.push({d,...opts}); },
    },'kick',{x:2,y:3,z:4,vx});
    assert.deepEqual(sources,[{x:2,y:3,z:4}]);
    assert.ok(parts.every(p=>p.bus===bus && p.d<.3 && p.volume>0));
    return parts;
  };
  const soft=strike(1), hard=strike(16);
  assert.ok(hard.length>soft.length && hard[0].volume>soft[0].volume);
  assert.ok(hard[1].attack<=.003 && hard[1].slide<1);
});
