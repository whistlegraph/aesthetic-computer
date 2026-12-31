import test from 'node:test';
import assert from 'node:assert/strict';

// The Origin ship, with the same geometry as a browser.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match, HEAD } = await import('../match.mjs');
const { HZ, SCHEME_LEAD, STAGE, STAGE_HALF, roofBoxes, CFG } = await import('../world.mjs');
const { HATCH_HOMES, HATCHES, HATCH_OPEN_TICKS, REEL_STOPS, hatchPoint, reelAt, spinHeads, headsCues, rocketDoorCue } = await import('../heads-round.mjs');
const { ROCKET_BUTTON, launchers, rocketDoorTick } = await import('../raxette.mjs');
const { carryPose } = await import('../sights.mjs');
const { headsLights, combatGuide, loanPose } = await import('../heads-show.mjs');
const { bowlLights, stoneGlow } = await import('../bowl-light.mjs');
const { rackFor } = await import('../armory.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

function court(count=1) {
  const m = new Match();
  m.half = STAGE_HALF;
  m.now = () => Date.UTC(2026,11,13,0,1,30);
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  m.setStageScheme('practice');
  m.stageChanged = () => m.setObjects(m.headsRound ? rackFor(STAGE,HATCHES.map((_,i)=>i),HATCH_HOMES) : []);
  for (let i=0;i<count;i++) {
    const button=HATCHES[0], p=m.seats[m.join()].player;
    Object.assign(p,{x:button.x*.8,z:button.z*.8,y:CFG.eyeHeight,skyEntry:false,onGround:true,alive:true});
  }
  m.random = () => .01;
  assert.ok(m.pressStone('flying-heads',0,0));
  return m;
}
function step(m,ticks) { for(let i=0;i<ticks;i++) m.step(); }
const hatches = m => [...m.items.values()].filter(it=>it.onHatch);

test('the server samples three reels once and everybody sees the same stops',()=>{
  const rolls=[0,.38,.99], round=spinHeads(70,()=>rolls.shift());
  assert.deepEqual(round.lineup,['head','kite','anvil']);
  assert.deepEqual(rolls,[]);
  for (let i=0;i<3;i++) {
    const t=round.start+REEL_STOPS[i];
    assert.ok(!reelAt(round,t-1,i).landed);
    assert.equal(reelAt(round,t-1,i).next,round.lineup[i]);
    assert.deepEqual(reelAt(round,t,i),{kind:round.lineup[i],landed:true,offset:0});
    assert.equal(reelAt(round,round.start,i,true).offset,0);
    assert.ok(t<round.start+SCHEME_LEAD);
  }
});

test('the announcer follows the live spin once, dropping stale calls and unneeded pickup prompts',()=>{
  const headsRound=spinHeads(40,()=>.6);
  const at=(age,left=3)=>({headsRound,tick:40+age,left});
  assert.deepEqual(headsCues({},at(0)),{line:0});
  assert.equal(headsCues(at(0),at(0)),undefined);
  for(const [stop,t] of REEL_STOPS.entries()) assert.deepEqual(headsCues(at(t-2),at(t+1)),{stop});
  const t=Math.round(HZ*1.14);
  assert.deepEqual(headsCues(at(t-1),at(t)),{line:1});
  assert.notEqual(headsCues(at(t-1),at(t),true)?.line,1);
  assert.deepEqual(headsCues(at(SCHEME_LEAD-1),at(SCHEME_LEAD)),{line:2});
  assert.equal(headsCues({},at(HZ*8)),undefined);
  assert.equal(headsCues({},at(SCHEME_LEAD)),undefined);
  assert.equal(headsCues({},at(t)),undefined);
  assert.equal(headsCues(at(2),at(HZ*8,2)),undefined);
  assert.deepEqual(headsCues(at(HZ*8),at(HZ*8+1,2)),{line:3});
  const ended=at(HZ*10,0);
  ended.headsRound={...headsRound,result:'won',ended:ended.tick};
  assert.deepEqual(headsCues(at(HZ*10-1,1),ended),{line:4});
  assert.equal(headsCues(ended,{...ended,tick:ended.tick+1}),undefined);
});

test('indicators direct unarmed players to a stocked hatch, then pick only live targets',()=>{
  const m=court();
  step(m,HZ);
  const me=m.seats[0].player, items=m.snapshot().items;
  const heads=[[1,9,1,9],[2,1,1,0]];
  const gun=combatGuide(me,0,true,items,heads,false);
  assert.equal(gun.targets.length,1);
  assert.ok(gun.targets[0].pickup && Math.abs(gun.targets[0].x-HATCH_HOMES[0].x)<.02);
  assert.deepEqual(combatGuide(me,0,true,items,heads,true).targets.map(p=>p.x),[9,1]);
  const petals=[{x:3,y:2,z:3,exposed:false},{x:4,y:1,z:1,exposed:true}];
  assert.deepEqual(combatGuide(me,0,false,[],[],true,petals).targets.map(p=>p.x),[4]);
  const duel={kind:'rocket',holders:[0,1]};
  assert.equal(combatGuide(me,2,false,[],[],true,[],duel,[me,me]),undefined);
  assert.equal(combatGuide(me,0,false,[],[],true,[],duel,[me,me]).scheme,'rocket');
});

test('a gun comes out of the Flying Heads socket and stays reachable, even with one player',()=>{
  const m=court(), s=m.seats[0];
  assert.equal(hatches(m).length,1);
  assert.equal(hatches(m)[0].stageSlot,0);
  assert.equal(m.snapshot().items.filter(it=>it.stageSlot!=null).length,1,'spare guns stay on the server');
  for(const it of hatches(m)) {
    const stone=HATCHES[it.stageSlot];
    assert.ok(Math.hypot(it.x,it.z)>Math.hypot(stone.x,stone.z));
  }
  m.reachForItem(s,true);
  assert.ok(!s.grab,'cannot grab through the door');
  step(m,HZ);
  for(const it of hatches(m)) {
    const {x,y,z}=hatchPoint(it.stageSlot);
    assert.deepEqual([it.x,it.y,it.z],[x,y,z]);
    assert.ok(Math.hypot(x,z)>11);
    assert.equal(it.rackAt,null);
  }
  assert.equal(m.snapshot().items.filter(it=>it.onHatch && !it.away).length,1);
  m.reachForItem(s,true);
  assert.ok(s.grab,'aimed pickup from initial position');
  step(m,28);
  const borrowed=m.held(0);
  assert.ok(borrowed && !borrowed.onHatch);
  step(m,HZ+10);
  assert.equal(m.held(0),borrowed);
  assert.equal(m.snapshot().items.filter(it=>it.stageSlot!=null).length,2,'one socket and the loan');
  const next=hatches(m).find(it=>it.stageSlot===borrowed.stageSlot);
  assert.ok(next && next!==borrowed && !next.awayUntil && !next.rackAt);
  assert.equal(hatches(m).length,1);
});

test('two players can take turns at one hatch without duplicating weapons or losing the first gun',()=>{
  const m=court(2);
  step(m,HZ);
  const {x,z}=HATCH_HOMES[0];
  for(const s of m.seats) if(s) Object.assign(s.player,{x:x*.91,z:z*.91});
  step(m,12);
  assert.equal([m.held(0),m.held(1)].filter(Boolean).length,1);
  step(m,HZ*1.5);
  const first=m.held(0), second=m.held(1);
  assert.ok(first && second && first.id!==second.id);
  assert.equal(first.stageSlot,0);
  assert.equal(second.stageSlot,0);
  assert.equal(hatches(m).length,1);
  assert.equal(hatches(m).filter(it=>it.stageSlot===0).length,1);
});

test('each press deals exactly one wave, followed by a short result and an unlocked bowl',()=>{
  const m=court(), first=m.headsRound;
  assert.equal(m.snapshot().headsRound.start,m.tick);
  step(m,SCHEME_LEAD+Math.round(2*HEAD.gap*HZ));
  assert.deepEqual(m.heads.map(h=>h.kind||'head'),first.lineup);
  assert.equal(m.snapshot().left,3);
  for (const h of m.heads) m.bullets.push({x:h.x,y:h.y,z:h.z-.54,vx:0,vy:0,vz:32,owner:0,born:m.tick,safeUntil:m.tick+HZ,bounces:0,id:5000+m.bullets.length});
  step(m,5);
  assert.equal(m.stageScheme,'practice');
  assert.equal(m.snapshot().headsRound.result,'won');
  assert.equal(m.snapshot().bowlTurn,1);
  assert.equal(m.items.size,0);
  step(m,6*HZ);
  assert.equal(m.wave,0);
  assert.equal(m.heads.length,0);
  assert.equal(m.snapshot().headsRound,undefined);
  const {x,z}=HATCHES[0];
  Object.assign(m.seats[0].player,{x:x*.8,z:z*.8});
  assert.ok(!m.pressStone('flying-heads',0,0));
  m.random=()=>.99;
  assert.ok(m.pressStone('flying-heads',0,1));
  assert.notDeepEqual(m.headsRound.lineup,first.lineup);
});

test('the rocket stone slides clear before the Rox pops, once for both draws',()=>{
  const slot=HATCHES.indexOf(ROCKET_BUTTON), open=HATCH_OPEN_TICKS;
  const first={id:launchers[1],issuedAt:0}, second={id:launchers[0],issuedAt:HZ};
  const at=(tick,items=[first])=>({duel:{kind:'rocket'},tick,items});
  assert.equal(rocketDoorCue({},at(0)),'open');
  assert.equal(rocketDoorCue(at(0),at(0)),undefined);
  assert.equal(rocketDoorCue(at(open-1),at(open+1)),'pop');
  assert.equal(rocketDoorCue(at(open),at(open+2)),undefined);
  assert.equal(rocketDoorCue(null,at(open)),undefined);
  assert.equal(rocketDoorCue({},at(HZ)),undefined);
  assert.equal(rocketDoorTick([second,first]),0);
  assert.equal(rocketDoorCue(at(HZ-1),at(HZ,[second,first])),undefined);
  const pose=t=>loanPose(ROCKET_BUTTON,t,t);
  assert.deepEqual(pose(open).pose,pose(0).pose);
  const out=pose(open+HZ*.25);
  assert.equal(out.pose.x,HATCH_HOMES[slot].x);
  assert.equal(out.pose.z,HATCH_HOMES[slot].z);
  assert.equal(pose(HZ),null);
  assert.deepEqual(loanPose(ROCKET_BUTTON,0,HZ).pose,out.pose);
});

test('flower guns and launchers emerge from the right wall, then follow the moving hand',()=>{
  for (const site of [HATCHES[3],HATCHES[4]]) {
    const start=loanPose(site,0), out=loanPose(site,HZ*.25), reaching=loanPose(site,HZ*.41);
    const radius=p=>Math.hypot(p.x,p.z);
    assert.ok(radius(start.pose)>radius(site));
    assert.ok(radius(out.pose)<radius(site));
    assert.equal(start.t,0);
    const target={x:1,y:1.6,z:0,yaw:0,pitch:0};
    const initial=carryPose(null,target,1,150,start);
    assert.deepEqual(initial.pose,start.pose);
    const next=carryPose(initial,target,1,560,reaching);
    assert.ok(next.reach>0 && next.reach<1);
    assert.ok(radius(next.pose)<radius(site) && radius(next.pose)>radius(target));
    assert.equal(loanPose(site,HZ),null);
    assert.deepEqual(carryPose(next,target,1,750).pose,target);
  }
});

test('the combat lights fill the dome and radiate from centre court with a static reduced-motion setting',()=>{
  const roll=spinHeads(0,()=>.33);
  const show=headsLights(roll,SCHEME_LEAD,[]);
  assert.ok(show.open && show.power && show.heat);
  const lights=bowlLights(0,null,show);
  assert.ok(lights[6]<-2.5);
  const a=[],b=[];
  stoneGlow(a,0,0,lights);
  stoneGlow(b,.13,5.73,lights);
  assert.ok(a[0]+a[1]+a[2]>b[0]+b[1]+b[2]);
  const reduced=headsLights(roll,HZ,[],true);
  assert.equal(reduced.wave,0);
  assert.equal(reduced.beat,0);
  assert.equal(reduced.heat,0);
  assert.equal(headsLights({...roll,result:'won',ended:9*HZ},12*HZ,[]),null);
});
