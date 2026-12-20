import test from 'node:test';
import assert from 'node:assert/strict';
import { WALK } from '../bowl-walk.mjs';
import { voyage } from '../bowl-ship.mjs';
import { drawChimes, windChimes } from '../pool-view.mjs';
import { Sfx } from '../sfx.mjs';

const start = Date.UTC(2026,11,17)/1000;
const docked = {up:[0,1,0],right:[1,0,0],forward:[0,0,1],speed:0,heading:0};
const breeze = {wind:10,gust:14,from:120};

function sail(stride, weather, course) {
  const step = windChimes(), hits = [];
  let bells;
  for (let i=0;i<=60*60;i+=stride) {
    const t = start+i/60;
    bells = step(t,weather,course || voyage(t),null,(at,n,power)=>{
      const b = bells[n];
      // The clapper has reached the inside of the cup at the instant it rings.
      const gap = Math.abs(Math.sin(b.sail-b.cup))*.4;
      assert.ok(Math.abs(gap-(.14-.043)) < 1e-9);
      assert.ok(Math.abs(Math.hypot(at.x-b.x,at.y-b.y,at.z-b.z) - b.size*.4) < 1e-9);
      assert.ok(power>0 && power<=1);
      hits.push({at,n,power,t:b.last});
    });
  }
  return hits;
}

test('a stationary, sheltered rail is quiet, the sailing bowl makes its own breeze',()=>{
  assert.deepEqual(sail(4,null,docked),[]);
  assert.ok(sail(4,null,null).length>0);
});

test('the rocking bowl rings its bells with no wind and no way on, and a level one stays quiet',()=>{
  const step = windChimes(), level = windChimes();
  let rocked = 0, bells;
  for (let i=0;i<=30*60*60;i+=2) {
    const t = start+i/60, course = {...voyage(t),speed:0};
    bells = step(t,null,course,null,()=>rocked++);
    level(t,null,{...course,rates:[0,0,0]},null,()=>assert.fail('rang without a roll'));
  }
  // A handful a minute: the swell is heard, and it never becomes a peal.
  assert.ok(rocked > 60 && rocked < 900, String(rocked));
  assert.ok(bells.every(b=>Number.isFinite(b.sail) && Number.isFinite(b.cup)));
});

test('all five chimes strike at the same instants at 60 and 15 fps in the same wind',()=>{
  const hits = sail(1,breeze,docked);
  assert.deepEqual(sail(4,breeze,docked),hits);
  assert.deepEqual([...new Set(hits.map(h=>h.n))].sort(),[0,1,2,3,4]);
  const last = new Map();
  for (const {n,t} of hits) {
    if (last.has(n)) assert.ok(t-last.get(n)>1);
    last.set(n,t);
  }
});

test('joins, jumps and paused audio never replay old impacts',()=>{
  const step = windChimes();
  for (const seconds of [0,0,30,-10,120,125]) {
    const bells = step(start+seconds,breeze,docked,null,()=>assert.fail('stale strike'));
    assert.ok(bells.every(b=>Number.isFinite(b.sail) && Math.abs(b.sail-b.cup)<.25));
  }
  for (let i=1;i<=600;i++) step(start+125+i/60,breeze,docked,null,null);
  step(start+135,breeze,docked,null,()=>assert.fail('backlog'));
});

test('slow frames keep the pendulums moving and only sound recent strikes',()=>{
  const expected = sail(1,breeze,docked).filter(hit=>Math.ceil(hit.t*2)/2-hit.t <= .25);
  assert.ok(expected.length>0);
  assert.deepEqual(sail(30,breeze,docked),expected);
});

test('brackets sit on posts, meshes are reused and reduced motion keeps the chimes still',()=>{
  const bells = windChimes()(start,breeze,docked);
  const draw = reduce=>{
    const calls=[];
    drawChimes((...args)=>calls.push(args),bells,reduce);
    return calls;
  };
  const normal = draw(false), still = draw(true);
  assert.equal(normal.length,15);
  for (const b of bells) {
    const i=b.step*3;
    assert.ok(Math.abs(Math.hypot(b.x-.45*b.tx,b.z-.45*b.tz)-WALK.railAt)<1e-9);
    assert.ok(Math.abs(b.y-1.14-WALK.rail-WALK.y)<1e-9);
    // (Two groups, one past each end of the floor piano: bell-grip.mjs CHIME.posts.)
    assert.ok(Math.min(Math.abs(b.yaw*32/Math.PI-3.4),Math.abs(b.yaw*32/Math.PI-28.6))<=1+1e-9);
    assert.equal(normal[i+1][7],b.cup);
    assert.equal(normal[i+2][7],b.sail);
    for (let j=i;j<i+3;j++) {
      assert.ok(normal[j][0].every(Number.isFinite));
      assert.equal(normal[j][0],still[j][0]);
      assert.equal(still[j][7] || 0,0);
    }
  }
});

test('the bell partials share one spatial source, follow strike strength and respect mute',()=>{
  let audible = true;
  const sfx = new Sfx({audible:()=>audible});
  sfx.audio = {state:'running'};
  const voices=[], at={x:16,y:5.8,z:1}, bus={}, bed={};
  let placed=0;
  sfx.environmentOutput = ()=>bed;
  sfx.positionedOutput = (p,d,target)=>{
    assert.equal(p,at);
    assert.equal(target,bed);
    placed++;
    return bus;
  };
  sfx.voice = (freq,seconds,options)=>voices.push({freq,seconds,...options});
  sfx.windBell(at,0,.2);
  sfx.windBell(at,0,1);
  sfx.windBell(at,4,1);
  audible=false;
  sfx.windBell(at,1,1);
  assert.equal(placed,3);
  assert.equal(voices.length,9);
  assert.ok(voices.every(v=>v.type==='sine' && v.bus===bus && v.volume>0 && v.volume<.04));
  assert.equal(voices[0].freq,392);
  assert.ok(voices[0].volume<voices[3].volume);
  assert.ok(voices[0].seconds>voices[2].seconds);
  assert.ok(voices[6].freq>voices[0].freq);
});
