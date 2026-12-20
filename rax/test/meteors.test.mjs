import test from 'node:test';
import assert from 'node:assert/strict';
import { APPROACH, SEA_PERIOD, WASH_END, deckWaterLevel, oceanGrid, openWater, surfAt, voyage, waterSurface } from '../bowl-ship.mjs';
import { WALK } from '../bowl-walk.mjs';
import { paintWash } from '../bowl-wash.mjs';
import { model } from '../paint.mjs';
import { drawMeteors, shower } from '../meteors.mjs';
import { Sfx } from '../sfx.mjs';

const at = seconds => voyage(Date.UTC(2026,11,13)/1000 + seconds);

test('two showers between breakers, synchronized even for late arrivals', () => {
  for (const cycle of [-1,0,1,2,400]) {
    const strikes = new Map();
    for (let tick=0; tick<SEA_PERIOD*8; tick++) {
      const time=cycle*SEA_PERIOD+tick/8, course=at(time);
      const event=shower(course);
      if (!event) continue;
      assert.ok(course.wash.age>=WASH_END && course.wash.age<SEA_PERIOD-APPROACH);
      assert.deepEqual(shower(at(time)),event);
      for (const {dt,x,y,z,radius} of event.falling) {
        if (dt<0 || dt>=1/8) continue;
        assert.ok(Math.hypot(x,z)-radius>WALK.outer);
        assert.equal(y,openWater(course,x,z));
        strikes.set(event.id,(strikes.get(event.id)??0)+1);
      }
    }
    assert.deepEqual([...strikes.keys()],[2*cycle,2*cycle+1]);
    assert.deepEqual([...strikes.values()],[5,5]);
  }
});

test('the large meteor descends, gives way to spray and clears', () => {
  const frames = seconds => {
    const draws=[];
    drawMeteors(at(seconds),(mesh,x,y,z,yaw,pitch,size)=>{
      assert.ok(mesh.length && mesh.every(Number.isFinite));
      assert.ok([x,y,z,yaw,pitch,size].every(Number.isFinite));
      draws.push({x,y,z,size});
    });
    return draws;
  };
  assert.deepEqual(frames(65),[]);
  const incoming=frames(72.65).filter(d=>d.size>1);
  assert.equal(incoming.length,2);
  const near=frames(73.3).find(d=>d.size>1);
  assert.ok(near.y<incoming[0].y && near.x>incoming[0].x);
  const splash=frames(74.15).find(d=>d.z===near.z);
  // (The plume stands on the swell where it struck, which has moved since the meteor was a moment above it.)
  assert.ok(splash && splash.y<near.y+.5 && splash.size===1);
  assert.deepEqual(frames(76),[]);
});

test('flyby and impact each sound once per shower without replaying missed cues', () => {
  const sfx=new Sfx(), pitches=[];
  Object.defineProperty(sfx,'ready',{value:true});
  sfx.audio={currentTime:0};
  sfx.environmentOutput=sfx.positionedOutput=sfx.wet=sfx.noise=()=>{};
  sfx.voice=frequency=>pitches.push(frequency);
  for (const t of [71.85,71.9,73.45,73.5,74.5]) sfx.meteors(at(t));
  assert.deepEqual(pitches,[650,135]);
  for (let tick=760; tick<1100; tick++) sfx.meteors(at(tick/10));
  assert.deepEqual(pitches,[650,135]);
  for (let tick=1100; tick<1500; tick++) sfx.meteors(at(tick/10));
  assert.deepEqual(pitches,[650,135,650,135]);
  sfx.meteors(at(74.5));
  assert.equal(pitches.length,4);
});

test('the largest impact sends two shrinking crests over the rail, then leaves dry stone', () => {
  const impact=73.35;
  const {x,z}=shower(at(impact)).falling.find(r=>r.radius>1);
  const distance=Math.hypot(x,z);
  const centre=impact+distance/7.5;
  const rail=at(centre-15/7.5);
  assert.ok(deckWaterLevel(rail,15*x/distance,15*z/distance)>WALK.y+1);
  assert.equal(deckWaterLevel(rail,0,0),-Infinity);
  const first=at(centre), second=at(centre+1.4);
  const depth=deckWaterLevel(first,0,0), echo=deckWaterLevel(second,0,0);
  assert.ok(depth>.7 && echo>.3 && echo<depth);
  assert.equal(waterSurface(first,0,0,2),depth);
  assert.ok(surfAt(first,{x:0,y:2,z:0})>.9);
  for(const t of [impact-.1,centre+.7,centre+2.2,impact+9]) {
    assert.equal(deckWaterLevel(at(t),0,0),-Infinity);
  }
  for(const course of [first,second]) {
    const mesh=model(m=>paintWash(m,course,true));
    assert.ok(mesh.length && mesh.every(Number.isFinite));
    const vertex=mesh.findIndex((v,i)=>i%6===0 && v===0 && mesh[i+2]===0);
    assert.ok(vertex>=0 && Math.abs(mesh[vertex+1]-deckWaterLevel(course,0,0))<1e-5);
  }
  assert.equal(model(m=>paintWash(m,at(impact+9),true)).length,0);
});

test('offshore impact rings lift swimmers and the ocean mesh with matching slopes', () => {
  const course=at(74.6), base={...course,surge:undefined};
  const mesh=oceanGrid().update(course,{x:0,z:15});
  let matches=0;
  for(let i=0;i<mesh.length;i+=6) {
    const x=mesh[i], z=mesh[i+2];
    if(Math.abs(Math.hypot(x,z)-20)>.0001) continue;
    const slope={}, y=openWater(course,x,z,slope);
    if(y-openWater(base,x,z)<2) continue;
    assert.equal(waterSurface(course,x,z),y);
    assert.ok(Math.abs(mesh[i+1]-y)<1e-5);
    const eps=.0001;
    const dx=(openWater(course,x+eps,z)-openWater(course,x-eps,z))/(2*eps);
    const dz=(openWater(course,x,z+eps)-openWater(course,x,z-eps))/(2*eps);
    assert.ok(Math.abs(dx-slope.dx)<1e-6 && Math.abs(dz-slope.dz)<1e-6);
    assert.ok(Math.abs(mesh[i+3]*2-1-dx)<1e-5 && Math.abs(mesh[i+4]*2-1-dz)<1e-5);
    matches++;
  }
  assert.ok(matches>0);
});
