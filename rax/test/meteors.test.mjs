import test from 'node:test';
import assert from 'node:assert/strict';
import { APPROACH, SEA_PERIOD, WASH_END, openWater, voyage } from '../bowl-ship.mjs';
import { WALK } from '../bowl-walk.mjs';
import { drawMeteors, shower } from '../meteors.mjs';
import { Sfx } from '../sfx.mjs';

const at = seconds => voyage(Date.UTC(2026,11,13)/1000 + seconds);

test('four showers between breakers, synchronized even for late arrivals', () => {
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
    assert.deepEqual([...strikes.values()],[5,5,5,5]);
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
  assert.ok(splash && splash.y<near.y && splash.size===1);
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
  assert.deepEqual(pitches,[650,135,650,135]);
  sfx.meteors(at(74.5));
  assert.equal(pitches.length,4);
});
