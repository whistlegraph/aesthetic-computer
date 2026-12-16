import test from 'node:test';
import assert from 'node:assert/strict';
import { SprayCloud } from '../spray-particles.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { model, boxesOf } from '../paint.mjs';

const red = {color:0xff0000, side:0x990000, top:0xffaaaa};
const still = {x:0,y:0,z:0}, air = {x:0,y:2,z:6,air:true};
const half = 14;
const sample = (cloud, now) => {
  const boxes = [];
  const count = cloud.draw(now,half,(...box)=>boxes.push(box));
  assert.equal(count,boxes.length);
  return boxes;
};

test('same cloud at slow and fast frame rates, no duplicate births per view', () => {
  function stream(step, pressure) {
    const cloud = new SprayCloud(()=>.5);
    for (let time=0;time<=200;time+=step) {
      const emit = () => cloud.emit(time,'a',[0,2,0],{...air,pressure},.3,red,still,half);
      emit();
      const first = sample(cloud,time);
      emit();
      assert.deepEqual(sample(cloud,time),first);
    }
    return sample(cloud,200);
  }
  const fast = stream(10,1);
  assert.deepEqual(fast,stream(50,1));
  assert.ok(stream(50,.2).length < fast.length);
  assert.equal(stream(50,0).length,0);
});

test('each can leaves an independent trail of colored solid grains', () => {
  const cloud = new SprayCloud(()=>.5);
  const blue = {color:0x0000ff,side:0x000099,top:0xaaaaff};
  cloud.emit(0,'a',[0,2,0],air,.3,red,still,half);
  cloud.emit(0,'b',[5,2,0],air,.3,blue,still,half);
  const before = sample(cloud,0);
  cloud.emit(30,'a',[3,2,0],air,.3,red,still,half);
  const after = sample(cloud,30);
  assert.ok(after[0][2] > before[0][2] && after[0][0] < .1);
  assert.ok(after.some(([x,,,,,,color])=>x>4 && color===blue.color));
  assert.ok(after.some(([x,,,,,,color])=>x>1 && x<2 && color===red.color));
  const mesh = model(({box}) => cloud.draw(60,half,box));
  assert.ok(boxesOf(mesh).every(b=>b.w>0 && b.w===b.h && b.h===b.d));
  assert.equal(sample(cloud,1000).length,0);
  assert.equal(cloud.nozzles.size,0);
});

test('overspray rebounds above the curved bank and drifts with the wind', () => {
  const x=12, floor=bowlHeight(x,0,half);
  function splash(wind) {
    const cloud = new SprayCloud(()=>.1);
    cloud.emit(0,'a',[x,floor+1,0],{x,y:floor,z:0},.15,red,wind,half);
    const drops = sample(cloud,150);
    assert.ok(drops.length>0);
    for (const [x,y,z] of drops) assert.ok(y>bowlHeight(x,z,half));
    assert.equal(sample(cloud,500).length,0);
    return drops[0][0];
  }
  assert.ok(splash({...still,x:4})>splash(still));
});

test('large flakes catch light in flight and return to their own ink', () => {
  const cloud = new SprayCloud(()=>.98);
  cloud.emit(0,'a',[0,2,0],{x:0,y:0,z:0},0,red,still,half);
  const first=cloud.grains[0];
  const at = t=>sample(cloud,first.born+t*first.flight*1000)[0];
  assert.equal(at(.1)[6],red.color);
  assert.deepEqual(at(.25).slice(6),[0xfff9e4,red.side,0xffffff]);
  assert.equal(at(.8)[6],red.color);
});

test('a paused renderer resumes without a backlog and room changes clear the cloud', () => {
  const cloud = new SprayCloud(()=>.4);
  const frame = now => {
    cloud.emit(now,'a',[0,2,0],air,.3,red,still,half);
    return sample(cloud,now);
  };
  assert.deepEqual(frame(0),frame(60000));
  cloud.clear();
  assert.equal(sample(cloud,60001).length,0);
  assert.equal(cloud.nozzles.size,0);
});
