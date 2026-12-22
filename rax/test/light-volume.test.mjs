import test from 'node:test';
import assert from 'node:assert/strict';
import { LIGHT_FLOATS, LightVolumes, lightTransform } from '../light-volume.mjs';
import { bowlLights, bowlVolumes } from '../bowl-light.mjs';
import { flowerDome, flowerLights } from '../flower-dome.mjs';
import { plantFlower } from '../freaky-flower.mjs';

const camera={eye:{x:0,y:0,z:0},right:[1,0,0],up:[0,1,0],forward:[0,0,1],sx:1,sy:1};
const pink=[1,.1,.5];

test('the light stream clips offscreen sources, bounds a near crossing and reuses its storage',()=>{
  const v=new LightVolumes().begin(camera,0,false,0);
  for (const p of [[0,0,-1],[5,0,3],[0,-5,3]]) v.glint(p,.2,pink,1);
  assert.equal(v.count,0);
  assert.equal(v.data,undefined);
  v.line([0,0,-1],[0,0,3],.3,pink,1);
  assert.equal(v.count,1);
  assert.deepEqual([...v.data.slice(0,4)],[-1,-1,1,1]);
  const data=v.data, capacity=data.length/LIGHT_FLOATS;
  for (let i=0;i<capacity;i++) v.glint([0,0,2],.3,pink,1);
  assert.equal(v.count,capacity);
  v.begin(camera,1,false,0);
  assert.equal(v.count,0);
  assert.equal(v.data,data);
});

test('a glow on a tipped pad travels with the mesh in roll, pitch, yaw order',()=>{
  const p=lightTransform(3,4,5,Math.PI/2,Math.PI/2,2,Math.PI/2)([1,2,3]);
  for (const [i,v] of [5,-2,9].entries()) assert.ok(Math.abs(p[i]-v)<1e-6);
});

test('the beam freezes with the clock and drops drifting dust for still and low quality views',()=>{
  function beam(time,still=false,quality=0) {
    const v=new LightVolumes().begin(camera,time,still,quality);
    v.beam([0,1,4],[0,-1,4],.1,.4,pink,.8,7);
    return [...v.data.slice(0,LIGHT_FLOATS*v.count)];
  }
  const a=beam(4);
  assert.ok(a.length>LIGHT_FLOATS);
  assert.deepEqual(beam(4),a);
  assert.notDeepEqual(beam(5),a);
  assert.deepEqual(beam(5,true),a.slice(0,LIGHT_FLOATS));
  assert.deepEqual(beam(5,false,2),a.slice(0,LIGHT_FLOATS));
});

test('the torch lights nearby surfaces even when the source is behind the eye',()=>{
  const v=new LightVolumes().begin(camera,0,false,0);
  v.point([.3,0,-.2],5,[1,.3,.05],.5);
  assert.equal(v.count,1);
  assert.deepEqual([...v.data.slice(0,4)],[-1,-1,1,1]);
  assert.equal(v.data[15],4);
  v.blob([.3,0,-.2],.075,[1,.3,.05],.5);
  assert.equal(v.count,1);
  v.blob([.3,0,1],.075,[1,.3,.05],.5);
  assert.equal(v.count,2);
  assert.equal(v.data[LIGHT_FLOATS+15],5);
});

test('the eight bowl lamps follow night, game and FF colours, with ball play taking precedence',()=>{
  const v=new LightVolumes(), eye={x:0,y:0,z:-32};
  function lamps(night,game,flower) {
    v.begin({...camera,eye},4,true,0);
    bowlVolumes(v,bowlLights(night,game,flower),flower);
    return v.count;
  }
  assert.equal(lamps(0),0);
  assert.equal(lamps(1),16);
  const flower=flowerLights(plantFlower(0,1),4);
  assert.equal(lamps(0,null,flower),16);
  const rgb=offset=>[...v.data.slice(offset+12,offset+15)];
  for (const [i,dye] of [flower.score.rim,flower.score.lamp].entries()) {
    const color=rgb(i*2*LIGHT_FLOATS);
    const moon=i ? [.48,.42,1] : [.32,.72,1];
    const blend=moon.map((v,j)=>v+(dye[j]-v)*flower.power);
    assert.ok(color.every((c,j)=>Math.abs(c-.18*flower.power*blend[j])<1e-6));
  }
  assert.equal(lamps(0,{power:1,kick:0,ball:{x:1,y:2,z:3}},flower),16);
  assert.ok(rgb(0)[0]<rgb(0)[2] && rgb(2*LIGHT_FLOATS)[0]>rgb(2*LIGHT_FLOATS)[2]);
  const glints=[];
  flowerDome([new Float32Array([0,0,2350,0,0,0])],flower,(p,color,power)=>glints.push({p,color,power}));
  // Flower one has ten ribs. The eight fixed bowl lamps are separate.
  assert.equal(glints.length,10*2*5);
  assert.ok(glints.every(({p,color,power})=>p.every(Number.isFinite) &&
    [flower.score.lamp,flower.score.rim].includes(color) && power>0));
});
