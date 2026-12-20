import test from 'node:test';
import assert from 'node:assert/strict';
import { OskiewarScene3D } from '../../xbox/live/scene3d.mjs';
import { Projector } from '../project.mjs';
import { drawFlowerGarden } from '../flower-garden.mjs';
import { drawFlowerFire, flowerBurn } from '../flower-fire.mjs';
import { drawFlower, flowerTargets, flowerVolley, plantFlower, FLOWER_COUNT } from '../freaky-flower.mjs';
import {
  skinOf, setSkin, SKIN_FLOATS, PETAL_SURFACE, EYE_SURFACE, STEM_SURFACE, FACE_SURFACE,
  FLOWER_GLOW_SURFACE, FLOWER_INK_SURFACE,
} from '../skin.mjs';

const eye={x:.5,y:1.7,z:-8};
const garden=(f,t,still=false,sparse=false)=>{
  const calls=[];
  drawFlowerGarden((...args)=>calls.push(args),f,t,null,still,sparse);
  return calls;
};
const tris=calls=>calls.reduce((n,[mesh])=>n+mesh.length/18,0);
function checkSurface(mesh,tag) {
  const skin=skinOf(mesh);
  assert.equal(skin.length,mesh.length/18*SKIN_FLOATS);
  for (let i=0;i<skin.length;i+=SKIN_FLOATS) assert.equal(skin[i],tag);
}

test('each recording grows in shared instances that sway, settle and fade with the root',()=>{
  const seeds=new Set();
  for (let n=1;n<=FLOWER_COUNT;n++) {
    const f=plantFlower(1,n);
    assert.equal(garden(f,1).length,0);
    const growing=garden(f,1.7), alive=garden(f,4);
    assert.ok(tris(alive)>tris(growing) && tris(alive)<=10*88+16*21);
    for (const [mesh] of growing) checkSurface(mesh,FLOWER_INK_SURFACE);
    const sparse=garden(f,4,false,true);
    assert.ok(tris(sparse)<=700 && tris(sparse)<.66*tris(alive));
    for(const [mesh,x,y,z] of sparse)
      assert.ok(alive.some(([m,a,b,c])=>m===mesh && a===x && b===y && c===z));
    const meshes=[...new Set(alive.map(a=>a[0]))];
    assert.equal(meshes.length,2);
    for(const mesh of meshes) {
      assert.ok(mesh.length>0 && mesh.length%18===0 && mesh.every(Number.isFinite));
      assert.ok(alive.filter(a=>a[0]===mesh).length>=2);
      checkSurface(mesh,FLOWER_INK_SURFACE);
    }
    seeds.add(meshes[1]);
    assert.notEqual(garden(f,4.2)[0][7],alive[0][7]);
    assert.deepEqual(garden(f,4,true),garden(f,5,true));
    assert.equal(flowerTargets(f,4).length,5);
    f.hp.fill(0); f.hit.fill(5);
    assert.equal(garden(f,7).length,0);
  }
  assert.equal(seeds.size,FLOWER_COUNT);
  assert.equal(garden({startedAt:0},4).length,0); // FF 80
});

test('only the hit flash and fire seeds glow, from windup through flight',()=>{
  const f=plantFlower(0,80);
  const draw=time=>{
    const frame={}, meshes=[];
    flowerTargets(f,time,frame);
    const mouth=drawFlower(mesh=>meshes.push(mesh),f,time,eye,{frame,shaders:true});
    return {meshes,mouth};
  };
  f.hit[1]=1;
  checkSurface(draw(1.02).meshes[1],FLOWER_GLOW_SURFACE);
  checkSurface(draw(1.09).meshes[1],PETAL_SURFACE);
  f.hp[1]=0;
  checkSurface(draw(1.2).meshes[1],FLOWER_INK_SURFACE);

  f.charge={at:2,windup:.8,seat:0,...eye};
  const {mouth}=draw(2.7);
  const seeds=[];
  drawFlowerFire(mesh=>seeds.push(mesh),f,2.7,mouth);
  f.ball=flowerVolley(f,f.charge,mouth,2.8);
  f.charge=null;
  drawFlowerFire(mesh=>seeds.push(mesh),f,3,mouth);
  assert.equal(seeds.length,6);
  for (const mesh of seeds) checkSurface(mesh,FLOWER_GLOW_SURFACE);
});

test('one wounded part darkens and burns as it loses health on both rendering paths',()=>{
  for (const shaders of [true,false]) {
    const f=plantFlower(0,1);
    const draw=hp=>{
      f.hp[0]=hp;
      f.hit[0]=hp===5 ? null : 2;
      const meshes=[], frame={}, clouds=[];
      flowerTargets(f,3,frame);
      drawFlower(mesh=>meshes.push(mesh),f,3,eye,{frame,shaders,
        burn:flowerBurn(clouds,eye,[0,0,1],3,false,false)});
      assert.ok(clouds.every(([d,m,...p])=>d>0 && m.every(Number.isFinite) && p.every(Number.isFinite)));
      return {meshes,count:clouds.length};
    };
    const clean=draw(5), warm=draw(4), charred=draw(1);
    assert.equal(clean.count,0);
    assert.ok(charred.count>warm.count && warm.count>0);
    assert.deepEqual(clean.meshes[1],charred.meshes[1]);
    const cool=({meshes})=>meshes[0].reduce((s,v,i)=>s+(i%6>=4 ? v : 0),0);
    assert.ok(cool(clean)>cool(warm) && cool(warm)>cool(charred));
    assert.deepEqual(draw(5),clean);
  }
});

test('the original unnumbered recording uses plain ink, including its motion lines',()=>{
  const f=plantFlower(0,0);
  drawFlower(mesh=>checkSurface(mesh,FLOWER_INK_SURFACE),f,1,eye,{shaders:true});
});

test('animated ink and aiming share one pose and the pigment coordinates stay on the original paint',()=>{
  for (let n=1;n<=FLOWER_COUNT;n++) {
    const f={...plantFlower(0,n),gaze:{...eye,yaw:.15,pitch:-.3}};
    const draw=(t,frame={})=>{
      const targets=flowerTargets(f,t,frame);
      const inks=[];
      drawFlower(mesh=>inks.push(mesh),f,t,eye,{frame,shaders:true,pulse:.86});
      for (const [i,mesh] of inks.entries()) {
        assert.equal(mesh,frame.parts[i].mesh);
        const hit=targets[i].collider.mesh;
        for (let k=0;k<hit.length;k++) assert.equal(mesh[k+(k-k%3)],hit[k]);
        const skin=skinOf(mesh);
        assert.equal(skin.length,mesh.length/18*SKIN_FLOATS);
        assert.ok(skin.every(Number.isFinite));
      }
      return inks;
    };
    const original=draw(1.1), moved=draw(1.7);
    for (const [i,mesh] of moved.entries()) {
      assert.equal(skinOf(mesh),skinOf(original[i]));
      assert.notEqual(mesh,original[i]);
    }
    const tags=new Set();
    for (const mesh of original) {
      const skin=skinOf(mesh);
      for(let i=0;i<skin.length;i+=SKIN_FLOATS) tags.add(skin[i]);
    }
    assert.deepEqual(tags,new Set([PETAL_SURFACE,EYE_SURFACE,STEM_SURFACE,FACE_SURFACE]));
  }
});

test('flower UVs survive both direct projection and a near plane clip',()=>{
  for (const z of [-4,-5]) {
    const scene=new OskiewarScene3D({maxTriangles:32});
    scene.uvs=new Float32Array(scene.maxTriangles*12);
    const p=new Projector(scene);
    p.card=true;
    p.camera({x:0,y:1,z:-5},{x:0,y:1,z:0},1);
    p.frame();
    const mesh=new Float32Array([0,1,z,1,0,0, .2,1,-4,0,1,0, 0,1.2,-4,0,0,1]);
    setSkin(mesh,new Float32Array([PETAL_SURFACE,.5,.5,.8,.1,.1,.8]));
    p.draw(mesh);
    assert.equal(scene.triangleCount,z===-5 ? 2 : 1);
    for(let j=0;j<scene.triangleCount*12;j+=4) {
      assert.equal(scene.uvs[j+3],PETAL_SURFACE);
      for (const k of [0,1]) {
        const uv=scene.uvs[j+k]/scene.uvs[j+2];
        assert.ok(uv>.099 && uv<.801);
      }
    }
  }
});
