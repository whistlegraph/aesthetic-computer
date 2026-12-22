import test from 'node:test';
import assert from 'node:assert/strict';
import { OskiewarScene3D } from '../../xbox/live/scene3d.mjs';
import { Projector } from '../project.mjs';
import { CFG, HZ, bodyBox } from '../world.mjs';
import { lightTransform } from '../light-volume.mjs';
import { parseSource, sourceFrame } from '../object-language.mjs';
import { blackoutHeadSource, blackoutChestSource } from '../blackout-creature.mjs';
import { drawBlackoutZombie } from '../blackout-enemies.mjs';

const kinds=['walker','runner','spitter','brute'];
const eye={x:0,y:CFG.eyeHeight,z:3,forward:{x:0,y:0,z:-1}};
const actor=(kind,props={})=>({kind,id:'w3',x:0,y:CFG.eyeHeight,z:0,yaw:0,speed:2,...props});

function posed(p,tick=0,view=eye) {
  const parts=[],glints=[];
  drawBlackoutZombie((mesh,...pose)=>parts.push({mesh,pose}),p,tick,
    {glint:(...args)=>glints.push(args)},view);
  return {parts,glints,triangles:parts.reduce((n,p)=>n+p.mesh.length/18,0)};
}

function extent({mesh,pose}) {
  const world=lightTransform(...pose),min=[Infinity,Infinity,Infinity],max=[-Infinity,-Infinity,-Infinity];
  for(let i=0;i<mesh.length;i+=6){
    const at=world([mesh[i],mesh[i+1],mesh[i+2]]);
    for(let j=0;j<3;j++) {
      min[j]=Math.min(min[j],at[j]);
      max[j]=Math.max(max[j],at[j]);
    }
  }
  return {min,max};
}

test('heads and chests compile unmodified as editable Rax KidLisp objects',()=>{
  for(const kind of kinds) {
    const head=blackoutHeadSource(kind),chest=blackoutChestSource(kind);
    for(const program of [head,chest]) {
      const shape=parseSource(program), {vertices}=sourceFrame(shape);
      assert.equal(shape.source,program);
      assert.equal(shape.animated,program===head);
      assert.ok(vertices.length>100*18 && vertices.length<=512*18 && vertices.every(Number.isFinite));
    }
    const shape=parseSource(head), at=t=>sourceFrame(shape,t).vertices.slice();
    assert.notDeepEqual(at(0),at(Math.PI));
    const still=parseSource(head.replace(/\(def gape [\d.]+\)/,'(def gape 0)'));
    assert.deepEqual(sourceFrame(still,0).vertices.slice(),sourceFrame(still,Math.PI).vertices);
  }
});

test('the crew reuses articulated meshes, including independent jaw poses and cheaper distant silhouettes',()=>{
  for(const kind of kinds) {
    const p=actor(kind), first=posed(p), far=posed(p,0,{...eye,z:18});
    assert.ok(first.triangles<2800 && far.triangles<850 && far.triangles<first.triangles/2);
    for(const {mesh,pose} of first.parts.concat(far.parts)){
      assert.ok(mesh instanceof Float32Array && mesh.length%18===0 && mesh.every(Number.isFinite));
      assert.ok(pose.every(Number.isFinite));
    }
    const original=first.parts[2].mesh.slice();
    const attack=posed({...p,wind:{start:0,end:HZ}},HZ/2);
    assert.notDeepEqual(attack.parts[2].mesh,original);
    assert.deepEqual(first.parts[2].mesh,original);
    const again=posed(p);
    first.parts.forEach(({mesh},i)=>assert.equal(again.parts[i].mesh,mesh));
  }
});

test('feet stay on the simulation floor and the skull remains in the headshot zone as the crew turns',()=>{
  for(const kind of kinds) for(const yaw of [0,35,90,190,275]) {
    const p=actor(kind,{yaw,y:CFG.eyeHeight+2.4,speed:4.5}), hit=bodyBox(p);
    for(let i=0;i<=12;i++) {
      const {parts}=posed(i<6 ? p : {...p,wind:{start:6,end:12}},i);
      const head=extent(parts[2]);
      assert.ok(head.min[0]>=hit.xMin && head.max[0]<=hit.xMax);
      assert.ok(head.min[2]>=hit.zMin && head.max[2]<=hit.zMax);
      assert.ok(head.max[1]>=p.y && head.max[1]<=hit.yMax);
      assert.ok(parts[2].pose[1]>=hit.yMax-.35);
      const feet=[extent(parts[6]).min[1],extent(parts[11]).min[1]];
      for(const foot of feet) assert.ok(foot>=hit.yMin-.001 && foot<hit.yMin+.34);
    }
  }
});

test('eye glints require the beam and a facing head, while a spitter always signals the landing point',()=>{
  const p=actor('spitter'), bright=posed(p).glints;
  assert.equal(bright.length,2);
  assert.ok(bright[1][0][0]-bright[0][0][0]>.08);
  assert.equal(posed(p,0,{...eye,light:0}).glints.length,0);
  assert.equal(posed(p,0,{...eye,forward:{x:1,y:0,z:0}}).glints.length,0);
  assert.equal(posed({...p,yaw:180}).glints.length,0);
  const wind={start:0,end:HZ,aim:[3,1.8,4]};
  const hit=posed({...p,wind},HZ/2,{...eye,light:0});
  assert.equal(hit.glints.length,1);
  assert.deepEqual(hit.parts.at(-1).pose,[3,1.8+.032,4,0,0,.5]);
  assert.ok(Math.abs(extent(hit.parts.at(-2)).max[0]-4.45)<.001);
});

test('a near attacker and its material tags project through the game camera',()=>{
  const scene=new OskiewarScene3D({maxTriangles:8192});
  scene.uvs=new Float32Array(scene.maxTriangles*12);
  const camera=new Projector(scene);
  camera.card=true;
  camera.camera(eye,{x:0,y:1,z:0},1);
  camera.frame();
  drawBlackoutZombie(camera.draw.bind(camera),actor('brute'),7,null,eye);
  assert.ok(scene.triangleCount>1800);
  assert.ok(scene.uvs.some(tag=>tag===-5));
});
