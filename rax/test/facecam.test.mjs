import test from 'node:test';
import assert from 'node:assert/strict';
import { avatarParts, avatarPaint, createSwathe } from '../../system/public/aesthetic.computer/lib/rax-avatar.mjs';
import { createFacecam, facecamAddress, facecamCommand } from '../facecam.mjs';
import { asleep, easePose, previewPose, puppetPose, rest, shoulderPose } from '../facecam-pose.mjs';
import { createPuppet, puppetSlot, SIDE } from '../facecam-puppet.mjs';
import { createPack } from '../hud-pack.mjs';
import { hairStyle } from '../hair.mjs';
import { model, tint } from '../paint.mjs';
import { phonesModel } from '../phones.mjs';

function result(shapes = {}, rotation = {}) {
  const data = new Float32Array([1,0,0,0, 0,1,0,0, 0,0,1,0, 0,0,0,1]);
  Object.assign(data, rotation);
  const categories = Object.entries(shapes).map(([categoryName, score]) => ({categoryName,score}));
  return {facialTransformationMatrixes:[{data}], faceBlendshapes:[{categories}]};
}

test('one mirrored head, two independent blinks and no camera coordinates in the result', () => {
  const data = result({eyeBlinkLeft:.93, eyeBlinkRight:.04, eyeLookInLeft:.65, eyeLookOutRight:.75,
    browInnerUp:.65, jawOpen:.31, mouthSmileLeft:.4, mouthSmileRight:.4, mouthPucker:.2},
    {1:-.2, 8:.4, 9:.3, 12:121, 13:56});
  data.faceLandmarks = [Array(478)];
  const pose = puppetPose(data);
  assert.deepEqual(Object.keys(pose), Object.keys(rest));
  assert.ok(pose.yaw < 0 && pose.pitch > 0 && pose.roll > 0);
  assert.deepEqual([pose.left,pose.right,pose.gazeX,pose.brow], [1,0,1,.65]);
  assert.ok(pose.jaw > .4 && pose.smile > .5 && pose.pucker > 0);
  const other = puppetPose(result({eyeBlinkRight:1, mouthFrownLeft:7, mouthFrownRight:1,
    eyeLookDownRight:2, jawOpen:3, mouthPucker:NaN}, {0:-1,8:-1,9:-2,10:0}));
  assert.deepEqual([other.left, other.right, other.jaw, other.smile, other.gazeY, other.pucker], [0,1,1,-1,-1,0]);
  for (const n of Object.values(other)) assert.ok(Number.isFinite(n) && Math.abs(n) <= 1);
});

test('shoulders turn, tilt, lean and lift separately from the face', () => {
  const point = (x,y,z=0) => ({x,y,z,visibility:.96});
  const points = [point(.5,.26)];
  points[11] = point(.75,.7);
  points[12] = point(.25,.7);
  const sample = (nose=points[0]) => shoulderPose({landmarks:[points]},960,480,nose);
  const flat = sample();
  assert.ok(Math.abs(flat.shrug) < .001);
  assert.deepEqual([flat.bodyYaw,flat.bodyRoll,flat.lean],[0,0,0]);
  points[11].y = points[12].y = .5;
  assert.ok(sample().shrug > .8);
  points[0].x = .45;
  points[11] = point(.75,.4,-.13);
  points[12] = point(.25,.6,.12);
  const tilt = sample();
  assert.ok(tilt.lean > 0 && tilt.bodyYaw > 0);
  assert.ok(Math.abs(tilt.bodyRoll - Math.atan(-.2)) < 1e-5);
  assert.deepEqual(Object.keys(tilt),['bodyYaw','bodyRoll','lean','shrug']);
  // A background person, an invisible joint or a crop below the camera
  // cannot move the puppet. Return to neutral while keeping the eyes live.
  assert.equal(sample(point(.86,.31)), null);
  for (const invalid of [{visibility:.35},{presence:.2},{x:NaN},{z:Infinity},{y:1.02},{x:.26}]) {
    points[11] = {...point(.75,.4),...invalid};
    assert.equal(sample(),null);
  }
  const pose = {...rest,...tilt};
  easePose(pose,puppetPose(result({eyeBlinkLeft:1})),500);
  assert.ok(Math.abs(pose.bodyRoll)<.001 && Math.abs(pose.shrug)<.001 && pose.left>.99);
});

test('no usable face returns no pose, short blinks survive smoothing and a lost face rests', () => {
  for (const value of [null, {}, result(), result({jawOpen:.5},{1:NaN})]) assert.equal(puppetPose(value),null);
  const pose = {...rest};
  easePose(pose, {...rest,left:1,yaw:.7,jaw:.8}, 33);
  assert.ok(pose.left > .8 && pose.right === 0 && pose.jaw > .6 && pose.yaw < .4);
  for (let i=0; i<15; i++) easePose(pose,asleep,33);
  for (const k in rest) assert.ok(Math.abs(pose[k]-asleep[k]) < .001);
});

test('only a local gesture can start capture and preview works without any media APIs', () => {
  assert.deepEqual(facecamAddress('facecam'),{handle:null});
  assert.deepEqual(facecamAddress('facecam:jeffrey'),{handle:'jeffrey'});
  for (const other of ['facecams','facecam:','facecam:jeffrey:true','facecam:../room']) assert.equal(facecamAddress(other),null);
  const notes = [];
  const cam = createFacecam({available:()=>false,announce:text=>notes.push(text)});
  assert.equal(cam.frame(50),null);
  assert.equal(cam.command('hello',true),false);
  assert.equal(facecamCommand('/facecameras'),false);
  assert.equal(cam.command(' /Facecam ON ',false),true);
  assert.equal(cam.capturing,false);
  assert.deepEqual(notes,[]);
  assert.equal(cam.command('/facecam wrong',true),true);
  assert.match(notes.pop(),/preview/);
  cam.command('/facecam on',true);
  assert.match(notes.pop(),/Join/);
  cam.command('/facecam preview',true);
  assert.equal(cam.frame(500).state,'preview');
  assert.notDeepEqual(cam.frame(500),cam.frame(700));
  assert.deepEqual(cam.frame(500,true),cam.frame(700,true));
  cam.command('/facecam off',true);
  assert.equal(cam.frame(800),null);
});

test('the public K preference follows the signed-in handle and respects sharing eligibility', t => {
  const saved = new Map(), notes = [];
  const before = Object.getOwnPropertyDescriptor(globalThis,'localStorage');
  t.after(()=>{
    if (before) Object.defineProperty(globalThis,'localStorage',before);
    else delete globalThis.localStorage;
  });
  Object.defineProperty(globalThis,'localStorage',{configurable:true,value:{
    getItem:k=>saved.get(k), setItem:(k,v)=>saved.set(k,v), removeItem:k=>saved.delete(k),
  }});
  let eligible = true;
  const cam = createFacecam({preview:true,available:()=>false,canShare:()=>eligible,announce:s=>notes.push(s)});
  const player = {handle:'Walker', signedIn:true};
  cam.identify({...player,signedIn:false});
  cam.command('/facecam public',true);
  assert.match(notes.pop(),/Sign in/);
  assert.equal(saved.size,0);
  cam.identify(player);
  cam.command('/facecam public',false);
  cam.preferenceChanged({key:'rax:facecam:public:walker',newValue:'1'});
  assert.equal(cam.publicK,false);
  cam.command('/facecam public',true);
  assert.equal(cam.frame(100).publicK,true);
  assert.equal(cam.capturing,false);
  eligible = false;
  assert.equal(cam.frame(200).publicK,false);
  eligible = true;
  cam.stop();
  assert.equal(cam.ownsKey,true);
  for (const member of [null, {...player,signedIn:false}, {...player,handle:'other'}]) {
    cam.identify(member);
    assert.equal(cam.publicK,false);
    assert.equal(cam.ownsKey,false);
  }
  cam.identify({...player,handle:'walker'});
  assert.equal(cam.publicK,true);
  cam.command('/facecam private',true);
  assert.equal(cam.publicK,false);
  assert.equal(cam.ownsKey,true);
  assert.equal(saved.size,0);
  cam.identify(null);
  cam.identify(player);
  assert.equal(cam.ownsKey,false);
  assert.equal(cam.publicK,false);
});

test('the puppet meets the bottom edge and slides beside touch controls', () => {
  const hud = {safeX:4,safeY:4,unit:1};
  for (const [w,h] of [[640,360],[195,422],[422,195],[160,284],[284,160]]) {
    const pack = createPack(w,h,hud);
    if (w !== 640) pack.claim('touch-buttons',{x:w-78,y:h-78,w:74,h:74});
    const box = puppetSlot(pack,w,h,hud);
    assert.ok(box && box.w >= 36 && box.h === box.w + 10);
    assert.ok(box.x >= hud.safeX && box.y >= h*.45);
    assert.equal(box.y+box.h,h);
    assert.equal(box.x+box.w,w-(w === 640 ? hud.safeX : 80));
    assert.deepEqual(pack.overlaps(),[]);
  }
  const blocked = createPack(200,180,hud);
  blocked.claim('panel',{x:100,y:36,w:100,h:144});
  assert.equal(puppetSlot(blocked,200,180,hud),null);
  assert.equal(blocked.taken.length,1);
});

test('a live HUD mesh follows the model, hair, headphones and expressions inside one hit area', () => {
  assert.ok(SIDE >= 80);
  const parts = avatarParts(), swathe = createSwathe(tint);
  const part = (shape,ink) => model(({tri})=>swathe(tri,shape,ink));
  const fighter = color => {
    const ink = avatarPaint([color]);
    return {key:color,head:part(parts.head,ink.faceInk),torso:part(parts.torso,ink.torsoInk),
      upperArm:part(parts.upperArm,ink.armInk)};
  };
  const pink = fighter(0xff98aa), blue = fighter(0x4392ff);
  const draw = createPuppet(), box = {x:550,y:270,w:80,h:90};
  let now = 0;
  function image(pose=rest,body=pink,hair=null,phones=0,state='live') {
    const mesh = draw({pose,state},body,hair,phones && phonesModel(model,phones),box,640,360,1,now+=34).slice();
    assert.ok(mesh.length > 0 && mesh.length % 18 === 0);
    let left = Infinity, right = -Infinity;
    for (let i=0; i<mesh.length; i+=6) {
      const x = 320-mesh[i], y = 180-mesh[i+1];
      assert.ok(x>=box.x && x<=box.x+box.w && y>=box.y && y<=box.y+box.h);
      if (y === 360) { left = Math.min(left,x); right = Math.max(right,x); }
    }
    // The torso itself touches the last row, including with a label.
    assert.ok(left < box.x+box.w/2 && right > box.x+box.w/2 && right-left > box.w*.3);
    return mesh;
  }
  const first = image();
  for (const pose of [previewPose(1300), {...rest,left:1}, {...rest,jaw:1}, {...rest,smile:1},
    {...rest,bodyYaw:.55}, {...rest,bodyRoll:-.35}, {...rest,shrug:.9}, {...rest,lean:.74},
    {...rest,yaw:.73, pitch:-.48,roll:-.58}, {...rest,gazeX:1}, {...rest,pucker:1}])
    assert.notDeepEqual(first,image(pose));
  const hair = hairStyle('jeffrey');
  assert.notDeepEqual(first,image(rest,blue));
  assert.notDeepEqual(first,image(rest,pink,hair));
  assert.notDeepEqual(image(rest,pink,hair),image(rest,pink,hair,1));
  const alex = hairStyle('alexf');
  const still = image(rest,pink,alex);
  assert.deepEqual(image({...rest,left:1,brow:1,gazeX:1},pink,alex),still);
  assert.notDeepEqual(image({...rest,jaw:1},pink,alex),still);
  for (const state of ['preview','starting','search']) image(asleep,blue,hairStyle('fifi'),1,state);
  assert.deepEqual(first,image());
});
