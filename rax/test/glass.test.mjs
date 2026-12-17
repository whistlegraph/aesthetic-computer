// 🪞 The glass by the mat (glass.mjs): its cut, its camera, and its surface on the card.
import assert from 'node:assert/strict';
import test from 'node:test';
import { GLASS, GLASS_STANDS, bankGlass, bankGlassVisible, refreshBankGlass, cutsBankGlass, BOWL_TABLET, FULL, glassBoxes, glassMeshes, glassCamera, glassDistance, glassCrop, beyondGlass, glassShader } from '../glass.mjs';
import { aboveDeck, acrossPlane } from '../platform-material.mjs';
import { mirrorCamera } from '../marble-mirror.mjs';
import { Projector } from '../project.mjs';
import { GLASS_SURFACE, skinOf } from '../skin.mjs';
import { OskiewarScene3D } from '../../xbox/live/scene3d.mjs';
import { flagstones } from '../flagstones.mjs';
import { BOWL_COURT, bowlHeight } from '../skate-bowl.mjs';
import { bowlLevel, FULL_AT, DRAIN_AT, WASH_END } from '../bowl-ship.mjs';
import { WALK } from '../bowl-walk.mjs';

test('twelve inset bank panels share one upright reflection across both outer edges',()=>{
  const tiles=bankGlass();
  flagstones(14,(x,z)=>bowlHeight(x,z,14),{court:BOWL_COURT,bankFace:tiles.face});
  const mesh=tiles.mesh(), skin=skinOf(mesh), centers=new Set();
  const view={eye:{x:0,y:1.7,z:0},forward:[0,0,1],right:[1,0,0],up:[0,1,0],sx:1,sy:1.6};
  const [cx,cy,hx,hy]=glassCrop(view,true);
  assert.ok(hx<.4 && hy<.4,'crop stays local to the bank');
  let left=0,right=0;
  for(let i=0;i<mesh.length;i+=18) {
    centers.add(mesh.slice(i,i+3).join());
    assert.equal(skin[i/18*7],GLASS_SURFACE);
    for (let j=0;j<3;j++) {
      const [x,y,z]=mesh.subarray(i+j*6,i+j*6+3);
      left=Math.min(left,x);
      right=Math.max(right,x);
      assert.ok(z>11 && Math.abs(x/z-cx)<hx && Math.abs((y-view.eye.y)*view.sy/z-cy)<hy);
      const u=skin[i/18*7+1+j*2];
      assert.ok(u>GLASS.rim && u<GLASS.w-GLASS.rim,'no dark bevel over outer panels');
    }
  }
  assert.equal(centers.size,12);
  assert.ok(left< -2.5 && right>2.5);
  const cutAt=x=>cutsBankGlass({xMin:x-.05,xMax:x+.05,yMin:1,yMax:2,zMin:12,zMax:13});
  assert.ok(cutAt(left) && cutAt(right) && !cutAt(4));
  const source=new Projector(), reflected=new Projector();
  source.camera({x:0,y:1.6,z:7},{x:0,y:1.6,z:13},1);
  glassCamera(reflected,source,glassCrop(source,true),true);
  assert.ok(reflected.eye.z>14 && reflected.forward[2]<0 && reflected.up[1]>0);
});

test('the bank reflection meets the pool at its waterline and keeps the eye in front', () => {
  const source = new Projector(), reflected = new Projector();
  const plane = (level, z = 10) => {
    const y = level + .48;
    source.camera({x:0,y,z}, {x:0,y,z:14}, 1);
    glassCamera(reflected, source, glassCrop(source, true), true, level);
    assert.ok(reflected.eye.z > z && reflected.forward[2] < 0);
    return (reflected.eye.z + z) / 2;
  };
  const full = bowlLevel(FULL_AT), draining = bowlLevel(DRAIN_AT + 6);
  for (const level of [full, draining]) {
    // At the outer edge of the six-metre crop, the two views meet on
    // the curved stone. The centre of the pool extends at least that far.
    const z = plane(level);
    assert.ok(Math.abs(bowlHeight(3,z,WALK.inner) - level) < 1e-6);
    assert.ok(bowlHeight(0,z,WALK.inner) < level);
  }
  assert.ok(plane(full,12.55) > 12.55);
  assert.equal(plane(bowlLevel(WASH_END)), plane(0));
  assert.ok(plane(0) > plane(full));
});

test('visible bowl mirror tiles stay active across flight heights', () => {
  const tiles = bankGlass();
  flagstones(14,(x,z)=>bowlHeight(x,z,14),{court:BOWL_COURT,bankFace:tiles.face});
  const mesh = tiles.mesh(), camera = new Projector();
  camera.card = true;
  for (const y of [8.9,9,10,75,100]) {
    const eye = {x:0,y,z:0};
    camera.camera(eye,{x:0,y:2,z:12},1);
    assert.ok(bankGlassVisible(camera,mesh,14));
    camera.camera(eye,{x:0,y:y+5,z:-12},1);
    assert.equal(bankGlassVisible(camera,mesh,14),false);
  }
});

// A box, a metre each way about its middle, eighteen numbers a triangle.
const box = () => {
  const out = [], q = (a, b, c, d) => { for (const p of [a, b, c, a, c, d]) out.push(...p, 0.5, 0.5, 0.5); };
  for (const s of [-1, 1]) {
    q([s, -1, -1], [s, 1, -1], [s, 1, 1], [s, -1, 1]);
    q([-1, s, -1], [1, s, -1], [1, s, 1], [-1, s, 1]);
    q([-1, -1, s], [1, -1, s], [1, 1, s], [-1, 1, s]);
  }
  return new Float32Array(out);
};
// Where a mesh's corner stands, posed as Projector.draw poses it (its camera's axes are the room's).
const posed = (mesh, x, y, z, yaw, pitch, scale, roll) => {
  const p = new Projector(new OskiewarScene3D({ maxTriangles: 4 }));
  p.eye = { x: 0, y: 0, z: 0 }; p.right = [1, 0, 0]; p.up = [0, 1, 0]; p.forward = [0, 0, 1];
  const m = new Float64Array(12), cy = Math.cos(yaw), sy = Math.sin(yaw), cp = Math.cos(pitch), sp = Math.sin(pitch), cr = Math.cos(roll), sr = Math.sin(roll);
  for (let row = 0; row < 3; row++) {
    const axis = [p.right, p.up, p.forward][row], k = row * 4;
    const across = axis[0] * cy - axis[2] * sy, ahead = axis[0] * sy + axis[2] * cy, up = axis[1] * cp + ahead * sp;
    m[k] = (across * cr + up * sr) * scale; m[k + 1] = (up * cr - across * sr) * scale; m[k + 2] = (ahead * cp - axis[1] * sp) * scale;
    m[k + 3] = [x, y, z][row];
  }
  const out = [];
  for (let i = 0; i < mesh.length; i += 6) {
    const [a, b, c] = [mesh[i], mesh[i + 1], mesh[i + 2]];
    out.push([0, 1, 2].map((r) => m[r * 4] * a + m[r * 4 + 1] * b + m[r * 4 + 2] * c + m[r * 4 + 3]));
  }
  return out;
};

test('a level cut is the same wherever the mesh stands across the room and however it is turned about up', () => {
  const mesh = box();
  for (const [floor, y, pitch, scale, roll] of [[0.3, 0.5, 0.2, 1.4, -0.3], [-1, -0.2, -0.6, 0.8, 0.9]]) {
    const deck = aboveDeck(mesh, floor, y, pitch, scale, roll), any = acrossPlane(mesh, 0, 1, 0, floor, 17, y, -40, 2.3, pitch, scale, roll);
    assert.deepEqual(Array.from(any), Array.from(deck));
    for (const [, cy] of posed(deck, 0, y, 0, 0, pitch, scale, roll)) assert.ok(cy >= floor - 1e-5, `${cy} under ${floor}`);
  }
});

test('the pane faces the front of the tablet and its collision follows the rotated rim', { skip: !GLASS_STANDS }, () => {
  const dx=BOWL_TABLET.x-GLASS.x, dz=BOWL_TABLET.z-GLASS.z;
  assert.ok(dz>0 && glassDistance(BOWL_TABLET.x,BOWL_TABLET.z)/Math.hypot(dx,dz)>.99);
  const intersects=(x,z)=>glassBoxes().some(b=>x>=b.xMin && x<=b.xMax && z>=b.zMin && z<=b.zMax);
  for(const u of [-1.95,0,1.95]){
    const x=GLASS.x+Math.cos(GLASS.yaw)*u,z=GLASS.z-Math.sin(GLASS.yaw)*u;
    assert.ok(intersects(x,z));
    assert.ok(!intersects(x+.5*Math.sin(GLASS.yaw),z+.5*Math.cos(GLASS.yaw)));
  }
});

test('the glass keeps what is on the eye\'s side of it and cuts what straddles it there', () => {
  const mesh = box(), pose = [0.4, 1, GLASS.z + 0.3, 0.7, 0.1, 1.2, 0];
  for (const side of [-1, 1]) {
    const kept = beyondGlass(mesh, side, ...pose);
    assert.ok(kept && kept !== mesh, 'a box across the glass is cut');
    for (const [x, , z] of posed(kept, ...pose)) assert.ok(side * glassDistance(x,z) >= GLASS.thick / 2 - 1e-5, `z ${z} on side ${side}`);
    assert.equal(beyondGlass(mesh, side, ...pose), kept, 'the same pose is cut once');
  }
  assert.equal(beyondGlass(mesh, 1, 0, 1, GLASS.z + 8, 0, 0, 1, 0), mesh, 'wholly on the eye\'s side: as it is');
  assert.equal(beyondGlass(mesh, -1, 0, 1, GLASS.z + 8, 0, 0, 1, 0), null, 'wholly behind the glass: nothing');
});

test('the glass\'s camera is the eye reflected through it, and the floor\'s is as it was', () => {
  const source = { eye: { x: 1, y: 2, z: 3 }, forward: [0, 0.6, 0.8], right: [0.8, 0, -0.6], up: [0, 1, 0], sx: 1.2, sy: 1.5, card: true, stretch: 1.25 }, target = { frame() {} };
  glassCamera(target, source);
  const d=glassDistance(source.eye.x,source.eye.z), e=target.eye;
  assert.ok(Math.abs(glassDistance(e.x,e.z)+d)<1e-9);
  assert.ok(Math.abs((e.x-source.eye.x)*Math.cos(GLASS.yaw)-(e.z-source.eye.z)*Math.sin(GLASS.yaw))<1e-9);
  const twice={frame(){}};
  glassCamera(twice,target);
  for(const axis of ['right','forward','up']) source[axis].forEach((v,i)=>assert.ok(Math.abs(v-twice[axis][i])<1e-9));
  assert.equal(target.sx, 1.5);
  mirrorCamera(target, source, 0.5);
  assert.deepEqual(target.eye, { x: 1, y: -1, z: 3 });
  assert.deepEqual(target.forward, [0, -0.6, 0.8]);
});

test('the glass reaches the card as glass, its metres on the pane true to the perspective', () => {
  const { live, plain, rim } = glassMeshes();
  assert.equal(live.length, plain.length);
  assert.ok(rim.length > 0);
  assert.equal(skinOf(live)[0], GLASS_SURFACE);
  const scene = new OskiewarScene3D({ maxTriangles: 64 }), p = new Projector(scene);
  scene.uvs = new Float32Array(64 * 12);
  p.textures = () => 0;
  p.camera({ x: 0, y: 2, z: 0 }, { x: 0, y: 2, z: 10 }, 1);
  p.frame();
  p.draw(live, GLASS.x, 0, GLASS.z, GLASS.yaw);
  assert.ok(scene.triangleCount >= 2, 'its south face is drawn');
  for (let t = 0; t < scene.triangleCount; t++) {
    const u = t * 12;
    assert.equal(scene.uvs[u + 3], GLASS_SURFACE);
    assert.ok(scene.vertices[t * 18 + 5] < 7.5, 'not a texture\'s (its blue is not lifted)');
    for (let k = 0; k < 3; k++) {
      const w = scene.uvs[u + k * 4 + 2], mu = scene.uvs[u + k * 4] / w, mv = scene.uvs[u + k * 4 + 1] / w;
      assert.ok(mu >= GLASS.rim - 1e-3 && mu <= GLASS.w - GLASS.rim + 1e-3 && mv >= GLASS.rim - 1e-3 && mv <= GLASS.h - GLASS.rim + 1e-3, `${mu}, ${mv}`);
    }
  }
});

test('the glass\'s shader is written for both cards', () => {
  for (const wgsl of [true, false]) {
    const code = glassShader(wgsl);
    assert.match(code, /glassPixel/);
    assert.equal(/\b(let|var|fn)\b/.test(code), wgsl);
    assert.equal((code.match(/\{/g) || []).length, (code.match(/\}/g) || []).length);
  }
});

test('the second drawing covers only the glass\'s part of the picture, and the shader reads it there', () => {
  const v = { eye: { x: 1, y: 1.7, z: -5 }, forward: [0, 0, 1], right: [1, 0, 0], up: [0, 1, 0], sx: 1, sy: 1.6, card: true, stretch: 1.2, shiftX: 0, shiftY: 0 };
  const crop = glassCrop(v), [cx, cy, hx, hy] = crop;
  assert.ok(hx < 0.6 && hy < 0.9, `${crop}`);
  const flat = (x, y, z) => [((x - v.eye.x) / (z - v.eye.z)) * v.sx * v.stretch, ((y - v.eye.y) / (z - v.eye.z)) * v.sy * v.stretch];
  for (const u of [-GLASS.w/2,GLASS.w/2]) for(const y of [0,GLASS.h]) for(const d of [-GLASS.thick/2,GLASS.thick/2]){
    const x=GLASS.x+Math.cos(GLASS.yaw)*u+Math.sin(GLASS.yaw)*d, z=GLASS.z-Math.sin(GLASS.yaw)*u+Math.cos(GLASS.yaw)*d;
    const [px, py] = flat(x,y,z);
    assert.ok(Math.abs(px - cx) <= hx && Math.abs(py - cy) <= hy, 'a corner of the glass is inside its crop');
  }
  // The cropped camera puts a point where the whole one would, moved and scaled by the crop.
  const whole = { frame() {} }, part = { frame() {} };
  glassCamera(whole, v); glassCamera(part, v, crop);
  const at = (c, [x, y, z]) => { const d = [x - c.eye.x, y - c.eye.y, z - c.eye.z], k = d[0] * c.forward[0] + d[1] * c.forward[1] + d[2] * c.forward[2];
    return [(d[0] * c.right[0] + d[1] * c.right[1] + d[2] * c.right[2]) / k * c.sx + c.shiftX, (d[0] * c.up[0] + d[1] * c.up[1] + d[2] * c.up[2]) / k * c.sy + c.shiftY]; };
  const point = [0.5, 1.2, -1];
  const [wx, wy] = at(whole, point), [qx, qy] = at(part, point);
  assert.ok(Math.abs(qx - (wx - cx) / hx) < 1e-9 && Math.abs(qy - (wy - cy) / hy) < 1e-9);
  assert.deepEqual(glassCrop({ ...v, eye: { x: 0, y: 1.7, z: 8 } }), FULL, 'with the glass behind the eye: the whole picture');
});

test('only a small, stable bank reflection reuses the last picture under load', () => {
  const crop = [0, 0, .2, .15];
  assert.ok(refreshBankGlass(4, 1, null, crop));
  assert.ok(refreshBankGlass(0, 1, crop, crop));
  assert.ok(refreshBankGlass(1, 1, crop, crop));
  for (const [level, ms] of [[2,33], [3,50], [4,80]]) {
    assert.equal(refreshBankGlass(level, ms-1, crop, [.003, .001, .2, .15]), false);
    assert.ok(refreshBankGlass(level, ms, crop, crop));
    assert.ok(refreshBankGlass(level, 1, crop, [0, .08, .2, .15]));
    assert.ok(refreshBankGlass(level, 1, crop, [0, 0, .25, .15]));
    assert.ok(refreshBankGlass(level, 1, FULL, FULL));
    assert.ok(refreshBankGlass(level, -1, crop, crop));
  }
});
