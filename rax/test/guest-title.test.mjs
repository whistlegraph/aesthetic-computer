import test from 'node:test';
import assert from 'node:assert/strict';
import { createPack, joinCode } from '../hud.mjs';
import { ErrorCorrectLevel } from '../qr.mjs';
import { GooPass } from '../goo.mjs';
import { titleLayout, makeGuestTitle } from '../guest-title.mjs';

const pair = { url: 'https://rax.ac/pair#preview', address: '9411' };
const cells = joinCode(pair.url, ErrorCorrectLevel.L);
const hud = {safeX: 6, safeY: 6};

test('one title reservation holds the code, address and lamps, even in a quarter of a TV', () => {
  for (const [width,height] of [[640,360],[320,360],[320,180],[240,320],[160,120],[1024,576]]) {
    const pack = createPack(width,height,hud);
    pack.claim('status',{x:width/3,y:6,w:width/2,h:12});
    const { at, rect, qr, pitch } = titleLayout(pack,width,height,cells,hud);
    assert.deepEqual(pack.overlaps(), []);
    assert.equal(pack.taken.length,2);
    assert.ok(qr.y > at.y && qr.y + qr.h < at.y + at.h);
    assert.ok(Math.abs(qr.x + qr.w/2 - width/2) <= 1);
    assert.equal(qr.w, qr.h);
    assert.equal(qr.w, (cells.length+8)*pitch);
    assert.ok(Number.isInteger(pitch) && pitch >= 1);
    assert.ok(rect.x >= at.x && rect.x+rect.w <= at.x+at.w);
    assert.ok(rect.y > at.y && rect.y+rect.h === at.y+at.h);
    assert.ok(at.x>=hud.safeX && at.y>=hud.safeY && at.x+at.w<=width-hud.safeX && at.y+at.h<=height-hud.safeY);
  }
  const slim = titleLayout(createPack(75,120,hud),75,120,cells,hud);
  assert.equal(slim.pitch,1);
  assert.ok(slim.rect.w > slim.qr.w + 2*slim.rim);
  const tight = createPack(40,40,hud);
  assert.equal(titleLayout(tight,40,40,cells,hud),null);
  assert.deepEqual(tight.taken,[]);
});

test('a narrow view keeps the QR pitch and drops the two volumes', () => {
  const layout = titleLayout(createPack(240,410,hud),240,410,cells,hud);
  assert.equal(layout.wings,false);
  assert.equal(layout.pitch,5);
  const layers = [];
  makeGuestTitle(240,410,layout,cells,pair)({overlay: mesh => layers.push(mesh)}, 0);
  assert.equal(layers.length,2);
});

test('title motion changes the KidLisp fields and lights, leaving every QR and address vertex fixed', () => {
  const layout = titleLayout(createPack(640,360,hud),640,360,cells,hud);
  const draw = makeGuestTitle(640,360,layout,cells,pair);
  const goo = new GooPass(null, null, null, {});
  const frame = (now, still = false, full = false) => {
    goo.begin();
    if (full) goo.area = 3;
    const meshes = [];
    draw({scene:{goo}, overlay: m => meshes.push(m)}, now, still);
    assert.equal(goo.count,0, 'title fields stay out of world rendering');
    assert.equal(goo.hudCount,full ? 0 : 2);
    assert.equal(meshes.length,full ? 4 : 2);
    assert.ok(meshes.every(m=>m.length && m.every(Number.isFinite)));
    assert.ok(goo.data.every(Number.isFinite));
    return { matrix:meshes.at(-1), lights:meshes.at(-2), fields:goo.data.slice() };
  };
  const first = frame(0), next = frame(1050);
  assert.equal(next.matrix, first.matrix);
  assert.notDeepEqual(next.lights, first.lights);
  assert.notDeepEqual(next.fields, first.fields);
  assert.deepEqual(frame(5400,true),first);
  assert.equal(frame(6000,false,true).matrix, first.matrix);
  goo.begin();
  assert.equal(goo.hudCount,0);
});

test('the world and HUD share a limited buffer without painting each other’s fields', () => {
  const pass = new GooPass(null,null,null,{});
  const camera = {sx:1,sy:1,nearest:Infinity,range:{a:1,b:2,c:3,d:4,split:5,open:6}};
  const field = {blend:.1,balls:[{center:[0,0,0],radius:1,color:[0,128,255]}]};
  const m = [1,0,0,0,0,1,0,0,0,0,1,15];
  assert.ok(pass.add(field,m,1,camera,true));
  assert.equal(camera.nearest,Infinity);
  const last = pass.data.slice(-84);
  m[11]=30;
  while (pass.add(field,m,1,camera)) {}
  assert.equal(camera.nearest,29);
  assert.equal(pass.hudCount,1);
  assert.equal(pass.count,23);
  assert.deepEqual(pass.data.slice(-84),last);
  const draws=[];
  const render = {setPipeline(){}, setBindGroup(){}, draw(...args){draws.push(args);}};
  pass.encode(render,{});
  pass.encodeHud(render);
  assert.deepEqual(draws,[[6,23],[6,1,0,23]]);
});
