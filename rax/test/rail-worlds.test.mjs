import {test} from 'node:test';
import assert from 'node:assert/strict';
import {Lens, Mesh, rgba} from '../pieces/rail-stage.mjs';
import {rides,eyeAt,floorAt,fresh,targets,project,start,tick,duration} from '../pieces/rail-rules.mjs';
import {world} from '../pieces/rail-worlds.mjs';
import {brush} from '../pieces/rail-ink.mjs';

const pen={cols:256,rows:256,bitmap(){}};
const eye={x:0,y:0,z:0,c:1,s:0,cp:1,sp:0,cr:1,sr:0};
test('depth beats submission order and a wall crossing the near plane stays solid',()=>{
  const l=new Lens();
  const wall=new Mesh(), panel=new Mesh();
  wall.quad([0,-3,2],[4,-3,-1],[4,3,-1],[0,3,2],0xf13568);
  panel.box(0,0,3,6,6,.2,0xb4fba4);
  for(const order of [[wall,panel],[panel,wall]]) {
    l.begin(eye,0,12);
    for(const m of order)l.draw(m);
    for(let y=0;y<256;y++) for(let x=0;x<256;x++)
      assert.equal(l.color[y*256+x],rgba(x<128?0xb4fba4:0xf13568)>>>0);
    assert.ok(l.depth[128*256+241]>l.depth[128*256+130]);
  }
});

test('the manor climbs real stairs, crosses the gallery and descends to the crypt',()=>{
  const at=z=>eyeAt(z*15,'ghost-post');
  assert.equal(floorAt('ghost-post',24),4.8);
  assert.ok(at(24).y-at(12).y>4.65);
  assert.ok(at(38).x-at(24).x>4.6);
  assert.ok(at(72).y-at(60).y< -4.65);
  assert.ok(at(16).sp>.3 && at(63).sp<-.3);
  assert.ok(at(108).y-at(96).y>4.65);
});

test('aim samples project from model space and have a clear line through the scenery',()=>{
  // Set RAX_ALL_RAIL_FRAMES=1 for the exhaustive pre-release check.
  const stride=process.env.RAX_ALL_RAIL_FRAMES==='1'?1:23;
  for(const {slug} of rides) {
    const g=fresh(slug);
    for(let t=1;t<duration;t+=stride) {
      const models=targets(g,t);
      if(!models.length)continue;
      const lens=world(pen,g,t,[]),e=eyeAt(t,slug);
      for(const d of models) {
        const {x,y,depth}=project(e,d.wx,d.wy,d.z);
        assert.equal(x,d.x);
        assert.equal(y,d.y);
        assert.ok(x-d.r>=6 && x+d.r<=250 && y-d.r>=30 && y+d.r<=222,slug+' frame '+t);
        const behind=1/lens.depth[Math.floor(y)*256+Math.floor(x)];
        assert.ok(behind>=depth-d.scale*.44,slug+' target '+d.i+' at '+t);
      }
    }
  }
});

test('the postmaster sheds a gold mark each hit and only scores on the third',()=>{
  const g=fresh('ghost-post');
  start(g);
  let first;
  while(!first) {
    first=targets(g,g.frame+1).find(m=>m.boss);
    if(!first)tick(g,false);
    assert.ok(g.frame<duration);
  }
  for(let i=0;i<3;i++) {
    if(i)for(let j=0;j<8;j++)tick(g,false);
    const boss=targets(g,g.frame+1).find(m=>m.boss);
    assert.equal(boss.armor,3-i);
    g.x=Math.round(boss.x);g.y=Math.round(boss.y);
    tick(g,true);
    assert.equal(g.hits,i===2?1:0);
  }
  assert.equal(targets(g).some(d=>d.boss),false);
});

test('the old offline player receives the same colours as the bitmap path',()=>{
  const a=new Uint8ClampedArray(256*256*4);
  const p=brush({view:()=>({width:256,height:256}),
    box(x,y,w,h,r,g,b) {
      for(let i=x;i<x+Math.floor(w);i++)a.set([r,g,b,255],(y*256+i)*4);
    }});
  const g=fresh('sock-hop'),l=world(p,g,87,targets(g,87));
  assert.deepEqual(a,l.pixels);
});
