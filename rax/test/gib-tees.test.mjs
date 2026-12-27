import assert from 'node:assert/strict';
import test from 'node:test';
import { drawShop, reflectShop, exhibits, samples } from '../gib-showroom.mjs';
import { mirrorMeshes, mirrorInSight, mirrorCrop, mirrorEye, beforeMirror, shopMirror } from '../gib-mirror.mjs';
import { shopWalls } from '../gib-place.mjs';
import { handleTees, orderable, product, rack, shirtColors, shirtFor, shopName, validSize, printable } from '../gib-t-product.mjs';
import { teeInk } from '../gib-tee.mjs';
import { tagLayout } from '../gib-tag.mjs';
import { issueGibT, gibTicket } from '../gib-t-ticket.mjs';
import { GIB_ROOM } from '../partitions.mjs';
import { showroom, tables } from '../midlife.mjs';
import { Projector } from '../project.mjs';
import { GLASS_SURFACE, skinOf } from '../skin.mjs';
import { readFileSync } from 'node:fs';
import { hairStyle } from '../hair.mjs';

test('five tees hang, one is for sale, and each player has a cut of hair of their own',()=>{
  assert.deepEqual(handleTees.map(t=>t.handle),['jeffrey','cheese','Lenko','ouchjake','holybeavis']);
  const rigid=readFileSync(new URL('../view.mjs',import.meta.url),'utf8').match(/const rigidCuts = new Map\(\[([^;]*)\]\);/)[1];
  for(const t of handleTees) {
    assert.ok(hairStyle(t.handle) || rigid.includes(`['${t.sku}'`),t.handle);
    assert.match(t.sku,/^[a-z]{1,12}$/);
    assert.equal(product(t.sku),t);
    assert.equal(orderable(t),t.handle==='jeffrey');
    assert.ok(validSize(t,'M') && !validSize(t,'OS'));
    assert.ok(printable(t,{color:t.sku}) && !printable(t,{color:'black'}));
    assert.ok(!shirtColors.includes(t) && !rack.includes(t));
    assert.equal(shopName(t),'@'+t.handle+' tee');
    assert.ok(shirtFor(t.sku).includes(t.hex));
    const layout=tagLayout({item:t});
    assert.ok(!layout.targets.royal && layout.targets.proof);
    assert.equal(!!(layout.targets.M && layout.targets.buy),t.sale);
    assert.equal(!!layout.targets.scan,t.sale);
  }
});

test('the ink stays on the print and the longest name fits',()=>{
  const picture={width:24,rgba:new Uint8Array(24*24*4).fill(255)};
  for(const t of handleTees) for(const {x,y,w,h} of teeInk(t,picture))
    assert.ok(x>=0 && y>=0 && x+w<=1 && y+h<=1 && w>0 && h>0,t.handle);
});

test('a saved palette inks the name on the print',()=>{
  const inks=new Set(teeInk(product('jeffrey')).map(c=>c.ink));
  for(const ink of [0x77bb41,0xf5ec00,0xc3d117,0xfec700]) assert.ok(inks.has(ink));
});

test('the tees hang inside the wall, over the tables and apart',()=>{
  const meshes=samples(), spans=[];
  for(const {item,index,x,y,z,yaw} of exhibits.filter(e=>e.wall)) {
    let low=Infinity,z0=Infinity,z1=-Infinity;
    const mesh=meshes[index];
    for(let i=0;i<mesh.length;i+=6) {
      const X=x+Math.cos(yaw)*mesh[i]+Math.sin(yaw)*mesh[i+2], Z=z-Math.sin(yaw)*mesh[i]+Math.cos(yaw)*mesh[i+2];
      assert.ok(Math.abs(X)<showroom.width && Math.abs(X)>Math.abs(tables[0].x)+tables[0].width/2,item.sku);
      low=Math.min(low,y+mesh[i+1]); z0=Math.min(z0,Z); z1=Math.max(z1,Z);
    }
    assert.ok(low>showroom.exit.y+1.9);
    spans.push([z0,z1]);
  }
  for(let i=1;i<spans.length;i++) assert.ok(spans[i][0]>=spans[i-1][1]-.03);
});

test('a tee can be bought by address, a gib shirt still needs a fall',()=>{
  const player={alive:true,life:3};
  const member={seat:0,handle:'a',room:{key:GIB_ROOM,match:{seats:[{player}]}}};
  const ticket=issueGibT(member,player,'key',Date.now(),'jeffrey');
  assert.equal(gibTicket(ticket,'key').color,'jeffrey');
  assert.equal(issueGibT(member,player,'key',Date.now(),'cheese'),null,'on display only');
  assert.equal(issueGibT(member,player,'key',Date.now(),'royal'),null);
  member.room.key='lobby';
  assert.equal(issueGibT(member,player,'key',Date.now(),'jeffrey'),null);
});

test('the mirror clears every wall and shows the shop from behind the glass',()=>{
  const {x,y,z,w,h}=shopMirror;
  assert.ok(Math.abs(x)<showroom.width-.06 && Math.abs(x)>showroom.width-.29);
  for(const b of shopWalls.filter(b=>b.yMax<2)) assert.ok(Math.abs(x)>Math.max(Math.abs(b.xMin),Math.abs(b.xMax)));
  const skin=skinOf(mirrorMeshes().live);
  assert.equal(skin[0],GLASS_SURFACE);
  const p=new Projector(), m=new Projector();
  p.card=true;
  const eye={x:0,y:1.6,z};
  p.camera(eye,{x,y:1.6,z},16/10);
  assert.ok(mirrorInSight(p));
  const crop=mirrorCrop(p);
  assert.ok(crop[2]<1 && crop[3]<=1);
  mirrorEye(m,p,crop);
  assert.ok(Math.abs(m.eye.x-2*x)<1e-9);
  assert.ok(Math.sign(m.forward[0])===-Math.sign(p.forward[0]));
  p.camera(eye,{x:-x,y:1.6,z},16/10);
  assert.ok(!mirrorInSight(p),'behind the back');
  const drawn=[];
  const display={kind:'water',meshes:samples(),hits:[1]};
  reflectShop((mesh,...pose)=>drawn.push(mesh),{...eye,yaw:0,pitch:0},display,null,0,true);
  assert.deepEqual(display.hits,[1],'the reflection has no targets');
  assert.ok(exhibits.every(e=>drawn.includes(display.meshes[e.index])));
  assert.ok(!drawn.includes(mirrorMeshes().live) && !drawn.includes(mirrorMeshes().plain));
  assert.equal(beforeMirror(mirrorMeshes().live,0,0,0,0,0,1,0),null);
  const live=[]; p.draw=mesh=>live.push(mesh);
  drawShop(p,{...eye,yaw:0,pitch:0},null,null,0,true,null,true);
  assert.ok(live.includes(mirrorMeshes().live));
});
