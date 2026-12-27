import assert from 'node:assert/strict';
import test from 'node:test';
import { drawShop, reflectShop, exhibits, samples } from '../gib-showroom.mjs';
import { mirrorMeshes, mirrorInSight, mirrorCrop, mirrorEye, beforeMirror, shopMirror } from '../gib-mirror.mjs';
import { shopWalls } from '../gib-place.mjs';
import { handleTees, virtualTees, realTees, teeWorn, TEE_COST, orderable, product, rack, shirtColors, shirtFor, shopName, validSize, printable } from '../gib-t-product.mjs';
import { gibHandle } from '../gib-handle.mjs';
import { teeInk, teeCell, teeCloth } from '../gib-tee.mjs';
import { tagLayout, price } from '../gib-tag.mjs';
import { issueGibT, gibTicket } from '../gib-t-ticket.mjs';
import { GIB_ROOM } from '../partitions.mjs';
import { showroom, tables } from '../midlife.mjs';
import { Projector } from '../project.mjs';
import { GLASS_SURFACE, skinOf } from '../skin.mjs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { avatarParts, createSwathe } from '../../system/public/aesthetic.computer/lib/rax-avatar.mjs';
import { outfitFor, bodyPattern, wearOutfit } from '../clothing.mjs';
import { model, tint } from '../paint.mjs';
import { wearAll, SKIN_FLOATS } from '../skin.mjs';
import { Match } from '../match.mjs';
import { ScoreStore } from '../scores.mjs';
import { markOf, REAL_MARK, VIRTUAL_MARK } from '../gib-kind.mjs';
import { readFileSync } from 'node:fs';
import { hairStyle } from '../hair.mjs';

test('five tees to wear, one of them printed, and each player has a cut of hair of their own',()=>{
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
    const {targets}=tagLayout({item:t});
    assert.ok(!targets.royal && targets.proof && targets.M && targets.buy && targets.scan);
    const worn=teeWorn(t.sku);
    assert.deepEqual(Object.keys(tagLayout({item:worn}).targets),['close','wear']);
    assert.ok(!worn.color && !orderable(worn) && !validSize(worn,'M') && markOf(worn)===VIRTUAL_MARK && markOf(t)===REAL_MARK);
    assert.equal(price(worn),'16 bops');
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
  const meshes=samples();
  assert.deepEqual(exhibits.filter(e=>e.wall).map(e=>e.item),[...virtualTees,...realTees]);
  for(const row of [virtualTees,realTees]) {
  const spans=[];
  for(const {item,index,x,y,z,yaw} of exhibits.filter(e=>row.includes(e.item))) {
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
  }
});

test('a tee costs 16 bops once, is worn at once, and shows on the body',()=>{
  const m=new Match(), i=m.join(), s=m.seats[i], {life}=s.player;
  const buy=tee=>m.buyTee(i,life,tee);
  s.bops=2*TEE_COST-1;
  assert.equal(buy('cheese'),false,'only in the shop');
  m.shop=true;
  for(const no of ['off','royal','wear-cheese','__proto__',null,{},['cheese']]) assert.equal(buy(no),false);
  assert.equal(m.buyTee(i,life-1,'cheese'),false);
  assert.equal(buy('cheese'),true);
  assert.equal(buy('cheese'),false,'once');
  assert.equal(buy('lenko'),false,'15 bops are not enough');
  assert.equal(s.bops,TEE_COST-1);
  const shown=()=>m.snapshot().players[i];
  assert.deepEqual([shown().tee,shown().tees],['cheese',['cheese']]);
  m.shop=false;
  assert.deepEqual([shown().tee,shown().tees],['cheese',undefined],'the wardrobe stays in the shop');
});

test('owned tees survive a restart, on or off',async t=>{
  const dir=await mkdtemp(join(tmpdir(),'rax-wardrobe-')), id='a'.repeat(64);
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const scores=new ScoreStore(dir);
  assert.equal(scores.wearTee(id,'cheese'),false);
  assert.equal(scores.keepTee('bogus','cheese'),false);
  assert.ok(scores.keepTee(id,'cheese') && scores.keepTee(id,'lenko') && !scores.keepTee(id,'cheese'));
  assert.equal(scores.wearTee(id,'jeffrey'),false,'not owned');
  assert.ok(scores.wearTee(id,'off') && scores.wearTee(id,'cheese'));
  await scores.close();
  const again=new ScoreStore(dir);
  await again.load();
  assert.deepEqual(again.tees.get(id),{own:['cheese','lenko'],on:'cheese'});
  assert.ok(again.wearTee(id,'off'));
  await again.close();
});

test('a worn tee keeps its own colour front and back, and the wearer their legs',()=>{
  const tee=teeWorn('lenko'), outfit=outfitFor('cheese',tee,true), body=avatarParts();
  assert.equal(outfitFor('cheese',tee,true),outfit);
  assert.ok(!outfit.leg && !outfit.thigh && outfitFor('jeffrey',tee,true).leg);
  assert.equal(outfitFor('cheese'),null);
  const pattern=bodyPattern(body.torso,outfit,10), red=0xd0071e;
  const plain=outfit.paint(0x123456,true), printed=outfit.paint(0x123456);
  assert.equal(outfitFor('cheese',tee,false).paint(0)(outfitFor('cheese',tee,false).torso[12][0].p),red,'no texture, plain dye');
  const chest=outfit.torso.flat().filter(q=>q.fabric?.print);
  assert.ok(chest.length && chest.every(q=>plain(q.p)===red && printed(q.p)===0xffffff));
  const mesh=model(({tri})=>createSwathe(tint)(tri,outfit.torso,printed));
  wearAll(mesh,8);
  wearOutfit(mesh,pattern,{front:42,cell:teeCell(2)});
  const skin=skinOf(mesh);
  let front=0, back=0;
  for(let i=0;i<skin.length;i+=SKIN_FLOATS) if(skin[i]===42) {
    const uv=skin.subarray(i+1,i+7);
    assert.ok(uv.every((n,k)=>k%2 ? n>0 && n<1/3 : n>2/3 && n<1),'its own cell');
    if(uv[0]===uv[2] && uv[1]===uv[3]) back++; else front++;
  }
  assert.ok(front && back);
  const px=new Uint8ClampedArray(256*256*4), at=(x,y)=>[...px.subarray(4*(y*256+x),4*(y*256+x)+4)];
  teeCloth(virtualTees,()=>({width:24,rgba:new Uint8Array(24*24*4).fill(255)}))(px,256,256);
  assert.deepEqual(at(175,4),[0xd0,7,0x1e,255]);
  assert.deepEqual(at(213,40),[255,255,255,255]);
  for(const item of virtualTees) assert.ok(gibHandle(item).width<80,'the name fits its cell');
  for(let i=3;i<px.length;i+=4) assert.equal(px[i],255,'no holes in the shirt');
});

test('a tee can be bought by address, a gib shirt still needs a fall',()=>{
  const player={alive:true,life:3};
  const member={seat:0,handle:'a',room:{key:GIB_ROOM,match:{seats:[{player}]}}};
  const ticket=issueGibT(member,player,'key',Date.now(),'jeffrey');
  assert.equal(gibTicket(ticket,'key').color,'jeffrey');
  assert.equal(issueGibT(member,player,'key',Date.now(),'cheese'),null,'virtual only');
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
