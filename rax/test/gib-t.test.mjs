import assert from 'node:assert/strict';
import test from 'node:test';
import { gibT, shirtColors, rack } from '../gib-t-product.mjs';
import { issueGibT, readGibT } from '../gib-t-ticket.mjs';
import { exhibits, handleColors, pop, sunglasses } from '../gib-showroom.mjs';
import { lenses } from '../sunglasses.mjs';
import { gibDisplay } from '../midlife-view.mjs';
import { drawHandle, gibHandle } from '../gib-handle.mjs';
import { tagLayout, tagPosition, sampleRect, price } from '../gib-tag.mjs';
import { aimedItem, supportLink } from '../gib-t.mjs';
import { qrcode, ErrorCorrectLevel } from '../qr.mjs';

const colors=[0x37ffb0,0xff3f99,0x090419,0xffcf02,0x69bcff].map(c=>({r:c>>16,g:c>>8&255,b:c&255}));
const member={handle:'MiXy',colors};
const handle=gibHandle(member);

test('the public name keeps its case and exact ink for each cell, including @ and dark colors',()=>{
  assert.equal(gibHandle({name:'drone',seat:3}),null);
  assert.equal(gibHandle({handle:'@'}),null);
  assert.deepEqual(gibHandle({handle:'@MiXy',colors}),handle);
  assert.equal(handle.text,'@MiXy');
  assert.deepEqual(handle.inks,[0x37ffb0,0xff3f99,0x090419,0xffcf02,0x69bcff]);
  assert.deepEqual(gibHandle({handle:'Ab'}).inks,[0xff69b4,0xc498ff,0xc498ff]);
  assert.deepEqual(gibHandle({handle:'Ab',colors}).inks,[0xff69b4,0xc498ff,0xc498ff]);
  const cells=new Set(),edges=new Set();
  drawHandle((x,y,w,h,c,outline)=>{
    const i=Math.floor((x+.5)/6);
    if(outline) edges.add(i);
    else {
      assert.equal(c,handle.inks[i]);
      assert.ok(x>=0 && x+w<=handle.width);
      cells.add(i);
    }
  },handle,0,0,1);
  assert.deepEqual([...cells],[0,1,2,3,4]);
  assert.ok(edges.has(2),'a fine keyline keeps very dark ink legible');
});

test('a late palette updates the stand once, even without an impact shot, and clears with the seat',()=>{
  const display=gibDisplay({register(){}});
  const visit=m=>display.hall(1,5,'bowl','water',m);
  const player={handle:member.handle};
  const index=exhibits.find(e=>e.item===handleColors).index;
  const frame=visit(player),old=frame.meshes[index];
  const stand=frame.meshes[exhibits.find(e=>e.item===sunglasses).index];
  assert.equal(frame.printable,false);
  assert.equal(frame.handle.text,'@MiXy');
  player.colors=colors;
  assert.equal(visit(player),frame);
  assert.deepEqual(frame.handle,handle);
  const sign=frame.meshes[index];
  assert.notEqual(sign,old);
  assert.equal(visit(structuredClone(member)).meshes[index],sign);
  assert.equal(frame.meshes[exhibits.find(e=>e.item===sunglasses).index],stand);
  assert.equal(visit(null).handle,null);
  display.clear();
  assert.notEqual(visit(member),frame);
  assert.equal(display.hall(2,5,'bowl','air').handle,null);
});

test('checkout grants track artwork changes without putting the name in a ticket',()=>{
  const player={midlife:{phase:'hall',kind:'air',tick:2},life:7,alive:false};
  const user={seat:1,handle:member.handle};
  const issue=()=>issueGibT(user,player,'fixture');
  const grant=()=>readGibT(issue(),'fixture');
  const original=grant();
  assert.ok(original);
  assert.equal(grant(),original);
  user.colors=colors;
  const updated=grant();
  assert.notEqual(updated,original);
  user.colors=structuredClone(colors);
  assert.equal(grant(),updated);
  assert.ok(!issue().includes(user.handle));
  assert.equal(issueGibT(user,player,'fixture',Date.now(),handleColors.sku),null);
  assert.equal(issueGibT(user,player,'fixture',Date.now(),sunglasses.sku),null);
});

test('handle colors advertise and hand off only $8 per month without personal data',()=>{
  assert.equal(price(handleColors),'$8/mo');
  assert.equal(supportLink(),
    'https://aesthetic.computer/support.html?source=handle-colors&amount=8&currency=usd&checkout=1');
  assert.equal(price(pop),'8 bops');
  assert.equal(price(sunglasses),'16 bops');
  assert.equal(price(sunglasses,true),'Owned');
  for(const shirt of shirtColors) assert.equal(price(shirt),'$30');
});

test('aim picks the closest sample and leaves the empty aisle free',()=>{
  const center={left:-.1,right:.1,bottom:-.25,top:.15,depth:6};
  const side={...center,left:.45,right:.5};
  assert.equal(aimedItem([side,null,{...center,top:-.25}]),undefined);
  assert.equal(aimedItem([center,side,null,{...center,depth:3}]),3);
  assert.deepEqual(sampleRect({...center,left:-1.5,top:1.1,right:0,bottom:0},{W:320,H:180,pixelScale:2}),
    {x:0,y:0,w:320,h:180});
});

const inside=(b,o)=>b.x>=o.x && b.y>=o.y && b.x+b.w<=o.x+o.w+.001 && b.y+b.h<=o.y+o.h+.001;
const overlap=(a,b)=>a.x<b.x+b.w && b.x<a.x+a.w && a.y<b.y+b.h && b.y<a.y+a.h;
const payment='https://aesthetic.computer/api/gib-t/pay/'+'f'.repeat(40)+'/5XL';
const modules=url=>qrcode(url,{errorCorrectLevel:ErrorCorrectLevel.M}).modules.length+8;
const order=modules(payment),subscription=modules(supportLink());

test('each item has only its own options, proof and handoff, with disjoint targets inside one seat',()=>{
  for(const {item} of exhibits) for(const input of ['keys','pad','touch']) {
    const tv=input==='pad',touch=input==='touch';
    const states=[{}];
    if(item.color) states.push({proof:true});
    const usesBops=item===pop || item===sunglasses, shown=item.tee && !item.sale;
    if(!usesBops && !shown) states.push({qr:item===handleColors?subscription:order});
    for(const s of states) {
      const tag=tagLayout({item,handle,tv,touch,...s});
      const {targets}=tag;
      const boxes=Object.values(targets);
      for(const [i,box] of boxes.entries()) {
        assert.ok(box.w>0 && box.h>0 && inside(box,{x:0,y:0,...tag}));
        assert.ok(Object.values(box).every(Number.isInteger));
        assert.ok(!boxes.slice(0,i).some(other=>overlap(box,other)));
      }
      if(s.proof) assert.deepEqual(Object.keys(targets),['close','image']);
      else if(s.qr) {
        assert.equal(targets.qr.w,targets.qr.h);
        assert.equal(targets.qr.w%s.qr,0,'whole modules with a four module quiet zone');
        assert.ok(tag.signature);
        assert.equal(!!targets.pay,!tv);
      } else {
        assert.equal(!!targets.pop,item===pop);
        assert.equal(!!targets.sunglasses,item===sunglasses);
        for(const lens of lenses) assert.equal(!!targets[lens.name],item===sunglasses);
        assert.equal(!!targets.scan,!usesBops && !shown);
        assert.equal(!!targets.buy,!tv && !usesBops && !shown);
        assert.equal(!!targets.proof,!!item.color);
        for(const id of Object.keys(gibT.variants)) assert.equal(!!targets[id],!!item.color && !shown);
        // An @handle tee comes in the one shirt it hangs in.
        for(const {color} of shirtColors) assert.equal(!!targets[color],rack.includes(item));
        assert.ok(!Object.keys(targets).some(id=>id.startsWith('$')));
      }
      for(const [W,H,pixelScale,inset,dpr=1] of [
        [640,360,6,13],[640,360,3,13],[320,360,3,9],[320,180,3,9],[240,135,2,8],
        [195,422,2,10,3],[130,282,3,6,2],[98,211,4,6],[422,195,2,10],[146,266,4,5],
        [960,540,2,4],[480,300,2,4,1.25],[260,160,2,4],[160,100,3,4],[60,38,8,4],
      ]) for(const [x,y] of [[0,0],[.49,.49],[.95,.95]]) {
        const view={W,H,pixelScale,safeX:inset,safeY:inset};
        const sample={x:W*pixelScale*x,y:H*pixelScale*y,w:32,h:28};
        const region=tagPosition(view,sample,tag,tv,dpr);
        assert.ok(inside(region,{x:inset*pixelScale,y:inset*pixelScale,
          w:(W-2*inset)*pixelScale,h:(H-2*inset)*pixelScale}));
        assert.ok(Number.isInteger(region.scale*dpr) && region.scale>0);
        if(touch && H>W && !s.qr && !s.proof) assert.ok(boxes.every(b=>b.h*region.scale>=44));
      }
    }
  }
});

test('normal tags sit just under their sample and move with it',()=>{
  const layout={W:480,H:300,pixelScale:2,safeX:4,safeY:4};
  const tag=tagLayout({item:rack[0],handle});
  for(const x of [150,500,720]) {
    const sample={x,y:230,w:120,h:120};
    const b=tagPosition(layout,sample,tag,false);
    assert.equal(b.edge,'top');
    assert.equal(b.x+b.pin,x+60);
    assert.equal(b.y,360);
    assert.ok(!overlap(b,sample));
  }
});

test('the landscape touch controls leave the middle open for walking',()=>{
  const view={W:480,H:300,pixelScale:2,safeX:4,safeY:4};
  const sample={x:190,y:230,w:138,h:128};
  const tag=tagLayout({item:rack[0],handle,touch:true,landscape:true});
  const region=tagPosition(view,sample,tag,false);
  assert.ok(!overlap(region,sample));
  assert.ok(!overlap(region,{x:460,y:280,w:40,h:40}));
  for(const id of Object.keys(gibT.variants)) {
    const box=tag.targets[id];
    assert.equal(box.y,tag.targets.XS.y);
    assert.ok(Math.min(box.w,box.h)*region.scale>=44);
  }
});

test('the shop tag uses the game HUD unit when there is room',()=>{
  for(const [pixelScale,unit] of [[1,1],[1,2],[2,1],[2,2],[6,1]]) {
    const view={W:960,H:600,pixelScale,unit,safeX:4,safeY:5};
    const tag=tagLayout({item:rack[0],handle});
    const box={x:220*pixelScale,y:50*pixelScale,w:31,h:27};
    const region=tagPosition(view,box,tag,false,2);
    assert.equal(region.scale,pixelScale*unit);
    assert.equal(region.edge,'top');
    assert.ok(region.y>box.y+box.h);
  }
});

test('a live print grant belongs to the same visit, life and body in the shared shop',async()=>{
  const {GIB_ROOM}=await import('../partitions.mjs');
  const player={alive:true,life:2},seat={player},match={seats:[seat]};
  const shopper={seat:0,room:{key:GIB_ROOM,match}};
  const ask=()=>issueGibT(shopper,player,'test');
  assert.equal(ask(),null);
  shopper.gibVisit={life:2,kind:'air',tick:20,shopper:seat};
  assert.ok(ask());
  match.seats[0]={player};
  assert.equal(ask(),null);
  match.seats[0]=seat;
  player.life++;
  assert.equal(ask(),null);
  player.life--;
  shopper.room.key='elsewhere';
  assert.equal(ask(),null);
});

test('ordinary movement in the shop stops at each stand and only crosses the exit on foot',async()=>{
  const {move,spawn,HZ,roofBoxes}=await import('../world.mjs');
  const {GIB_ROOM}=await import('../partitions.mjs');
  const {showroom,tables}=await import('../midlife.mjs');
  const {shopSpawn,shopPose,throughShopExit}=await import('../gib-place.mjs');
  const fixed=roofBoxes(undefined,GIB_ROOM);
  for(const x of [0,...tables.map(t=>-t.x),4.6]) {
    let p={...spawn(0),...shopSpawn(0),x},crossed=false;
    for(let tick=0;tick<4*HZ;tick++) {
      const start=p.z;
      p=move(p,{seq:tick+1,fwd:1,right:0,yaw:0,pitch:0,buttons:0},[],tick,fixed);
      if(x===0 && tick>=HZ && tick<2*HZ)
        assert.ok(Math.abs((p.z-start)*HZ-5)<.001,'steady aisle speed');
      if(throughShopExit(p)) {
        assert.equal(throughShopExit({...p,onGround:false}),false);
        crossed=true;
      }
    }
    assert.equal(crossed,x===0);
    const table=tables.find(t=>t.x===-x);
    const wall=table ? table.z-table.depth/2 : showroom.end;
    assert.ok(Math.abs(shopPose(p).z-wall+.4)<.001);
  }
});
