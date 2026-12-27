import assert from 'node:assert/strict';
import test from 'node:test';
import { drawMidlife, drawShop, exhibits, pop, samples } from '../gib-showroom.mjs';
import { shopCentre } from '../gib-place.mjs';
import { gate, showroom, tables } from '../midlife.mjs';
import { isReal } from '../gib-kind.mjs';
import { rack, orderable, product } from '../gib-t-product.mjs';
import { Projector, LOOK_LENS } from '../project.mjs';
import { skinOf, SKIN_FLOATS } from '../skin.mjs';

const keys=rack.map((_,i)=>100+i);
const meshes=samples(keys);

test('only the buyer loses the Pop, shadow, plate and hit while every other target stays put',()=>{
  const p=new Projector(), frame={meshes,hits:[]}, draws=[];
  p.draw=mesh=>draws.push(mesh);
  const s={phase:'hall',kind:'water',x:0,y:0,z:tables[0].z-3.85};
  const {index}=exhibits.find(e=>e.item===pop);
  for (const shop of [false,true]) {
    const body={x:0,y:1.6,z:s.z-shopCentre};
    if (shop) p.camera(body,{...body,y:1.45,z:body.z+1},16/10);
    const draw=wearing=>{
      draws.length=0;
      if (shop) drawShop(p,{...body,pop:wearing},frame);
      else drawMidlife(p,s,16/10,0,true,s,frame,wearing);
    };
    draw(false);
    const count=draws.length;
    const before=frame.hits.slice();
    assert.ok(before[index] && draws.includes(meshes[index]));
    draw(true);
    assert.equal(draws.length,count-(shop?2:3));
    assert.ok(!draws.includes(meshes[index]));
    assert.equal(frame.hits[index],undefined);
    for (const e of exhibits) if (e.item!==pop) {
      assert.ok(draws.includes(meshes[e.index]));
      assert.deepEqual(frame.hits[e.index],before[e.index]);
    }
    draw(false);
    assert.deepEqual(frame.hits,before);
  }
});

test('sunglasses have their own table past the shirt and the aisle stays clear',()=>{
  const tabled=exhibits.filter(e=>!e.wall);
  const all=['royal','pop','handle-colors','sunglasses'];
  assert.equal(tables.length,3);
  assert.deepEqual(tabled.map(e=>e.item.sku),all);
  assert.deepEqual(new Set(tabled.map(e=>e.table)),new Set(tables));
  const real=e=>isReal(e.item);
  assert.deepEqual(exhibits.filter(real).map(e=>e.item.sku),['royal','jeffrey']);
  assert.ok(exhibits.every(e=>Math.sign(e.x)===(real(e)?-1:1)),'real things on one side, virtual on the other');
  assert.deepEqual(exhibits.filter(e=>e.table===tables[2]).map(e=>e.item.sku),['sunglasses']);
  assert.ok(tables[2].z-tables[2].depth/2>tables[0].z+tables[0].depth/2);
  assert.ok(tables.every(t=>Math.abs(t.x)-t.width/2>.8));
  for(const {index,item,table,x,y,z,yaw} of tabled) {
    const mesh=meshes[index],skin=skinOf(mesh);
    assert.equal(item.sku,all[index]);
    assert.equal(y,showroom.exit.y+table.height);
    assert.ok(z>gate.z && z<showroom.exit.z-showroom.exit.radius);
    let bottom=Infinity,top=-Infinity,near=Infinity,far=-Infinity;
    for(let i=0;i<mesh.length;i+=6) {
      const u=mesh[i],v=mesh[i+1],w=mesh[i+2];
      const X=x+Math.cos(yaw)*u+Math.sin(yaw)*w, Z=z-Math.sin(yaw)*u+Math.cos(yaw)*w;
      assert.ok(Math.abs(-X-table.x)<table.width/2,item.sku+' width');
      assert.ok(Math.abs(Z-table.z)<table.depth/2,item.sku+' depth');
      bottom=Math.min(bottom,v); top=Math.max(top,v);
      near=Math.min(near,w); far=Math.max(far,w);
    }
    assert.ok(Math.abs(bottom)<.001 && top>.2 && far-near>.04,item.sku);
    const prints=new Set();
    if(skin) for(let i=0;i<skin.length;i+=SKIN_FLOATS) if(skin[i]>=0) prints.add(skin[i]);
    assert.deepEqual([...prints],orderable(item)?[keys[index]]:[],item.sku);
    if(index>=rack.length) assert.equal(product(item.sku),undefined);
  }
});

test('projected targets follow the table in front of either camera and clear when looking back',()=>{
  const p=new Projector(), frame={meshes,hits:[]};
  p.lens=LOOK_LENS;
  p.draw=()=>{};
  const targets=()=>frame.hits.flatMap((h,i)=>h?[i]:[]).sort((a,b)=>a-b);
  for(const kind of ['water','air']) {
    const s={phase:'hall',kind,x:0,y:0,z:tables[0].z-3.85};
    drawMidlife(p,s,16/10,0,true,s,frame);
    assert.deepEqual(targets(),exhibits.filter(e=>frame.hits[e.index] || !e.wall).map(e=>e.index));
    assert.ok(frame.hits[0].left>frame.hits[1].right,'two independent targets');
    assert.ok(frame.hits[0].left>frame.hits[3].right,'the shirt and glasses have separate targets');
    for(const {index,x,z} of exhibits.filter(e=>!e.wall)) {
      const h=frame.hits[index];
      assert.ok(h.left>0 || h.right<0,'center aisle accepts movement');
      const pt=p.project(x,showroom.exit.y+.98,z);
      assert.ok(pt && pt.x>h.left && pt.x<h.right);
    }
    drawMidlife(p,s,16/10,0,true,{yaw:180},frame);
    assert.ok(exhibits.every(e=>!frame.hits[e.index]));
    s.z=showroom.exit.z-2;
    drawMidlife(p,s,9/16,0,true,s,frame);
    assert.deepEqual(targets(),[]);
  }
});
