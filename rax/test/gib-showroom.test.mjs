import assert from 'node:assert/strict';
import test from 'node:test';
import { drawMidlife, exhibits, samples } from '../gib-showroom.mjs';
import { gate, showroom, tables } from '../midlife.mjs';
import { rack, orderable, product } from '../gib-t-product.mjs';
import { Projector, LOOK_LENS } from '../project.mjs';
import { skinOf, SKIN_FLOATS } from '../skin.mjs';

const keys=rack.map((_,i)=>100+i);
const meshes=samples(keys);

test('three print samples plus distinct Pop and handle color stands fit the same tables',()=>{
  const all=['royal','art','sleeve','pop','handle-colors'];
  assert.deepEqual(exhibits.map(e=>e.item.sku),all);
  assert.deepEqual(new Set(exhibits.map(e=>e.table)),new Set(tables));
  for(const {index,item,table,x,y,z,yaw} of exhibits) {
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
    for(const {row,z} of tables.filter(t=>t.side===-1)) {
      const s={phase:'hall',kind,x:0,y:0,z:z-3.85};
      drawMidlife(p,s,16/10,0,true,s,frame);
      const items=exhibits.filter(e=>e.table.row===row);
      assert.deepEqual(targets(),items.map(e=>e.index).sort((a,b)=>a-b));
      if(row===1) assert.ok(frame.hits[4].right<frame.hits[3].left,'two independent targets');
      for(const {index,x,z} of items) {
        const h=frame.hits[index];
        assert.ok(h.left>0 || h.right<0,'center aisle accepts movement');
        const pt=p.project(x,showroom.exit.y+.98,z);
        assert.ok(pt && pt.x>h.left && pt.x<h.right);
      }
      drawMidlife(p,s,16/10,0,true,{yaw:180},frame);
      assert.ok(items.every(e=>!frame.hits[e.index]));
    }
    const s={kind,phase:'hall',x:0,y:0,z:showroom.exit.z-2};
    drawMidlife(p,s,9/16,0,true,s,frame);
    assert.deepEqual(targets(),[]);
  }
});
