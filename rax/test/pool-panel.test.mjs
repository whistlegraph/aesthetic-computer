import assert from 'node:assert/strict';
import test from 'node:test';
import { createPanel, panelAxes } from '../panel.mjs';
import { POOL_PANEL, POOL_SPEAKER, POOL_INSET, poolFaces, WALK } from '../bowl-walk.mjs';
import { BOWL_COURT, bowlHeight, bowlRay } from '../skate-bowl.mjs';
import { flagstones } from '../flagstones.mjs';
import { bowlLevel, DRAIN_AT } from '../bowl-ship.mjs';
import { poolPiece } from '../pieces/pool-panel.mjs';

const stations = ['ac','kpbj','r8dio'].map(id => ({ id, label:id }));
function listener(room) {
  const piece = poolPiece({
    clock:() => 0, signal:() => ({}), stations:() => stations,
    status:() => room.station || 'off',
    current:() => stations.find(s => s.id === room.station),
    tune:id => room.station = id,
  });
  const panel = createPanel({ ...POOL_PANEL, piece });
  panel.step();
  return {
    piece, panel,
    tap(x, y, endX=x) {
      panel.act('touch',x,y);
      panel.act('lift',endX,y);
      panel.step();
    },
  };
}

test('the screen and speaker fit inside one flagstone, clear of the grout and water', () => {
  const p = POOL_PANEL;
  const {up, across, through} = panelAxes(p);
  const local = (v,axis) => (v[0]-p.x)*axis[0]+(v[1]-p.y)*axis[1]+(v[2]-p.z)*axis[2];
  const speaker = [POOL_SPEAKER.x,POOL_SPEAKER.y,POOL_SPEAKER.z];
  assert.ok(Math.abs(p.w/p.h-p.cols/p.rows)<1e-9);
  assert.ok(Math.abs(local(speaker,across)+p.w*5/8)<1e-9);
  assert.ok(Math.abs(local(speaker,through))<1e-9);
  const edges = [], centers = new Set();
  const faces = poolFaces();
  flagstones(WALK.inner,(x,z)=>bowlHeight(x,z,WALK.inner),{
    court:BOWL_COURT, bankInset:POOL_INSET,
    bankFace(a,b,c,panel) {
      faces.face(a,b,c,panel);
      if (Math.abs(local(a,through)-POOL_INSET.depth)>1e-9) return;
      centers.add(a.join());
      for (const v of [b,c]) assert.ok(Math.abs(local(v,through)-POOL_INSET.depth)<1e-9);
      edges.push([b,c].map(v=>[-local(v,across),local(v,up)]));
    }
  });
  assert.equal(centers.size,1);
  assert.ok(edges.length > 8, 'irregular outline follows the curved, split bank edges');
  for (const controls of [false,true]) {
    let count = 0;
    faces.dial((a,b,c,ink,{texture,uv}) => {
      assert.equal(texture,77);
      for (const [i,v] of [b,c].entries()) {
        const point = [-local(v,across),local(v,up)];
        const [u,t] = uv[i+1];
        const [x,y] = edges[count][i];
        assert.ok(Math.hypot(point[0]-x,point[1]-y)<1e-9,'glass reaches each stone edge');
        const d = local(v,through);
        assert.ok(d>0 && d<POOL_INSET.depth,'controls sit ahead of the picture and the stone');
        if (controls) {
          assert.ok(Math.abs(u-(.5+x/p.w))<1e-9 && Math.abs(t-(.5-y/p.h))<1e-9);
        } else assert.ok(u>=0 && t>=0 && u<=1 && t<=1,'no image wrap');
      }
      count++;
    },77,controls);
    assert.equal(count,edges.length);
  }

  for (const height of [-p.h/2,p.h/2]) {
    for (const side of [-p.w/2,p.w*3/4]) {
      for (const [[x,y],[u,v]] of edges) {
        const margin = ((u-x)*(height-y)-(v-y)*(side-x))/Math.hypot(u-x,v-y);
        assert.ok(margin>.04,'the whole display clears every beveled edge');
      }
      const [x,y,z] = [p.x,p.y,p.z].map((n,i)=>n+up[i]*height-across[i]*side);
      const face = {x,y,z};
      assert.ok(face.y > bowlLevel(DRAIN_AT) && face.y < WALK.y);
      const wall = bowlRay(face,{x:through[0],y:through[1],z:through[2]},.07,WALK.inner);
      assert.ok(wall && wall.t > .005,'the physical bank cannot block aiming');
    }
  }
});

test('Pool Panel shares station and off, but volume and tab stay local', () => {
  const room = {}, a = listener(room), b = listener(room);
  a.tap(50,75,150);
  assert.equal(room.station,undefined);
  a.tap(50,75);
  assert.equal(room.station,'ac');
  b.tap(50,75);
  assert.equal(room.station,null);
  a.tap(125,102);
  assert.equal(a.piece.volume,.9);
  assert.equal(b.piece.volume,1);
  a.tap(155,132); // Clock
  a.tap(150,75);
  assert.equal(room.station,null);
  b.tap(150,75);
  assert.equal(room.station,'kpbj');
  a.tap(50,133);
  a.tap(50,102);
  assert.equal(room.station,'r8dio');
});

test('private ticket page survives tab changes, and goes away on disconnect', () => {
  const room = {}, a = listener(room), b = listener(room);
  const board = { waiting:0, tickets:[{id:'8b7197',status:'working',summary:'Pool Panel'}] };
  a.piece.receive(board, performance.now());
  a.panel.step();
  const privateFace = a.panel.pixels.slice();
  assert.notDeepEqual(b.panel.pixels, privateFace);
  a.tap(100,10);
  assert.notDeepEqual(a.panel.pixels, privateFace);
  a.piece.receive(board, performance.now());
  a.tap(50,75);
  assert.equal(room.station,'ac');
  a.tap(170,132);
  assert.deepEqual(a.panel.pixels,privateFace);
  a.piece.receive(null,performance.now());
  a.panel.step();
  assert.notDeepEqual(a.panel.pixels,privateFace);
  a.tap(50,75);
  assert.equal(room.station,null);
});
