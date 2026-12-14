import assert from 'node:assert/strict';
import test from 'node:test';
import { createPanel, panelAxes } from '../panel.mjs';
import { POOL_PANEL, POOL_SPEAKER, WALK } from '../bowl-walk.mjs';
import { bowlRay } from '../skate-bowl.mjs';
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

test('the screen and speaker sit in the bank between the full pool and the lip', () => {
  const p = POOL_PANEL;
  const {up, through:[x,y,z]} = panelAxes(p);
  assert.equal(p.w/p.h,p.cols/p.rows);
  assert.equal(POOL_SPEAKER.z-p.z,p.w/2+p.w/8);
  for (const height of [-p.h/2,0,p.h/2]) {
    for (const side of [p.z-p.w/2,0,p.z+p.w/2,POOL_SPEAKER.z+p.w/8]) {
      const face = {x:p.x+up[0]*height, y:p.y+up[1]*height, z:side};
      assert.ok(face.y > bowlLevel(DRAIN_AT) && face.y < WALK.y);
      // The marble must meet the back of the case without covering the glass.
      const wall = bowlRay(face,{x,y,z},p.deep,WALK.inner);
      assert.ok(wall && wall.t > .01);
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
