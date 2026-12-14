import assert from 'node:assert/strict';
import test from 'node:test';
import { createPanel } from '../panel.mjs';
import { POOL_PANEL } from '../bowl-walk.mjs';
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
