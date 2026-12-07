// 🎚️ An 8BitDo Ultimate 2 on Linux reads a trigger as 0 until it is first touched,
// and 0 is half pulled: the FF1's drone thrust forward on its own (2026-11-30).
import test from 'node:test';
import assert from 'node:assert/strict';
import { readGamepads } from '../controller.mjs';

const pad = (index, rt, lt = -1) => ({
  id: '8BitDo Ultimate 2 Wireless (Vendor: 2dc8 Product: 6012)', index, connected: true, mapping: '', timestamp: 1,
  axes: [0, 0, 0, 0, rt, lt, 0, 0],
  buttons: Array.from({ length: 24 }, () => ({ value: 0, pressed: false, touched: false })),
});
const read = (p) => readGamepads({ getGamepads: () => [p] })[0].buttons;

test('a trigger never touched is let go, not half pulled', () => {
  const b = read(pad(7, 0, 0));
  assert.equal(b[6].value, 0);
  assert.equal(b[7].value, 0);
});

test('once a trigger has moved, its whole travel reads', () => {
  assert.equal(read(pad(8, 1))[7].value, 1);
  assert.equal(read(pad(8, -1))[7].value, 0);
  assert.equal(read(pad(8, 0))[7].value, 0.5);
});

test('both raw Ultimate 2 identifiers map every control to the browser standard', () => {
  for (const [slot, id] of ['2dc8 Product: 6012', '0000 Product: 0000'].entries()) {
    const p = pad(10+slot,-1);
    p.id = '8BitDo Ultimate 2 Wireless (Vendor: '+id+')';
    const device = () => readGamepads({ getGamepads: () => [p] })[0];
    for (const [raw, standard] of [[0,0],[1,1],[3,2],[4,3],[6,4],[7,5],[10,8],[11,9],[13,10],[14,11],[12,16]]) {
      p.buttons[raw]={pressed:true,value:1};
      assert.deepEqual(device().buttons.flatMap((b,i)=>b.pressed?[i]:[]),[standard]);
      p.buttons[raw]={pressed:false,value:0};
    }
    for (const [axis,value,standard] of [[5,1,6],[4,1,7],[7,-1,12],[7,1,13],[6,-1,14],[6,1,15]]) {
      const previous=p.axes[axis]; p.axes[axis]=value;
      assert.deepEqual(device().buttons.flatMap((b,i)=>b.pressed?[i]:[]),[standard]);
      p.axes[axis]=previous;
    }
    p.axes.splice(0,4,.5,-.3,.7,-.9);
    assert.deepEqual(device().axes,[.5,-.3,.7,-.9]);
    p.mapping='standard'; assert.equal(device(),p);
    p.mapping=''; p.id='Xbox Wireless Controller'; assert.equal(device(),p);
    p.mapping='standard'; assert.equal(device(),p);
  }
});
