import test from 'node:test';
import assert from 'node:assert/strict';
import { TouchPad, stickHome, moveZone, touchButtons, playButtons } from '../touch.mjs';

const w = 390, h = 844;
const finger = (pointerId,clientX,clientY) => ({pointerId,clientX,clientY,pointerType:'touch'});
const at = (id, b) => finger(id,b.x+b.w/2,b.y+b.h/2);
const caps = touchButtons('play', w, h, {context:playButtons({body:true, held:true, shot:true})});

test('either thumb can start, cross the center, stop, and start again independently', () => {
  for (const cameraFirst of [true,false]) {
    const t = new TouchPad();
    const left = finger(1,95,660), right = finger(2,300,420);
    for (const f of cameraFirst ? [right,left] : [left,right]) t.down(f,w,h,0);
    assert.equal(t.look.id,2);
    assert.equal(t.stick.id,1);
    assert.equal(t.pinch,null);
    t.move(finger(1,95,600),w,h);
    t.move(finger(2,140,445),w,h);
    const a = t.sample(w,h,500);
    assert.deepEqual([a.dx,a.dy,a.fwd>.99,a.run,a.zoom],[-160,25,true,null,0]);
    t.move(finger(1,215,600),w,h);
    assert.ok(t.sample(w,h,600).right>.8);
    t.up(cameraFirst ? left : right,610);
    const b = t.sample(w,h,620);
    if (cameraFirst) {
      assert.equal(b.right,0);
      t.move(finger(2,130,440),w,h);
      assert.equal(t.sample(w,h,630).dx,-10);
      t.down(left,w,h,640);
    } else {
      assert.ok(b.right>.8);
      assert.equal(b.dx,0);
      t.down(right,w,h,640);
    }
    assert.equal(t.look.id,2);
    assert.equal(t.stick.id,1);
    t.cancel(left);
    t.cancel(right);
    assert.deepEqual(t.sample(w,h,700),{dx:0,dy:0,right:0,fwd:0,run:null,zoom:0,events:[]});
  }
});

test('taps, holds and small stick jitter never set a destination or engage a throttle', () => {
  for (const x of [70,280]) for (const ms of [50,600,10000]) {
    const t = new TouchPad(), f = finger(9,x,600);
    t.down(f,w,h,0);
    t.move(finger(9,x+2,600),w,h);
    const sample = t.sample(w,h,ms);
    assert.equal(sample.run,null);
    assert.equal(sample.fwd,0);
    assert.equal(sample.right,0);
    t.up(f,ms);
    assert.deepEqual(t.sample(w,h,ms+1).events,[]);
  }
});

test('jump and fire allow dragging to aim, including while running. A cancel releases the held key', () => {
  for (const name of ['jump','fire']) {
    const t = new TouchPad(), b = caps.find(b=>b.name===name);
    const f = at(4,b);
    const walk = finger(2,86,620);
    t.down(walk,w,h,0,false,caps);
    t.move(finger(2,86,555),w,h);
    assert.equal(t.down(f,w,h,0,false,caps),b);
    t.move(finger(4,f.clientX-100,f.clientY+12),w,h);
    assert.equal(t.pressed.get(4).code, name==='jump' ? 'Space' : 'KeyF');
    const step=t.sample(w,h,510);
    assert.deepEqual([step.fwd>.99,step.dx,step.dy,step.run],[true,-100,12,null]);
    assert.equal(t.cancel(f),b);
    assert.equal(t.look,null);
    assert.equal(t.pressed.size,0);
    assert.ok(t.sample(w,h,520).fwd>.99);
    t.up(walk,540);
    t.down(f,w,h,550,false,caps);
    assert.equal(t.up(f,560),b);
    assert.equal(t.look,null);
    assert.equal(t.sample(w,h,570).events.length,0);
  }
});

test('the stick and all equipment buttons fit portrait, split view and landscape safe areas', () => {
  for (const [width,height,left,right,bottom] of [[320,568,0,0,0],[360,640,0,0,24],[390,844,0,0,34],[430,932,0,0,34],
    [844,390,47,47,21],[568,320,0,0,12],[768,1024,0,0,20],[1024,768,0,0,20],[375,744,0,0,20]]) {
    const {x,y,r}=stickHome(width,height,left,bottom);
    assert.ok(moveZone(x,y,width,height));
    assert.ok(x-r>left && y-r>0 && y+r<height-bottom);
    const layout = state=>touchButtons('play',width-right,height,{context:playButtons({body:true,...state}),inset:bottom,rightInset:right,device:'iphone'});
    for (const state of [{},{held:true,shot:true},{skate:true,held:true},{skate:true,face:true},{fencing:'fight'}]) {
      const buttons=layout(state);
      assert.deepEqual(buttons.slice(0,2).map(b=>[b.x,b.y]),layout({}).slice(0,2).map(b=>[b.x,b.y]));
      for (const [i,b] of buttons.entries()) {
        assert.ok(b.x>x+r+4 && b.x+b.w<=width-right && b.y+b.h<=height-bottom && b.y>=0);
        for (const a of buttons.slice(0,i)) assert.ok(a.x-b.x>=b.w+8 || a.y-b.y>=b.h+8);
      }
    }
  }
});

test('a second non-movement finger can pinch without stealing a stick or creating a tap', () => {
  const t = new TouchPad(), a=finger(1,220,410), b=finger(2,300,410);
  const left=finger(3,82,620);
  t.down(a,w,h,0);
  t.down(left,w,h,10);
  t.down(b,w,h,20);
  t.move(finger(3,82,560),w,h);
  t.move(finger(2,340,410),w,h);
  const moving=t.sample(w,h,100);
  assert.ok(moving.zoom>0 && moving.fwd>.99);
  t.up(left,120);
  assert.equal(t.sample(w,h,130).fwd,0);
  assert.ok(t.pinch);
  t.up(b,150);
  t.up(a,160);
  assert.deepEqual(t.sample(w,h,200).events,[]);
});
