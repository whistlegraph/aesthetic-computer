import assert from 'node:assert/strict';
import test from 'node:test';
import { createPanel, panelAxes, panelHit } from '../panel.mjs';
import { POOL_PANEL, POOL_SPEAKER, POOL_INSET, poolFaces, WALK } from '../bowl-walk.mjs';
import { BOWL_COURT, bowlHeight, bowlRay } from '../skate-bowl.mjs';
import { flagstones } from '../flagstones.mjs';
import { bowlLevel, DRAIN_AT } from '../bowl-ship.mjs';
import { poolPiece } from '../pieces/pool-panel.mjs';

const stations = ['ac','kpbj','r8dio'].map(id => ({ id, label:id }));
function listener(room, preferences = {}) {
  const piece = poolPiece({
    focused:preferences.focused, visible:preferences.visible, now:preferences.now,
    initialVolume: preferences.volume,
    announcer:()=>!preferences.muted, toggleAnnouncer:()=>{preferences.muted=!preferences.muted;},
    saveVolume: volume => preferences.volume = volume,
    clock:preferences.now || (() => 0), signal:() => ({}), stations:() => stations,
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
  assert.ok(p.contains((.5-local(speaker,across)/p.w)*p.cols,(.5-local(speaker,up)/p.h)*p.rows));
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
  let count = 0;
  faces.dial((a,b,c,ink,{texture,uv}) => {
    assert.equal(texture,77);
    for (const [i,v] of [b,c].entries()) {
      const point = [-local(v,across),local(v,up)];
      const [u,t] = uv[i+1];
      const [x,y] = edges[count][i];
      assert.ok(Math.hypot(point[0]-x,point[1]-y)<1e-9,'glass reaches each stone edge');
      const d = local(v,through);
      assert.ok(d>0 && d<POOL_INSET.depth,'controls sit ahead of the stone');
      assert.ok(Math.abs(u-(.5+x/p.w))<1e-9 && Math.abs(t-(.5-y/p.h))<1e-9);
    }
    count++;
  },77);
  assert.equal(count,edges.length);
  const rim=[];
  faces.dialRim((a,b,c,d,ink)=>rim.push({a,b,c,d,ink}));
  const controls=[];
  faces.dialRim(a=>controls.push([-local(a,across),local(a,up)]),false,true);
  assert.equal(rim.length,edges.length*3);
  for (let i=0;i<edges.length;i++) {
    const [x,y]=edges[i][0];
    assert.ok(Math.hypot(controls[i][0]-x,controls[i][1]-y)<=4*p.w/p.cols+1e-9,
      'leave the radio title and controls unobstructed');
    const stripe=rim[edges.length+i];
    assert.ok((stripe.ink>>16)>220 && (rim[i].ink>>16)<60 && (rim[2*edges.length+i].ink>>16)<60);
    assert.deepEqual(stripe.b,rim[edges.length+(i+1)%edges.length].a);
    assert.ok(local(stripe.a,through)<POOL_INSET.depth/2,'the stripe sits above the glass');
  }

  for (const [col,row,inside] of [[86,68,true],[171,164,true],[150,194,true],[8,8,false],[225,206,false]]) {
    const height = (.5-row/p.rows)*p.h, side = (col/p.cols-.5)*p.w;
    const [x,y,z] = [p.x,p.y,p.z].map((n,i)=>n+up[i]*height-across[i]*side);
    const dir = {x:through[0],y:through[1],z:through[2]};
    const hit = panelHit(p,{x:x-dir.x,y:y-dir.y,z:z-dir.z},dir);
    assert.equal(!!hit,inside);
    if (!inside) continue;
    assert.ok(y > bowlLevel(DRAIN_AT) && y < WALK.y);
    const wall = bowlRay({x,y,z},dir,.07,WALK.inner);
    assert.ok(wall && wall.t > .005,'the physical bank cannot block aiming');
  }
});

test('the wall wakes without tuning, holds focus and sleeps without muting', () => {
  let now=0, focused=false, visible=false;
  const room = {station:'ac'};
  const {panel,piece,tap} = listener(room,{now:()=>now,focused:()=>focused,visible:()=>visible});
  assert.equal(piece.surface,'stone');
  const frame=panel.frame, grain=panel.pixels.slice();
  now+=40;
  panel.step();
  assert.equal(panel.frame,frame);
  panel.act('move',86,98);
  now+=120;
  panel.step();
  assert.equal(panel.frame,frame,'a reflection behind the camera does no work');
  visible=true;
  panel.step();
  assert.equal(piece.surface,'stone');
  assert.notDeepEqual(panel.pixels,grain,'the reflection moves without waking the radio');
  tap(86,98);
  assert.equal(piece.surface,'radio');
  assert.equal(room.station,'ac');
  tap(86,98);
  assert.equal(room.station,'kpbj');
  now+=31000;
  panel.step();
  assert.equal(piece.surface,'stone');
  focused=true;
  panel.step();
  assert.equal(piece.surface,'radio');
  now+=60000;
  panel.step();
  assert.equal(piece.surface,'radio');
  focused=false;
  panel.step();
  now+=8100;
  panel.step();
  assert.equal(piece.surface,'stone');
  assert.equal(room.station,'kpbj');
  assert.equal(piece.volume,1);
});

test('Pool Panel shares station and off, but volume and tab stay local', () => {
  const room = {}, a = listener(room), b = listener(room);
  a.tap(86,68,165);
  assert.equal(room.station,undefined);
  a.tap(86,68);
  assert.equal(room.station,'ac');
  b.tap(86,68);
  assert.equal(room.station,null);
  a.tap(46,164);
  assert.equal(a.piece.volume,.9);
  assert.equal(b.piece.volume,1);
  a.tap(150,194); // Clock
  a.tap(86,98);
  assert.equal(room.station,null);
  b.tap(86,98);
  assert.equal(room.station,'kpbj');
  a.tap(80,194);
  a.tap(86,128);
  assert.equal(room.station,'r8dio');
});

test('private asks page survives tab changes, and goes away on disconnect', () => {
  const room = {}, a = listener(room), b = listener(room);
  const board = { waiting:0, asks:[{id:'8b7197',status:'working',summary:'Pool Panel'}] };
  a.piece.receive(board, performance.now());
  a.panel.step();
  const privateFace = a.panel.pixels.slice();
  assert.notDeepEqual(b.panel.pixels, privateFace);
  a.tap(110,30);
  assert.notDeepEqual(a.panel.pixels, privateFace);
  a.piece.receive(board, performance.now());
  a.tap(86,68);
  assert.equal(room.station,'ac');
  a.tap(160,194);
  assert.deepEqual(a.panel.pixels,privateFace);
  a.piece.receive(null,performance.now());
  a.panel.step();
  assert.notDeepEqual(a.panel.pixels,privateFace);
  a.tap(86,68);
  assert.equal(room.station,null);
});

test('pool volume and mute follow one listener across reloads', () => {
  const room = {station:'kpbj'}, device = {};
  const a = listener(room, device);
  a.tap(46,164);
  assert.equal(listener(room, device).piece.volume,.9);
  for (let i=0; i<9; i++) a.tap(46,164);
  assert.equal(listener(room, device).piece.volume,0);
  assert.equal(listener(room).piece.volume,1);
  assert.equal(room.station,'kpbj');
});

test('the radio toggles only this listener’s trampoline voice',()=>{
  const room={station:'ac'}, mine={volume:60}, theirs={volume:40};
  const a=listener(room,mine), b=listener(room,theirs);
  a.tap(98,143,200);
  assert.ok(!mine.muted);
  const before=a.panel.pixels.slice();
  a.tap(98,143);
  assert.equal(mine.muted,true);
  assert.notDeepEqual(a.panel.pixels,before);
  assert.equal(room.station,'ac');
  assert.equal(a.piece.volume,.6);
  assert.equal(b.piece.volume,.4);
  assert.ok(!theirs.muted);
  a.tap(150,194);
  a.tap(98,143);
  assert.equal(mine.muted,true);
  a.tap(80,194);
  a.tap(98,143);
  assert.equal(mine.muted,false);
});
