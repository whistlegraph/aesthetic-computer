import test from 'node:test';
import assert from 'node:assert/strict';
import { oskiePad } from '../pieces/oskie-panel.mjs';
import { panelAxes, panelHit } from '../panel.mjs';
import { BANK_INSETS, OSKIE_INSET, OSKIE_PANEL, POOL_PANEL, poolFaces, WALK } from '../bowl-walk.mjs';
import { flagstones } from '../flagstones.mjs';
import { BOWL_COURT, bowlHeight, bowlRay } from '../skate-bowl.mjs';
import { bowlLevel, DRAIN_AT } from '../bowl-ship.mjs';

test('the garden occupies its own stone on the southwest bank, across the bowl from the radio', () => {
  const faces = poolFaces(), centers = new Set();
  flagstones(WALK.inner, (x,z) => bowlHeight(x,z,WALK.inner), {
    court:BOWL_COURT, bankInset:BANK_INSETS,
    bankFace(a,b,c,inset) {
      if (inset) centers.add(a.join());
      faces.face(a,b,c,inset);
    },
  });
  assert.equal(centers.size,2);
  const p = OSKIE_PANEL, {across,up,through} = panelAxes(p);
  assert.ok(p.x < 0 && p.z < 0);
  assert.ok(Math.hypot(p.x-POOL_PANEL.x,p.z-POOL_PANEL.z) > 20);
  const dot = (v,axis) => (v[0]-p.x)*axis[0]+(v[1]-p.y)*axis[1]+(v[2]-p.z)*axis[2];
  let triangles = 0;
  faces.oskie((a,b,c,ink,{uv,texture}) => {
    assert.equal(texture,23);
    for (const [i,v] of [a,b,c].entries()) {
      assert.ok(dot(v,through)>0 && dot(v,through)<OSKIE_INSET.depth);
      assert.ok(v[1]>bowlLevel(DRAIN_AT));
      assert.ok(uv[i].every(t => t>0 && t<1));
      assert.ok(Math.abs(uv[i][0]-(.5-dot(v,across)/p.w))<1e-9);
      assert.ok(Math.abs(uv[i][1]-(.5-dot(v,up)/p.h))<1e-9);
    }
    triangles++;
  },23);
  assert.ok(triangles>8);
  const dir = {x:through[0],y:through[1],z:through[2]};
  for (const [col,row,inside] of [[128,128,true],[92,30,true],[46,30,false],[28,193,false],[139,214,true]]) {
    const [x,y,z] = [p.x,p.y,p.z].map((n,i) => n+up[i]*(.5-row/p.rows)*p.h+across[i]*(.5-col/p.cols)*p.w);
    const eye = {x:x-dir.x,y:y-dir.y,z:z-dir.z};
    assert.equal(!!panelHit(p,eye,dir),inside);
    if (inside) {
      assert.ok(bowlRay(eye,dir,1.3,WALK.inner).t>1);
      assert.equal(panelHit(POOL_PANEL,eye,dir),null);
    }
  }
});

test('Oskie receives gamepad axes and buttons except host navigation', () => {
  const sticks = {LS:[-.3,.6],RS:[.8,-.4]};
  assert.deepEqual(oskiePad(sticks,Array(17).fill(true)), {
    connected:true, leftX:-.3, leftY:-.6, rightX:.8, rightY:.4,
    down:['A','B','X','Y','LeftShoulder','RightShoulder','LeftTrigger','RightTrigger',
      'Menu','LeftStick','RightStick','ArrowUp','ArrowDown','ArrowLeft','ArrowRight']
  });
  assert.deepEqual(oskiePad(sticks,{8:true}).down,[]);
});
