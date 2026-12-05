import assert from 'node:assert/strict';
import test from 'node:test';
import { SCHEME_ROWS, schemeSwitchFor, schemeScreenRow, reachesSchemeSwitch } from '../stage-furniture.mjs';
import { TOWER_TRAMPOLINE, Trampoline, trampolineHeight } from '../trampoline.mjs';
import { towerTrampolineMat, bounceCue } from '../trampoline-props.mjs';

test('all three rows can be pointed at from the playable side of each arrangement', () => {
  for (const current of SCHEME_ROWS) {
    const screen=schemeSwitchFor(current.mode), eye={x:screen.x,y:screen.y,z:screen.z+1.7};
    for (const row of SCHEME_ROWS) {
      const dz=screen.face-1.7, length=Math.hypot(dz,row.offset);
      const aim={x:0,y:row.offset/length,z:dz/length};
      assert.equal(schemeScreenRow(screen,eye,aim)?.mode,row.mode);
      assert(reachesSchemeSwitch(eye,aim,current.mode));
    }
    assert.equal(schemeScreenRow(screen,eye,{x:0,y:0,z:1}),null);
    assert.equal(schemeScreenRow(screen,eye,{x:0,y:1,z:-1}),null);
  }
});

test('the tower mesh follows the packed shared surface from the middle to the pinned rim', () => {
  const geometry=TOWER_TRAMPOLINE, bed=new Trampoline([],geometry);
  const resting=towerTrampolineMat([]);
  for(let i=0;i<32;i++) { bed.press(2,-4,-150); bed.step([],1/60); }
  const packed=bed.snapshot();
  const loaded=towerTrampolineMat(packed);
  assert.notEqual(loaded,resting);
  assert.deepEqual(loaded,towerTrampolineMat(bed));
  let dip=0,rim=0;
  for(let i=0;i<loaded.length;i+=6) {
    const [x,y,z]=loaded.subarray(i,i+3), r=Math.hypot(x,z);
    assert(r<=geometry.half+.00001);
    if (r<geometry.half-.2 && r>1) {
      assert(Math.abs(y-trampolineHeight(packed,x,z,geometry))<.001);
      dip=Math.max(dip,geometry.height-y);
    }
    if (Math.abs(r-geometry.half)<.0001 && Math.abs(y-geometry.height)<.001) rim++;
  }
  assert(dip>.13 && rim>=48);
  assert(bounceCue({x:-9,z:3,y:geometry.height+1.7,alive:true},'pad',null,geometry));
});
