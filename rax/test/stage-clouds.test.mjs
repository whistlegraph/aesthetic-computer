import test from 'node:test';
import assert from 'node:assert/strict';
import { createCloudBed, cloudImmersion } from '../stage-clouds.mjs';
import { STAGE_CLOUD_TOP, STAGE_CLOUD_BOTTOM } from '../stage-furniture.mjs';
import { skyAt } from '../sky.mjs';

test('the camera enters cloud below the roof and is fully immersed at the fall boundary',()=>{
  assert.equal(cloudImmersion(0),0);
  assert.equal(cloudImmersion(STAGE_CLOUD_TOP),0);
  assert.equal(cloudImmersion((STAGE_CLOUD_TOP+STAGE_CLOUD_BOTTOM)/2),.5);
  assert.equal(cloudImmersion(STAGE_CLOUD_BOTTOM),1);
  assert.equal(cloudImmersion(STAGE_CLOUD_BOTTOM-20),1);
});

test('wind advects a persistent surface shared with a newly arriving observer',()=>{
  const camera={x:0,y:3,z:0}, north={from:180,wind:8}, sky=skyAt(.5);
  const model=build=>{let faces=0;build({quad(){faces++;}});return {faces};};
  const clouds=createCloudBed(model), fresh=createCloudBed(model);
  const a=clouds(camera,north,1800000000,sky,240);
  const b=clouds(camera,north,1800000001,sky,240);
  const other=fresh(camera,north,1800000001,sky,240);
  assert(Math.abs(a.driftX-b.driftX)<.001);
  assert(Math.abs((b.driftZ-a.driftZ+96)%96-3.81)<.001);
  assert(Math.abs(b.driftZ-other.driftZ)<.001);
  assert(Math.abs(b.driftX-other.driftX)<.001);
  assert.equal(a.mesh,b.mesh,'wind translates the cached geometry');
  const high=clouds({x:3000,y:200,z:-7200},north,1800000001,sky,240);
  assert(Math.abs(high.x-3000)<=12 && Math.abs(high.z+7200)<=12);
});
