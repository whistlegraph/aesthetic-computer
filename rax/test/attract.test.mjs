import test from 'node:test';
import assert from 'node:assert/strict';
import { tvAttractDirector } from '../flyover.mjs';
import { WALK, OSKIE_PANEL, POOL_PANEL } from '../bowl-walk.mjs';
import { paintScreen } from '../no-paint.mjs';
import { tide, voyage, waterSurface } from '../bowl-ship.mjs';
import { bowlHeight } from '../skate-bowl.mjs';

function room(count = 0) {
  const cast = Array.from({length:count}, (_, seat) => ({seat, handle:'guest'+seat}));
  const players = cast.map(({seat}) => ({
    x: seat ? -4 : 3, y:1.7, z:seat, yaw:0, pitch:0, alive:true, life:1, vx:2, vz:0,
  }));
  return {seat:count ? 0 : -1, cast, state:{players}, body:i=>players[i], walk:WALK, aspect:16/9};
}

test('TV times the first scan from readiness and gives control back on input or pairing', () => {
  const tv = tvAttractDirector(), r = room();
  assert.equal(tv(0,0,null),null);
  assert.equal(tv(35000,0,r),null);
  assert.equal(tv(46999,0,r),null);
  assert.equal(tv(47000,0,r).kind,'bank');
  assert.equal(tv(48000,48000,r),null);
  assert.equal(tv(59999,48000,r),null);
  assert.equal(tv(60000,48000,r).kind,'bank');
  assert.equal(tv(61000,48000,null),null);
  assert.equal(tv(99000,48000,r),null);
  assert.equal(tv(134999,48000,r).kind,'wide');
  assert.equal(tv(135000,48000,r),null);
});

test('fresh public camera has priority for one cut, a lost camera stays off for that shot', () => {
  const tv = tvAttractDirector(), r = room(1);
  const eye = r.eye = {at:12000,x:3,y:7,z:5,yaw:90,pitch:0,platforms:['tiktok']};
  tv(0,0,r);
  const {kind,shot} = tv(12000,0,r);
  assert.equal(kind,'live');
  assert.deepEqual([shot.x,shot.y,shot.z,shot.yaw,shot.pitch],[3,7,5,90,0]);
  assert.ok(Math.abs(shot.lx-11)<1e-6 && Math.abs(shot.lz-5)<1e-6);
  assert.equal(tv(13199,0,r).kind,'live');
  assert.equal(tv(13200,0,r).kind,'bank');
  eye.at = 13300;
  assert.equal(tv(13300,0,r).kind,'bank');
  eye.at = 18000;
  assert.deepEqual(tv(18000,0,r),{kind:'pov',seat:0});
  eye.at = 48000;
  r.state.offlineEyes = ['live'];
  assert.equal(tv(48000,0,r).kind,'follow');
  eye.at = 84000;
  eye.platforms = [];
  r.state.offlineEyes = [];
  assert.equal(tv(84000,0,r).kind,'follow');
});

test('TV uses the LIVE follow and group cameras and holds a POV until its subject leaves', () => {
  const tv = tvAttractDirector(), r = room(2);
  tv(0,0,r);
  assert.ok(tv(12000,0,r).shot.liveFollow);
  assert.deepEqual(tv(18000,0,r),{kind:'pov',seat:0});
  r.seat = 1;
  assert.equal(tv(19000,0,r).seat,0);
  const guest = r.cast.shift();
  assert.equal(tv(20000,0,r).kind,'glide');
  r.cast.push(guest);
  assert.equal(tv(22000,0,r).kind,'glide');
  const {kind,shot} = tv(23000,0,r);
  assert.equal(kind,'group');
  assert.equal(shot.lx,-.5);
  r.cast.pop();
  assert.equal(tv(26000,0,r).kind,'overhead');
  assert.equal(tv(30000,0,r).kind,'wide');
  assert.equal(tv(36000,0,r),null);
});

test('unattended laps tour each stone, keep clear of the flood and return to the title', () => {
  const tv = tvAttractDirector(), r = room();
  const epoch = 1800000000, base = epoch - tide(epoch).age;
  tv(0,0,r);
  for (const [lap,panel] of [OSKIE_PANEL,paintScreen,POOL_PANEL].entries()) {
    const start = lap * 36000;
    assert.equal(tv(start+11999,0,r),null);
    for (let ms=12000; ms<36000; ms+=100) {
      r.ocean = voyage(base + ms/1000);
      const {kind,shot,panel:focus} = tv(start+ms,0,r);
      const {x,y,z,lx,lz} = shot;
      assert.ok(Object.values(shot).every(Number.isFinite));
      assert.equal(kind,ms<18000?'bank':ms<23000?'glide':ms<30000?'overhead':'wide');
      if (kind==='bank') assert.deepEqual([lx,lz],[panel.x,panel.z]);
      assert.equal(focus,kind==='bank' ? panel : undefined);
      assert.ok(y >= waterSurface(r.ocean,x,z)+.99);
      assert.ok(y >= bowlHeight(x,z,WALK.inner)+1);
    }
    assert.equal(tv(start+36000,0,r),null);
  }
});
