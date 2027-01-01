import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { HZ, CFG, move, spawn, surfaceHit, slabOf, STAGE, STAGE_HALF } from '../world.mjs';
import { flagstones } from '../flagstones.mjs';
import { BOWL_LIP, BOWL_COURT, bowlHeight } from '../skate-bowl.mjs';
import { PICKUP } from '../hitboxes.mjs';
import { houseSmg, houseRox, wingsFor, phonesFor } from '../armory.mjs';
import { model } from '../paint.mjs';
import { Projector } from '../project.mjs';
import { glassPanels, drawBankArt, poolFaces, WALK, PAD, PADS, PAD_ITEMS, onPad, walkBoxes, walkTop } from '../bowl-walk.mjs';

// (A test's own roof is square and furnished, world.mjs BARE_STAGE: the bare roof's solids are put together here as roofBoxes does there.)
const slab = { ...slabOf(STAGE_HALF), round: STAGE_HALF, shaftInset: .6 }, roof = [slab, ...walkBoxes()];
// (🧹 Only what has a pad is lent, bowl-walk.mjs PAD_ITEMS.)
const lent = () => [...wingsFor(STAGE), phonesFor(STAGE)[0], houseSmg({ id: 'house-smg-stage', x: 0, z: 0 }), houseRox({ id: 'house-rox-stage', x: 0, z: 0 })].filter(o => PAD_ITEMS.includes(o.id)).map(onPad);
const body = (over) => ({ ...spawn(0), x: 0, y: CFG.eyeHeight, z: 0, yaw: 0, pitch: 0, ...over });
let seq = 0;
const walk = (p, cmd = {}) => move(p, { seq: ++seq, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0, ...cmd }, [], seq / HZ, roof, false, null, STAGE_HALF);
const out = (p) => Math.hypot(p.x, p.z), feet = (p) => p.y - CFG.eyeHeight;
const degrees = (a) => a * 180 / Math.PI;

test('every thing the bare roof lends lies on its own pad on the walkway, none in the bowl', () => {
  const things = lent();
  assert.deepEqual(things.map(o => o.id).sort(), [...PAD_ITEMS].sort());
  assert.equal(new Set(things.map(o => `${o.x},${o.z}`)).size, things.length);
  for (const o of things) {
    const r = Math.hypot(o.x, o.z);
    assert.ok(r > WALK.inner && r < WALK.railAt, `${o.id} is on the deck`);
    assert.equal(o.shelf, WALK.y + PAD.height);
    assert.equal(walkTop(o.x, o.z), o.shelf);
    assert.ok(r - STAGE_HALF > PICKUP.reach, 'out of reach from the coping');
  }
  // Evenly round the ring.
  const gaps = PADS.map((p, k) => (PADS[(k + 1) % PADS.length].angle - p.angle + 2 * Math.PI) % (2 * Math.PI));
  for (const gap of gaps) assert.ok(PADS.length === 1 || Math.abs(gap - 2 * Math.PI / PADS.length) < 1e-9); // (one pad has no gap to the next)
  assert.equal(WALK.y, bowlHeight(BOWL_LIP, 0, STAGE_HALF));
});

test('a body walks up the bank on to the deck, is stopped by the rail and slides along it', () => {
  for (const yaw of [0, 45, 200, 313]) {
    let p = body({ yaw });
    for (let k = 0; k < HZ * 6; k++) p = walk(p, { yaw, fwd: 1 });
    assert.ok(p.onGround && Math.abs(feet(p) - WALK.y) < 1e-6, `stands on the deck at ${yaw}`);
    assert.ok(Math.abs(out(p) - (WALK.railAt - CFG.playerRadius)) < 1e-6, `held at the rail at ${yaw}`);
    const from = Math.atan2(p.x, p.z);
    for (let k = 0; k < HZ; k++) p = walk(p, { yaw: degrees(Math.atan2(p.x, p.z)) + 70, fwd: 1 });
    assert.ok(p.onGround && out(p) < WALK.railAt && Math.abs(Math.atan2(p.x, p.z) - from) > .3, `slides round at ${yaw}`);
  }
  // Still, and a minute on, it has not sunk through a seam between two cells.
  let p = body({ x: Math.sin(1) * 15, z: Math.cos(1) * 15, y: CFG.eyeHeight + WALK.y, onGround: true });
  for (let k = 0; k < HZ; k++) p = walk(p);
  assert.ok(p.onGround && Math.abs(feet(p) - WALK.y) < 1e-6);
});

test('the rail is solid to a round and a jump clears it', () => {
  const eye = { x: 0, y: WALK.y + .5, z: 15 };
  for (const yaw of [0, 33, 90, 251]) {
    const a = yaw * Math.PI / 180, from = { x: Math.sin(a) * 15, y: eye.y, z: Math.cos(a) * 15 };
    const hit = surfaceHit(from, { x: Math.sin(a), y: 0, z: Math.cos(a) }, 20, [], 0, STAGE_HALF, null, slab, roof);
    assert.ok(hit && Math.abs(15 + hit.t - WALK.railAt) < .35, `a round stops at the rail at ${yaw}`);
  }
  assert.ok(roof.filter(b => b.walk === 'rail').every(b => b.yMin === WALK.y && b.yMax === WALK.y + WALK.rail && !b.platform && !b.stair));
  let p = body({ z: WALK.railAt - CFG.playerRadius, y: CFG.eyeHeight + WALK.y, onGround: true });
  p = walk(p, { fwd: 1, buttons: 1 });
  for (let k = 0; k < HZ && p.y > 0; k++) p = walk(p, { fwd: 1 });
  assert.ok(out(p) > WALK.outer && feet(p) < WALK.y, 'over the rail and off the roof');
});

test('a body steps up on to a pad and takes what is there; a body at the coping does not', { skip: !PAD_ITEMS.includes('house-smg-stage') }, () => {
  const m = new Match(), seat = m.join();
  m.half = STAGE_HALF;
  m.setWalls(roof);
  m.setObjects(lent());
  const gun = m.items.get('house-smg-stage'), pad = PADS.find(p => p.id === gun.id);
  assert.equal(gun.y, pad.y);
  const stand = (x, z, y) => { Object.assign(m.seats[seat].player, { x, y: y + CFG.eyeHeight, z, vx: 0, vy: 0, vz: 0, onGround: true }); for (let k = 0; k < HZ / 4; k++) m.step(); };
  stand(0, STAGE_HALF - .05, WALK.y);
  assert.equal(gun.holder, -1, 'not from the coping');
  stand(0, 0, 0);
  assert.equal(gun.holder, -1, 'nor from the court');
  assert.ok([...m.items.values()].every(it => it.holder < 0 && !(it.wearer >= 0) && it.y === pad.y));
  let p = body({ z: STAGE_HALF + .3, y: CFG.eyeHeight + WALK.y, onGround: true });
  for (let k = 0; k < HZ && Math.abs(p.z - pad.z) > .05; k++) p = walk(p, { fwd: .4 });
  assert.ok(p.onGround && Math.abs(feet(p) - pad.y) < 1e-6, 'stepped up');
  stand(p.x, p.z, pad.y);
  assert.equal(gun.holder, seat);
});

test('Mime covers twelve complete stones with one upright picture and open joints', () => {
  const faces = poolFaces(), centers = new Set(), triangles = new Map();
  const key = p => p.map(v=>v.toFixed(6)).join();
  let origin, pitch;
  flagstones(STAGE_HALF,(x,z)=>bowlHeight(x,z,STAGE_HALF),{
    court:BOWL_COURT,bankFace(a,b,c) {
      faces.face(a,b,c);
      triangles.set(key(a),(triangles.get(key(a)) || 0)+1);
    }
  });
  faces.mural((a,b,c,ink,{texture,uv}) => {
    assert.equal(texture,77);
    const center = key([a[0],a[1]-.007,a[2]-.012]);
    centers.add(center);
    triangles.set(center,triangles.get(center)-1);
    for (const [i,[x,y,z]] of [a,b,c].entries()) {
      const [u,v] = uv[i];
      assert.ok(z < -11 && u>=0 && v>=0 && u<=1 && v<=1);
      origin ??= {x,y,u,v};
      if (Math.abs(u-origin.u)>1e-6) pitch ??= (x-origin.x)/(u-origin.u);
      if (pitch) {
        assert.ok(pitch>5 && pitch<6);
        assert.ok(Math.abs(x-origin.x-(u-origin.u)*pitch)<1e-6);
        assert.ok(Math.abs(y-origin.y+(v-origin.v)*pitch*3/4)<1e-6);
      }
    }
  },77);
  assert.equal(centers.size,12);
  for (const center of centers) assert.equal(triangles.get(center),0);
});

test('the sign stencil still covers a continuous rectangle across bevels', () => {
  const stones = flagstones(STAGE_HALF,(x,z)=>bowlHeight(x,z,STAGE_HALF),{court:BOWL_COURT});
  let area = 0, near = -Infinity, far = Infinity;
  drawBankArt(stones, (a,b,c,ink,{texture,uv}) => {
    assert.equal(texture,77);
    area += Math.abs((b[0]-a[0])*(c[1]-a[1])-(c[0]-a[0])*(b[1]-a[1]))/2;
    for (const [i,[x,y,z]] of [a,b,c].entries()) {
      const [u,v] = uv[i];
      assert.ok(u >= -1e-6 && u <= 1.000001 && v >= -1e-6 && v <= 1.000001);
      assert.ok(Math.abs(x - (u-.5)*4.8) < 1e-6 && Math.abs(y - (3.907-v*3.6)) < 1e-6);
      near = Math.max(near,z);
      far = Math.min(far,z);
    }
  },77);
  assert.ok(near < -11 && far < -13.5 && near-far > 2);
  assert.ok(Math.abs(area-4.8*3.6)<.01);
});

test('frameless glass reflects per eye with a clear spill gap and no opaque bars',()=>{
  const view=(x,up=[0,1,0],things=[],cuts)=>glassPanels(model,{x,y:WALK.y+.5,z:14.5},up,
    {x:0,y:.38,z:-.92},[.67,.81,.88],[.1,.42,.66],things,cuts);
  const a=view(0), b=view(2), c=view(0,[.5,.866,0]);
  assert.ok(a.length>0 && a.every(Number.isFinite));
  assert.notDeepEqual(a,b);
  assert.notDeepEqual(a,c);
  for(let i=0;i<a.length;i+=6) {
    const r=Math.hypot(a[i],a[i+2]);
    assert.ok(Math.abs(r-WALK.railAt)<.1);
    assert.ok(a[i+1]>WALK.y+.16 && a[i+1]<WALK.y+WALK.rail+.001);
    assert.ok(a[i+3]>=4 && a[i+3]<=15,'visible through the tinted faces');
  }
  assert.ok(view(0,undefined,[{x:0,y:4,z:13,height:2,width:.8,ink:0x33fff1}]).length>a.length);
  assert.ok(view(0,undefined,[],[{xMin:-3,xMax:3,yMin:4,yMax:6,zMin:15,zMax:17}]).length<a.length);
});

test('panel bounds include the moving highlights and culling preserves every visible vertex', () => {
  const p = new Projector({});
  p.card = true;
  for (const eye of [{x:0,y:1.7,z:-4}, {x:9,y:5,z:11}, {x:0,y:5,z:17}]) {
    p.camera(eye, {x:0,y:4,z:0}, 1.6);
    const view = misses => glassPanels(model,eye,[0,1,0],{x:0,y:.38,z:-.92},
      [.67,.81,.88],[.1,.42,.66],[],null,null,misses);
    const all = view(), misses = p.misses(), bounds = [];
    const kept = view((...b) => { bounds.push(b); return misses(...b); });
    if (!eye.x && eye.z < 0) assert.ok(kept.length > 0 && kept.length < all.length);
    const stride = all.length / bounds.length;
    let offset = 0;
    bounds.forEach(([x,y,z,r], i) => {
      const panel = all.subarray(i * stride, (i + 1) * stride);
      const hidden = misses(x,y,z,r);
      for (let j = 0; j < panel.length; j += 6) {
        assert.ok(Math.hypot(panel[j]-x,panel[j+1]-y,panel[j+2]-z) <= r + 1e-5);
        if (hidden) assert.ok(misses(panel[j],panel[j+1],panel[j+2],0));
      }
      if (hidden) return;
      assert.deepEqual(kept.subarray(offset,offset+stride),panel);
      offset += stride;
    });
    assert.equal(kept.length, offset);
  }
});
