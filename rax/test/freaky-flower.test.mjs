import test from 'node:test';
import assert from 'node:assert/strict';
// Use the same Origin bowl geometry as the public client.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { STAGE, STAGE_HALF, CFG, HZ, roofBoxes } = await import('../world.mjs');
const { Match } = await import('../match.mjs');
const { command } = await import('../net.mjs');
const { actorRay } = await import('../boss-shape.mjs');
const { lockDirection, sightDirection, moving } = await import('../hitboxes.mjs');
const { FLOWER_BUTTON, atFlower } = await import('../bank-stone.mjs');
const { OBBY_BUTTON } = await import('../obby.mjs');
const { SERVE } = await import('../bowl-soccer.mjs');
const { flagstones } = await import('../flagstones.mjs');
const { bowlHeight, BOWL_COURT } = await import('../skate-bowl.mjs');
const {
  FLOWER_HP, RESET_SECONDS, IDLE_SECONDS, drawFlower, flowerFoot, isFlowerGun,
  flowerStage, flowerTargets, plantFlower, resetAt, strikeFlower,
} = await import('../freaky-flower.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const atStone = {x:0, y:CFG.eyeHeight, z:-10.05, onGround:true, skyEntry:false, vx:0, vy:0, vz:0};
function origin() {
  const m = new Match();
  m.half = STAGE_HALF;
  m.now = () => Date.UTC(2026,11,13);
  m.setWalls(roofBoxes(STAGE_HALF,STAGE));
  m.setStageScheme('practice');
  Object.assign(m.seats[m.join()].player,atStone);
  return m;
}

function room() {
  const m = origin();
  assert.ok(m.pressFlower(0));
  for (let i=0;i<HZ;i++) m.step();
  return m;
}

function draw(f, t) {
  const calls = [];
  drawFlower((mesh,x,y,z,yaw,pitch,scale,roll) => calls.push({mesh,x,y,z,yaw,pitch,scale,roll}), f, t);
  return calls;
}

test('the planted Wand ribbons and their hit triangles agree through a full flap', () => {
  const f = plantFlower(-1), initial = flowerTargets(f, 0);
  for (const t of [0, .18, .4, .84, 1.15, 1.56]) {
    const parts = flowerTargets(f, t), calls = draw(f, t);
    assert.equal(calls.reduce((n,c) => n+c.mesh.length/18, 0), 218);
    calls.splice(3,1); // Three hand-drawn motion lines are only ink.
    assert.deepEqual(parts.at(-1), initial.at(-1));
    assert.equal(moving({flower:f, time:t}).length, 5);
    for (const [i, part] of parts.entries()) {
      const {mesh,x,y,z,yaw,pitch,scale,roll} = calls[i];
      assert.deepEqual([yaw,pitch,scale], [0,0,1]);
      const c = Math.cos(roll), s = Math.sin(roll), hit = part.collider.mesh;
      for (let j=0,k=0; j<mesh.length; j+=6,k+=3) {
        assert.ok(Math.abs(hit[k]   - (x + mesh[j]*c - mesh[j+1]*s)) < 1e-6);
        assert.ok(Math.abs(hit[k+1] - (y + mesh[j]*s + mesh[j+1]*c)) < 1e-6);
        assert.ok(Math.abs(hit[k+2] - (z + mesh[j+2])) < 1e-6);
      }
      for (const x of [-1.2,0,1.2]) {
        const eye = {...atStone,x};
        const dir = sightDirection(part, eye);
        const nearest = parts.map(other => actorRay(eye,dir,other));
        assert.ok(Number.isFinite(nearest[i]));
        assert.equal(nearest[i], Math.min(...nearest), 'clear shot from x='+x+' to '+part.name);
      }
    }
  }
});

test('petals can break in any order, protected ink stops shots and falling ink lets them through', () => {
  const m = room(), eye = m.seats[0].player;
  const before = m.snapshot();
  assert.deepEqual(before.flower.hp, [3,3,3,5,3]);
  assert.equal(m.gunSafeFor(0), false);
  assert.ok(m.walls.includes(flowerFoot));
  const shoot = part => m.railShot(eye, sightDirection(part,eye), 0, 'test-rail');
  const [left,top,right,face,stem] = m.flowerParts();
  assert.equal(m.flowerTarget(face.id), undefined);
  shoot(stem);
  shoot(face);
  assert.equal(m.events.at(-1).type, 'ricochet');
  assert.equal(m.flower, before.flower);
  for (const petal of [top,right,left]) {
    for (let n=0; n<petal.max; n++) shoot(petal);
    assert.equal(m.flowerTarget(petal.id), undefined);
    const through = m.projectileContact(eye, sightDirection(petal,eye), 20, m.tick/HZ, 0);
    assert.equal(through.zombie, null);
    assert.equal(m.seats[0].kills || 0, 0);
  }
  assert.equal(flowerStage(m.flower), 'face');
  assert.equal(m.flowerTarget(face.id).id, 'flower:face');
  assert.equal(strikeFlower(m.flower, 4, 0), m.flower);
  assert.deepEqual(before.flower.hp, [3,3,3,5,3]);
  for (let n=0; n<face.max; n++) shoot(face);
  assert.equal(flowerStage(m.flower), 'stem');
  assert.equal(m.flowerParts().length, 1);
  for (let n=0; n<stem.max+2; n++) shoot(stem);
  assert.equal(flowerStage(m.flower), 'down');
  assert.equal(m.gunSafeFor(0), true);
  assert.equal(m.walls.includes(flowerFoot), false);
  assert.equal(m.flowerParts().length, 0);
  assert.equal(m.snapshot().players[0].kills, 1);
  assert.equal(m.events.filter(e => e.type === 'bossdown').length, 1);
  assert.ok(draw(m.flower, m.tick/HZ+.4).length > 5);
  assert.deepEqual(draw(m.flower, m.tick/HZ+4), []);
  assert.equal(resetAt(m.flower), m.tick/HZ+RESET_SECONDS);
});

test('the loan clears the flower by sight or lock, then the stone rearms without auto-spawning', () => {
  for (const locked of [false,true]) {
    const m = room(), p = m.seats[0].player;
    const gun = [...m.items.values()].find(it => it.holder === 0);
    assert.ok(gun.auto);
    const full = gun.ammo;
    let seq = 0;
    for (const id of ['right','left','top','face','stem']) {
      const lock = 'flower:'+id, count = m.flowerTarget(lock).max;
      for (let n=0; n<count; n++) {
        const part = m.flowerTarget(lock);
        const d = sightDirection(part,p);
        const yaw = Math.atan2(d.x,d.z)*180/Math.PI, pitch = Math.asin(d.y)*180/Math.PI;
        m.input(0,[{seq:++seq, yaw, pitch, fwd:0, right:0, use:true, ...(locked && {lock})}]);
        for (let k=0; k<36; k++) m.step();
      }
      assert.equal(m.flowerTarget(lock), undefined);
    }
    assert.equal(gun.ammo, full-17);
    assert.equal(m.seats[0].kills, 1);
    assert.equal(flowerStage(m.flower), 'down');
    const end = Math.round(resetAt(m.flower)*HZ);
    while (m.tick < end-1) m.step();
    assert.equal(flowerStage(m.flower), 'down');
    assert.equal(m.pressFlower(0), false);
    assert.equal(m.held(0), null);
    m.step();
    assert.equal(m.walls.includes(flowerFoot), false);
    assert.equal(m.flower, null);
    assert.equal(m.pressFlower(0), true);
    assert.deepEqual(m.flower.hp, FLOWER_HP);
    assert.equal(m.held(0).ammo,full);
    assert.equal(m.gunSafeFor(0), false);
  }
});

test('the extra lock names and solo fire only work for exposed flower parts in the room', () => {
  const m = room(), eye = m.seats[0].player, away = {x:0,y:0,z:-1};
  const c = lock => command({seq:1,fwd:0,right:0,yaw:0,pitch:0,use:true,lock});
  assert.equal(c('flower:top').lock, 'flower:top');
  assert.equal(c('flower:all').lock, undefined);
  assert.equal(m.lockAim('flower:face',eye,away,eye), null);
  assert.deepEqual(m.lockAim('flower:top',eye,away,eye), lockDirection(m.flowerTarget('flower:top'),eye,away,eye));
  assert.ok(m.lockAim('flower:top',eye,away,eye)?.y > .35);
  const ordinary = new Match();
  ordinary.join();
  assert.equal(ordinary.gunSafe, true);
  assert.equal(ordinary.lockAim('flower:top',eye,away,eye), null);
  assert.equal(Object.hasOwn(ordinary.snapshot(),'flower'), false);
  assert.equal(ordinary.walls.includes(flowerFoot), false);
});

test('south stone fits the real grout alongside the serve and butterfly stones', () => {
  const edges = [], stones = [SERVE,OBBY_BUTTON,FLOWER_BUTTON];
  flagstones(STAGE_HALF, (x,z)=>bowlHeight(x,z,STAGE_HALF), {court:BOWL_COURT,
    socket:stones.map((p,i)=>({...p,capture:(_,edge)=>{ edges[i]=edge; }}))});
  for (const [i,p] of stones.entries()) assert.deepEqual(edges[i],p.edge);
  assert.ok(FLOWER_BUTTON.z < -BOWL_COURT);
  assert.ok(atFlower({...atStone,alive:true}));
});

test('Origin stays quiet until a nearby live player presses. Never grow a solid through a player', () => {
  const m=origin(), p=m.seats[0].player;
  assert.ok(!m.flower);
  assert.equal(m.pressFlower(5),false);
  for (const bad of [{alive:false},{y:5},{z:0},{skyEntry:true},{seaTicks:1},{frozen:true}]) {
    Object.assign(p,atStone,{alive:true,seaTicks:0,frozen:false},bad);
    assert.equal(m.pressFlower(0),false);
    assert.ok(!m.flower);
  }
  Object.assign(p,{frozen:false});
  const q = m.seats[m.join()].player;
  Object.assign(q,atStone,{z:5.72});
  assert.ok(m.pressFlower(0));
  assert.equal(m.pressFlower(0),false);
  assert.equal(m.flowerParts().length,0);
  assert.deepEqual(draw(m.flower,m.tick/HZ),[]);
  const bud = draw(m.flower,m.tick/HZ+.5)[0];
  assert.ok(bud.scale>0 && bud.scale<1);
  assert.ok(Math.abs(bud.z + bud.scale*5.73-5.73) < .0001);
  for (let i=0;i<HZ;i++) m.step();
  assert.equal(m.flowerParts().length,5);
  assert.equal(m.walls.includes(flowerFoot),false);
  Object.assign(m.seats[1].player,atStone,{x:.9});
  m.step();
  assert.ok(m.walls.includes(flowerFoot));
  const current=m.flower;
  assert.equal(m.pressFlower(1),true);
  assert.equal(m.flower,current);
  assert.ok(isFlowerGun(m.held(1).id));
  m.leave(1);
  assert.equal(m.flower,current);
  assert.equal(m.held(1),null);
  m.setStageScheme('flying-heads');
  assert.ok(!m.flower);
  assert.equal(m.pressFlower(0),false);
  assert.equal(m.held(0),null);
});

test('the loan passes through friends, cannot be thrown at them, and expires when abandoned', () => {
  const m = room(), p = m.seats[0].player, gun=m.held(0);
  const q = m.seats[m.join()].player;
  Object.assign(q,atStone,{z:-6});
  const health=q.health;
  const shot=() => m.fireGun({...p,yaw:0,pitch:-5},gun,{});
  shot();
  for(let i=0;i<=HZ;i++) m.step();
  assert.equal(m.seats[1].player.health,health);
  assert.equal(m.bullets.length,0);
  assert.deepEqual(m.flower.hp,FLOWER_HP);
  gun.ammo=1;
  shot();
  assert.ok(gun.ammo>1);
  m.useItem(m.seats[0],{drop:true,use:true});
  assert.equal(m.held(0),null);
  assert.equal(gun.thrownBy,-1);
  assert.ok(gun.awayUntil>m.tick);
  assert.equal(m.pressFlower(0),true);
  m.tick = IDLE_SECONDS*HZ-1;
  m.step();
  assert.equal(m.flower,null);
  assert.equal(m.held(0),null);
  assert.equal(m.bullets.length,0);
  assert.ok(!m.items.has(gun.id));
});
