import test from 'node:test';
import assert from 'node:assert/strict';
import { CFG, HOME_ROOM, HORIZON, HZ, move, slabOf, spawn, STAGE_HALF, SWIM_TICKS } from '../world.mjs';
import { SHIP_SEA, shipBoxes, seaLegs, voyage, openWater, oceanGrid, surfAt, seaEye, hullRadius, seaCurrent, bowBearing, fromDeck, seaFrame, seaLevel, waterSurface, stabilize, skyFrame, DRAIN_AT, DRAIN_RADIUS, WASH_AT, SEA_PERIOD } from '../bowl-ship.mjs';
import { Match } from '../match.mjs';
import { reconcile, movementCorrection } from '../net.mjs';
import { BowlPaint } from '../bowl-paint.mjs';
import { BowlDye, drawWaterFire, waveFire, paintWash, poolCover, spindrift, washMist, seaMist, sprayLens, WASH_END } from '../bowl-wash.mjs';
import { GIB_PARTITION, FOUNDRY, SILT, FUNGUS_PARTITION, inactiveRegion, PARTITIONS,
  crossing, latticeCentre, roundRouter, sightOffset } from '../partitions.mjs';
import { middle } from '../lattice.mjs';
import { newRig, stepRig, standOf } from '../gait.mjs';
import { footing } from '../skate-bowl.mjs';
import { WALK, walkBoxes } from '../bowl-walk.mjs';
import { fallDepth, Sfx } from '../sfx.mjs';
import { incomingWave, breaker, oilFront, oilContact } from '../bowl-ship.mjs';

test('a jump over the rail starts one cry before splashdown, while hops and swimming stay quiet', () => {
  const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes, ...walkBoxes()];
  let p = { ...spawn(0), x:0, z:WALK.inner + .8, y:WALK.y + CFG.eyeHeight, vx:0, vz:7, onGround:true, wrist:false };
  let first, last;
  for (let tick=0; tick < HZ*2 && !p.swimming; tick++) {
    p = move(p, {seq:tick, yaw:0, pitch:0, fwd:1, right:0, buttons:+!tick, jumpPressed:!tick}, [],
      tick/HZ, walls, false, null, STAGE_HALF);
    const depth = fallDepth(p, 100, true);
    if (p.z <= WALK.outer || p.swimming) assert.equal(depth, null);
    else {
      first ??= p;
      assert.ok(depth !== null && depth >= (last ?? 0) && depth <= 1);
      last = depth;
    }
  }
  assert.ok(first?.vy > 0 && last > .5 && p.swimming);
  for (const flag of ['skyEntry', 'leapt', 'boat', 'climb', 'onGround']) {
    assert.equal(fallDepth({...first, [flag]:true}, 100, true), null);
  }
  assert.equal(fallDepth(first, 100), null);
  assert.equal(fallDepth({...first, y:-10, vy:-12}, 100), .1);

  const sfx = new Sfx(), calls = [];
  sfx.fallScream = (depth, seat, at) => calls.push([depth, seat, at]);
  sfx.otherFalls([first, first, p], 0, 100, true);
  assert.deepEqual(calls, [[0, 1, first]]);
});

test('the ship sails on a shared great circle and floats a swimmer alongside', () => {
  const start = Date.UTC(2026, 11, 13) / 1000;
  const a = voyage(start), b = voyage(start + 1);
  assert.ok(b.longitude > a.longitude && b.latitude > a.latitude);
  assert.equal(b.crestOffset - a.crestOffset, b.speed);
  const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes];
  for (const [x,y] of [[24,0], [0,-9]]) {
    let p = { ...spawn(0), x, z: 0, y, onGround: false };
    for (let tick = 0; tick < SWIM_TICKS; tick++) {
      p = move(p, {seq:tick, yaw:0,pitch:0,fwd:0,right:0,buttons:0}, [], tick/HZ, walls, false, null, STAGE_HALF);
      if (x === 0) assert.ok(p.y < 0, 'a swimmer under the keel stays below deck');
    }
    if (x === 24) {
      assert.ok(p.swimming);
      assert.ok(Math.abs(p.y - SHIP_SEA.level) < CFG.eyeHeight);
    }
  }
});

test('the bowl is its own raft: it turns, drifts and heaves by the clock alone, and the sea and sky turn the other way', () => {
  const t = Date.UTC(2026, 11, 13) / 1000 + SEA_PERIOD, a = voyage(t), b = voyage(t + SEA_PERIOD);
  assert.deepEqual(voyage(t), a, 'two eyes at one moment see one raft');
  assert.notEqual(a.spin, b.spin); assert.notDeepEqual(a.drift, b.drift);
  assert.ok(Math.abs(a.heave) < 1 && bowBearing(a) >= 0 && bowBearing(a) < 360);
  // North projects into the same tilted sky as the sun and the dome.
  const north = fromDeck(a, { x: 0, y: 0, z: 1 }), sky = skyFrame(a);
  assert.ok(Math.abs(north.x-Math.sin(sky.yaw)*Math.cos(sky.pitch))<1e-9);
  assert.ok(Math.abs(north.y+Math.sin(sky.pitch))<1e-9);
  assert.ok(Math.abs(north.z-Math.cos(sky.yaw)*Math.cos(sky.pitch))<1e-9);
  // The sea's squares stay within reach of the eye, and no hull is left: only the tub's posts.
  const sea = seaFrame(a, { x: 3, z: -4 });
  assert.equal(sea.tiles.length, 3);
  assert.ok(sea.tiles.some(([x, , z]) => Math.hypot(x - 3, z + 4) < 180));
  assert.ok(shipBoxes.every(box => box.yMax <= 3.9), 'nothing stands above the walkway');
});

test('the offshore fire stays on the water as the bowl turns and heels', () => {
  const start = Date.UTC(2026,11,14)/1000;
  function sample(seconds) {
    const course = voyage(seconds);
    const {vector, yaw} = seaFrame(course, {x:0,y:0,z:0});
    const parts = [];
    drawWaterFire((mesh,x,y,z,turn,pitch,scale,roll,shadow) => {
      assert.ok(Math.abs(turn-yaw)<1e-10);
      assert.equal(pitch, course.pitch);
      assert.equal(roll, course.roll);
      assert.equal(shadow, false);
      assert.ok(scale > 0 && Number.isFinite(scale));
      const [u,v,w] = vector([x,y-SHIP_SEA.level-course.heave,z]);
      parts.push([u+course.drift[0], v, w+course.drift[1], scale]);
    }, course, seconds);
    return parts;
  }
  const first = sample(start);
  for (const elapsed of [0, 5, 63, 192, 480]) {
    const flames = sample(start+elapsed);
    assert.ok(flames.length > 1);
    for (const [i, [x,y,z]] of flames.entries()) {
      assert.ok(Math.abs(y)<1e-6, 'each flame starts at sea level');
      assert.ok(z>300 && Math.abs(x-first[i][0])<1e-6 && Math.abs(z-first[i][2])<1e-6);
    }
  }
  const next = sample(start+.25);
  assert.ok(first.every((part,i) => part[3] !== next[i][3]), 'only flickering flames');
  assert.deepEqual(sample(start), first);
});

test('public room addresses do not put scenery, drones or shots in the sea around the bowl', () => {
  const bowl = latticeCentre(HOME_ROOM, HOME_ROOM);
  const route = roundRouter(HOME_ROOM, HOME_ROOM, HORIZON);
  for (const part of [GIB_PARTITION, FOUNDRY, SILT, FUNGUS_PARTITION]) {
    const at = middle(part.cube), there = latticeCentre(part.key, HOME_ROOM);
    assert.ok(Math.hypot(at.x, at.y, at.z) < HORIZON, part.name+' is within drawing distance');
    assert.equal(sightOffset(bowl, there, HORIZON), null, part.name+' seen from the bowl');
    assert.equal(sightOffset(there, bowl, HORIZON), null, 'bowl seen from '+part.name);
    assert.equal(crossing(HOME_ROOM, HOME_ROOM, at), null, 'drone entry into '+part.name);
    assert.equal(crossing(part.key, HOME_ROOM, {x:0, y:5, z:(part.half ?? 8)+4}), null, 'drone exit from '+part.name);
    assert.equal(route?.(at) ?? null, null, 'outbound shot to '+part.name);
    assert.equal(roundRouter(part.key, HOME_ROOM, HORIZON), null, 'no shot transfer from '+part.name);
  }
});

test('the shop, battlefields and the room of the drawing are public, the cliffs are opt-in and retired room names lead home', () => {
  assert.deepEqual(PARTITIONS,[GIB_PARTITION,FOUNDRY,SILT,FUNGUS_PARTITION]); // (✏️ the picture stone in the north bank leads to Fungushead's room: fungus-stone.mjs)
  for (const room of ['cliffs', '-4,0,0', 'laklok', '4,0,0']) assert.ok(inactiveRegion(room));
});

test('a swimmer leaps out of the sea on jump, and with wings on flaps up past the walkway', () => {
  const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes];
  assert.ok(!shipBoxes.some(box => box.drawn), 'no stair is left');
  const swim = (p, cmd, tick) => move(p, {seq:tick, yaw:0,pitch:0,fwd:0,right:0,buttons:0, ...cmd}, [], tick/HZ, walls, false, null, STAGE_HALF);
  for (const wings of [undefined, 3]) {
    let p = { ...spawn(0), x: 24, z: 0, y: 0, onGround: false, ...(wings ? { wings } : {}) }, tick = 0, top = -Infinity;
    for (; tick < SWIM_TICKS/2; tick++) p = swim(p, {}, tick);
    assert.ok(p.swimming);
    const duration = wings ? HZ * 4 : HZ * 2;
    for (let n = 0; n < duration; n++, tick++) {
      const press = n % 20 === 0; // (a press every third of a second: the leap, then the flaps)
      p = swim(p, { buttons: press && (wings || n === 0) ? 1 : 0, jumpPressed: press && (wings || n === 0) }, tick);
      assert.equal(fallDepth(p, 100, true), null);
      top = Math.max(top, p.y);
      if (!wings && p.swimming) break;
    }
    if (wings) {
      assert.ok(top - CFG.eyeHeight > 3.88, `feet above the walkway: ${top}`);
      assert.ok(!p.seaTicks, 'flying out ends the swim');
    }
    else {
      assert.ok(top > SHIP_SEA.level + 2.5, `a leap: ${top}`);
      assert.ok(p.swimming, 'and back in the sea');
      assert.equal(p.seaTicks, SWIM_TICKS);
      assert.ok(fallDepth(swim(p, {}, tick + 1), 100, true) > 0);
    }
  }
});

const start = Date.UTC(2026,11,13)/1000;

test('the first stroke after clearing the rail can catch the swell', () => {
  const walls = [{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true},...shipBoxes,...walkBoxes()];
  let p = {...spawn(0),x:0,z:WALK.inner+.8,y:WALK.y+CFG.eyeHeight,vx:0,vz:7,onGround:true,wrist:false};
  for (let tick=0;tick<3*HZ;tick++) {
    p = move(p,{seq:tick,yaw:0,pitch:0,fwd:1,right:0,buttons:+!tick,jumpPressed:!tick,bike:!!p.swimming},
      [],tick/HZ,walls,false,null,STAGE_HALF,null,null,start+80+tick/HZ);
  }
  assert.ok(p.boat && !p.swimming && !p.seaTicks && p.z > WALK.outer);
});

test('skim across the pool, leap off, and catch a moving breaker offshore', () => {
  const walls = [{...slabOf(STAGE_HALF), round:STAGE_HALF, ship:true}];
  const swim = (x,y,z) => ({...spawn(0), x,y,z, vx:0,vy:0,vz:0, swimming:true, onGround:false});
  const step = (p,t,keys={}) => move(p,{seq:1,yaw:0,pitch:0,buttons:0,fwd:1,right:0,...keys},
    [],t-start,walls,false,null,STAGE_HALF,null,null,t);
  let p = step(swim(0,3.03,0),start+20,{bike:true});
  assert.ok(p.boat && !p.swimming);
  for (let i=1;i<=HZ;i++) p = step(p,start+20+i/HZ);
  assert.ok(p.boat && p.vz > 5 && p.z > 2);
  const off = step(p,start+21+1/HZ,{buttons:1});
  assert.ok(off.leapt && off.vy > 0 && !off.boat && !off.swimming);
  const t = start+SEA_PERIOD-5, course = voyage(t);
  const {age,angle} = incomingWave(course.wash), {crest} = breaker(age,0);
  const x = crest*Math.sin(angle), z = crest*Math.cos(angle);
  p = step(swim(x,waterSurface(course,x,z)+.48,z),t,{bike:true,fwd:0});
  for (let i=1;i<=HZ/2;i++) {
    const time = t+i/HZ;
    p = step(p,time,{fwd:0});
    assert.ok(p.boat && !p.seaTicks);
    assert.ok(Math.abs(p.y-CFG.eyeHeight-waterSurface(voyage(time),p.x,p.z)-.085)<.001);
  }
  assert.ok(Math.hypot(p.vx,p.vz)>.5);
});
test('the knees absorb local deck rise while the soles stay on the court',()=>{
  const p={...spawn(0),x:0,z:7,y:CFG.eyeHeight,onGround:true,yaw:0};
  const rig=newRig(p,0), bases=[];
  const pitch={up:[0,1,0],rates:[0,0,.09],heave:0};
  assert.ok(seaLegs(pitch,p).sink>seaLegs(pitch,{...p,z:-7}).sink);
  const feet=[];
  for(let i=0;i<720;i++) {
    const t=i/60, course=voyage(start+t), bank=footing(p.x,p.z,STAGE_HALF,course.up);
    const b=bank.balance=seaLegs(course,p);
    assert.ok(Math.abs(b.fore)<.14 && Math.abs(b.across)<.14 && Math.abs(b.sink)<.14);
    stepRig(rig,p,t*1000,bank);
    const {base,legs}=standOf(rig,p,0,t*1000);
    bases.push(base);
    legs.forEach(({ankle},j)=>{
      feet[j] ??= ankle;
      assert.ok(Math.hypot(...ankle.map((v,k)=>v-feet[j][k]))<.001);
    });
  }
  assert.ok(Math.max(...bases)-Math.min(...bases)>.06);
});
test('open sea normals follow the physical water and the mesh meets a swimmer',()=>{
  const mesh=oceanGrid(), c=voyage(start+35), eps=.0001;
  const vertices=mesh.update(c,{x:0,z:15});
  assert.ok(vertices.every(Number.isFinite) && mesh.skin.every(Number.isFinite));
  let samples=0;
  for(let i=0;i<vertices.length;i+=6) {
    const x=vertices[i],z=vertices[i+2];
    if(Math.abs(Math.hypot(x,z)-20)>.0001) continue;
    const slope={}, y=openWater(c,x,z,slope);
    assert.ok(Math.abs(y-vertices[i+1])<1e-5);
    assert.equal(waterSurface(c,x,z),y);
    assert.ok(Math.abs((openWater(c,x+eps,z)-openWater(c,x-eps,z))/(2*eps)-slope.dx)<1e-6);
    assert.ok(Math.abs((openWater(c,x,z+eps)-openWater(c,x,z-eps))/(2*eps)-slope.dz)<1e-6);
    assert.ok(Math.abs(vertices[i+3]*2-1-slope.dx)<1e-5);
    assert.ok(Math.abs(vertices[i+4]*2-1-slope.dz)<1e-5);
    samples++;
  }
  assert.ok(samples>100);
  assert.equal(mesh.update(voyage(start+36),{x:0,z:15}),vertices);
});

test('the distant ridge is drawn at the same height a swimmer feels',()=>{
  const c=voyage(start+SEA_PERIOD-19);
  const {age,angle}=incomingWave(c.wash);
  assert.equal(age,-19);
  const {crest}=breaker(age,0);
  assert.ok(crest>150);
  const x=crest*Math.sin(angle), z=crest*Math.cos(angle), y=waterSurface(c,x,z);
  assert.ok(y-openWater(c,x,z)>13);
  let found=false;
  paintWash({quad(...args){
    for(const [u,h,v] of args.slice(0,4))
      if(Math.hypot(u-x,h-y,v-z)<1e-5) found=true;
  },tri(){}},c,true);
  assert.ok(found);
});

test('the foghorn precedes the same offshore crest that crosses the rim',()=>{
  for(let i=1;i<=4;i++) {
    const at=t=>voyage(start+i*SEA_PERIOD+t);
    const c=at(-6.9), {angle,age,cycle}=incomingWave(c.wash);
    assert.equal(cycle,i);
    const impact=at(0);
    assert.ok(Math.cos(angle-impact.wash.angle+(c.spin-impact.spin)*Math.PI/180)>.99999);
    const {crest}=breaker(age,0), u=crest*Math.sin(angle), v=crest*Math.cos(angle);
    assert.ok(crest>80 && waterSurface(c,u,v)-openWater(c,u,v)>11);
    for(const t of [-6.9,7.5]) {
      assert.equal(!!waveFire(at(t)),i===2);
    }
  }
});

test('the glowing ridge follows the moving oil across the court and clears with it',()=>{
  const at=age=>voyage(start+2*SEA_PERIOD+age);
  for (const t of [5.8,7.6,8.5,9.6]) {
    const c=at(t), {mesh,lights}=waveFire(c);
    assert.ok(mesh.length && mesh.every(Number.isFinite));
    assert.deepEqual(waveFire(c).mesh,mesh);
    assert.ok(lights.length>0 && lights.length<=16);
    assert.ok(lights.every(([a,b,r])=>r>0 && [a,b].every(([x,,z])=>oilContact(c.wash,x,z))));
    let feet=0;
    const {angle}=c.wash;
    for (let i=0;i<mesh.length;i+=6) {
      assert.ok(mesh[i+3]<-8, 'fire uses the emissive material');
      if (mesh[i+5]!==0) continue;
      const along=mesh[i]*Math.sin(angle)+mesh[i+2]*Math.cos(angle);
      assert.ok(Math.abs(along-oilFront(c.wash.age))<1e-5);
      feet++;
    }
    assert.ok(feet>0);
  }
  for (const t of [-24,11,20,50,90]) assert.equal(waveFire(at(t)),null);
});

test('the burning front kills once, a jump clears it and ordinary water stays safe',()=>{
  const cross=(cycle,jump,stall=false)=>{
    const m=new Match();
    m.half=STAGE_HALF;
    m.setStageScheme('practice');
    m.setWalls([{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true}]);
    const time=start+cycle*SEA_PERIOD+4.97+WALK.outer/6.1-.45;
    m.now=()=>time*1000+m.tick*1000/HZ;
    const seat=m.join(), s=m.seats[seat];
    Object.assign(s.player,{x:0,z:0,y:CFG.eyeHeight,vx:0,vy:0,vz:0,onGround:true});
    for(let i=0;i<HZ;i++) {
      if (!stall || i<17) m.input(seat,[{seq:i+1,yaw:0,pitch:0,fwd:0,right:0,buttons:+(jump && i===10)}]);
      m.step();
    }
    return {m,s,seat};
  };
  assert.ok(Math.abs(oilFront(4.97+WALK.outer/6.1))<1e-5);
  assert.ok(cross(1,false).s.player.alive);
  assert.ok(cross(2,true).s.player.alive);
  for (const stall of [false,true]) {
    const {m,s,seat}=cross(2,false,stall);
    assert.equal(s.player.health,0);
    assert.equal(s.player.alive,false);
    assert.equal(s.deaths,1);
    assert.deepEqual(m.deaths,[{seat,attacker:-1}]);
    const life=s.player.life;
    for (let i=0;i<HZ;i++) m.step();
    assert.ok(s.player.alive && s.player.life===life+1);
    assert.equal(s.deaths,1);
  }
});

test('breakers sweep the rim and the same side rises, sprays and lifts swimmers',()=>{
  const quadrants=new Set();
  for(let i=0;i<8;i++) {
    const at=t=>voyage(start+i*SEA_PERIOD+t);
    const c=at(3.5), a=c.wash.angle, x=Math.sin(a), z=Math.cos(a);
    quadrants.add(Math.round(a/(Math.PI/2)) & 3);
    const rise=waterSurface(c,25*x,25*z)-openWater(c,25*x,25*z);
    assert.ok(rise>12);
    assert.equal(waterSurface(c,-25*x,-25*z),openWater(c,-25*x,-25*z));
    let top=-Infinity, dot, surface;
    paintWash({quad:(...args)=>{
      for(const [u,y,v] of args.slice(0,4)) if(y>top) {
        top=y;
        dot=(u*x+v*z)/Math.hypot(u,v);
        surface=waterSurface(c,u,v);
      }
    }},c,true);
    assert.ok(top>7 && dot>.75);
    assert.ok(Math.abs(surface-top)<1e-6);
    const hit=at(5.5), b=hit.wash.angle;
    assert.ok(hit.up[0]*Math.sin(b)+hit.up[2]*Math.cos(b)>0);
    const eye={x:14*Math.sin(b),y:WALK.y+1.5,z:14*Math.cos(b)};
    assert.ok(sprayLens()(hit,eye,5.5,0)?.[1]>.5);
    assert.equal(sprayLens()(hit,{...eye,x:-eye.x,z:-eye.z},5.5,0),undefined);
  }
  assert.equal(quadrants.size,4);
});

test('cross seas spin the bowl both ways without dragging the crest or snapping on replay',()=>{
  const delta=(a,b)=>((b-a+900)%360+360)%360-180;
  const turns=[];
  const first=voyage(start+SEA_PERIOD+8);
  for(let i=0;i<6;i++) {
    const at=t=>voyage(start+i*SEA_PERIOD+t);
    const hit=at(4.5), crossing=at(9);
    turns.push(delta(hit.spin,at(14.5).spin));
    const seaAngle=c=>c.wash.angle*180/Math.PI+c.spin;
    assert.ok(Math.abs(delta(seaAngle(hit),seaAngle(crossing)))<1e-8);
    assert.ok(Math.abs(delta(at(-.001).spin,at(.001).spin))<.005);
  }
  // (The sea turns it now, by where each breaker finds the tub tilted: bowl-ship.mjs turnAt. The turns were a formula's, and larger.)
  assert.ok(Math.max(...turns)>10 && Math.min(...turns)<-10, turns.join(', '));
  assert.deepEqual(voyage(start+SEA_PERIOD+8),first);
});

test('ordinary swell moves between breakers without looping at the wash boundary',()=>{
  const heights=[], surf=[];
  for(let i=0;i<300;i++) {
    const c=voyage(start+15+i/10);
    heights.push(waterSurface(c,0,24));
    surf.push(surfAt(c,{x:0,y:2,z:16}));
    assert.ok(surfAt(c,{x:0,y:2,z:0})<=.28);
  }
  assert.ok(Math.max(...heights)-Math.min(...heights)>2);
  assert.ok(Math.max(...surf)-Math.min(...surf)>.45);
  const before=voyage(start+SEA_PERIOD-.001), after=voyage(start+SEA_PERIOD+.001);
  assert.ok(Math.abs(waterSurface(before,0,24)-waterSurface(after,0,24))<.03);
  const plumes=[];
  spindrift(before,()=>assert.fail('spray after breaker'));
  spindrift(voyage(start+4),(...args)=>plumes.push(args));
  assert.ok(plumes.length>0 && plumes.flat().every(Number.isFinite));
});

test('whitecaps mist between breakers and the breaking front crosses the deck',()=>{
  const plumes=[];
  seaMist(voyage(start+35),(...p)=>plumes.push(p));
  assert.ok(plumes.length && plumes.length<=352 && plumes.flat().every(Number.isFinite));
  washMist(voyage(start+35),()=>assert.fail('dry deck'));
  const fronts=[6.5,9].map(t=>{
    const z=[];
    washMist(voyage(start+t),(x,y,along)=>z.push(along));
    assert.ok(z.length>0 && z.length<=136);
    return z.reduce((a,b)=>a+b)/z.length;
  });
  assert.ok(fronts[0]>0 && fronts[1]<0);
});

test('lens beads follow spray contact, drain and reset between views',()=>{
  const lens=sprayLens(), deck={x:-2,y:1.65,z:-7}, swimmer={x:0,y:0,z:24};
  const at=(t,eye,level=-1)=>lens(voyage(start+t),eye,start+t,level);
  assert.equal(at(8,deck),undefined);
  assert.equal(at(8.8,{...deck,y:12}),undefined);
  const hit=at(8.8,deck);
  assert.ok(hit[1]>.7);
  const later=at(9.5,deck);
  assert.ok(later[0]>.6 && later[2]===hit[2]);
  for(let t=10;t<=15;t++) at(t,deck);
  assert.equal(at(15.1,deck),undefined);
  assert.equal(at(16,swimmer,.2),undefined);
  assert.ok(at(16.3,swimmer)[1]===1);
  assert.equal(at(16.4,deck),undefined);
  assert.ok(at(17,swimmer,-.1));
  lens(null);
  assert.equal(at(17.1,swimmer),undefined);
});

test('the barge has bounded pitch, roll and heave and an offshore camera stays level', () => {
  let tilt=0, low=0, high=0;
  for(let i=0;i<SEA_PERIOD*10;i++) {
    const c=voyage(start+i/10), camera={right:[1,0,0],up:[0,1,0],forward:[0,0,1]};
    stabilize(camera,c,1);
    const eye={x:25,y:seaLevel(c,25,13),z:13}, frame=seaFrame(c,eye);
    assert.ok(Math.abs(frame.height)<1e-8);
    assert.ok(Math.abs(frame.vector(camera.up)[1]-1)<1e-8);
    assert.ok(Math.abs(frame.vector(camera.right)[1])<1e-8);
    assert.ok(Math.abs(frame.vector(camera.forward)[1])<1e-8);
    for(const [x,y,z] of frame.tiles) assert.ok(Math.abs(y-seaLevel(c,x,z))<1e-8);
    tilt=Math.max(tilt,Math.hypot(c.pitch,c.roll));
    low=Math.min(low,c.heave); high=Math.max(high,c.heave);
  }
  assert.ok(tilt>.07 && tilt<.2 && high-low>1 && high-low<4);
});

test('the hull displaces the sea below the court and drifts under a level camera',()=>{
  const at={x:0,y:4,z:-39}, mesh=oceanGrid();
  assert.ok(hullRadius(SHIP_SEA.level)>14);
  const first=voyage(start+24.35), xs=[], ys=[];
  for(let t=0;t<60;t++) {
    const c=voyage(start+t), eye=seaEye(c,at,1);
    const plane=seaFrame(c,eye);
    assert.ok(Math.abs(plane.height-(at.y-SHIP_SEA.level))<1e-8);
    assert.ok(Math.abs(seaEye(c,at,0).y-at.y)<1e-8);
    xs.push(eye.x); ys.push(eye.y);
    const v=mesh.update(c,at);
    let wet=0,total=0;
    for(let i=0;i<v.length;i+=6) {
      const r=Math.hypot(v[i],v[i+2]), level=v[i+1];
      if(r<11.5) assert.ok(level<0,'no salt water through the floor');
      if(Math.abs(r-14)<.001) {
        total++;
        if(level>-4.7) wet++;
      }
    }
    assert.ok(total && wet/total>.75,'the tub remains immersed across the swell');
  }
  assert.ok(Math.max(...xs)-Math.min(...xs)>3);
  assert.ok(Math.max(...ys)-Math.min(...ys)>2);
  assert.deepEqual(voyage(start+24.35),first,'replay after the history cache turns over');
});

test('the vessel passes a drifting swimmer but the hull stays sheltered',()=>{
  const course=voyage(start+23), walls=[{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true},...shipBoxes];
  const x=0,z=25;
  const current=seaCurrent(course,x,z);
  const length=Math.hypot(current.x,current.z);
  assert.ok(length>.4 && length<2.4);
  const near=seaCurrent(course,0,15);
  assert.ok(Math.hypot(near.x,near.z)<.02);
  let p={...spawn(0),x,z,y:waterSurface(course,x,z)+.48,vx:0,vz:0,onGround:false,swimming:true};
  for(let i=1;i<=HZ*2;i++) {
    p=move(p,{seq:i,buttons:0,yaw:0,fwd:0,right:0},[],i/HZ,walls,false,null,STAGE_HALF,
      undefined,undefined,start+23+i/HZ);
  }
  assert.ok((p.x-x)*current.x+(p.z-z)*current.z>.4*length);
});

test('coasting feels the deck tilt and predicted commands replay on the same swell', () => {
  const walls=[{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true}];
  const p={...spawn(0), x:0,y:CFG.eyeHeight,z:0, yaw:0, vy:0,vz:7,vx:0, onGround:true,bike:true,
    monowheel:{type:'skateboard',speed:7,roll:0}};
  const commands=Array.from({length:12},(_,i)=>({seq:i+1,fwd:0,right:0,buttons:0,yaw:0,pitch:0}));
  const time=start+4;
  const run=t=>commands.reduce((body,c,i)=>move(body,c,[],(i+1)/HZ,walls,false,null,STAGE_HALF,
    undefined,undefined,t+(i+1)/HZ),p);
  const replay=reconcile(p,commands,0,[],0,walls,false,null,STAGE_HALF,null,null,[],time*1000);
  assert.deepEqual(replay.player,run(time));
  assert.ok(run(time).monowheel.speed<run(NaN).monowheel.speed);
});

test('each breaker weathers shared marble once, clears chalk history and preserves raised platforms', () => {
  const m=new Match();
  m.half=STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls([{...slabOf(STAGE_HALF),ship:true,round:STAGE_HALF}]);
  m.bowlPaint=new BowlPaint();
  m.platformPaint=new BowlPaint(true);
  m.bowlPaint.blood(0,0,.5,1);
  m.platformPaint.blood(0,0,.5,1);
  m.chalk[0]=[[{x:0,y:0,z:0}],[{x:1,y:3,z:1,platform:'raised'}]];
  let time=start+WASH_AT-.1;
  m.now=()=>time*1000;
  const old=m.bowlPaint.revision, raised=m.platformPaint.revision;
  m.step();
  assert.equal(m.bowlPaint.revision,old);
  time+=.2;
  m.step();
  assert.ok(m.bowlPaint.tiles.size>0);
  assert.equal(m.bowlPaint.revision,old+1);
  assert.equal(m.bowlPaint.epoch,0);
  assert.equal(m.platformPaint.revision,raised);
  assert.equal(m.takeChalk()[0].strokes[0][0].platform,'raised');
  m.bowlPaint.blood(0,0,.5,1);
  const fresh=m.bowlPaint.revision;
  m.step();
  assert.equal(m.bowlPaint.revision,fresh);
  time+=SEA_PERIOD;
  m.step();
  assert.equal(m.bowlPaint.revision,fresh+1);
});

test('a crest overtops the rail and the receding water closes around the drain',()=>{
  const extent=t=>{
    let top=0,radius=0;
    function face(...args) {
      args.pop();
      for(const [x,y,z] of args) {
        assert.ok(Number.isFinite(x+y+z));
        top=Math.max(top,y);
        radius=Math.max(radius,Math.hypot(x,z));
      }
    }
    paintWash({quad:face,tri:face},voyage(start+t));
    return {top,radius};
  };
  assert.ok(extent(5).top>5.1);
  assert.ok(extent(WASH_AT).radius>14);
  assert.ok(extent(20).radius>10);
  assert.ok(extent(WASH_END-2).radius<8);
  assert.equal(extent(WASH_END).radius,0);
});

test('the counter retracts and both water meshes leave the jumping surface clear',()=>{
  const inner = mesh => {
    let r=Infinity;
    for(let i=0;i<mesh.length;i+=6) r=Math.min(r,Math.hypot(mesh[i],mesh[i+2]));
    return r;
  };
  const cover=age=>poolCover(age,0x66ffff);
  assert.equal(inner(cover(DRAIN_AT)),0);
  const half=inner(cover(DRAIN_AT+.625))/(DRAIN_RADIUS-.07); // (of the mat's own radius: half open)
  assert.ok(half>.47 && half<.53);
  assert.equal(cover(DRAIN_AT+1.25),null);
  assert.equal(cover(SEA_PERIOD-.1),null);
  assert.equal(inner(cover(WASH_AT)),0);
  for (const shaded of [false,true]) {
    let closest=Infinity;
    paintWash({quad(...args) {
      for (const [x,,z] of args.slice(0,4)) closest=Math.min(closest,Math.hypot(x,z));
    }},voyage(start+DRAIN_AT+2),shaded);
    assert.ok(Math.abs(closest-DRAIN_RADIUS)<.001);
  }
});

test('swimmers near the centre find their footing as the funnel opens',()=>{
  const walls=[{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true},...shipBoxes,...walkBoxes()];
  const step=(p,t,buttons=0,fwd=0)=>move(p,{seq:Math.round(t*HZ),yaw:0,pitch:0,fwd,right:0,buttons},
    [],t,walls,false,null,STAGE_HALF,undefined,undefined,start+t);
  const standing={...spawn(0),x:0,z:0,y:CFG.eyeHeight,vx:0,vy:0,vz:0,onGround:true};
  let p=standing;
  for(let i=8*HZ;i<=WASH_END*HZ;i++) {
    const t=i/HZ;
    p=step(p,t,t>=15 && t<17 ? 2 : 0,t>=12 && t<13 ? 1 : 0);
    assert.equal(p.seaTicks,undefined);
    if(t>=11 && t<=DRAIN_AT) assert.ok(p.swimming,`swimming at ${t}`);
    if(t>=DRAIN_AT+2) assert.ok(!p.swimming && p.onGround);
    if(t===14) assert.ok(p.z>1);
    if(t===17) assert.ok(p.y<waterSurface(voyage(start+t),p.x,p.z) && p.y>=1.55);
    if(t===22) assert.ok(Math.abs(p.y-waterSurface(voyage(start+t),p.x,p.z)-.48)<.1);
  }
  assert.ok(!p.swimming && p.onGround);
  assert.ok(Math.abs(p.y-CFG.eyeHeight)<.01);
  assert.ok(!step({...standing,z:WALK.inner+.6,y:WALK.y+CFG.eyeHeight},15).swimming);
  const full=voyage(start+15);
  assert.equal(waterSurface(full,0,0,-2),seaLevel(full,0,0));
  assert.ok(waterSurface(full,0,0)>waterSurface(voyage(start+DRAIN_AT+7),0,0));
});

test('the drain lowers the surface and carries swimmers around and inward, but they can swim free',()=>{
  const walls=[{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true},...shipBoxes,...walkBoxes()];
  const course=voyage(start+DRAIN_AT+6);
  assert.ok(waterSurface(course,0,0)<waterSurface(course,0,4)-.2);
  const swim=fwd=>{
    let p={...spawn(0),x:0,z:DRAIN_RADIUS+3.13,y:3.03,onGround:false,swimming:true};
    for(let i=DRAIN_AT*HZ;i<=(DRAIN_AT+6)*HZ;i++) {
      p=move(p,{seq:i,yaw:0,pitch:0,fwd,right:0,buttons:0},[],i/HZ,walls,false,null,STAGE_HALF,null,null,start+i/HZ);
    }
    return p;
  };
  const drift=swim(0), escape=swim(1);
  // The pool leans as the bowl rolls, so a trough can stand the drifter on the court for a moment.
  assert.ok(drift.swimming || waterSurface(course,drift.x,drift.z) > 1);
  assert.ok(drift.x < -1 && Math.hypot(drift.x,drift.z)<DRAIN_RADIUS+2.93);
  assert.ok(!escape.swimming && escape.z>10);
});

test('delayed socket snapshots and UDP corrections replay the same swimming height',()=>{
  const walls=[{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true}];
  const commands=Array.from({length:18},(_,i)=>({seq:i+1,fwd:1,right:0,buttons:0,yaw:0,pitch:0}));
  for (const age of [15,DRAIN_AT+6]) {
    const epoch=(start+age)*1000;
    const player={...spawn(0),x:0,z:5,y:waterSurface(voyage(start+age),0,5)+.48,
      vx:0,vy:0,vz:2.4,swimming:true,onGround:false};
    const packet={tick:120,epoch:1,players:[player],acks:[0]};
    const replay=s=>reconcile(s.players[0],commands,s.acks[0],[],s.tick,walls,false,null,
      STAGE_HALF,null,null,[],s.epoch).player;
    const udp=movementCorrection(packet,{tick:108,epoch:epoch-200});
    const predicted=replay(udp);
    assert.ok(predicted.swimming);
    assert.deepEqual(predicted,replay({...packet,epoch}));
    assert.equal(packet.epoch,1);
  }
});

test('the match and a joining client agree on swimming during the drain',()=>{
  const m=new Match(), walls=[{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true}];
  m.half=STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls(walls);
  const time=start+DRAIN_AT+3;
  m.now=()=>time*1000 + m.tick*1000/HZ;
  const seat=m.join();
  const p={...m.seats[seat].player,x:0,z:0,y:CFG.eyeHeight,vx:0,vy:0,vz:0,onGround:true};
  m.seats[seat].player={...p};
  const commands=Array.from({length:HZ*2},(_,i)=>({seq:i+1,fwd:1,right:0,buttons:0,yaw:0,pitch:0}));
  for(const cmd of commands) {
    m.input(seat,[cmd]);
    m.step();
  }
  const actual=m.snapshot().players[seat];
  const predicted=reconcile(p,commands,0,[],0,walls,false,null,STAGE_HALF,null,null,[],time*1000).player;
  assert.ok(actual.swimming && predicted.swimming && !actual.seaTicks);
  assert.ok(actual.x<-.1 && Math.abs(actual.x-predicted.x)<.01);
  assert.ok(Math.abs(actual.y-predicted.y)<.01 && Math.abs(actual.z-predicted.z)<.01);
});

test('the approaching crest lifts a swimmer outside the rail without flooding the dry deck from below',()=>{
  const time=start+3.5, course=voyage(time), a=-course.spin*Math.PI/180;
  const x=25*Math.sin(a),z=25*Math.cos(a);
  const level=waterSurface(course,x,z);
  assert.ok(level-seaLevel(course,x,z)>8);
  assert.equal(waterSurface(course,0,0),seaLevel(course,0,0));
  let swimmer={...spawn(0),x,z,y:SHIP_SEA.level+.48,swimming:true,onGround:false};
  const walls=[{...slabOf(STAGE_HALF),ship:true,round:STAGE_HALF}];
  for(let i=0;i<SWIM_TICKS;i++)
    swimmer=move(swimmer,{seq:i,buttons:0,yaw:0,fwd:0,right:0},[],i/HZ,walls,false,null,STAGE_HALF,
      undefined,undefined,time+(i-SWIM_TICKS)/HZ);
  assert.ok(swimmer.y>1 && swimmer.swimming);
});

test('ocean detail reduces triangles without changing buoyancy or breaking the seam', () => {
  const c = voyage(start + 31);
  const water = waterSurface(c, 4, 18);
  for (const [level, spokes] of [112,112,84,56,56].entries()) {
    const grid = oceanGrid(false, level);
    assert.equal(grid.vertices.length / 18, spokes * 41 * 2);
    for (const eye of [{x:0,z:0}, {x:60,z:-80}]) {
      const v = grid.update(c, eye);
      assert.equal(v, grid.vertices);
      assert.ok(v.every(Number.isFinite) && grid.skin.every(Number.isFinite));
      // Final spoke's second triangle joins the first at every ring.
      for (let ring = 0; ring < 41; ring++) {
        const a = ring * 36, b = ((spokes - 1) * 41 + ring) * 36;
        assert.deepEqual(v.subarray(b + 30,b + 36), v.subarray(a,a + 6));
        assert.deepEqual(v.subarray(b + 24,b + 30), v.subarray(a + 6,a + 12));
      }
    }
    assert.equal(waterSurface(c, 4, 18), water);
  }
  assert.equal(oceanGrid(true, 4).vertices.length, oceanGrid(true).vertices.length);
});

test('opposite spokes match the scalar waves at every detail level and grid centre', () => {
  for (const [level, spokes] of [[0,112],[2,84],[3,56]]) {
    const mesh=oceanGrid(false,level);
    for (const [cx,cz,time] of [[0,0,2.4],[60,-80,34.6],[-104,32,53.2]]) {
      const course=voyage(start+time), v=mesh.update(course,{x:cx,z:cz});
      // Each spoke starts with two triangles per ring. The second vertex
      // is on the next ring, whose filter uses the larger grid spacing.
      const stride=v.length/spokes;
      for(let i=0;i<spokes;i++) {
        let last=0;
        for(let k=i*stride+6;k<(i+1)*stride;k+=36) {
          const x=v[k], z=v[k+2], r=Math.hypot(x-cx,z-cz);
          const spacing=Math.max(2*Math.PI*r/spokes,r-last);
          last=r;
          const slope={};
          const height=openWater(course,x,z,slope,spacing);
          const ceiling=-.35+Math.max(0,Math.hypot(x,z)-11.8)*1.7;
          // The GPU buffer rounds world positions and normals to float32.
          assert.ok(Math.abs(v[k+1]-Math.min(height,ceiling))<.0001);
          assert.ok(Math.abs(2*v[k+3]-1-slope.dx)<.0001);
          assert.ok(Math.abs(2*v[k+4]-1-slope.dz)<.0001);
        }
      }
    }
  }
});

test('spray entering the flooded bowl mixes, spreads, and leaves with the water', () => {
  const dye = new BowlDye();
  dye.advance(0, 15);
  const tip = {x:2,y:0,z:1};
  dye.spray([2,4,1], {...tip,y:3}, 0xff0000, 15, 3);
  assert.equal(dye.grid.size, 0);
  dye.spray([2,4,1], tip, 0xff0000, 15, 3);
  dye.spray([2,2,1], tip, 0x0000ff, 15, 3);
  const ink = dye.shade(2,1,0);
  assert.ok((ink >> 16) > 100 && (ink & 255) > 100);
  assert.equal(dye.shade(3,1,0), 0);
  dye.advance(300, 15.3);
  assert.ok(dye.shade(3,1,0) > 0);
  for (const shaded of [false,true]) {
    const colors = d => {
      const faces=[];
      paintWash({tri(){},quad(a,b,c,e,ink,skin){faces.push([ink,skin]);}},voyage(start+15),shaded,d);
      return faces;
    };
    // Card shading samples the dye texture in deck space. Its mesh,
    // slopes and foam stay identical, even at the edge of the stain.
    if (shaded) assert.deepEqual(colors(dye), colors(null));
    else assert.notDeepEqual(colors(dye), colors(null));
  }
  dye.advance(450, WASH_END);
  assert.equal(dye.grid.size, 0);
});

test('spraying across a grid line keeps coverage continuous and clears the texture after drain', () => {
  const drop = x => {
    const dye=new BowlDye();
    dye.advance(0,15);
    dye.spray([x,4,-3], {x,y:0,z:-3}, 0xff0000,15,1);
    return dye;
  };
  const left=drop(2.49), right=drop(2.51);
  assert.ok(Math.abs((left.shade(2,-3,0)>>16)-(right.shade(2,-3,0)>>16))<=4);
  const dye=drop(2.5);
  const {pixels,width}=dye.picture();
  const at=4*((width/2-3)*width+width/2+2);
  const a=Math.round(255*(1-Math.exp(-.5)));
  assert.deepEqual([...pixels.slice(at,at+8)],[a,0,0,a,a,0,0,a]);
  assert.equal(dye.shade(2.5,-3,0),a<<16);
  dye.advance(40,15.04);
  assert.ok(dye.shade(2,-2,0)>0, 'a stain begins to spread on the next sheet');
  assert.ok(dye.painted);
  dye.advance(80,WASH_END);
  assert.ok(dye.picture().pixels.every(v=>v===0));
  assert.equal(dye.painted,false);
});

test('swimmers tuck, link and open flips while dive and leap keep their own motion',()=>{
  const walls=[{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true}];
  const swimmer=()=>({...spawn(0),x:0,z:4,y:3.03,yaw:0,vx:0,vy:0,vz:0,swimming:true,onGround:false});
  const step=(p,seq,fwd=0,right=0,buttons=2)=>move(p,{seq,yaw:0,pitch:0,fwd,right,buttons},[],
    seq/HZ,walls,false,null,STAGE_HALF,null,null,start+15+seq/HZ);
  const dive=step(swimmer(),1);
  assert.ok(!dive.footTrick && dive.swimming);
  assert.ok(step(swimmer(),1,0,0,1).leapt);
  for (const [fwd,right,name] of [[1,0,'frontflip'],[-1,0,'backflip'],[0,1,'sideflip'],[0,-1,'sideflip'],[1,1,'frontflip']]) {
    let p=step(swimmer(),1,fwd,right);
    assert.equal(p.footTrick,name);
    // A stroke to one side crosses a hair of the leaning surface.
    assert.ok(Math.abs(p.y-dive.y)<1e-4);
    assert.equal(p.flipAngle,Math.atan2(right,fwd));
    const n=p.flipTicks;
    for(let i=2;i<=n+1;i++) p=step(p,i,fwd,right);
    assert.equal(p.flipSeries?.count,1);
    for(let i=n+2;i<=2*n+1;i++) p=step(p,i);
    assert.equal(p.footAward?.name,'double '+name);
    assert.ok(!p.footTrick);
  }
  let p=swimmer();
  for(let i=1;i<=10;i++) p=step(p,i,1);
  p=step(p,11,1,0,0);
  assert.ok(p.flipOpen.twist);
  assert.ok(!step({...p,frozen:true},12,1).footTrick);
  assert.ok(!step({...p,boat:true},12,1).footTrick);
});

test('the sea turns and pushes the tub: one pose from a cold start or a long watch, bounded, smooth, and never the same twice',()=>{
  const delta=(a,b)=>((b-a+900)%360+360)%360-180, t=start+7*SEA_PERIOD+61.37;
  // A late joiner works the pose out from nothing. One who has watched for minutes holds the same.
  const cold=voyage(t);
  for(let i=4000;i>0;i--) voyage(t-i/20);
  assert.deepEqual(voyage(t),cold);
  // About its steady course it is turned by a few degrees, a little faster as a breaker strikes, and it keeps near its route.
  let before=voyage(t), fastest=0, widest=0, furthest=0;
  const turns=[];
  for(let i=1;i<=2*SEA_PERIOD*10;i++) {
    const s=t+i/10, c=voyage(s), turned=delta(((s-Date.UTC(2026,11,13)/1000)*.595)%360,c.spin);
    fastest=Math.max(fastest,Math.abs(delta(before.spin,c.spin))*10);
    widest=Math.max(widest,Math.abs(turned));
    furthest=Math.max(furthest,Math.hypot(c.drift[0],c.drift[1]));
    if(i%100===0) turns.push(Math.round(turned*10));
    before=c;
  }
  assert.ok(fastest>1.5 && fastest<14, String(fastest));
  assert.ok(widest>8 && widest<60, String(widest));
  assert.ok(furthest>3 && furthest<16, String(furthest));
  // No two stretches of the watch turn it alike: nothing here repeats on a short clock.
  assert.ok(new Set(turns).size>turns.length*.8);
});
