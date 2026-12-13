import test from 'node:test';
import assert from 'node:assert/strict';
import { CFG, HZ, move, slabOf, spawn, STAGE_HALF } from '../world.mjs';
import { SHIP_SEA, shipBoxes, voyage, bowBearing, fromDeck, seaFrame, seaLevel, waterSurface, stabilize, skyFrame, WASH_AT, SEA_PERIOD } from '../bowl-ship.mjs';
import { Match } from '../match.mjs';
import { reconcile } from '../net.mjs';
import { BowlPaint } from '../bowl-paint.mjs';
import { paintWash, WASH_END } from '../bowl-wash.mjs';
import { inactiveRegion, PARTITIONS } from '../partitions.mjs';

test('the ship sails on a shared great circle and floats a swimmer alongside', () => {
  const start = Date.UTC(2026, 11, 13) / 1000;
  const a = voyage(start), b = voyage(start + 1);
  assert.ok(b.longitude > a.longitude && b.latitude > a.latitude);
  assert.equal(b.crestOffset - a.crestOffset, b.speed);
  const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes];
  for (const [x,y] of [[24,0], [0,-9]]) {
    let p = { ...spawn(0), x, z: 0, y, onGround: false };
    for (let tick = 0; tick < HZ * 3; tick++) {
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
  const t = Date.UTC(2026, 11, 14) / 1000, a = voyage(t), b = voyage(t + 60);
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

test('the cliffs are opt-in and retired room names lead home', () => {
  assert.equal(PARTITIONS.length, 0);
  for (const room of ['cliffs', '-4,0,0', 'laklok', '4,0,0']) assert.ok(inactiveRegion(room));
});

test('a swimmer leaps out of the sea on jump, and with wings on flaps up past the walkway', () => {
  const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes];
  assert.ok(!shipBoxes.some(box => box.drawn), 'no stair is left');
  const swim = (p, cmd, tick) => move(p, {seq:tick, yaw:0,pitch:0,fwd:0,right:0,buttons:0, ...cmd}, [], tick/HZ, walls, false, null, STAGE_HALF);
  for (const wings of [undefined, 3]) {
    let p = { ...spawn(0), x: 24, z: 0, y: 0, onGround: false, ...(wings ? { wings } : {}) }, tick = 0, top = -Infinity;
    for (; tick < HZ * 3; tick++) p = swim(p, {}, tick);
    assert.ok(p.swimming);
    for (let n = 0; n < HZ * 6; n++, tick++) {
      const press = n % 20 === 0; // (a press every third of a second: the leap, then the flaps)
      p = swim(p, { buttons: press && (wings || n === 0) ? 1 : 0, jumpPressed: press && (wings || n === 0) }, tick);
      top = Math.max(top, p.y);
    }
    if (wings) assert.ok(top - CFG.eyeHeight > 3.88, `feet above the walkway: ${top}`);
    else { assert.ok(top > SHIP_SEA.level + 2.5, `a leap: ${top}`); assert.ok(p.swimming, 'and back in the sea'); }
  }
});

const start = Date.UTC(2026,11,13)/1000;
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

test('one breaker clears shared marble and its chalk history once, preserving raised platforms', () => {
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
  m.step();
  assert.ok(m.bowlPaint.tiles.size>0);
  time+=.2;
  m.step();
  assert.equal(m.bowlPaint.tiles.size,0);
  assert.equal(m.bowlPaint.epoch,1);
  assert.ok(m.platformPaint.tiles.size>0);
  assert.equal(m.takeChalk()[0].strokes[0][0].platform,'raised');
  m.bowlPaint.blood(0,0,.5,1);
  m.step();
  assert.ok(m.bowlPaint.tiles.size>0);
  time+=SEA_PERIOD;
  m.step();
  assert.equal(m.bowlPaint.epoch,2);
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
  assert.ok(extent(20).radius<8);
  assert.equal(extent(WASH_END).radius,0);
});

test('the approaching crest lifts a swimmer outside the rail without flooding the dry deck from below',()=>{
  const time=start+3.5, course=voyage(time), a=-course.spin*Math.PI/180;
  const x=25*Math.sin(a),z=25*Math.cos(a);
  const level=waterSurface(course,x,z);
  assert.ok(level-seaLevel(course,x,z)>8);
  assert.equal(waterSurface(course,0,0),seaLevel(course,0,0));
  let swimmer={...spawn(0),x,z,y:SHIP_SEA.level+.48,swimming:true,onGround:false};
  const walls=[{...slabOf(STAGE_HALF),ship:true,round:STAGE_HALF}];
  for(let i=0;i<HZ;i++)
    swimmer=move(swimmer,{seq:i,buttons:0,yaw:0,fwd:0,right:0},[],i/HZ,walls,false,null,STAGE_HALF,
      undefined,undefined,time-.8+i/HZ);
  assert.ok(swimmer.y>1 && swimmer.swimming);
});
