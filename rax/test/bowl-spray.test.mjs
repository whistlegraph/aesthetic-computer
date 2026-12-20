import test from 'node:test';
import {command} from '../net.mjs';
import {guestShot} from '../flyover.mjs';
import {EYE_RADIUS,drawGuestEye} from '../spectator-models.mjs';
import assert from 'node:assert/strict';
import {Match} from '../match.mjs';
import {BowlPaint,LocalBowlPaint,PAINT_SIZE,PAINT_TILE,keyOf} from '../bowl-paint.mjs';
import {paintScale} from '../bowl-surface.mjs';
import {WALK,walkBoxes} from '../bowl-walk.mjs';
import {sprayGrip,gripPoint} from '../sights.mjs';
import { isSprayInk, flakeTile, BowlUploads } from '../bowl-texture.mjs';
import {sprayFor,waveSprays} from '../armory.mjs';
import {sourceFrame} from '../object-language.mjs';
import {CFG, HZ, MAX_PLAYERS, STAGE, STAGE_HALF, slabOf} from '../world.mjs';
import {GLOW_INK, SPRAY_INK, SPRAY_REACH, bowlHeight, RAINBOW_CAN, ZEBRA_CAN, sprayInk, sprayColors} from '../skate-bowl.mjs';
import {SEA_PERIOD, WASH_AT, breaker} from '../bowl-ship.mjs';

function coverage(paint) {
  let pixels=0, opacity=0;
  for (const {bytes} of paint.tiles.values()) for (let i=3;i<bytes.length;i+=4) {
    if (!bytes[i]) continue;
    pixels++;
    opacity+=bytes[i];
  }
  return {pixels,opacity};
}

test('wave colors rotate and stay distinct even with a can in every hand',()=>{
  const m=new Match();
  m.onWaveItems=items=>m.setObjects(items);
  const held=new Map();
  for (let cycle=1;cycle<=31;cycle+=2) {
    m.washAshore(cycle,cycle*SEA_PERIOD);
    const cans=m.snapshot().items.filter(o=>o.kind==='spraypaint');
    assert.equal(cans.length,held.size+3);
    assert.equal(new Set(cans.map(can=>can.sprayColor)).size,cans.length);
    for (const can of cans) {
      if (held.has(can.id)) assert.equal(can.sprayColor,held.get(can.id));
      else if (held.size<MAX_PLAYERS) {
        m.items.get(can.id).holder=held.size;
        held.set(can.id,can.sprayColor);
      }
    }
    m.washAshore(cycle+1,(cycle+1)*SEA_PERIOD);
    assert.deepEqual([...m.items.values()].filter(o=>o.kind==='spraypaint').map(o=>o.id),cans.map(can=>can.id));
  }
  assert.equal(held.size,MAX_PLAYERS);
});

test('each can has its own model and paints its own pigment',()=>{
  const m=new Match();
  const colors=new Set(), models=new Set();
  for(const wave of [1,3]) {
    m.washAshore(wave,Date.UTC(2026,11,13,8)/1000+wave*SEA_PERIOD);
    m.setObjects(m.waveItems);
    for(const o of m.waveItems.filter(o=>!o.noodle)) { // (🍝 the wave's noodles come with them: noodle.test.mjs)
      const can=m.items.get(o.id);
      colors.add(o.sprayColor);
      models.add(sourceFrame(o.geometry).vertices.slice(3,6).join(','));
      m.bowlPaint=new BowlPaint();
      m.spray(can,{seat:0,x:0,y:1,z:0},{x:0,y:0,z:1});
      const {bytes}=m.bowlPaint.tiles.values().next().value;
      const i=bytes.findIndex((v,j)=>j%4===3 && v>0);
      assert.ok(i>=3);
      assert.equal(bytes[i-3]<<16 | bytes[i-2]<<8 | bytes[i-1],sprayInk(o.sprayColor,m.tick));
    }
  }
  assert.equal(colors.size,5,'the second delivery repeats the glow can');
  assert.equal(models.size,colors.size);
});

test('distance widens a pass, pressure and repeat dabs build opacity',()=>{
  const dab=(distance,pressure,count=1)=>{
    const paint=new BowlPaint();
    for(let i=0;i<count;i++) paint.spray(null,{x:0,z:0,pressure},SPRAY_INK,i,distance);
    return coverage(paint);
  };
  const near=dab(2,1);
  assert.ok(near.pixels>0 && dab(6,1).pixels>near.pixels*2);
  assert.ok(dab(2,.5).opacity<near.opacity);
  assert.ok(dab(2,1,3).opacity>near.opacity);
});

test('wet paint runs downhill in the preview, room and replay, stopping on release or motion',()=>{
  const m=new Match(), can={sprayColor:SPRAY_INK}, preview=new LocalBowlPaint(), replay=new BowlPaint();
  m.bowlPaint=new BowlPaint();
  const point={x:12,y:bowlHeight(12,0,STAGE_HALF),z:0}, p={seat:0,x:11,y:point.y+1,z:0};
  const sample=(map,x,z)=>{
    const k = paintScale(Math.hypot(x,z));
    const u=Math.floor((x*k+14)*PAINT_SIZE/28),v=Math.floor((z*k+14)*PAINT_SIZE/28);
    return map.tiles.get(keyOf(u,v))?.bytes[((v&31)*PAINT_TILE+(u&31))*4+3] || 0;
  };
  let runs=0;
  m.bowlPaint.onStroke=(stroke,before,revision)=>{
    if (stroke[6]) runs++;
    replay.applyStroke({stroke:JSON.parse(JSON.stringify(stroke)),ids:before.map(([id])=>id),revision});
  };
  for(let i=0;i<=2*HZ;i+=4) {
    m.tick=i;
    m.spray(can,p,point,i);
    preview.preview(i*1000/HZ,point,SPRAY_INK,i,Math.SQRT2,i);
    if (i<=HZ/2) assert.equal(runs,0);
  }
  assert.ok(runs>0);
  for(const map of [m.bowlPaint,preview,replay]) {
    assert.ok(sample(map,11.41,0)>0);
    assert.equal(sample(map,12.59,0),0);
  }
  for (const [id,tile] of m.bowlPaint.tiles) assert.deepEqual(replay.tiles.get(id).bytes,tile.bytes);
  const count=runs;
  m.spray(can,p,null);
  for(let i=0;i<=HZ;i+=4) {
    m.tick+=4;
    m.spray(can,p,{...point,z:i*.012});
  }
  assert.equal(runs,count);
});

test('a distant fan leaves separated specks beyond the old reach',()=>{
  const map=new BowlPaint();
  assert.ok(SPRAY_REACH>=9);
  map.spray(null,{x:0,z:0},SPRAY_INK,42,9);
  let outer=0, empty=0;
  for(let x=512+22;x<512+28;x++) for(let y=507;y<517;y++) {
    const tile=map.tiles.get(keyOf(x,y));
    if (tile?.bytes[((y%32)*32+x%32)*4+3]) outer++;
    else empty++;
  }
  assert.ok(outer>0 && empty>outer);
});

test('walk on, paint only reachable marble, release, wash and drop',()=>{
  const m=new Match(), [object]=sprayFor(STAGE);
  m.half=STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls([{...slabOf(STAGE_HALF),ship:true,round:STAGE_HALF}]);
  m.bowlPaint=new BowlPaint();
  m.setObjects([object]);
  const seat=m.join(), can=m.items.get(object.id);
  let age=WASH_AT-.5, seq=0;
  m.now=()=>Date.UTC(2026,11,13)+age*1000;
  const step=(chalk,drop=false)=>{
    m.input(seat,[{seq:++seq,buttons:0,yaw:0,pitch:-35,fwd:0,right:0,chalk,drop}]);
    m.step();
  };
  const p=m.seats[seat].player;
  const point={x:object.x,y:0,z:object.z+4};
  Object.assign(p,{x:object.x,z:object.z,y:CFG.eyeHeight,onGround:true,vx:0,vy:0,vz:0});
  assert.equal(m.bowlChalk(p,point),null);
  step();
  assert.equal(can.holder,seat);
  for (const bad of [{y:1},{z:object.z+SPRAY_REACH},{pressure:0}]) step({...point,...bad});
  assert.equal(m.bowlPaint.tiles.size,0);
  step(point);
  assert.ok(m.snapshot().items.find(it=>it.id===can.id).sprayTip);
  const dab=coverage(m.bowlPaint);
  assert.ok(dab.pixels>0);
  for (let i=0;i<15;i++) m.step(); // a slow frame without a release
  step({...point,x:point.x+1});
  assert.ok(coverage(m.bowlPaint).pixels>dab.pixels*2);
  assert.equal(m.chalk[seat].length,0);
  step();
  assert.ok(!can.sprayTip);
  step(point);
  const wet = coverage(m.bowlPaint);
  age=WASH_AT+.1;
  step();
  const worn = coverage(m.bowlPaint);
  assert.equal(worn.pixels,wet.pixels);
  assert.ok(worn.opacity>0 && worn.opacity<wet.opacity);
  step(point);
  // A pass on the curved wall follows its actual elevation.
  Object.assign(m.seats[seat].player,{x:STAGE_HALF*.65,z:0,y:CFG.eyeHeight});
  const x=STAGE_HALF*.87, y=bowlHeight(x,0,STAGE_HALF);
  assert.ok(y>0);
  step({x,y,z:0});
  assert.ok(can.sprayTip && Math.abs(can.sprayTip.y-y)<.04);
  step(null,true);
  assert.equal(can.holder,-1);
  assert.ok(!can.sprayTip);
});

test('every wave brings a skateboard to occupied bowls and preserves riders',()=>{
  const m=new Match();
  m.soccer=true;
  const seat=m.join();
  m.washAshore(1,SEA_PERIOD);
  const deck=m.bikes.find(b=>b.washed);
  assert.ok(deck);
  deck.rider=seat;
  m.washAshore(2,2*SEA_PERIOD);
  m.washAshore(3,3*SEA_PERIOD);
  assert.deepEqual(m.bikes.filter(b=>b.washed).map(b=>b.id),[deck.id,'skateboard-wave-3','skates-wave-3']);
  assert.equal(deck.rider,seat);
});

test('the incoming crest towers above the lip',()=>{
  assert.ok(breaker(4,0).height>13);
});

test('the nozzle moves with strides and trails a sweep without moving the paint target',()=>{
  const base={x:0,y:1,z:0,pitch:0,yaw:0};
  const rig={phase:0,amp:0,vf:0,vs:0,tilt:0,dip:0};
  const target=Object.freeze({x:0,y:0,z:3});
  const at=t=>gripPoint(sprayGrip(base,rig,target,t),[0,.218,.032]);
  const still=at(0);
  rig.phase=Math.PI;
  assert.deepEqual(at(100),still);
  rig.amp=1;
  const left=at(120);
  rig.phase=Math.PI/2;
  const right=at(180);
  assert.ok(Math.abs(left[1]-right[1])>.05 && Math.abs(left[0]-right[0])>.05);
  rig.amp=0;
  const side={...target,x:-3};
  const sweep=sprayGrip(base,rig,side,196), settled=sprayGrip(base,rig,side,560);
  assert.ok(settled.x<sweep.x && sweep.x<0);
  assert.ok(sweep.roll>0 && settled.roll===0);
});

test('air spray stops at solids, coats the shared eye and breaks a wet stroke',()=>{
  const m=new Match(), [object]=waveSprays(3,[]);
  m.half=STAGE_HALF;
  m.setStageScheme('practice');
  const slab={...slabOf(STAGE_HALF),ship:true,round:STAGE_HALF};
  m.setWalls([slab]);
  m.bowlPaint=new BowlPaint();
  m.setObjects([object]);
  const seat=m.join(), can=m.items.get(object.id), p=m.seats[seat].player;
  Object.assign(p,{x:0,y:CFG.eyeHeight,z:0,yaw:0});
  can.holder=seat;
  const guest={seat:-1,guestView:{mode:'chase',subject:seat}};
  m.guestSessions=()=>[guest,guest];
  const eye=guestShot('chase',p,0,STAGE_HALF);
  const raw={seq:1,yaw:0,pitch:0,fwd:0,right:0,chalk:{...eye,air:true,pressure:.6,key:'overview'}};
  const {chalk}=command(raw);
  assert.equal(chalk.key,undefined);
  assert.equal(m.bowlChalk(p,{...chalk,y:28}),null);
  assert.equal(m.bowlChalk(p,{...chalk,pressure:0}),null);
  m.setWalls([slab,{xMin:-1,xMax:1,yMin:0,yMax:4,zMin:-2,zMax:-1}]);
  m.spray(can,p,m.bowlChalk(p,chalk));
  assert.equal(can.sprayTip.z,-1);
  assert.ok(!m.events.some(e=>e.type==='eye-paint'));
  m.setWalls([slab]);
  for (let i=0;i<3;i++) m.spray(can,p,m.bowlChalk(p,chalk));
  const hits=m.snapshot().events.filter(e=>e.type==='eye-paint');
  assert.equal(hits.length,1);
  assert.equal(hits[0].key,'chase'+seat);
  assert.equal(hits[0].ink,object.sprayColor);
  assert.ok(hits[0].normal[2]>.95);
  const {sprayTip}=m.snapshot().items.find(it=>it.id===can.id);
  assert.ok(sprayTip.air && sprayTip.pressure===.6);
  assert.ok(Math.abs(Math.hypot(sprayTip.x-eye.x,sprayTip.y-eye.y,sprayTip.z-eye.z)-EYE_RADIUS)<1e-6);
  const colors=[];
  drawGuestEye({quad:(a,b,c,d,inks)=>colors.push(...inks)},20,{normal:hits[0].normal,ink:hits[0].ink});
  assert.ok(colors.includes(object.sprayColor) && new Set(colors).size>20);
  assert.equal(m.bowlPaint.tiles.size,0);
  let from;
  m.bowlPaint.spray=last=>{from=last};
  m.spray(can,p,{x:.1,y:.05,z:0,air:true});
  m.spray(can,p,{x:.3,y:0,z:0});
  assert.equal(from,null);
});

test('only nighttime spray waves bring glow, and a held can survives sunrise', () => {
  const midnight=Date.UTC(2026,11,13,8)/1000; // Los Angeles in December
  for (const soccer of [false,true]) {
    const m=new Match(), seat=m.join();
    m.soccer=soccer;
    m.weather={rise:7/24,set:17/24};
    m.onWaveItems=items=>m.setObjects(items);
    let cycle=soccer ? 0 : 1;
    const delivery=seconds=>{
      const wave=cycle;
      cycle+=soccer ? 1 : 2;
      m.washAshore(wave,midnight+seconds);
      const cans=m.snapshot().items.filter(it=>it.id.startsWith('spray-wave-'+wave+'-'));
      assert.equal(cans.length,3);
      return cans.find(it=>it.sprayColor===GLOW_INK);
    };
    assert.equal(delivery(17*3600-1),undefined);
    assert.ok(delivery(17*3600),'sunset');
    assert.ok(delivery(24*3600),'midnight');
    const sunrise=(24+7)*3600;
    assert.ok(delivery(sunrise-1),'just before sunrise');
    assert.equal(delivery(sunrise),undefined,'sunrise');
    const held=delivery((24+17)*3600);
    m.items.get(held.id).holder=seat;
    assert.equal(delivery((24+18)*3600),undefined,'no duplicate while held at night');
    assert.equal(delivery(sunrise+24*3600),undefined);
    assert.equal(m.items.get(held.id).holder,seat);
  }
});

test('a late tick uses sunset at the wave, not the time of the tick', () => {
  const m=new Match();
  m.waveDeliveries=true;
  m.half=STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls([{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true}]);
  m.bowlPaint=new BowlPaint();
  m.onWaveItems=items=>m.setObjects(items);
  // Wave 15 lands at 16:49:55 in Los Angeles. Sunset is five seconds later.
  m.weather={rise:7/24,set:(16*60+50)/1440};
  const advance=(cycle,age)=>{
    m.now=()=>Date.UTC(2026,11,13)+(cycle*SEA_PERIOD+WASH_AT+age)*1000;
    m.step();
  };
  advance(15,-.1);
  advance(15,8);
  assert.equal(m.waveItems.filter(o=>o.item==='spraypaint').length,3);
  assert.ok(!m.waveItems.some(o=>o.sprayColor===GLOW_INK));
  advance(17,0);
  assert.equal(m.waveItems.filter(o=>o.sprayColor===GLOW_INK).length,1);
});

test('spray drops alternate zebra and rainbow, skipping patterns already held', () => {
  for (const offset of [0,1]) { // Raxball and the alternating chalk court
    for (let i=0;i<34;i++) {
      const colors = waveSprays(2*i+offset,[],true).map(o=>o.sprayColor);
      assert.equal(colors[1],i%2 ? RAINBOW_CAN : ZEBRA_CAN);
      assert.ok(sprayColors.includes(colors[0]));
      assert.equal(colors[2],GLOW_INK);
      const day=waveSprays(2*i+offset,[],false).map(o=>o.sprayColor);
      assert.deepEqual(day,[sprayColors[2*i%sprayColors.length],colors[1],sprayColors[(2*i+1)%sprayColors.length]]);
    }
  }
  const zebra={sprayColor:ZEBRA_CAN}, rainbow={sprayColor:RAINBOW_CAN};
  assert.equal(waveSprays(1,[zebra])[1].sprayColor,RAINBOW_CAN);
  assert.equal(waveSprays(3,[rainbow])[1].sprayColor,ZEBRA_CAN);
  const solids=waveSprays(3,[zebra,rainbow]);
  assert.equal(solids.length,3);
  assert.ok(solids.every(o=>o.sprayColor>=0));
  const held=waveSprays(3,[zebra,rainbow,{sprayColor:GLOW_INK}],true);
  assert.equal(new Set(held.map(o=>o.sprayColor)).size,3);
  assert.ok(held.every(o=>sprayColors.includes(o.sprayColor)));
});

test('zebra sprays alternating bands with hard black and white edges', () => {
  const m=new Match(), can=waveSprays(1,[])[1];
  m.bowlPaint=new BowlPaint();
  for (const seq of [0,11,12,23,24]) {
    m.tick=seq;
    m.spray(can,{seat:0,x:0,y:1,z:0},{x:seq/10,y:0,z:1});
    assert.equal(can.sprayTip.ink,seq>=12 && seq<24 ? 0xffffff : 0);
  }
});

test('all 35 metallic cans and the non-metallic glow can stay in rotation', () => {
  const colors = Array.from({length:sprayColors.length}, (_, i) => waveSprays(2*i+1, [], true)).flat().map(can => can.sprayColor);
  assert.equal(new Set(colors).size, 36);
  for (const color of [0,0xffffff,0xc0c0c0,0xff976b,0x00cdfb,0xba78ff,RAINBOW_CAN,ZEBRA_CAN]) assert.ok(colors.includes(color));
  for (const color of colors) assert.equal(isSprayInk(sprayInk(color)),color!==GLOW_INK);
  for (let i=0;i<70;i++) assert.ok(isSprayInk(sprayInk(RAINBOW_CAN,i)));
  assert.equal(sprayFor(STAGE)[0].sprayColor, colors[0]);
});

test('glow survives a shared stroke over old paint, a late join and weathering',()=>{
  const room=new BowlPaint(), remote=new BowlPaint(), late=new LocalBowlPaint();
  room.pixel(512,512,0xdc0034,255);
  room.line({x:-.3,z:0},{x:.3,z:0},.3,0xdc0034,255);
  for (const id of room.tiles.keys()) remote.apply(room.packet(id));
  room.onStroke=(stroke,before,revision)=>remote.applyStroke({stroke,ids:before.map(([id])=>id),revision});
  room.spray({x:-.3,z:0},{x:.3,z:0},GLOW_INK,98,1);
  for (const [id,tile] of room.tiles) {
    assert.deepEqual(remote.tiles.get(id).bytes,tile.bytes);
    late.apply(room.packet(id));
  }
  const id=keyOf(512,512);
  const sample=map=>[...map.tiles.get(id).bytes.slice(0,4)];
  assert.deepEqual(sample(late),[177,255,203,255]);
  room.weather();
  late.applyWash({revision:room.revision,ids:[...room.tiles.keys()]},0);
  assert.deepEqual(sample(late),sample(room));
  assert.deepEqual(sample(room),[177,255,203,184]);
});

test('a glow map only lights exact pigment, honours opacity and clears on overpaint',()=>{
  const map=new BowlPaint(), uploads=new BowlUploads(true), writes=[];
  const draw=darkness=>uploads.updateMetal(map,(x,y,bytes,w,h,glow)=>writes.push(glow?.slice()),null,darkness);
  for (let y=0;y<4;y++) for (let x=0;x<4;x++) map.pixel(x,y,GLOW_INK,255);
  map.pixel(4,0,GLOW_INK-1,255);
  map.pixel(4,4,GLOW_INK,128);
  map.finish();
  const saved=map.tiles.get(0).bytes.slice();
  draw(0);
  assert.equal(uploads.uniforms[6],0);
  draw(.5);
  assert.equal(uploads.uniforms[6],.5);
  assert.equal(writes.length,1,'dusk lights an old stroke without uploading it again');
  assert.deepEqual(map.tiles.get(0).bytes,saved);
  const expected=new Uint8Array(64);
  expected[0]=240; expected[9]=8;
  assert.deepEqual(writes[0],expected);
  for (let y=0;y<4;y++) for (let x=0;x<4;x++) map.pixel(x,y,SPRAY_INK,255);
  map.finish(); draw();
  expected[0]=0;
  assert.deepEqual(writes[1],expected);
  map.clear(); draw(1);
  assert.deepEqual(writes[2],new Uint8Array(64));
  assert.equal(uploads.uniforms[6],0);
});

test('only the uploaded copy carries the flake flag and clear pixels stay clear',()=>{
  // A near match shares the same first twelve bits as the pink can.
  const tile = new Uint8Array([255,20,147,244, 0,0,0,0, 94,83,79,213, 255,20,148,245]);
  const saved=tile.slice();
  const gpu=flakeTile(tile);
  assert.deepEqual(tile,saved);
  assert.deepEqual([...gpu],[255,20,147,245, 0,0,0,0, 94,83,79,212, 255,20,148,244]);
  assert.deepEqual(flakeTile(tile,tile),gpu);
});

test('the room accepts spray on the visible walkway within reach',()=>{
  const m=new Match(), [object]=waveSprays(3,[]);
  m.half=STAGE_HALF;
  m.setStageScheme('practice');
  const slab={...slabOf(STAGE_HALF),ship:true,round:STAGE_HALF};
  m.setWalls([slab,...walkBoxes()]);
  m.bowlPaint=new BowlPaint();
  m.setObjects([object]);
  const seat=m.join(), can=m.items.get(object.id), p=m.seats[seat].player;
  can.holder=seat;
  Object.assign(p,{x:14.5,y:WALK.y+CFG.eyeHeight,z:0});
  const dest={x:15.3,y:WALK.y,z:.1};
  assert.deepEqual(m.bowlChalk(p,dest),dest);
  assert.equal(m.bowlChalk(p,{...dest,y:0}),null);
  assert.equal(m.bowlChalk(p,{...dest,x:16.35}),null,'behind rail');
  assert.equal(m.bowlChalk(p,{...dest,x:17}),null,'outside walkway');
  Object.assign(p,{x:0,z:14});
  // Origin's item pads are gone. Add a real obstruction for this check.
  const padSite={...dest,x:0,z:15.2};
  assert.deepEqual(m.bowlChalk(p,padSite),padSite);
  m.setWalls([slab,...walkBoxes(),{type:'box',walk:'pad',stair:true,
    xMin:-.45,xMax:.45,yMin:WALK.y,yMax:WALK.y+.12,zMin:14.75,zMax:15.65}]);
  assert.equal(m.bowlChalk(p,padSite),null,'under pad');
  assert.equal(m.bowlChalk(p,dest),null,'out of reach');
  Object.assign(p,{x:14.5,z:0});
  m.setWalls([slab]);
  assert.equal(m.bowlChalk(p,dest),null,'no deck in room');
});

test('walkway preview, room spray and restored paint agree around the ring',()=>{
  const room=new BowlPaint(), local=new LocalBowlPaint(), restored=new LocalBowlPaint();
  let seq=0;
  for(const [x,z] of [[15.2,0],[-15.2,0],[0,15.2],[0,-15.2],[11,10]]) {
    const point={x,y:WALK.y,z};
    room.spray(null,point,0xff00ff,123,2);
    local.preview(100,point,0xff00ff,123,2,++seq);
    assert.equal(room.revision,seq);
  }
  assert.equal(restored.restore([...room.tiles.keys()].map(id=>room.packet(id))),seq);
  for (const [id,tile] of room.tiles) {
    assert.deepEqual(local.tiles.get(id).bytes,tile.bytes);
    assert.deepEqual(restored.tiles.get(id).bytes,tile.bytes);
  }
});

test('spray crosses the lip without moving existing paint tiles',()=>{
  const paint=new BowlPaint();
  paint.spray({x:13.85,z:0},{x:14.6,z:0},0xff00ff,71,1.7);
  const v=PAINT_SIZE/2;
  assert.equal(keyOf(PAINT_SIZE-1,v),16*32+31);
  assert.ok(keyOf(PAINT_SIZE,v)>=1024);
  const seam = Math.floor(v + paintScale(14)*v);
  for(let u=seam-2;u<seam+2;u++) {
    const tile=paint.tiles.get(keyOf(u,v));
    assert.ok(tile.bytes[4*(u%PAINT_TILE)+3]>0);
  }
});

test('rolling over a can lets a skater spray a rainbow without dismounting',()=>{
  const m=new Match(), object=waveSprays(7,[]).find(o=>o.sprayColor===RAINBOW_CAN);
  m.half=STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls([{...slabOf(STAGE_HALF),ship:true,round:STAGE_HALF}]);
  m.bowlPaint=new BowlPaint();
  m.setObjects([object]);
  const seat=m.join(), can=m.items.get(object.id);
  const p=m.seats[seat].player;
  Object.assign(p,{x:object.x,z:object.z,y:CFG.eyeHeight,onGround:true,vx:0,vy:0,vz:2,
    bike:true,monowheel:{type:'skateboard',speed:2,roll:0}});
  m.bikes=[{id:'skateboard-bowl-1',rider:seat,x:p.x,y:p.y,z:p.z,yaw:0}];
  m.now=()=>Date.UTC(2026,11,13);
  const point={x:p.x,y:0,z:p.z+3};
  for(let seq=1;seq<=16;seq++) {
    m.input(seat,[{seq,buttons:0,yaw:0,pitch:-35,fwd:1,right:0,chalk:point}]);
    m.step();
    assert.equal(can.holder,seat);
    assert.equal(m.seats[seat].player.monowheel.type,'skateboard');
  }
  assert.ok(coverage(m.bowlPaint).pixels>0);
  assert.notEqual(sprayInk(RAINBOW_CAN,1),can.sprayTip.ink);
  assert.equal(can.sprayTip.ink,sprayInk(RAINBOW_CAN,can.paintAt));
  assert.equal(m.bowlChalk({...p,monowheel:null},point),null);
  assert.equal(m.bowlChalk(m.seats[seat].player,{...point,z:100}),null);
});
