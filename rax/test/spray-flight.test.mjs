import assert from 'node:assert/strict';
import test from 'node:test';
import {BowlPaint,LocalBowlPaint,PAINT_SCALE,PAINT_SIZE,PAINT_TILE,keyOf,sprayRadius} from '../bowl-paint.mjs';
import {paintScale} from '../bowl-surface.mjs';
import {Match} from '../match.mjs';
import {command} from '../net.mjs';
import {WALK,walkBoxes} from '../bowl-walk.mjs';
import {CFG,HZ,STAGE_HALF,slabOf} from '../world.mjs';
import {sprayShape,sprayWidth,bowlHeight,SPRAY_REACH} from '../skate-bowl.mjs';
import {activeLaunch,sprayFlight,sprayTarget} from '../spray-flight.mjs';
import {SprayCloud,drawSprayReticle} from '../spray-particles.mjs';
import {waveSprays} from '../armory.mjs';

const origin={x:0,y:CFG.eyeHeight,z:-6,seat:0};
const tip=angle=>({x:0,y:origin.y+SPRAY_REACH*Math.sin(angle),
  z:origin.z+SPRAY_REACH*Math.cos(angle),air:true});
const flight=(angle,boxes=[])=>sprayFlight(origin,tip(angle),STAGE_HALF,boxes,WALK);

test('airborne paint reaches the far bank, stops at walls and falls back from overhead',()=>{
  const high=flight(Math.PI/2), long=flight(Math.PI/4,walkBoxes());
  assert.ok(high.paint && long.paint);
  assert.ok(high.seconds>1.5 && Math.abs(high.z-origin.z)<1e-5);
  assert.ok(long.z-origin.z>18);
  assert.equal(long.y,bowlHeight(long.x,long.z,STAGE_HALF));
  const wall={xMin:-2,xMax:2,zMin:-2,zMax:-1,yMin:0,yMax:5};
  const stop=flight(0,[wall]);
  assert.equal(stop.paint,false);
  assert.ok(Math.abs(stop.z-wall.zMin)<.001);
  const low=flight(0);
  assert.ok(low.paint && low.seconds>0 && low.z>stop.z);
  const soft=sprayFlight(origin,{...tip(0),pressure:.2},STAGE_HALF,[],null);
  assert.ok(soft.z<low.z);
  assert.equal(sprayFlight(origin,origin,STAGE_HALF,[],null),null);
});

test('the server owns impact time, paints after release, clears in-flight pigment on wash and replays the same pixels',()=>{
  const m=new Match(), [object]=waveSprays(3,[]), remote=new BowlPaint();
  m.half=STAGE_HALF;
  m.now=()=>Date.UTC(2026,11,13,0,1,30);
  m.setStageScheme('practice');
  m.setWalls([{...slabOf(STAGE_HALF),ship:true,round:STAGE_HALF}]);
  m.bowlPaint=new BowlPaint();
  m.bowlPaint.onStroke=(stroke,before,revision)=>remote.applyStroke({
    stroke:JSON.parse(JSON.stringify(stroke)),ids:before.map(([id])=>id),revision});
  m.setObjects([object]);
  const i=m.join(), can=m.items.get(object.id), p=m.seats[i].player;
  Object.assign(p,origin,{onGround:true});
  can.holder=i;
  const aim={...tip(Math.PI/4),size:1,fan:3,angle:99,arc:{seconds:0,x:3,z:8,paint:true,seed:303}};
  const c=command({seq:1,fwd:0,right:0,pitch:45,yaw:0,chalk:aim});
  assert.equal(c.chalk.arc,undefined);
  assert.equal(c.chalk.angle,undefined);
  assert.equal(m.bowlChalk(p,{...c.chalk,x:50}),null);
  const point=m.bowlChalk(p,c.chalk);
  assert.equal(point.size,1);
  assert.equal(point.fan,3);
  assert.ok(Math.abs(point.angle+Math.PI/2)<1e-6);
  for(let j=0;j<8;j++) m.spray(can,p,point,j);
  assert.equal(m.paintFlights.length,1);
  const arc=can.sprayTip.arc;
  const queued=m.paintFlights[0];
  assert.ok(arc.paint && queued.tick===Math.ceil(arc.seconds*HZ));
  assert.equal(queued.point.z,arc.z);
  assert.equal(queued.seed,arc.seed);
  assert.equal(arc.seed,origin.seat);
  assert.equal(arc.angle,queued.point.angle);
  m.spray(can,p,null);
  while (m.tick<queued.tick-1) m.step();
  assert.equal(m.bowlPaint.tiles.size,0);
  m.step();
  assert.ok(m.bowlPaint.tiles.size);
  assert.equal(m.paintFlights.length,0);
  for(const [id,tile] of m.bowlPaint.tiles) assert.deepEqual(tile.bytes,remote.tiles.get(id).bytes);
  m.spray(can,p,point);
  assert.equal(m.paintFlights.length,1);
  m.cleanBowl();
  assert.equal(m.paintFlights.length,0);
  assert.equal(m.bowlPaint.tiles.size,0);
});

test('all the grains from a launch use its stroke, with the room taking precedence over prediction',()=>{
  const aim={size:1,fan:3,pressure:.5};
  const painted={...aim,arc:{seed:51,paint:true}}, guess={...aim,arc:{seed:52,paint:true}};
  assert.equal(activeLaunch(aim,54,null,guess),guess.arc);
  assert.equal(activeLaunch(aim,54,painted,guess),painted.arc);
  assert.equal(activeLaunch(aim,55,painted,null),undefined);
  assert.equal(activeLaunch({...aim,size:2},54,painted,guess),undefined);
  assert.equal(activeLaunch(aim,50,painted,guess),undefined);
});

test('the rendered grain rises and descends to the physical target, never changing direction on release',()=>{
  const cloud=new SprayCloud(()=>.5);
  const arc=flight(Math.PI/4), ink={color:0xff0044};
  cloud.emit(0,'can',[0,origin.y,origin.z],{...tip(Math.PI/4),arc},0,ink,{x:0,y:0,z:0},STAGE_HALF);
  const {born,flight:duration}=cloud.grains[0];
  const at=f=>{
    const grains=[];
    cloud.draw(born+duration*1000*f,STAGE_HALF,(x,y,z)=>grains.push({x,y,z}));
    return grains[0];
  };
  const first=at(.01), peak=at(.5), last=at(.9999);
  assert.ok(peak.y>first.y+3 && peak.y>last.y+3);
  assert.ok(Math.hypot(last.x-arc.x,last.y-arc.y,last.z-arc.z)<.01);
  assert.equal(at(1.2),undefined);
});

test('size and fan control the footprint, preview, and sight while untrusted settings are ignored',()=>{
  const raw={seq:1,fwd:0,right:0,yaw:0,pitch:0};
  for(const value of [22,-6,.5,'1',[],null]) {
    const c=command({...raw,chalk:{x:0,y:0,z:0,size:value,fan:value}});
    assert.deepEqual(c.chalk,{x:0,y:0,z:0});
  }
  const brush=(size,fan)=>{
    const point=sprayShape(origin,{x:0,y:0,z:0},{size,fan});
    const paint=new BowlPaint(), local=new LocalBowlPaint(), hits=[];
    const put=paint.pixel.bind(paint);
    paint.pixel=(x,z,...rest)=>{hits.push([x,z]);put(x,z,...rest);};
    paint.spray(null,point,0xff3344,42,3);
    local.preview(1000,point,0xff3344,42,3,1);
    for(const [id,tile] of paint.tiles) assert.deepEqual(tile.bytes,local.tiles.get(id).bytes);
    const span=i=>Math.max(...hits.map(p=>p[i]))-Math.min(...hits.map(p=>p[i]));
    return {width:span(0),height:span(1),pixels:hits.length};
  };
  const horizontal=brush(2,1), vertical=brush(2,3);
  assert.ok(horizontal.width>horizontal.height*2);
  assert.ok(vertical.height>vertical.width*2);
  assert.ok(brush(2,0).pixels>brush(-2,0).pixels*5);
  assert.equal(sprayWidth(0),1);
  const sight=(size,fan)=>{
    const points=[];
    drawSprayReticle((x,y)=>points.push([x,y]),0,0,0xff0000,0,null,0,true,{size,fan});
    return [0,1].map(i=>Math.max(...points.map(p=>p[i])));
  };
  assert.ok(sight(2,0)[0]>sight(-2,0)[0]);
  assert.ok(sight(2,3)[1]>sight(2,3)[0]*2);
});

test('the top of the sight permits a vertical shower, while normal aim and overhead blockers still work',()=>{
  const eye={...origin,x:.04,y:1.74,z:-6.02}, angle=85*Math.PI/180;
  const high=sprayTarget(eye,{x:0,y:Math.sin(angle),z:Math.cos(angle)},origin,SPRAY_REACH);
  assert.deepEqual(high,{x:0,y:origin.y+SPRAY_REACH,z:-6});
  const block={xMin:-2,xMax:2,zMin:-7,zMax:-5,yMin:4,yMax:5};
  const shot=sprayFlight(origin,high,STAGE_HALF,[block],WALK,13);
  assert.equal(shot.paint,false);
  assert.equal(shot.seed,undefined);
  assert.ok(Math.abs(shot.y-block.yMin)<.01);
  assert.deepEqual(sprayTarget(eye,{x:.6,y:.8,z:0},origin,5),{x:eye.x+3,y:eye.y+4,z:eye.z});
});

test('falling windblown grains end at the centres of inked pixels across the court, bank, coping and walk',()=>{
  const ink={color:0xdd1122}, wind={x:-2,z:1.5};
  let seed=1025;
  const random=()=>((seed=1664525*seed+1013904223>>>0)/2**32);
  const level=(x,z)=>Math.hypot(x,z)>STAGE_HALF ? WALK.y : bowlHeight(x,z,STAGE_HALF);
  for (const [x,z] of [[0,-6],[13.53,1.2],[13.92,0],[14.98,.5],[-16.28,0]]) {
    for (const size of [-2,0,2]) for (const fan of [0,2]) {
      const y=level(x,z), cloud=new SprayCloud(random), paint=new BowlPaint();
      const arc={x,y,z,paint:true,seconds:1,seed:9876,distance:3.7,...(fan ? {angle:.87} : {})};
      const aim={x,y:y+3,z,air:true,pressure:.82,size,fan,arc,...(fan ? {angle:1.2} : {})};
      const mark={x,y,z,pressure:aim.pressure*.65,size,fan,angle:arc.angle};
      paint.spray(null,mark,ink.color,arc.seed,arc.distance);
      const radius=sprayRadius(arc.distance,mark.pressure,size);
      for (const at of [0,60]) cloud.emit(at,'a',[x,y+1.7,z],aim,radius,ink,wind,STAGE_HALF);
      const targets=[];
      cloud.draw(1062,STAGE_HALF,(...box)=>targets.push(box));
      assert.ok(targets.length>10);
      for (const [px,py,pz,width] of targets) {
        assert.ok(width>0 && Math.abs(py-level(px,pz))<1e-8);
        const k=paintScale(Math.hypot(px,pz))*PAINT_SCALE;
        const a=px*k+PAINT_SIZE/2, b=pz*k+PAINT_SIZE/2;
        const u=Math.floor(a), v=Math.floor(b);
        assert.ok(Math.hypot(a-u-.5,b-v-.5)<1e-6);
        const tile=paint.tiles.get(keyOf(u,v));
        assert.ok(tile?.bytes[4*((v&31)*PAINT_TILE+(u&31))+3]>0);
      }
      assert.equal(cloud.draw(1150,STAGE_HALF,()=>{}),0);
    }
  }
});
