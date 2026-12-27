import test from 'node:test';
import assert from 'node:assert/strict';

const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const {CFG, STAGE, STAGE_HALF, HZ, DT, move, roofBoxes, spawn, eyeHeightOf,
  insideRaxball, domeContact} = await import('../world.mjs');
const {Match} = await import('../match.mjs');
const {createBowlSoccer, SERVE} = await import('../bowl-soccer.mjs');
const {bowlDome, bowlHeight} = await import('../skate-bowl.mjs');
const {WALK} = await import('../bowl-walk.mjs');
const {BOWL_TRAMPOLINE} = await import('../trampoline.mjs');
const {kickoffCircle} = await import('../trampoline-props.mjs');
const {ballObjective} = await import('../scheme-line.mjs');
const {BALL,kickBall} = await import('../ball.mjs');
const {lands} = await import('../bop.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const cap = bowlDome(STAGE_HALF);
const dry = Date.UTC(2026,11,13);
const idle = {buttons:0,yaw:0,pitch:0,fwd:0,right:0};
const radius = p => Math.hypot(p.x,p.z);
const walk = {x:15,z:0,y:WALK.y+CFG.eyeHeight};
const surface = (x,z) => ({x,z,y:bowlHeight(x,z,STAGE_HALF)+CFG.eyeHeight});
function court(n=3,parked) {
  const m = new Match();
  m.half=STAGE_HALF;
  m.now=()=>dry;
  m.setWalls(roofBoxes(STAGE_HALF,STAGE));
  m.setStageScheme('practice');
  m.soccer=true;
  m.bowlBall=createBowlSoccer(m,parked);
  for (let i=0;i<n;i++) m.join();
  Object.assign(m.seats[0].player,surface(-10.2,SERVE.z));
  return m;
}
const serve = m => assert.ok(m.pressStone('soccer',0,m.bowlTurn));

test('the countdown locks living bodies inside, excluding parked, trial, dead and incoming bodies',()=>{
  const m=court(8,i=>i===4);
  const [a,b,c,d,e,f,g,h]=m.seats;
  Object.assign(c.player,walk);
  d.player.alive=false;
  f.trial=true;
  g.player.skyEntry=true;
  h.player.y=cap.y+cap.radius+CFG.eyeHeight+2;
  serve(m);
  const game=m.bowlBall;
  assert.deepEqual(game.panels.players,[0,1]);
  assert.deepEqual(m.ballBodies().map(p=>p.seat),[0,1]);
  for (const visit of [c,e,f,g]) {
    assert.ok(radius(visit.player)>STAGE_HALF);
    assert.equal(visit.player.raxball,false);
  }
  assert.equal(h.player.raxball,false);
  assert.ok(h.player.y>cap.y+cap.radius);
  assert.equal(d.player.raxball,false);
  assert.equal(m.snapshot().players[0].raxball,true);
  const members=m.seats.flatMap((s,i)=>s ? [{seat:i}] : []);
  for (const seat of [0,1,2,-1]) {
    const card=ballObjective(game.panels,members,seat,0);
    assert.deepEqual(card.leaders.map(s=>s.seat),[0,1]);
    assert.equal(card.progress,[0,1].includes(seat) ? 'Playing':'Watching');
  }
  m.handover(1);
  assert.ok(game.playing(b));
  m.leave(1);
  assert.equal(m.join(),1);
  assert.equal(m.seats[1].player.raxball,false);
  assert.deepEqual(game.panels.players,[0]);
  assert.ok(!game.playing(m.seats[1]));
  assert.ok(radius(m.seats[1].player)>STAGE_HALF);
  m.join(true);
  assert.equal(m.seats[8].player.skyEntry,undefined);
  assert.equal(m.seats[8].player.raxball,false);
  for(let i=0;i<4*HZ;i++) game.step();
  Object.assign(c.player,{...surface(0,0),vx:6});
  const near={x:.4,y:BALL.r,z:0,vx:0,vy:0,vz:0};
  assert.ok(!kickBall(near,c.player));
  assert.equal(game.playerBop(a,c),false);
  assert.ok(!lands({...a.player,...surface(0,0),y:c.player.y+1.9,vy:-4,onGround:false},c.player));
  assert.deepEqual(m.ballBodies().map(p=>p.seat),[0]);
  assert.equal(game.panels.bops,undefined);
  game.watch(a);
  assert.equal(a.player.raxball,false);
  assert.deepEqual(game.panels.players,[]);
  for(let i=0;i<3*HZ;i++) game.step();
  assert.ok(!game.active);
  assert.ok(m.seats.every(s=>!s || !('raxball' in s.player)));
});

test('a visit keeps its side at respawn and a planned handoff keeps the roster',()=>{
  const m=court();
  Object.assign(m.seats[2].player,walk);
  serve(m);
  for (const s of m.seats.slice(1,3)) Object.assign(s.player,{alive:false,fell:true,respawnAt:0});
  m.step();
  for(const i of [1,2]) {
    const p=m.seats[i].player;
    assert.ok(p.alive && p.life>1);
    assert.equal(p.raxball,i===1);
    assert.equal(radius(p)<cap.rim,i===1);
  }
  const copy=court();
  copy.bowlBall.restore(JSON.parse(JSON.stringify(m.bowlBall.checkpoint())));
  assert.deepEqual(copy.bowlBall.panels.players,[0,1]);
  assert.ok(radius(copy.seats[2].player)>STAGE_HALF);
  assert.equal(copy.trampoline,null);
  copy.bowlBall.reset();
  assert.ok(copy.trampoline);
  assert.ok(!('raxball' in copy.seats[2].player));
  const loose=court();
  loose.bowlBall.resume(m.bowlBall.flight());
  assert.deepEqual(loose.bowlBall.panels.players,[]);
  assert.equal(loose.trampoline,null);
});

test('the same dome stops a run through either face, a jump into the ceiling and a landing from above',()=>{
  const m=court();
  const r=CFG.playerRadius;
  assert.ok(insideRaxball({...spawn(1),...surface(13.1,0)}));
  assert.ok(!insideRaxball({...spawn(1),...walk}));
  assert.ok(!insideRaxball({...spawn(1),x:0,z:0,y:-4}));
  assert.ok(!insideRaxball({...spawn(1),x:0,z:0,y:cap.y+cap.radius+2}));
  const player={...spawn(1), x:14,z:0,y:cap.y,vx:12,vz:4,vy:0,raxball:true};
  const contact=domeContact(player);
  assert.ok(contact.x<=cap.radius-r+1e-6);
  assert.equal(contact.vx,0);
  assert.equal(contact.vz,4);
  const watcher=domeContact({...player,raxball:false,x:13.5,vx:-18});
  assert.ok(watcher.x>=cap.radius+r-1e-6);
  assert.equal(watcher.vx,0);
  assert.equal(watcher.vz,4);
  for (const inside of [true,false]) {
    let p={...spawn(1),...(inside ? surface(12.8,0) : walk),raxball:inside,vx:inside?36:-36};
    const cmd={...idle,yaw:inside?90:-90,fwd:1};
    for (let i=0;i<120;i++) {
      p=move(p,cmd,[],i*DT,m.walls,false,null,STAGE_HALF,null,m.trampoline,dry/1000+i*DT);
      assert.equal(p.raxball,inside);
      assert.ok(inside ? radius(p)<=cap.radius-r+1e-6 : radius(p)>=cap.radius+r-1e-6);
      assert.ok(Number.isFinite(p.y));
    }
    const up={...spawn(1),x:0,z:0,y:cap.y+cap.radius+(inside?-.32:1.76),
      onGround:false,raxball:inside,vy:inside?22:-22};
    const before=structuredClone(up);
    const bounced=move(up,idle,[],DT,m.walls,false,null,STAGE_HALF);
    assert.deepEqual(up,before);
    assert.ok(inside ? bounced.y+.2<=cap.y+cap.radius+1e-6 :
      bounced.y-eyeHeightOf(bounced)>=cap.y+cap.radius-1e-6);
    assert.equal(bounced.vy,0);
    assert.equal(bounced.onGround,!inside);
  }
});

test('a compressed spring hardens flush at serve and reopens without a stored launch',()=>{
  const m=court(2), game=m.bowlBall, s=m.seats[1], bed=m.trampoline;
  assert.equal(bed.geometry,BOWL_TRAMPOLINE);
  bed.active=true;
  bed.heights[24]=-.37;
  bed.velocities[24]=18;
  Object.assign(s.player,{x:0,z:0,y:CFG.eyeHeight-.37,vy:-2,onGround:true,
    trampoline:{ticks:17,origin:2},trampolineBeat:{phase:'compress',load:1}});
  serve(m);
  assert.equal(s.player.y,CFG.eyeHeight);
  assert.equal(s.player.vy,0);
  assert.ok(!s.player.trampoline && !s.player.trampolineBeat);
  assert.equal(m.trampoline,null);
  assert.equal(m.snapshot().trampoline,undefined);
  assert.equal(m.flight()?.trampoline,undefined);
  for(let i=0;i<4*HZ;i++) {
    const predicted=move(s.player,idle,[],(m.tick+1)*DT,m.walls,false,null,STAGE_HALF,undefined,bed,dry/1000);
    game.step();
    m.step();
    assert.ok(s.player.raxball);
    assert.equal(s.player.y,predicted.y);
    assert.ok(Math.abs(s.player.y-CFG.eyeHeight)<.001);
    assert.equal(s.player.trampoline,undefined);
  }
  assert.equal(game.panels.phase,'play');
  const mark=kickoffCircle();
  assert.ok(mark.length>0 && mark===kickoffCircle());
  for(let i=1;i<mark.length;i+=6) assert.ok(Math.abs(mark[i])<.004);
  game.reset();
  assert.ok(m.trampoline && m.trampoline!==bed && !m.trampoline.active);
  assert.deepEqual(m.snapshot().trampoline,[]);
  assert.ok(!('raxball' in s.player));
  m.step();
  assert.ok(s.player.trampoline);
});

test('the HUD and the local preview cannot kick for a watcher before its next position packet',async()=>{
  const {BowlPlayback}=await import('../raxball-playback.mjs');
  const b={x:0,y:BALL.r,z:0,vx:0,vy:0,vz:0,wash:0,at:0,roomTick:301,
    panels:{scheme:'soccer',phase:'play',startedAt:0,players:[0]}};
  const view=new BowlPlayback();
  view.receive(null,b,0,301,0);
  view.frame(b,0,301);
  const p={...spawn(1),...surface(-.45,0),vx:6};
  assert.ok(!view.touch(b,p,1,0,301));
  assert.ok(!view.touch(b,{...p,raxball:false},0,0,301));
  assert.ok(view.touch(b,p,0,0,301));
});

test('glass, panorama, video and both use the same geometry, clock and translucent panels',async()=>{
  const {domeMesh,raxballFrame}=await import('../raxball-effects.mjs');
  const {skinOf}=await import('../skin.mjs');
  const {stadiumLine}=await import('../raxball-display.mjs');
  const panel={scheme:'soccer',phase:'play',startedAt:0,players:[0,3]};
  const sample={panels:panel,x:0,y:2,z:3,vx:6,vy:0,vz:8};
  const game=raxballFrame(sample,5*HZ,false);
  assert.deepEqual(stadiumLine(game,panel),['0:02','2 PLAYERS','36 KM/H']);
  const result={...panel,phase:'drop',winner:3,endedAt:5*HZ};
  assert.deepEqual(stadiumLine(raxballFrame({...sample,panels:result},6*HZ,false),result),
    ['0:02','GOAL  P4','FINAL']);
  const bare=domeMesh(game);
  for(const [sky,film,band] of [[1,2,true],[null,2,true],[1,null,false],[null,null,true]]) {
    const mesh=domeMesh(game,{sky,film,band});
    assert.deepEqual(mesh,bare);
    const skin=skinOf(mesh);
    if (!sky && !film) {assert.equal(skin,null); continue;}
    let high=0,low=0;
    for(let i=0;i<skin.length;i+=7) {
      if(skin[i]<0) continue;
      const led=skin[i]===2;
      if(led) low++; else high++;
      const mark=led ? -96 : -94;
      for(let j=1;j<=6;j++) assert.ok(skin[i+j]>=mark && skin[i+j]<=mark+1);
      assert.ok(mesh[i/7*18+3]>1.5);
    }
    assert.equal(high,sky ? 48*2*(band?8:14) : 0);
    assert.equal(low,film ? 48*2*6 : 0);
  }
});

test('the broadcast tracks the displayed ball and keeps a heading over the bank',async()=>{
  const {stadiumShot}=await import('../raxball-display.mjs');
  const {Projector}=await import('../project.mjs');
  const camera=new Projector({});
  assert.equal(stadiumShot({pop:-1}).kind,'hatch');
  for (const [pop,kind] of [[0,'ball'],[5,'sideline'],[10,'overhead'],[15,'ball']]) {
    for (const [x,z] of [[0,0],[SERVE.x,SERVE.z],[10.5*Math.cos(-.66),10.5*Math.sin(-.66)],
        [2.3/.45,2.8/.45],[0,13.4]]) {
      const ball={x,z,y:bowlHeight(x,z,STAGE_HALF)+BALL.r};
      const shot=stadiumShot({pop,ball});
      assert.equal(shot.kind,kind);
      assert.equal(shot.aim.x,ball.x);
      assert.equal(shot.aim.z,ball.z);
      assert.ok(shot.eye.y>bowlHeight(shot.eye.x,shot.eye.z,STAGE_HALF));
      camera.replayCamera(shot,2.5,1,false);
      for (const axis of [camera.right,camera.up,camera.forward]) assert.ok(Math.abs(Math.hypot(...axis)-1)<1e-6);
      const centre=camera.project(x,ball.y,z);
      assert.ok(centre && Math.abs(centre.x)<.5 && Math.abs(centre.y)<.5);
    }
  }
});

test('the camera and score have separate UVs and only the live picture flips on WebGL',async()=>{
  const {domeMesh}=await import('../raxball-effects.mjs');
  const {skinOf}=await import('../skin.mjs');
  const game={dome:1};
  const display={sky:1,film:2,camera:3,band:true};
  const normal=skinOf(domeMesh(game,display));
  const flipped=skinOf(domeMesh(game,{...display,flipY:true}));
  const count=[0,0,0,0];
  for (let i=0;i<normal.length;i+=7) {
    const key=normal[i];
    if (key<0) continue;
    count[key]++;
    assert.equal(flipped[i],key);
    for (let v=i+2;v<=i+6;v+=2) {
      assert.equal(normal[v-1],flipped[v-1]);
      if (key===3) assert.ok(Math.abs(normal[v]+flipped[v]+191)<.0001);
      else assert.equal(normal[v],flipped[v]);
      if (key===2) assert.ok(normal[v]+96>.78);
    }
  }
  assert.deepEqual(count,[0,48*2*8,48*2,48*2*5]);
});

test('the moving crest follows the ship bearing over the glass and leaves runoff after it passes',async()=>{
  const {wetDome}=await import('../raxball-effects.mjs');
  const {arrival}=await import('../bowl-ship.mjs');
  const g={dome:1};
  const sample=(age,angle=0)=>wetDome(g,{age,angle});
  assert.equal(sample(3),undefined);
  assert.equal(sample(26),undefined);
  const front=sample(arrival(6));
  assert.ok(front && front[2]>5.7);
  const east=sample(arrival(6),Math.PI/2);
  assert.ok(Math.abs(east[0]-front[2])<.001);
  assert.ok(Math.abs(east[2]+front[0])<.001);
  const drops=sample(12);
  assert.ok(drops?.length>0);
  assert.notDeepEqual(sample(12.1),drops);
  for(const mesh of [front,east,drops]) {
    assert.ok(mesh.every(Number.isFinite));
    for(let i=0;i<mesh.length;i+=6) {
      const r=Math.hypot(mesh[i],mesh[i+1]-cap.y,mesh[i+2]);
      assert.ok(Math.abs(r-cap.radius)<.13);
      assert.ok(mesh[i+1]>=cap.lip-.01);
      assert.ok(mesh[i+3]>1.5);
    }
  }
});

test('the stadium screens keep pace with the display and step down with its detail',async()=>{
  const {stadiumRate,pictureDue}=await import('../raxball-display.mjs');
  assert.deepEqual([0,1,2,3,4].map(level=>stadiumRate(level,false)),[60,60,30,20,10]);
  assert.equal(stadiumRate(0,true),10);
  // Count the pictures over ten seconds of slightly uneven frames.
  const rate=(fps,hz)=>{
    let last=0, count=0;
    for(let i=1;i<=fps*10;i++) {
      const at=i/fps+.001*Math.sin(i*2.4);
      if (pictureDue(at-last,hz)) { last=at; count++; }
    }
    return count/10;
  };
  for (const [fps,hz,want] of [[60,60,60],[120,60,60],[60,30,30],[120,30,30],[60,20,20],[60,10,10],[30,60,30]])
    assert.ok(Math.abs(rate(fps,hz)-want)<1,fps+' fps at '+hz+': '+rate(fps,hz));
});
