import test from 'node:test';
import assert from 'node:assert/strict';

// Use the public Origin bowl, as in bowl-ball.test.mjs.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { STAGE, STAGE_HALF, CFG, HZ, roofBoxes, move, eyeHeightOf } = await import('../world.mjs');
const { Match } = await import('../match.mjs');
const { OBBY_BUTTON, STONES, Obby, buttonDepth, stoneRise, settledStones,
  obbyWalls, atObby, obbyStep } = await import('../obby.mjs');
const { SERVE } = await import('../bowl-soccer.mjs');
const { obbyStones } = await import('../obby-stones.mjs');
const { flagstones } = await import('../flagstones.mjs');
const { bankGlass } = await import('../glass.mjs');
const { bowlHeight, BOWL_COURT } = await import('../skate-bowl.mjs');
const { heldControlHints, obbyHint } = await import('../hud.mjs');
const { obbyObjective, schemeDisplay } = await import('../scheme-line.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const dry = Date.UTC(2026,11,13);
const start = {x:10*Math.sin(OBBY_BUTTON.bearing),z:10*Math.cos(OBBY_BUTTON.bearing),y:CFG.eyeHeight,onGround:true};
function origin() {
  const match = new Match();
  match.half = STAGE_HALF;
  match.now = () => dry;
  match.setWalls(roofBoxes(STAGE_HALF,STAGE));
  match.setStageScheme('practice');
  const seat = match.join(), visitor = match.seats[seat];
  Object.assign(visitor.player,start);
  return {match,seat,visitor};
}

test('both moving stones fit their own holes in the same bank', () => {
  const sockets = [SERVE,OBBY_BUTTON];
  const edges = [], before = bankGlass(), after = bankGlass();
  flagstones(STAGE_HALF, (x,z)=>bowlHeight(x,z,STAGE_HALF), {court:BOWL_COURT,
    socket:SERVE,bankFace:before.face});
  flagstones(STAGE_HALF, (x,z)=>bowlHeight(x,z,STAGE_HALF), {court:BOWL_COURT,
    bankFace:after.face,
    socket:sockets.map((p,i)=>({...p,capture:(_,edge)=>{ edges[i]=edge; }}))});
  for (const [i,p] of sockets.entries()) {
    assert.deepEqual(edges[i],p.edge);
    assert.ok(p.edge.length>=6);
  }
  assert.deepEqual(after.mesh(),before.mesh());
  assert.ok(OBBY_BUTTON.x<0);
  assert.ok(OBBY_BUTTON.z>BOWL_COURT);
});

test('only a visitor at the north wall can start a shared climb', () => {
  const {match,seat,visitor} = origin();
  assert.ok(!match.snapshot().obby);
  assert.equal(match.pressObby(-1),false);
  for (const change of [{z:4},{y:9},{alive:false},{skyEntry:true},{frozen:true},{seaTicks:30}]) {
    const player = visitor.player;
    visitor.player = {...player,...change};
    assert.equal(match.pressObby(seat),false);
    visitor.player = player;
  }
  assert.ok(atObby(visitor.player));
  assert.equal(match.pressObby(seat),true);
  const run = match.obby;
  const second = match.join();
  Object.assign(match.seats[second].player,start);
  assert.equal(match.pressObby(second),false);
  assert.equal(match.obby,run);
  assert.deepEqual(match.snapshot().obby.steps,[]);
  match.setStageScheme('flying-heads');
  assert.ok(!match.obby);
  assert.equal(match.pressObby(seat),false);
  match.setStageScheme('practice');
  match.setWalls([]);
  assert.equal(match.pressObby(seat),false);
});

test('visible landings and predicted platforms agree throughout ascent and retreat', () => {
  const start = 71, run = new Obby(start), base = [{slab:true}];
  assert.equal(buttonDepth(run,start),0);
  assert.equal(buttonDepth(run,start+10),1);
  assert.equal(buttonDepth(run,run.until),0);
  let max = 0;
  for (let t=start-1; t<=run.until+1; t++) {
    const n = settledStones(run,t);
    const visible = STONES.filter((_,i)=>stoneRise(run,t,i)===1).length;
    assert.equal(n,visible);
    const walls = obbyWalls(base,run,t);
    assert.equal(walls.length,n+1);
    assert.equal(walls,obbyWalls(base,run,t));
    if (n) assert.equal(walls.at(-1),STONES[n-1].box);
    else assert.equal(walls,base);
    max = Math.max(max,n);
  }
  assert.equal(max,25);
  assert.equal(base.length,1);
});

test('the switch sinks into the bank, each stone rises, and the crystal clears the summit', () => {
  const render = obbyStones(), wire = new Obby(0).snapshot([]);
  const frame = (tick,still=false) => {
    const draws = [];
    render((mesh,...pose)=>draws.push({mesh,pose}),wire,tick,still);
    return draws;
  };
  assert.equal(frame(0).length,1);
  const rising = frame(20);
  assert.equal(rising.length,2);
  const [x,y,z] = rising[0].pose;
  assert.ok(x*OBBY_BUTTON.x+z*OBBY_BUTTON.z>0 && y<0);
  assert.ok(rising[1].pose[1] < STONES[0].y);
  assert.equal(frame(20,true).length,1);
  const settled = frame(400);
  assert.equal(settled.length,STONES.length+2);
  for (const [i,{x,y,z}] of STONES.entries()) {
    assert.deepEqual(settled[i+1].pose,[x,y,z]);
    assert.ok(settled[i+1].mesh.every(Number.isFinite));
  }
  wire.summitAt=401;
  wire.steps=[[0,STONES.length]];
  assert.ok(frame(402).length>settled.length);
  assert.equal(frame(402,true).length,STONES.length+1);
  assert.equal(frame(401+2*HZ).length,STONES.length+1);
  wire.steps=[];
  assert.equal(frame(401+3*HZ).length,settled.length);
});

test('real movement commands and prediction agree on every jump from the button to the summit', () => {
  const {match,seat,visitor} = origin();
  match.pressObby(seat);
  const run = match.obby;
  let seq = 0;
  const wire = match.snapshot().obby;
  const advance = cmd => {
    const walls = obbyWalls(match.wallsWhole,wire,match.tick+1);
    const predicted = move(visitor.player,cmd,[],match.tick/HZ,walls,false,null,STAGE_HALF,null,null,dry/1000);
    match.input(seat,[{...cmd,seq:++seq}]);
    match.step();
    assert.equal(visitor.ack,seq);
    const p=visitor.player;
    assert.ok(Math.hypot(p.x-predicted.x,p.y-predicted.y,p.z-predicted.z)<.001);
  };
  for (let t=0;t<HZ;t++) advance({yaw:0,pitch:0,fwd:0,right:0,buttons:0});
  for (const [i,target] of STONES.entries()) {
    const p = visitor.player;
    const yaw = Math.atan2(target.x-p.x,target.z-p.z)*180/Math.PI;
    // Press forward just before the jump, release on landing, then aim.
    const takeoff = i ? 3 : 1;
    for (let t=0;t<HZ;t++) {
      advance({yaw,pitch:0,fwd:1,right:0,buttons:t===takeoff?1:0});
      if (t>takeoff && visitor.player.onGround) break;
    }
    for (let t=0;t<21;t++) advance({yaw,pitch:0,fwd:0,right:0,buttons:0});
    assert.ok(visitor.player.onGround,'landed on '+(i+1));
    assert.ok(Math.abs(visitor.player.y-eyeHeightOf(visitor.player)-target.y)<.01);
    assert.equal(obbyStep(match.snapshot().obby,seat),i+1);
  }
  assert.equal(STONES.at(-1).summit,true);
  const won = run.summitAt;
  assert.ok(won > run.startedAt);
  advance({yaw:0,pitch:0,fwd:0,right:0,buttons:0});
  assert.equal(run.summitAt,won);
});

test('a jumper can pass up through a stone, while a sky entry falls past it', () => {
  const {match,seat,visitor} = origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const {x,y,z} = STONES[0];
  const step = (p,buttons=0) => move(p,{yaw:0,pitch:0,fwd:0,right:0,buttons},
    [],0,match.walls,false,null,STAGE_HALF,null,null,dry/1000);
  const floor = bowlHeight(x,z,STAGE_HALF);
  let p={...visitor.player,x,y:floor+CFG.eyeHeight,z};
  let top=0;
  for (let t=0;t<HZ;t++) {
    p=step(p,t===0?1:0);
    top=Math.max(top,p.y-eyeHeightOf(p));
  }
  assert.ok(top>y);
  assert.ok(p.onGround && Math.abs(p.y-eyeHeightOf(p)-y)<.01);
  const arriving = step({...p,y:y+CFG.eyeHeight+.04,skyEntry:true,vy:-7,onGround:false});
  assert.ok(arriving.y-eyeHeightOf(arriving)<y && !arriving.onGround);
});

test('climbers keep their own step in air, extend the course and leave it to reset', () => {
  const {match,seat,visitor} = origin();
  const other = match.join();
  match.pressObby(seat);
  const run = match.obby, expiry = run.until;
  match.tick = expiry-5*HZ;
  for (const [i,s] of [visitor,match.seats[other]].entries()) {
    const {x,y,z} = STONES[i+2];
    Object.assign(s.player,{x,y:y+CFG.eyeHeight,z,onGround:true});
  }
  run.step(match);
  assert.ok(run.until>expiry);
  assert.deepEqual(match.snapshot().obby.steps,[[seat,3],[other,4]]);
  visitor.player.onGround=false;
  run.step(match);
  assert.equal(obbyStep(match.snapshot().obby,seat),3);
  Object.assign(visitor.player,start);
  run.step(match);
  assert.deepEqual(match.snapshot().obby.steps,[[other,4]]);
  match.leave(other);
  assert.equal(match.join(),other);
  assert.equal(obbyStep(match.snapshot().obby,other),0);
  match.tick=run.until-1;
  match.step();
  assert.ok(!match.snapshot().obby);
  assert.ok(!match.walls.some(b=>b.obby));
  assert.equal(match.pressObby(seat),true);
});

test('the wall action switches between raise and serve, the obby has no countdown', () => {
  assert.match(obbyHint('keys'),/\{F\}/);
  assert.match(obbyHint('touch'),/Tap/);
  assert.match(obbyHint('pad'),/RT/);
  const state = {};
  const hints = context => heldControlHints(state,1,'pad',['RT'],context).map(r=>r.action);
  assert.deepEqual(hints({obby:true}),['raise']);
  assert.deepEqual(hints({soccer:true}),['serve']);
  const wire = {steps:[[0,25],[1,1]]}, p = {alive:true,x:0,z:0,y:CFG.eyeHeight};
  assert.equal(obbyObjective(wire,2,p),null);
  assert.equal(obbyObjective(wire,2,{...p,...start}).progress,'0/25');
  assert.equal(obbyObjective(wire,1,p).progress,'1/25');
  const objective = obbyObjective(wire,0,p);
  assert.ok(objective.won && objective.action==='Summit');
  const display = schemeDisplay({...objective,width:400,height:100,unit:1});
  assert.ok(!display.digit);
  assert.equal(display.theme.icon,'spiral');
});
