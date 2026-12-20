import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import WebSocket from 'ws';

const dry = Date.UTC(2026,11,13);
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { createBowlSoccer, SERVE, GOAL, insideSocket, atServe } = await import('../bowl-soccer.mjs');
const { BALL, createBowlBall, ballAt } = await import('../ball.mjs');
const { SEA_PERIOD, WASH_AT, WASH_END } = await import('../bowl-ship.mjs');
const { CFG, HZ, STAGE, STAGE_HALF, move, slabOf, spawn } = await import('../world.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');
const { createRaxServer } = await import('../server.mjs');
const { originQuery } = await import('../spectator-state.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

test('a kick climbs the bank, rolls back and floats through a wash', () => {
  let time = 0, players = [{x:2.5,y:CFG.eyeHeight,z:-4,vx:9,vz:0}];
  const sim = createBowlBall({now:()=>dry+time, ballBodies:()=>players});
  const b = sim.ball;
  sim.step();
  assert.ok(sim.kicked && b.vy > 0);
  players = [];
  let bank = false;
  for (let i=0; i<1200; i++) {
    sim.step();
    assert.ok(Math.hypot(b.x,b.z) <= STAGE_HALF - BALL.r + 1e-6);
    const h = bowlHeight(b.x,b.z,STAGE_HALF);
    assert.ok(b.y >= h + BALL.r - 1e-6);
    if (h > .1) bank = true;
  }
  assert.ok(bank && sim.still());
  time = 13000;
  sim.step();
  assert.ok(b.y > 2);
  time = 0;
  for (let i=0; i<240; i++) sim.step();
  assert.ok(sim.still());
});

test('resuming a serve preserves the countdown, hatch travel and launch velocity', () => {
  const run = tick => ({tick,seats:[],ballBodies:()=>[],now:()=>dry});
  const room = run(900);
  const game = createBowlSoccer(room);
  assert.equal(game.flight(),null);
  assert.ok(game.open({x:-10.2,y:CFG.eyeHeight,z:SERVE.z,alive:true}));
  for (const i of [HZ,3*HZ+2,4*HZ]) {
    while (room.tick-900 < i) { room.tick++; game.step(); }
    const saved = game.flight();
    const other = run(0), copy = createBowlSoccer(other);
    copy.resume({...saved,x:NaN});
    assert.equal(copy.panels.phase,'ready');
    copy.resume(JSON.parse(JSON.stringify(saved)));
    assert.deepEqual(copy.flight(),saved);
    assert.equal(copy.panels.serve,game.panels.serve);
    assert.equal(copy.panels.cue,undefined);
    // The new room starts counting at zero.
    assert.equal(other.tick-copy.panels.startedAt,i);
    other.tick++; room.tick++;
    game.step(); copy.step();
    assert.deepEqual(copy.ball,game.ball);
    assert.equal(copy.panels.phase,game.panels.phase);
  }
});

test('an empty room and a server restart keep the same ball, never a former kicker', {timeout:12000}, async t => {
  const stateDir = await mkdtemp(join(tmpdir(),'raxball-'));
  let app, ws;
  async function start() {
    app = createRaxServer({guests:true,stateDir,listHandles:async()=>[]});
    await app.ready;
    app.server.listen(0,'127.0.0.1');
    await once(app.server,'listening');
  }
  function joinBowl() {
    ws = new WebSocket('ws://127.0.0.1:'+app.server.address().port+'/play?'+originQuery);
    return new Promise((resolve,reject)=>{
      ws.on('error',reject);
      ws.on('message',raw=>{
        const data = JSON.parse(raw);
        if (data.type==='ball') resolve(data);
      });
    });
  }
  t.after(async()=>{
    ws?.close();
    await app?.close();
    await rm(stateDir,{recursive:true});
  });
  await start();
  assert.equal((await joinBowl()).panels.phase,'ready');
  const {match,bowlBall:game}=app.rooms.get(STAGE);
  match.now=()=>dry;
  const seat = match.join();
  assert.ok(game.open({x:-10.2,y:CFG.eyeHeight,z:SERVE.z,alive:true}));
  for(let i=0;i<4*HZ;i++) game.step();
  const painting = game.panels.painting;
  Object.assign(game.ball,{x:3,z:-2,y:BALL.r,vx:0,vy:0,vz:0});
  match.ballBodies=()=>[{seat,x:2.5,z:-2,y:CFG.eyeHeight,vx:3,vz:0}];
  game.step();
  assert.equal(game.panels.lastTouch,seat);
  match.ballBodies=()=>[];
  Object.assign(game.ball,{x:3,z:-2,y:BALL.r,vx:0,vy:0,vz:0});
  const check = b => {
    assert.equal(b.panels.phase,'play');
    assert.equal(b.panels.lastTouch,null);
    assert.deepEqual(b.panels.painting,painting);
    assert.equal(b.panels.cue,undefined);
    assert.equal(b.x,3); assert.equal(b.z,-2);
    assert.ok(Number.isInteger(b.roomTick) && Number.isFinite(b.wash));
  };
  for (const reboot of [false,true]) {
    const closed = once([...app.rooms.get(STAGE).clients.keys()][0],'close');
    ws.close();
    await closed;
    assert.equal(app.rooms.has(STAGE),false);
    if (reboot) { await app.close(); await start(); }
    check(await joinBowl());
  }
});

test('a second push cannot replace the retry needed to play a lost fast kick', {timeout:8000}, async t => {
  const app = createRaxServer({guests:true,listHandles:async()=>[]});
  let ws;
  t.after(async()=>{ ws?.close(); await app.close(); });
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  ws = new WebSocket('ws://127.0.0.1:'+app.server.address().port+'/play?'+originQuery);
  await new Promise((resolve,reject)=>{
    ws.on('error',reject);
    ws.on('message',raw=>{ if (JSON.parse(raw).type==='ball') resolve(); });
  });
  const {clients,match,bowlBall:game} = app.rooms.get(STAGE);
  const [socket] = clients.keys(), seat = match.join();
  match.now = ()=>dry;
  assert.ok(game.open({x:-10.2,y:CFG.eyeHeight,z:SERVE.z,alive:true}));
  for (let i=0;i<4*HZ;i++) game.step();
  Object.assign(game.ball,{x:0,y:BALL.r,z:0,vx:0,vy:0,vz:0});
  const speeds = [4,10];
  match.ballBodies = ()=>speeds.length
    ? [{seat,x:game.ball.x-.6,z:0,y:CFG.eyeHeight,vx:speeds.shift(),vz:0}] : [];
  const packets = [];
  await new Promise(resolve=>{
    socket.movementPeer = {ready:()=>true,close(){},send(text) {
      if (typeof text !== 'string') return;
      const p = JSON.parse(text);
      if (p.ball || p.flight) packets.push(p);
      if (p.flight && !p.flight.panels.cue) resolve();
    }};
  });
  const [first,retry,next] = packets;
  assert.equal(first.ball.panels.cue,'kick');
  assert.deepEqual(retry.flight,first.ball);
  assert.ok(retry.after < first.ball.tick);
  assert.equal(next.after,first.ball.tick+1,'ordinary flight still waits for the second push');
  assert.ok(next.flight.vx>first.ball.vx);
});

test('the court starts empty and stays empty across waves, even on a wrist roll', {timeout:8000}, async () => {
  const app = createRaxServer({guests:true,listHandles:async()=>[]});
  let ws;
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server,'listening');
    ws = new WebSocket('ws://127.0.0.1:' + app.server.address().port + '/play?' + originQuery);
    const b = await new Promise((resolve,reject) => {
      ws.on('error',reject);
      ws.on('message', raw => {
        const msg = JSON.parse(raw);
        if (msg.type === 'ball') resolve(msg);
      });
    });
    assert.ok(b.x < SERVE.x-BALL.r && Math.abs(b.z-SERVE.z) < .001);
    assert.deepEqual(b.panels,{phase:'ready',serve:0,goal:0});
    assert.ok(b.y < SERVE.y);
    const {match} = app.rooms.get(STAGE);
    assert.equal(match.bikes.length,0);
    assert.equal(typeof match.onWaveItems,"function");
    const court = [...match.items.values()].filter(o => Math.hypot(o.x,o.z) <= STAGE_HALF);
    assert.equal(court.length, 0);
    let clock=dry+(WASH_AT-.1)*1000;
    match.now=()=>clock;
    match.lastWash=null;
    match.random=()=>0;
    match.step();
    for (const cycle of [0,1,2,5]) {
      match.bowlPaint.spray(null,{x:0,z:0},0xff0088,42,1);
      const before=match.bowlPaint.revision;
      for (const age of [WASH_AT+.1, WASH_AT+9, WASH_END+1]) {
        clock=dry+(cycle*SEA_PERIOD+age)*1000;
        match.step();
        assert.equal(match.lastWash,cycle);
        assert.deepEqual(match.snapshot().items,[]);
        assert.deepEqual(match.bikes,[]);
        assert.deepEqual(app.store.objects(STAGE).filter(o=>o.item),[]);
      }
      assert.ok(match.bowlPaint.wash.revision>before,'the wave still weathers paint');
    }

    // Exercise the old delivery mechanics explicitly while distribution is paused.
    match.waveDeliveries=true;
    clock=dry+9900;
    match.lastWash=null;
    match.step();
    clock+=200;
    match.step();
    assert.ok(match.bikes.some(b=>b.id==='skateboard-wave-0'));
    const skim = () => match.snapshot().items.find(o=>o.kind==='skimboard');
    assert.equal(skim().id,'skimboard-wave-0');
    assert.ok(match.items.get('bowl-wrist')?.drifting);
    assert.ok(match.waveItems.every(o=>o.item==='spraypaint' || o.noodle)); // (🍝 noodle.mjs)
    const cans = () => [...match.items.values()].filter(o=>o.kind==='spraypaint');
    assert.equal(cans().length,3);
    assert.equal(new Set(cans().map(o=>o.sprayColor)).size,3);
    assert.ok(cans().every(o=>o.drifting));
    const [saved, loose] = cans();
    clock=dry+19000;
    match.step();
    const rider=match.join(), deck=skim();
    assert.ok(deck.y > 2.5);
    Object.assign(match.seats[rider].player,{x:deck.x,y:deck.y+.48,z:deck.z,swimming:true,
      onGround:false,skyEntry:false,vx:0,vy:0,vz:0});
    match.step();
    assert.ok(match.seats[rider].player.boat);
    assert.equal(skim(),undefined);
    match.leave(rider);
    clock=dry+60000;
    for(let i=0;i<HZ;i++) match.step(); // let the floating deck settle after the time jump
    match.step();
    const board=match.bikes.find(b=>b.washed);
    const seat=match.join();
    Object.assign(match.seats[seat].player,{x:board.x,y:board.y,z:board.z,vx:1,vy:0,vz:0,onGround:true,skyEntry:false,swimming:false});
    match.input(seat,[{seq:1,yaw:0,pitch:0,fwd:1,right:0,bike:true,buttons:0}]);
    match.step();
    assert.equal(board.rider,seat);
    assert.equal(match.seats[seat].player.monowheel?.type,'skateboard');
    saved.holder=match.join();
    clock+=SEA_PERIOD*1000;
    match.step();
    assert.equal(match.items.get(saved.id),saved);
    assert.ok(!match.items.has(loose.id));
    assert.equal(cans().length,4);
    assert.equal(new Set(cans().map(o=>o.sprayColor)).size,4);
    assert.equal(skim(),undefined,'unclaimed skimboard washes out with the water');
    clock+=SEA_PERIOD*1000-41000;
    match.step();
    assert.equal(skim().id,'skimboard-wave-2');
    assert.ok(match.waveItems.every(o=>o.item==='spraypaint' || o.noodle)); // (🍝 noodle.mjs)
  } finally {
    ws?.close();
    await app.close();
  }
});

test('swimming the floating ball back into the full pool hatch scores once', () => {
  const walls = [{...slabOf(STAGE_HALF), round:STAGE_HALF, ship:true}];
  const start = dry/1000 + 20;
  let t = start, swimmer;
  const game = createBowlSoccer({now:()=>t*1000, seats:[{}], ballBodies:()=>swimmer ? [swimmer] : []});
  assert.ok(game.open({alive:true,x:SERVE.x,z:SERVE.z,y:3.03,swimming:true}));
  for (let i=0; i<6*HZ; i++) { t+=1/HZ; game.step(); }
  assert.equal(game.panels.phase,'play');
  const b = game.ball;
  assert.ok(b.y > GOAL.y + 1);
  swimmer = {...spawn(0),seat:0,x:b.x+1,z:b.z,y:3.03,swimming:true,onGround:false};
  for (let i=0; i<5*HZ && game.panels.phase==='play'; i++) {
    t+=1/HZ;
    swimmer = move(swimmer,{seq:i,yaw:-90,pitch:0,fwd:1,right:0,buttons:0},
      [],t-start,walls,false,null,STAGE_HALF,null,null,t);
    game.step();
  }
  assert.equal(game.panels.lastTouch,0);
  assert.equal(game.panels.phase,'drop');
  assert.equal(game.panels.winner,0);
  const entry = {...b};
  for (let i=0; i<8; i++) game.step();
  assert.ok(b.y < entry.y && b.x === entry.x, 'dip before passing through the stone');
  for (let i=8; i<HZ; i++) game.step();
  assert.equal(game.panels.phase,'scored');
  assert.deepEqual(game.panels.scores,[[0,1]]);
});

test('a full pool still rejects wide and airborne balls at the hatch', () => {
  const game = createBowlSoccer({now:()=>dry+20000, ballBodies:()=>[]});
  assert.ok(game.open({alive:true,x:SERVE.x,z:SERVE.z,y:3.03,swimming:true}));
  for (let i=0; i<6*HZ; i++) game.step();
  const b = game.ball;
  const water = b.y;
  for (const offset of [-1,1]) {
    Object.assign(b,{x:GOAL.x,y:water,z:GOAL.z+offset,vx:-1,vy:0,vz:0});
    game.step();
    assert.equal(game.panels.phase,'play');
  }
  Object.assign(b,{x:GOAL.x,y:water+.2,z:GOAL.z,vx:-1,vy:0,vz:0});
  game.step();
  assert.equal(game.panels.phase,'play');
});

test('a nearby player releases one ball, a kick up the wall scores and the same stone returns it', () => {
  let bodies = [];
  const game = createBowlSoccer({now:()=>dry, ballBodies:()=>bodies});
  const player = {x:-10.2,z:SERVE.z,y:CFG.eyeHeight,alive:true};
  const b = game.ball;
  assert.equal(game.open({...player,alive:false}),false);
  assert.equal(game.open({...player,y:10}),false);
  assert.equal(game.open({...player,x:-8}),false);
  assert.equal(game.step(),false);
  assert.equal(GOAL,SERVE);
  assert.ok(SERVE.y > 1 && SERVE.y < 1.5);
  assert.ok(SERVE.s > .95, 'the panel faces across the court');
  assert.ok(SERVE.corners.every(([u])=>SERVE.y-SERVE.s*u > .2), 'whole panel above floor');
  assert.equal(atServe({...player,x:SERVE.x,y:CFG.eyeHeight+SERVE.y}),true);
  assert.ok(insideSocket(0,0,BALL.r));
  for (const [x,z] of SERVE.corners) assert.ok(!insideSocket(x,z,BALL.r));
  assert.ok(game.open(player));
  assert.equal(game.open(player),false);
  const cues = [];
  function step() {
    game.step();
    const {cue, phase, goal, serve} = game.panels;
    assert.ok(goal >= 0 && goal <= 1 && serve >= 0 && serve <= 1);
    if (cue) cues.push(cue);
    if (phase !== 'play') assert.equal(ballAt({...b,panels:game.panels}, .05).y, b.y);
  }
  for (let i=0; i<1200; i++) step();
  assert.deepEqual(cues,['open','pop']);
  assert.equal(game.panels.phase,'play');
  assert.equal(game.panels.serve,1);
  assert.equal(game.panels.goal,1);
  assert.equal(b.y,BALL.r);
  assert.ok(b.x > SERVE.x+3);
  assert.equal(game.open(player),false);
  Object.assign(b,{x:GOAL.x,y:GOAL.y+2,z:GOAL.z,vx:9});
  step();
  assert.equal(game.panels.phase,'play');
  // A shot into the adjacent stone must rebound without scoring.
  Object.assign(b,{x:-9,y:BALL.r,z:2,vx:-10,vy:2,vz:0});
  for (let i=0;i<90;i++) {
    step();
    assert.equal(game.panels.phase,'play');
  }
  for (let round=0; round<2; round++) {
    Object.assign(b,{x:-9,y:BALL.r,z:GOAL.z,vx:0,vy:0,vz:0});
    bodies = [{x:b.x+.55,y:CFG.eyeHeight,z:b.z,vx:-6,vz:0}];
    step();
    bodies = [];
    let shut = false;
    for (let i=0; i<180; i++) {
      step();
      if (game.panels.phase === 'scored') {
        assert.equal(game.panels.goal,0);
        assert.ok(b.y < SERVE.y);
        shut = true;
      }
    }
    assert.ok(shut);
    assert.deepEqual(cues.splice(-3),['kick','net','goal']);
    for (let i=0;i<600;i++) assert.equal(game.step(),false);
    assert.deepEqual(game.panels,{phase:'ready',serve:0,goal:0});
    if (!round) {
      assert.ok(game.open(player));
      for (let i=0;i<240;i++) step();
      assert.equal(game.panels.phase,'play');
    }
  }
});

test('each serve starts a new race and only the final kick wins', () => {
  let bodies = [];
  const seats=[{},{}];
  const game = createBowlSoccer({seats,now:()=>dry, ballBodies:()=>bodies});
  const advance = phase => {
    for (let i=0; i<360 && game.panels.phase !== phase; i++) game.step();
    assert.equal(game.panels.phase, phase);
  };
  const shot = () => Object.assign(game.ball,{x:-9,y:BALL.r,z:GOAL.z,vx:0,vy:0,vz:0});
  const kick = seat => {
    shot();
    bodies = [{seat,x:-8,y:CFG.eyeHeight,z:GOAL.z,life:1,
      kickSteps:[{life:1,x:-8.45,y:CFG.eyeHeight,z:GOAL.z,vx:-6,vz:0},{}]}];
    game.step();
    assert.ok(game.kicked);
    bodies = [];
  };
  assert.ok(game.open({alive:true,x:-10.2,y:CFG.eyeHeight,z:SERVE.z}));
  assert.equal(game.panels.phase,'countdown');
  const firstPrint = game.panels.painting;
  assert.ok(firstPrint.artist.startsWith('@'));
  for(let i=1;i<3*HZ;i++) {
    game.step();
    assert.equal(game.panels.phase,'countdown');
    if (i===1) assert.equal(game.panels.cue,'open');
    if (i>=HZ/4) assert.equal(game.panels.serve,1);
    assert.equal(game.panels.scheme,'soccer');
  }
  game.step();
  assert.equal(game.panels.phase,'pop');
  assert.equal(game.panels.scheme, 'soccer');
  advance('play');
  kick(1);
  assert.equal(game.panels.lastTouch,1);
  kick(0);
  assert.equal(game.panels.lastTouch,0);
  advance('drop');
  assert.deepEqual(game.panels.painting,firstPrint);
  assert.equal(game.panels.winner, 0);
  advance('scored');
  assert.equal(game.panels.winner, 0);
  advance('ready');
  assert.deepEqual(game.panels.scores,[[0,1]]);
  assert.ok(game.open({alive:true,x:-10.2,y:CFG.eyeHeight,z:SERVE.z}));
  advance('pop');
  assert.notEqual(game.panels.painting.code,firstPrint.code);
  assert.equal(game.panels.winner, null);
  advance('play');
  shot();
  Object.assign(game.ball,{vx:-10,vy:2});
  advance('scored');
  assert.equal(game.panels.winner, null);
  assert.deepEqual(game.panels.scores,[[0,1]]);
  for(const replace of [false,true]) {
    advance('ready');
    assert.ok(game.open({alive:true,x:-10.2,y:CFG.eyeHeight,z:SERVE.z}));
    advance('play');
    kick(0);
    if (replace) seats[0]={};
    advance('scored');
    assert.equal(game.panels.winner,replace ? null : 0);
    assert.deepEqual(game.panels.scores,replace ? undefined : [[0,2]]);
  }
});

test('RAX BALL holds its roll at rest and stays visible in moonlight', async () => {
  const {raxBall,rollingBall} = await import('../soccer-panels.mjs');
  const base=raxBall(), roll=rollingBall(base);
  const eye={x:1,y:1,z:1}, lamp={x:0,y:1,z:0};
  const at={x:0,y:0,z:0};
  const moved=roll({...at,vx:1,vz:2},.08,eye,lamp,0).slice();
  assert.notEqual(moved[0],base[0]);
  assert.deepEqual(roll(at,.08,eye,lamp,0),moved);
  for (let n=0;n<moved.length;n+=6) {
    assert.ok(Math.abs(Math.hypot(...moved.subarray(n,n+3))-BALL.r)<.004);
    for(let c=n+3;c<n+6;c++) assert.ok(moved[c]>=base[c]*.44);
  }
});


test('bright rubber and painting highlights never encode a transparency flag', async () => {
  const {raxBall,rollingBall,ballSwatch} = await import('../soccer-panels.mjs');
  const {ballGallery} = await import('../bowl-soccer.mjs');
  const {skinOf} = await import('../skin.mjs');
  for (const {code} of ballGallery) {
    const rgba = new Uint8ClampedArray(12*12*4);
    ballSwatch(code)(rgba,12,12);
    assert.ok(rgba.every((c,i)=>i%4!==3 || c===255));
    assert.ok(new Set(rgba).size>3);
  }
  const shell=raxBall(12), print=raxBall(12,15), roll=rollingBall(shell);
  const eye={x:0,y:1,z:0};
  for (const surface of [shell,print]) {
    const mesh=roll({x:0,y:0,z:0},0,eye,eye,1,surface);
    assert.ok(skinOf(mesh).includes(12));
    if (surface===print) assert.ok(skinOf(mesh).includes(15));
    assert.ok(mesh.every((v,i)=>i%6<3 || v>=0 && v<1.5));
  }
});

test('both hemispheres and every equatorial strip carry the painting', async () => {
  const {raxBall} = await import('../soccer-panels.mjs');
  const {skinOf,SKIN_FLOATS} = await import('../skin.mjs');
  const mesh = raxBall(12,15), skin = skinOf(mesh);
  for (let n=0,o=0;n<mesh.length;n+=18,o+=SKIN_FLOATS) {
    if (Math.hypot(mesh[n],mesh[n+1],mesh[n+2]) > BALL.r+.0001) continue;
    assert.equal(skin[o],15);
    for (let j=1;j<7;j++) assert.ok(skin[o+j]>=-64 && skin[o+j]<=-63);
  }
});

test('Raxball rebounds without held jump and counts landings, not triangular combo points', async () => {
  const { Match } = await import('../match.mjs');
  const match = new Match();
  match.join();
  match.join();
  for (let i=0; i<3*HZ; i++) match.step();
  const game = createBowlSoccer({seats:match.seats, now:()=>dry, ballBodies:()=>[]});
  match.onPlayerBop = game.playerBop;
  const [s, target] = match.seats;
  assert.equal(game.playerBop(s,target),false);
  assert.ok(game.open({alive:true,x:SERVE.x,z:SERVE.z,y:3.03}));
  for (let i=0; i<6*HZ; i++) game.step();
  assert.equal(game.panels.phase,'play');
  Object.assign(s.player, {x:target.player.x,z:target.player.z,y:target.player.y+1.9,vy:-3,onGround:false});
  let contacts = 0;
  for (let i=0; i<3*HZ && contacts<3; i++) {
    for (const seat of [0,1]) match.input(seat,[{seq:match.seats[seat].ack+1,buttons:0,fwd:0,right:0,yaw:0,pitch:0}]);
    match.step();
    const changed = game.step();
    if (game.panels.bop) {
      assert.ok(changed);
      assert.deepEqual(game.panels.bop,{attacker:0,target:1});
      assert.deepEqual(game.panels.bops,[[0,++contacts]]);
    }
  }
  assert.deepEqual([contacts,s.combo,s.pending],[3,3,6]);
  game.step();
  assert.equal(game.panels.bop,undefined);
  assert.equal(game.panels.scores,undefined);
  match.leave(0);
  match.join();
  assert.equal(game.panels.bops,undefined);
});

test('the glass dome turns a high shot back into the bowl', async () => {
  const { bowlDome } = await import('../skate-bowl.mjs');
  const { raxballFrame, domeMesh } = await import('../raxball-effects.mjs');
  const dome = bowlDome(STAGE_HALF), limit = dome.radius - BALL.r;
  // The glass leaves the lip where the marble ends, and stands straight up at its widest.
  assert.ok(Math.abs(Math.hypot(dome.rim, dome.lip - dome.y) - dome.radius) < 1e-9);
  assert.ok(Math.abs(bowlHeight(dome.rim, 0, STAGE_HALF) - dome.lip) < 1e-6);
  const sim = createBowlBall({now:()=>dry, ballBodies:()=>[]});
  const b = Object.assign(sim.ball, {x:0, y:3, z:0, vx:6, vy:30, vz:2});
  let touched = false, peak = 0;
  for (let i=0; i<900; i++) {
    sim.step();
    const far = Math.hypot(b.x, b.y - dome.y, b.z);
    if (b.y > dome.lip) assert.ok(far <= limit + 1e-6);
    if (far > limit - 1e-6 && b.y > dome.y) touched = true;
    peak = Math.max(peak, b.y);
  }
  assert.ok(touched && peak < dome.y + dome.radius && sim.still());
  // It is drawn from the count, whole in play, and lights where the ball meets it.
  const sample = (phase, more = {}) => ({x:0, y:1, z:0, panels:{scheme:'soccer', phase, startedAt:0, ...more}});
  assert.equal(domeMesh(raxballFrame(sample('countdown'), 0, false)), undefined);
  const rising = domeMesh(raxballFrame(sample('countdown'), 40, false));
  const whole = domeMesh(raxballFrame(sample('play'), 600, false));
  assert.ok(rising.length > 0 && whole.length > rising.length - 48*36 && whole.length % 18 === 0);
  assert.ok(whole.every((n, i) => i % 6 !== 3 || n > 1.5));
  const near = {...sample('play'), x:0, y:dome.y + limit - .2, z:0};
  assert.ok(domeMesh(raxballFrame(near, 600, false)).length === whole.length + 20*18);
  assert.equal(domeMesh(raxballFrame(sample('scored', {winner:0, endedAt:600}), 600 + 3*HZ, false)), undefined);
});
