import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { WebSocket } from 'ws';

// Use the shipped Origin geometry and stones.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { STAGE, STAGE_HALF, CFG, roofBoxes, spawn, PROTOCOL, SCHEME_IDLE, HZ } = await import('../world.mjs');
const { MovementInput } = await import('../movement-input.mjs');
const { voyage } = await import('../bowl-ship.mjs');
const { nearbyRemote, rcSurface } = await import('../rc-cars.mjs');
const { playingScheme } = await import('../scheme-handoff.mjs');
const { createRaxServer } = await import('../server.mjs');
const { createBowlSoccer, SERVE } = await import('../bowl-soccer.mjs');
const { OBBY_BUTTON, FIRE_BUTTON } = await import('../obby.mjs');
const { FLOWER_BUTTON, HEADS_BUTTON, facesStone, stoneEnabled } = await import('../bank-stone.mjs');
const { RACK, ROCKET_BUTTON } = await import('../raxette.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');
const { flowerStone, headsStone, rocketStone, stonePlane } = await import('../stone-plug.mjs');
const { skinOf, SKIN_FLOATS } = await import('../skin.mjs');
const { stoneCover } = await import('../soccer-panels.mjs');
const { obbyStones } = await import('../obby-stones.mjs');
const { saberRack } = await import('../saber-model.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const stones = { soccer: SERVE, flower: FLOWER_BUTTON, obby: OBBY_BUTTON, saber: RACK, 'flying-heads': HEADS_BUTTON, rocket: ROCKET_BUTTON };
const games = Object.keys(stones);
test('all game stones face the approaching player, including on a slope', () => {
  for (const stone of Object.values(stones)) {
    const p = { x:stone.x*.8, z:stone.z*.8 };
    const angle = Math.atan2(stone.x-p.x,stone.z-p.z);
    const look = degrees => {
      const yaw = angle + degrees*Math.PI/180;
      return { x:Math.sin(yaw)*.5, y:-Math.sqrt(.75), z:Math.cos(yaw)*.5 };
    };
    assert.equal(facesStone(p, stone, look(0)), true);
    assert.equal(facesStone(p, stone, look(69)), true);
    assert.equal(facesStone(p, stone, look(71)), false);
    assert.equal(facesStone(p, stone, look(180)), false);
    assert.equal(facesStone(p, stone, null), false);
    assert.equal(facesStone(stone, stone, look(180)), true);
  }
});

function place(m, seat, stone) {
  const button = stones[stone], scale = 1 - 2.65 / Math.hypot(button.x, button.z);
  const x = button.x * scale, z = button.z * scale;
  Object.assign(m.seats[seat].player, {x, z, y: CFG.eyeHeight + bowlHeight(x, z, STAGE_HALF),
    vx:0, vy:0, vz:0, onGround:true, skyEntry:false, alive:true});
}
function court(enableRC=false) {
  const m = new Match();
  m.enableRC = enableRC;
  m.half = STAGE_HALF;
  m.now = () => Date.UTC(2026,11,13);
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  m.setStageScheme('practice');
  m.bowlBall = createBowlSoccer(m);
  for (const stone of games) place(m, m.join(), stone);
  return m;
}
// Inspect each game separately so a display priority cannot hide an overlap.
function running(m) {
  return [m.obby && 'obby', m.flower && 'flower', m.duel.holders.some(x => x != null) && m.duel.kind,
    m.bowlBall.active && 'soccer', m.training && 'training', m.waves && 'flying-heads'].filter(Boolean);
}
function* orders(keys) {
  if (!keys.length) yield [];
  for (const a of keys) for (const rest of orders(keys.filter(x => x !== a))) yield [a, ...rest];
}

function drive(m,seat) {
  const car=m.rc.cars[0], course=voyage(m.now()/1000,m.focusedBowl);
  Object.assign(m.seats[seat].player,{x:car.rx,z:car.rz,skyEntry:false,
    y:rcSurface(course,car.rx,car.rz)+CFG.eyeHeight});
  assert.ok(m.remoteControl(seat,'take',0,m.bowlTurn));
  assert.ok(m.remoteControl(seat,'drive',0,m.bowlTurn));
  return car;
}
const throttle=(seq,bowlTurn)=>({seq,bowlTurn,rcDrive:true,fwd:1,right:0,yaw:0,pitch:0,buttons:3,jumpPressed:true});

test('the open RC handset leaves all sixteen arrivals clear for other actions',()=>{
  const m=court(true), course=voyage(m.now()/1000);
  assert.equal(m.snapshot().rc.cars.length,1);
  for(let seat=0;seat<16;seat++) {
    const p=spawn(seat,1,STAGE_HALF);
    assert.ok(p.alive);
    assert.equal(nearbyRemote(m.rc.cars,p,course),undefined);
  }
});

test('returning to focus releases a holiday climber and clears the centre',()=>{
  const m=court(), seat=m.join();
  m.setFocusedBowl('holiday');
  Object.assign(m.seats[seat].player,{x:0,z:.8,y:CFG.eyeHeight,skyEntry:false,onGround:true});
  m.input(seat,[{seq:1,fwd:0,right:0,yaw:180,pitch:0,buttons:1,jumpPressed:true}]);
  m.step();
  assert.ok(m.seats[seat].player.pole);
  m.setFocusedBowl(true);
  const p=m.seats[seat].player;
  assert.equal(p.pole,undefined);
  assert.equal(p.poleCooldown,undefined);
  assert.equal(m.snapshot().rc,undefined);
  assert.equal(m.snapshot().trampBowl,undefined);
});

test('guest RC input respects turn changes on both transports',()=>{
  for (const fast of [false,true]) {
    const m=court(true), seat=m.join(), input=new MovementInput();
    m.seats[seat].trial=true;
    const car=drive(m,seat), turn=m.bowlTurn;
    input.receive(m,seat,1,[throttle(1,turn+1)],fast);
    m.step();
    assert.equal(car.charge,1);
    assert.equal(car.cool,0);
    input.receive(m,seat,1,[throttle(2,turn)],fast);
    m.step();
    assert.ok(car.boost && car.air);
    assert.equal(m.seats[seat].last.buttons,0);
    assert.equal(m.seats[seat].last.fwd,0);
  }
});

test('a delayed RC packet cannot cross a mode switch while waiting for a missing sequence',()=>{
  const m=court(true), seat=m.join(), input=new MovementInput();
  const old=drive(m,seat);
  input.receive(m,seat,1,[throttle(2,m.bowlTurn+1)],true);
  m.setFocusedBowl(true);
  assert.equal(old.owner,-1);
  assert.equal(m.seats[seat].player.remote,undefined);
  assert.equal(m.seats[seat].player.rcDrive,undefined);
  assert.equal(m.remoteControl(seat,'take',0,m.bowlTurn),false);
  assert.equal(m.snapshot().rc,undefined);
  m.setFocusedBowl(false);
  const car=drive(m,seat);
  input.receive(m,seat,1,[{...throttle(1,m.bowlTurn),fwd:0,buttons:0}],true);
  m.step();
  m.step();
  assert.equal(m.seats[seat].ack,2);
  assert.equal(car.charge,1);
  assert.equal(car.cool,0);
  // An old packet with no turn cannot steer the replacement car.
  input.receive(m,seat,1,[throttle(3,undefined)],true);
  m.step();
  assert.equal(car.charge,1);
  input.receive(m,seat,1,[throttle(4,m.bowlTurn)],true);
  m.step();
  assert.ok(car.boost && car.air);
});

test('each stone clears the RC driver and queued jumps, then returns the car on a fresh turn',()=>{
  for (const game of games) {
    const m=court(true), seat=m.join(), driver=m.seats[seat], turn=m.bowlTurn;
    const car=drive(m,seat);
    m.input(seat,[throttle(1,turn)]);
    assert.ok(m.pressStone(game,games.indexOf(game),turn),game);
    assert.equal(driver.player.remote,undefined);
    assert.equal(driver.player.rcDrive,undefined);
    assert.equal(car.owner,-1);
    assert.equal(m.snapshot().rc,undefined);
    assert.equal(m.remoteControl(seat,'take',0,turn),false);
    m.step();
    assert.equal(driver.last.buttons,0);
    assert.equal(driver.last.fwd,0);
    m.bowlBall.reset();
    m.setStageScheme('practice',null,true);
    assert.equal(m.snapshot().rc.cars.length,1);
    assert.equal(m.bowlTurn,turn+1);
    assert.equal(m.remoteControl(seat,'take',0,turn),false);
    drive(m,seat);
  }
});

test('all 720 same-tick orders admit exactly the first eligible game, including duplicate requests', () => {
  let tried = 0;
  for (const order of orders(games)) {
    const m = court(), [first] = order;
    assert.equal(m.pressStone(first, games.indexOf(order[1]), 0), false, 'out of reach');
    assert.equal(m.bowlScheme, null);
    for (const stone of order) {
      const seat = games.indexOf(stone);
      assert.equal(m.pressStone(stone, seat, 0), stone === first);
      assert.equal(m.pressStone(stone, seat, 0), false);
      assert.deepEqual(running(m), [first]);
    }
    assert.equal(m.tick, 0);
    const state = m.snapshot();
    assert.equal(state.bowlScheme, first);
    assert.deepEqual(games.filter(game => stoneEnabled(state.bowlScheme, game)), [first]);
    m.mayTrain = () => true;
    assert.equal(m.startTraining(1, {}, 'test'), false);
    assert.deepEqual(running(m), [first]);
    tried++;
  }
  assert.equal(tried, 720);
});

test('the head stone starts a shared countdown, ignores repeat presses and releases the court on defeat', () => {
  const m = court(), game = 'flying-heads', seat = games.indexOf(game);
  const s = m.seats[seat];
  for (const changes of [{alive:false}, {skyEntry:true}, {frozen:true}, {seaTicks:1}, {y:20}]) {
    const before = {...s.player};
    Object.assign(s.player, changes);
    assert.equal(m.pressStone(game, seat, 0), false);
    s.player = before;
  }
  s.trial = true;
  assert.equal(m.pressStone(game, seat, 0), false);
  s.trial = false;
  s.grab = 'chalk';
  assert.equal(m.pressStone(game, seat, 0), false);
  delete s.grab;
  m.items.set('chalk', {id:'chalk',kind:'chalk',holder:seat});
  assert.equal(m.pressStone(game, seat, 0), false);
  m.items.delete('chalk');
  assert.ok(m.pressStone(game, seat, 0));
  assert.equal(m.snapshot().schemeStartTick, 3 * HZ);
  assert.ok(playingScheme(m));
  for (let i=0; i<3*HZ-1; i++) m.step();
  assert.equal(m.wave, 0);
  assert.equal(m.pressStone(game, seat, 0), false);
  m.step();
  assert.equal(m.wave, 1);
  assert.equal(m.heads[0].kind || 'head',m.headsRound.lineup[0]);
  assert.ok(m.heads[0].y > 8 && m.heads[0].vy < 0);
  for (const p of m.seats) if (p) m.damage(p.player.seat, 150, -1);
  m.step();
  assert.equal(m.stageScheme, 'practice');
  assert.equal(m.snapshot().headsRound.result,'lost');
  assert.equal(m.snapshot().bowlTurn, 1);
  assert.deepEqual(running(m), []);
  place(m, seat, game);
  assert.equal(m.pressStone(game, seat, 0), false);
  assert.ok(m.pressStone(game, seat, 1));
});

test('a lone saber reserves the rack, releasing it invalidates stale presses, and the next seat can join', () => {
  const m = court();
  assert.ok(m.pressStone('saber', 3, 0));
  assert.equal(m.duel.startedAt, null);
  assert.equal(m.pressFlower(1), false);
  assert.equal(m.pressObby(2), false);
  assert.equal(m.bowlBall.open(m.seats[0].player), false);
  m.duel.use(m, m.seats[3].player, {drop:true});
  assert.equal(m.pressStone('flower', 1, 0), false);
  assert.deepEqual(running(m), []);
  const state = m.snapshot();
  assert.equal(state.bowlScheme, undefined);
  assert.equal(state.bowlTurn, 1);
  assert.ok(m.pressStone('saber', 3, 1));
  place(m, 0, 'saber');
  assert.ok(m.pressStone('saber', 0, 1));
  assert.equal(m.duel.startedAt, 0);
  assert.deepEqual(running(m), ['saber']);
  m.leave(3);
  assert.ok(m.pressStone('obby', 2, 2));
  assert.equal(m.duel.take(m, 0), false);
  assert.deepEqual(running(m), ['obby']);
});

test('a late teammate joins the existing flower and the idle court stays free between games', () => {
  const m = court();
  assert.ok(m.pressStone('flower', 1, 0));
  const flower = m.flower, late = m.join();
  place(m, late, 'flower');
  assert.ok(m.pressStone('flower', late, 0));
  assert.equal(m.flower, flower);
  assert.equal(m.held(late)?.kind, 'shoot');
  m.clearFlower();
  assert.equal(m.flower,null);
  assert.ok(m.pressStone('soccer', 0, 1));
  assert.equal(m.bowlBall.panels.phase, 'countdown');
  assert.equal(m.pressStone('obby', 2, 1), false);
  m.bowlBall.restore({...m.bowlBall.checkpoint(), phase:'scored', age:90, scores:[[0,1]]});
  assert.equal(m.pressStone('obby', 2, 1), false);
  m.bowlBall.step();
  assert.equal(m.snapshot().bowlTurn, 2);
  assert.ok(m.pressStone('obby', 2, 2));
  assert.deepEqual(m.bowlBall.panels.scores, [[0,1]]);
  m.obby.until = m.tick + 1;
  m.step();
  assert.equal(m.bowlScheme, null);
  assert.equal(m.snapshot().bowlTurn, 3);
});

test('one flower win returns every loan and blocks stale presses before the next game', () => {
  const m = court();
  assert.ok(m.pressStone('flower', 1, 0));
  for (let i=0; i<HZ; i++) m.step();
  for (const part of m.flowerParts()) for (let i=0; i<part.max; i++)
    m.hitFlower(part, {x:part.x, y:part.y, z:part.z, owner:1}, {x:0,y:0,z:1});
  assert.ok(m.flower.hp.every(hp => !hp));
  assert.deepEqual(m.flower.clearedBy,[1]);
  assert.equal(m.flowerGuns.length,0);
  for (const seat of games.keys()) assert.equal(m.held(seat),null);
  assert.equal(playingScheme(m), false);
  assert.equal(m.pressStone('flower', 1, 0), false);
  assert.equal(m.pressStone('obby', 2, 0), false);
  for (let i=0; m.flower && i<5*HZ; i++) m.step();
  assert.equal(m.flower,null);
  place(m, 1, 'flower');
  assert.equal(m.pressStone('flower', 1, 0), false);
  place(m, 2, 'obby');
  assert.ok(m.pressStone('obby', 2, 1));
  assert.deepEqual(running(m), ['obby']);
});

test('all six available panels have tinted stone and a fine edge, turning plain gray when locked', () => {
  const texture=27;
  const cover=stoneCover(texture), flower=flowerStone(texture), heads=headsStone(texture), rocket=rocketStone(texture), rack=saberRack(texture), pads=obbyStones(texture);
  for (const [site,render] of [
    [SERVE, (draw,on) => cover(draw,null,null,on)],
    [FLOWER_BUTTON, (draw,on) => flower(draw,null,0,on)],
    [HEADS_BUTTON, (draw,on) => heads(draw,on,false,false)],
    [RACK, (draw,on) => rack(draw,null,on)],
    [ROCKET_BUTTON, (draw,on) => rocket(draw,null,on)],
    [OBBY_BUTTON, (draw,on) => pads(draw,null,0,true,null,null,null,null,null,on)],
  ]) {
    const meshes = on => { const result=[]; render(m=>result.push(m),on); return result; };
    const marked=meshes(true), plain=meshes(false);
    assert.equal(plain.length,1);
    const [base]=plain;
    assert.equal(base.length,site.edge.length*18,'only the unmarked face remains');
    for (let i=0;i<base.length;i+=6) {
      assert.deepEqual(marked[0].subarray(i,i+3),base.subarray(i,i+3));
      assert.equal(base[i+3],base[i+4]);
      assert.equal(base[i+4],base[i+5]);
      assert.ok(marked[0][i+4]-marked[0][i+3]>.06);
      assert.ok(marked[0][i+4]-marked[0][i+3]<.14);
    }
    assert.deepEqual(skinOf(marked[0]).subarray(0,skinOf(base).length),skinOf(base));
    assert.equal(meshes(false)[0],base);
    const again=meshes(true), {local}=stonePlane(site);
    const faceDepth=local(base.subarray(0,3))[2];
    let markVertices=0, trimLight=0, trimDark=0;
    for (const [j,mesh] of marked.entries()) {
      assert.equal(again[j],mesh);
      const skin=skinOf(mesh);
      assert.equal(skin.length,mesh.length/18*SKIN_FLOATS);
      for (let i=0;i<skin.length;i+=SKIN_FLOATS) assert.equal(skin[i],texture);
      for (let i=0;i<mesh.length;i+=6) {
        const ink=mesh[i+3], depth=local(mesh.subarray(i,i+3))[2];
        assert.ok(Math.abs(ink-base[3])<.23,'no bright trim or deep shadow');
        if (j===0 && i<base.length) {
          assert.ok(Math.abs(depth-faceDepth)<1e-5);
        } else {
          assert.ok(depth>faceDepth && depth-faceDepth<.006,'flat ink just above the face');
          if (depth-faceDepth<.003) {
            if (ink>base[3]+.1) trimLight++;
            if (ink<base[3]-.1) trimDark++;
            continue;
          }
          assert.ok(ink<base[3]-.05,'a faint mark remains up close');
          assert.equal(ink,mesh[i+4]);
          assert.equal(ink,mesh[i+5]);
          markVertices++;
        }
      }
    }
    assert.ok(trimLight && trimDark,'the seam has contrast on both sides of the bowl');
    assert.ok(markVertices>0);
  }
});

test('six simultaneous primary sockets cannot start competing games or revive a stale turn', {timeout:10000}, async t => {
  const app = createRaxServer({oneRoom:true, guests:true, movementRTC:true, listHandles:async()=>[]});
  const clients = [];
  t.after(async () => {
    for (const ws of clients) ws.terminate();
    await app.close();
  });
  await app.ready;
  app.clock.stepping(true);
  app.server.listen(0,'127.0.0.1');
  await once(app.server, 'listening');
  const url = `ws://127.0.0.1:${app.server.address().port}/play?room=${STAGE}&protocol=${PROTOCOL}`;
  await Promise.all(games.map(async game => {
    const ws = new WebSocket(url);
    clients.push(ws);
    ws.on('message', raw => {
      const p = JSON.parse(raw);
      if (p.type === 'welcome') { ws.game = game; ws.seat = p.seat; ws.epoch = p.movementEpoch; ws.emit('joined'); }
      if (p.type === 'pong') ws.emit('done');
    });
    await once(ws, 'joined');
  }));
  const m = app.rooms.get(STAGE).match;
  for (const ws of clients) {
    assert.ok(ws.seat >= 0);
    place(m, ws.seat, ws.game);
  }
  const race = async (turn, oldSeat = false) => Promise.all(clients.map(async ws => {
    const done = once(ws, 'done');
    for (let i=0; i<6; i++) ws.send(JSON.stringify({
      type:ws.game+'-open', in:STAGE, epoch:ws.epoch + Number(oldSeat), bowlTurn:turn,
    }));
    ws.send(JSON.stringify({type:'ping', at:0}));
    await done;
  }));
  await race(0,true);
  assert.deepEqual(running(m), []);
  for (let turn = 0; turn < 12; turn++) {
    for (const ws of clients) place(m, ws.seat, ws.game);
    if (turn) {
      await race(turn - 1);
      assert.deepEqual(running(m), []);
    }
    await race(turn);
    assert.equal(running(m).length, 1);
    const [winner] = running(m);
    assert.equal(m.snapshot().bowlScheme, winner);
    if (winner === 'saber' || winner === 'rocket') m.duel.reset();
    if (winner === 'flower') m.clearFlower();
    if (winner === 'obby') m.obby = null;
    if (winner === 'soccer') m.bowlBall.restore({...m.bowlBall.checkpoint(),phase:'ready'});
    if (winner === 'flying-heads') m.resetWaves();
    clients.push(clients.shift());
  }
});

test('unattended sabers return to the rack, while joining and a legal strike renew the turn', () => {
  const m = court();
  assert.ok(m.pressStone('saber', 3, 0));
  m.tick = SCHEME_IDLE - 1;
  m.duel.step(m);
  assert.equal(m.bowlScheme, 'saber');
  m.tick++;
  m.duel.step(m);
  assert.equal(m.bowlScheme, null);
  assert.ok(m.pressStone('saber', 3, 1));
  m.tick += SCHEME_IDLE - 1;
  place(m, 0, 'saber');
  assert.ok(m.pressStone('saber', 0, 1));
  m.tick += SCHEME_IDLE - 1;
  m.duel.step(m);
  assert.equal(m.bowlScheme, 'saber');
  m.duel.use(m, m.seats[3].player, {use:true});
  assert.equal(m.duel.lastAction, m.tick);
  m.tick += SCHEME_IDLE - 1;
  m.duel.step(m);
  assert.equal(m.bowlScheme, 'saber');
  m.tick++;
  m.duel.step(m);
  assert.equal(m.duel.snapshot(), null);
  assert.ok(m.pressStone('flower', 1, 2));
});

test('a real kick at the idle deadline keeps play alive, then a quiet ball parks without a goal', () => {
  const m = court(), game = m.bowlBall;
  const saved = {...game.checkpoint(), phase:'play', opening:1, cleared:true,
    age:SCHEME_IDLE-1, idle:SCHEME_IDLE-1, scores:[[0,3]],
    ball:{x:-9,y:.34,z:SERVE.z,vx:0,vy:0,vz:0}};
  game.restore(saved);
  assert.equal(m.snapshot().bowlScheme, 'soccer');
  m.ballBodies = () => [{seat:0,x:-8,y:CFG.eyeHeight,z:SERVE.z,life:1,
    kickSteps:[{life:1,x:-8.45,y:CFG.eyeHeight,z:SERVE.z,vx:-6,vz:0},{}]}];
  game.step();
  assert.ok(game.kicked);
  assert.equal(game.flight().idle, 0);
  assert.equal(m.bowlScheme, 'soccer');
  m.ballBodies = () => [];
  game.restore(saved);
  game.step();
  assert.equal(game.active, false);
  assert.equal(game.panels.phase,'ready');
  assert.deepEqual(game.panels.scores,[[0,3]]);
  assert.ok(m.pressStone('obby', 2, 1));
});

test('focused-bowl interrupts each game in place and rejects stale presses after reopening', () => {
  for (const game of games) {
    const m = court(), seat = games.indexOf(game);
    assert.ok(m.pressStone(game, seat, m.bowlTurn),game);
    if (game === 'saber' || game === 'rocket') {
      place(m,0,game);
      assert.ok(m.pressStone(game,0,m.bowlTurn));
    }
    const visit = m.seats[seat], {x,z} = visit.player, turn = m.bowlTurn;
    m.setFocusedBowl(true);
    assert.equal(m.bowlTurn,turn+1);
    m.setFocusedBowl(true);
    assert.equal(m.bowlTurn,turn+1);
    assert.equal(m.seats[seat],visit);
    assert.deepEqual([visit.player.x, visit.player.z],[x,z]);
    assert.deepEqual(running(m),[]);
    assert.equal(playingScheme(m),false);
    const state = m.snapshot();
    assert.equal(state.bowlMode,'focused-bowl');
    assert.equal(state.bowlScheme,undefined);
    assert.equal(state.trampoline,undefined);
    assert.deepEqual(state.items,[]);
    for (const other of games) {
      place(m,seat,other);
      assert.equal(m.pressStone(other,seat,m.bowlTurn),false);
      assert.equal(m.pressStone(other,seat),false);
    }
    m.mayTrain = () => true;
    assert.equal(m.startTraining(seat,{},'test'),false);
    m.setStageScheme('flying-heads');
    assert.equal(m.stageScheme,'practice');
    place(m,seat,'soccer');
    assert.equal(m.bowlBall.open(visit.player),false);
    m.bowlBall.reset();
    assert.equal(m.trampoline,null);
    m.step();
    assert.deepEqual(running(m),[]);
    m.setFocusedBowl(false);
    assert.equal(m.snapshot().bowlMode,undefined);
    assert.ok(m.trampoline);
    place(m,seat,game);
    assert.equal(m.pressStone(game,seat,turn),false);
    assert.equal(m.pressStone(game,seat,turn+1),false);
    assert.ok(m.pressStone(game,seat,turn+2),game);
  }
});

test('focus closes Sad Campfire and clears the torch and the player’s foothold', () => {
  const m = court(), p = m.seats[0].player;
  Object.assign(p, {x:10*Math.sin(FIRE_BUTTON.bearing),z:10*Math.cos(FIRE_BUTTON.bearing)});
  assert.ok(m.pressStone('obby',0,m.bowlTurn));
  assert.equal(m.obby.song,'fire');
  m.lightTorch(0);
  assert.equal(m.held(0)?.kind,'torch');
  p.obbyRide = [1,0];
  m.setFocusedBowl(true);
  assert.equal(m.obby,null);
  assert.equal(p.obbyRide,undefined);
  assert.equal(m.pressObby(0),false);
  m.lightTorch(0);
  assert.equal(m.takeTorch(0),false);
  assert.deepEqual(m.snapshot().items,[]);
  m.setFocusedBowl(false);
  assert.ok(!m.held(0));
  assert.ok(m.pressStone('obby',0,m.bowlTurn));
  assert.equal(m.obby.song,'fire');
});

test('focus cancels queued activity inputs, rides, tools, wing rewards and future wave deliveries', async () => {
  const {MovementInput} = await import('../movement-input.mjs');
  const m = court(), s = m.seats[0], lane = new MovementInput();
  const input = seq => ({seq, yaw:0, pitch:0, fwd:1, right:0, buttons:1, jumpPressed:true,
    use:true, bike:true, kick:true, punch:1, chalk:{x:1,y:0,z:0}, stageScheme:'flying-heads'});
  m.wristMode = 'pickup';
  m.waveDeliveries = true;
  m.soccer = true;
  m.washAshore(5);
  m.washWrist(1);
  m.popWings();
  m.bikes.push({id:'board',rider:0});
  Object.assign(s.player,{bike:true,monowheel:{},bell:{n:2},wings:2});
  m.input(0,[input(1)]);
  lane.receive(m,0,1,[input(3)],true);
  m.setFocusedBowl(true);
  assert.equal(s.player.bike,false);
  assert.equal(s.player.wings,undefined);
  assert.equal(s.player.bell,undefined);
  assert.equal(m.hasWrist(0),false);
  assert.deepEqual(m.snapshot().items,[]);
  m.washAshore(6);
  m.washWrist(2);
  m.setObjects([{id:'chalk',item:'chalk',x:0,z:0}]);
  assert.equal(m.bikes.length,0);
  assert.deepEqual(m.snapshot().items,[]);
  lane.receive(m,0,1,[input(2)],true);
  lane.receive(m,0,1,[input(5)],true);
  m.setFocusedBowl(false);
  lane.receive(m,0,1,[{...input(4),use:false,bike:false}],true);
  m.input(0,[{...input(6),bowlTurn:0}]);
  assert.deepEqual(s.queue.map(c=>c.seq),[1,2,3,4,5,6]);
  for (const c of s.queue.filter(c=>c.seq!==4)) {
    assert.equal(c.fwd,1);
    assert.equal(c.buttons,1);
    assert.ok(!c.use && !c.bike && !c.kick && !c.punch && !c.chalk && !c.stageScheme);
  }
});
