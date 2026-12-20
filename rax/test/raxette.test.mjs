import test from 'node:test';
import assert from 'node:assert/strict';

// Use the same bowl geometry as a real Origin seat.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { CFG, HZ, STAGE_HALF, STAGE, SCHEME_LEAD, SCHEME_CELEBRATION, roofBoxes } = await import('../world.mjs');
const { RACK, SABERS, MOVES, GUARD_LAG_TICKS, guardLag, atRack, rackApproach, saberFor, rival, duelState } = await import('../raxette.mjs');
const { dyePort } = await import('../bowl-wash.mjs');
const { saberRack, drawSabers, saberPose } = await import('../saber-model.mjs');
const { DuelPlayback } = await import('../raxette-playback.mjs');
const { duelObjective, schemeDisplay } = await import('../scheme-line.mjs');
const { drawSchemeCard } = await import('../scheme-scroll.mjs');
const { Room } = await import('../room.mjs');
const { command } = await import('../net.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

function court(n=3) {
  const m = new Match();
  m.half = STAGE_HALF;
  m.now = () => Date.UTC(2026,11,13);
  m.setWalls([...roofBoxes(STAGE_HALF,STAGE)]);
  m.setStageScheme('practice');
  for (let i=0; i<n; i++) {
    Object.assign(m.seats[m.join()].player, {...rackApproach(i),y:CFG.eyeHeight,
      onGround:true,skyEntry:false,vx:0,vy:0,vz:0,health:54});
  }
  return m;
}

function step(m,n=1) { while (n-- > 0) m.step(); }
function press(m,seat,extra={}) {
  const s = m.seats[seat];
  m.input(seat,[command({seq:s.ack+1,fwd:0,right:0,use:true,yaw:seat===1 ? 180 : 0,pitch:0,...extra})]);
}
function positions(m,d=1.65) {
  for (let i=0;i<2;i++)
    Object.assign(m.seats[i].player,{x:5,z:2+i*d,y:CFG.eyeHeight,vx:0,vy:0,vz:0,onGround:true,
      sitting:false,yaw:i*180,pitch:0});
}
function duel() {
  const m = court();
  assert.ok(m.duel.take(m,0));
  assert.ok(m.duel.take(m,1));
  step(m,SCHEME_LEAD);
  positions(m);
  return m;
}

test('the rack clears all eight faucet positions and both approaches face the same stone', () => {
  for (let cycle=0;cycle<8;cycle++) {
    const port=dyePort(cycle);
    const clearance=Math.abs(RACK.x*port.z-RACK.z*port.x);
    assert.ok(clearance>4.8);
  }
  const [a,b]=[0,1].map(rackApproach);
  assert.ok(Math.hypot(a.x-b.x,a.z-b.z)<MOVES.slash.reach);
  for (const p of [a,b]) assert.ok(atRack({...p,alive:true,y:CFG.eyeHeight}));
});

test('each hook arms one distinct player in reach on foot or in the pool', () => {
  const m = court(), p = m.seats[0].player;
  assert.equal(m.snapshot().duel,undefined);
  assert.ok(atRack(p));
  assert.ok(atRack({...p,swimming:true,onGround:false,y:3.03}));
  assert.ok(!atRack({...p,swimming:true,onGround:false,y:3.03,seaTicks:50}));
  for (const mod of [{alive:false},{x:1},{skyEntry:true},{y:10},{bike:true},{monowheel:true},{frozen:true}])
    assert.equal(atRack({...p,...mod}),false);
  assert.equal(m.duel.take(m,12),false);
  m.seats[0].grab = 'gun';
  assert.equal(m.duel.take(m,0),false);
  delete m.seats[0].grab;
  assert.ok(m.duel.take(m,0));
  assert.equal(m.duel.take(m,0),false);
  assert.equal(m.duel.take(m,'0'),false);
  assert.equal(m.held(0),SABERS[0]);
  assert.equal(saberFor(m.duel,null),undefined);
  const before = m.snapshot();
  assert.deepEqual(before.duel.holders,[0,null]);
  press(m,0);
  step(m);
  assert.equal(m.duel.startedAt,null);
  assert.equal(m.duel.moves[0],null);
  assert.equal(m.seats[0].player.health,54);
  assert.ok(m.duel.take(m,1));
  assert.deepEqual(before.duel.holders,[0,null], 'a replay frame stays put');
  assert.deepEqual(m.duel.holders,[0,1]);
  assert.equal(m.duel.take(m,2),false);
  assert.equal(rival(m.duel,1),0);
  assert.equal(rival(m.duel,2),null);
  assert.deepEqual(m.seats.slice(0,3).map(s=>s.player.health),[100,100,54]);
  press(m,0,{drop:true});
  press(m,1);
  step(m,SCHEME_LEAD-1);
  assert.deepEqual(m.duel.moves,[null,null]);
  assert.deepEqual(m.duel.holders,[0,1]);
});

test('return, death or departure while waiting restores both hooks without a win', () => {
  for (const action of ['drop','death','leave']) {
    const m = court(1);
    assert.ok(m.duel.take(m,0));
    if (action==='drop') { press(m,0,{drop:true}); step(m); }
    if (action==='death') m.damage(0,100,-1);
    if (action==='leave') m.leave(0);
    assert.equal(m.duel.snapshot(),null);
    assert.equal(m.held(0),null);
    assert.ok(!m.events.some(e=>e.type==='duelWon'));
  }
});

test('a slash needs its contact tick, range, facing and a clear path', () => {
  for (const scenario of ['hit','far','back','wall','high']) {
    const m = duel();
    if (scenario==='far') positions(m,2.5);
    if (scenario==='wall') m.walls.push({xMin:4,xMax:6,yMin:0,yMax:4,zMin:2.7,zMax:2.8});
    if (scenario==='high') m.seats[1].player.y+=2;
    press(m,0,{yaw:scenario==='back' ? 180 : 0});
    step(m,MOVES.slash.contact);
    assert.equal(m.duel.moves[0]?.name,'slash');
    assert.equal(m.seats[1].player.health,100);
    press(m,0,{yaw:scenario==='back' ? 180 : 0});
    step(m,4);
    assert.equal(m.seats[1].player.health,scenario==='hit' ? 76 : 100,scenario);
    if (scenario==='hit') assert.ok(m.seats[1].player.vz>0);
    assert.equal(m.events.filter(e=>e.type==='saberMove').length,1);
  }
});

test('forward thrust reaches farther, jumping cuts down and a parry opens an immediate riposte', () => {
  const m = duel();
  positions(m,2.42);
  press(m,0,{fwd:1});
  step(m,MOVES.thrust.contact+1);
  assert.equal(m.duel.moves[0].name,'thrust');
  assert.equal(m.seats[1].player.health,68);
  step(m,MOVES.thrust.ticks);
  positions(m);
  press(m,1,{buttons:1,jumpPressed:true});
  step(m,MOVES.air.contact+1);
  assert.equal(m.duel.moves[1].name,'air');
  assert.equal(m.seats[0].player.health,62);
  step(m,MOVES.air.ticks);
  positions(m);
  press(m,0);
  press(m,1,{buttons:2});
  step(m,MOVES.slash.contact+1);
  assert.equal(m.events.find(e=>e.type==='saberClash')?.seat,1);
  assert.equal(m.duel.moves[0].name,'recoil');
  assert.equal(m.duel.moves[1],null);
  press(m,1);
  step(m,MOVES.slash.contact+1);
  assert.equal(m.seats[0].player.health,38);
  assert.equal(m.seats[1].player.health,68);
});

test('simultaneous strikes clash without a seat-order advantage', () => {
  const m = duel();
  press(m,1);
  press(m,0);
  step(m,MOVES.slash.contact+1);
  assert.deepEqual(m.duel.moves.map(x=>x.name),['recoil','recoil']);
  assert.equal(m.events.filter(e=>e.type==='saberClash').length,1);
  assert.ok(m.seats.slice(0,2).every(s=>s.player.health===100));
});

// The defender answers what is on their screen, which is the room a trip ago.
test('a guard raised before the blade arrives on the defender\'s screen turns it aside at any ping', () => {
  const contact=MOVES.slash.contact;
  for (const rtt of [0,50,90,400]) {
    const lag=rtt ? Math.min(GUARD_LAG_TICKS,Math.ceil(rtt*HZ/1000)) : 0;
    // `late`: how many ticks after the room's contact tick the guard gets there.
    for (const late of [-3,1,lag,lag+1]) {
      const m=duel(), b=m.seats[1];
      if (rtt) b.link={rtt,jitter:0};
      assert.equal(guardLag(m,1),lag);
      press(m,0);
      for (let n=0; n<=contact+lag+2; n++) {
        if (n===contact+late) press(m,1,{buttons:2});
        step(m);
        // Nothing lands while the room waits out the defender's trip.
        if (n<contact+lag) assert.equal(b.player.health,100,`rtt ${rtt}, guard ${late}, tick ${n}`);
      }
      const inTime=late<=lag;
      assert.equal(b.player.health,inTime ? 100 : 76,`rtt ${rtt}, guard ${late}`);
      assert.equal(m.events.filter(e=>e.type==='saberClash').length,inTime ? 1 : 0,`rtt ${rtt}, guard ${late}`);
      assert.equal(m.events.filter(e=>e.type==='hit').length,inTime ? 0 : 1);
      assert.equal(m.duel.held,null);
    }
  }
});

test('a touch lands once after the hold, and the guard lasts twelve ticks on the defender\'s own clock', () => {
  const contact=MOVES.slash.contact, guard=MOVES.parry.guard;
  for (const rtt of [0,50,90]) {
    const lag=rtt ? Math.ceil(rtt*HZ/1000) : 0;
    // The guard reaches the room `early` ticks before the contact tick.
    for (const early of [guard-lag-1,guard-lag]) {
      const m=duel(), b=m.seats[1];
      if (rtt) b.link={rtt,jitter:0};
      for (let n=Math.min(0,contact-early); n<=contact+lag+2; n++) {
        if (n===contact-early) press(m,1,{buttons:2});
        if (n===0) press(m,0);
        step(m);
      }
      const guarded=early<guard-lag;
      assert.equal(b.player.health,guarded ? 100 : 76,`rtt ${rtt}, guard ${early} ticks ahead`);
      assert.equal(m.events.filter(e=>e.type==='hit').length,guarded ? 0 : 1);
    }
    // Turned away, or dead, the guard does nothing and the hold ends with the duel.
    const m=duel(), b=m.seats[1];
    if (rtt) b.link={rtt,jitter:0};
    press(m,0);
    step(m,contact+1);
    if (lag) {
      assert.equal(m.duel.held?.i,0);
      press(m,1,{buttons:2,yaw:0});
      step(m,lag);
    }
    assert.equal(b.player.health,76,'a guard facing away');
    press(m,0);
    step(m,MOVES.slash.ticks);
    press(m,0);
    step(m,contact+1);
    if (lag) assert.equal(m.duel.held?.i,0);
    m.duel.death(m,1);
    assert.equal(m.duel.held,null);
    assert.equal(m.duel.result?.winner,0);
    step(m,lag+2);
    assert.equal(m.events.filter(e=>e.type==='hit').length,1,'a held touch does not outlive the bout');
  }
});

test('strikes that each fighter saw land first bind, and neither ping wins the exchange', () => {
  const contact=MOVES.slash.contact;
  for (const [rtt,gap,bound] of [[0,0,true],[0,2,false],[60,2,true],[60,4,true],[60,5,false],[400,6,true],[400,7,false]]) {
    for (const first of [0,1]) {
      const m=duel(), second=1-first;
      for (const s of m.seats.slice(0,2)) if (rtt) s.link={rtt,jitter:0};
      press(m,first);
      step(m,gap);
      press(m,second);
      step(m,contact+GUARD_LAG_TICKS+2);
      const health=m.seats.slice(0,2).map(s=>s.player.health);
      assert.equal(m.events.filter(e=>e.type==='saberClash').length,bound ? 1 : 0,`rtt ${rtt}, ${gap} ticks apart`);
      assert.deepEqual(health,bound ? [100,100] : first ? [76,100] : [100,76],`rtt ${rtt}, ${gap} ticks apart, seat ${first} first`);
    }
  }
});

test('a delayed swing follows the displayed rival step through windup, never the client position', () => {
  for (const scenario of ['delayed','no reference','low ping','early dodge','wall','warp','guard','future','old life']) {
    const m=duel(), a=m.seats[0], b=m.seats[1];
    positions(m,1.95);
    a.link={rtt:scenario==='low ping' ? 0 : 90,jitter:0};
    step(m,11);
    if (scenario==='early dodge') b.player.z+=.2;
    step(m);
    // Contact is six steps after the displayed sample, so test the
    // position at the end of that windup, not at the button press.
    const seen=b.moves-MOVES.slash.contact;
    press(m,0,{saberStep:scenario==='no reference' ? undefined : scenario==='future' ? b.moves+50 : seen,
      position:{x:5,y:CFG.eyeHeight,z:4}});
    if (scenario==='guard') press(m,1,{buttons:2});
    for (let n=0; n<=MOVES.slash.contact; n++) {
      if (scenario==='old life' && n===2) b.player.life++;
      if (n) b.player.z+=scenario==='warp' ? .32 : .11;
      step(m);
      if (n===2 && scenario==='wall')
        m.walls.push({xMin:4,xMax:6,yMin:0,yMax:4,zMin:4.21,zMax:4.26});
      if (n<MOVES.slash.contact) assert.equal(b.player.health,100);
    }
    assert.equal(b.player.health,scenario==='delayed' ? 76 : 100,scenario);
    assert.equal(m.events.some(e=>e.type==='saberClash'),scenario==='guard',scenario);
    assert.equal(m.events.filter(e=>e.type==='saberMove' && e.seat===0).length,1);
    assert.ok(b.player.z>4.4,'no rollback of the live body');
  }
});

test('a retreat arriving in one packet gives the same contact as six separate steps', () => {
  for (const batch of [1,3,6]) for (const delay of [0,5]) {
    const m=duel(), b=m.seats[1];
    positions(m,1.91);
    m.seats[0].link={rtt:90,jitter:0};
    const run=(n,fwd)=>m.input(1,Array.from({length:n},(_,j)=>
      ({seq:b.ack+j+1,fwd,right:0,yaw:180,pitch:0})));
    for (let i=0;i<7;i++) {
      run(1,0);
      step(m);
    }
    const start=b.moves;
    press(m,0,{saberStep:start-delay});
    for (let i=1;i<=MOVES.slash.contact;i++) {
      if (i%batch===0) run(batch,-1);
      step(m);
    }
    assert.equal(b.moves,start+6);
    assert.ok(b.player.z>2+MOVES.slash.reach,'the rival moved beyond the blade');
    step(m);
    assert.equal(b.player.health,delay ? 76 : 100,`batch ${batch}, delay ${delay}`);
  }
});

test('saber references stay bounded by the room clock and disappear with the duel', () => {
  const c={seq:1,fwd:0,right:0,yaw:0,pitch:0,use:true};
  for (const saberStep of [-1,2.5,Infinity,NaN,'1',null,Number.MAX_SAFE_INTEGER+1])
    assert.equal(command({...c,saberStep}).saberStep,undefined);
  assert.equal(command({...c,saberStep:2,use:false}).saberStep,undefined);
  assert.equal(command({...c,saberStep:0}).saberStep,0);
  const m=duel(), b=m.seats[1];
  m.seats[0].link={rtt:600,jitter:50};
  const seen=b.moves-20;
  b.player.z=4.4;
  step(m,12);
  press(m,0,{saberStep:seen});
  step(m,MOVES.slash.contact+1);
  assert.equal(b.player.health,100,'no hit against a pose older than the cap');
  assert.ok(!('trail' in m.duel.snapshot()));
  m.duel.leave(1);
  assert.deepEqual(m.duel.trail,[[],[]]);
});

test('a batched strike keeps its exact input and pose when the room confirms past that command',()=>{
  const m=duel(), v=new DuelPlayback();
  press(m,0,{use:false});
  step(m,2); // one missing input tick before the batch
  const p=m.seats[0].player;
  const receive=now=>v.receive(m.snapshot().duel,{seat:0,life:p.life,ack:m.seats[0].ack,tick:m.tick,now});
  receive(0);
  const c={seq:2,fwd:0,right:0,use:true,yaw:0,pitch:0};
  assert.equal(v.predict(p,c,0),'slash');
  m.input(0,[c,{...c,seq:3,use:false}]);
  step(m);
  assert.equal(m.seats[0].ack,3);
  const event=m.events.find(e=>e.type==='saberMove');
  assert.equal(event.seq,2);
  assert.equal(m.duel.moves[0].seq,2);
  const now=MOVES.slash.contact*1000/HZ;
  const draw=()=>{
    const snapshot=m.snapshot(), grips=new Map();
    drawSabers(()=>{},v.frame(snapshot.duel,now),snapshot.players,p,0,m.tick-6,grips,true);
    return grips.get(0).pose;
  };
  const predicted=draw();
  assert.deepEqual(predicted,saberPose(p,{name:'slash',at:0},MOVES.slash.contact));
  receive(now);
  assert.deepEqual(draw(),predicted);
  assert.equal(v.audible(event),false);
  assert.equal(m.seats[1].player.health,100);
  step(m,MOVES.slash.contact);
  assert.equal(m.seats[1].player.health,76);
});

test('the two fighters cannot involve a bystander, or be hit, blasted or rearmed by one', () => {
  const m = duel(), p = m.seats[0].player, other = m.seats[2].player;
  m.hit(p,2,100,{x:1,y:0,z:0},10,'punch');
  m.hit(p,2,100,{x:1,y:0,z:0},10);
  m.explode({x:5,y:1,z:2,owner:2},0);
  assert.equal(p.vx,0);
  assert.equal(p.health,100);
  Object.assign(other,{x:5,z:2.8});
  press(m,0);
  step(m,MOVES.slash.contact+1);
  assert.equal(m.seats[2].player.health,54);
  assert.equal(m.seats[1].player.health,76);
  Object.assign(m.seats[2].player,{x:0,z:-10.05});
  assert.equal(m.pressFlower(2),false);
  assert.ok(!m.flower);
  assert.equal(m.held(2),null);
  assert.equal(m.held(0),SABERS[0]);
  assert.equal(m.held(1),SABERS[1]);
});

test('a lethal strike awards one win and returns both sabers immediately for a fresh pair', () => {
  const m = duel();
  const score = m.seats[0].player.score;
  for (let i=0;i<5;i++) {
    positions(m);
    press(m,0);
    step(m,MOVES.slash.contact+1);
    if (i<4) step(m,MOVES.slash.ticks);
  }
  assert.equal(m.seats[1].player.alive,false);
  assert.equal(m.seats[0].player.score,score);
  assert.equal(m.seats[0].kills,1);
  assert.equal(m.seats[1].deaths,1);
  assert.deepEqual(m.snapshot().duel.result,{winner:0,loser:1,endedAt:m.tick});
  assert.equal(m.events.filter(e=>e.type==='duelWon').length,1);
  assert.equal(m.held(0),null);
  assert.equal(m.held(1),null);
  assert.ok(m.duel.take(m,2));
  assert.equal(m.duel.result,null);
  Object.assign(m.seats[0].player,rackApproach(0));
  assert.ok(m.duel.take(m,0));
  assert.equal(rival(m.duel,0),2);
  assert.equal(m.duel.startedAt,m.tick);
  assert.deepEqual(m.duel.moves,[null,null]);
});

test('environmental death ends the bout, a departure or stage change only clears it', () => {
  const m = duel();
  m.damage(0,100,-1,true);
  assert.equal(m.duel.result.winner,1);
  step(m,SCHEME_CELEBRATION);
  assert.equal(m.snapshot().duel,undefined);
  const next = duel();
  next.leave(2);
  assert.ok(next.duel.fighting(0));
  next.leave(1);
  assert.equal(next.duel.snapshot(),null);
  const other = duel();
  other.setStageScheme('flying-heads');
  assert.equal(other.duel.snapshot(),null);
  assert.equal(other.duel.take(other,1),false);
});

test('parking a body returns its blade, but handing it to the same player preserves the duel', () => {
  const room=new Room(()=>{});
  const m=room.match=duel();
  m.handover(0);
  assert.equal(rival(m.duel,0),1);
  room.park({seat:0,ws:{},handle:'tester'});
  assert.equal(m.duel.snapshot(),null);
  assert.ok(m.seats[0]?.player.alive);
});

test('every draw removes one real blade from the rack and puts the grip on the correct wrist', () => {
  const rack=saberRack(null), m=court();
  const check=held=>{
    const marked=[], grips=new Map(), players=m.seats.map(s=>s?.player);
    const draw=(mesh,...coords)=>{
      assert.ok(mesh.length>0 && mesh.every(Number.isFinite) && coords.every(Number.isFinite));
      marked.push(mesh);
    };
    rack(draw,m.duel);
    assert.equal(marked.length,3-held);
    drawSabers(draw,m.duel,players,players[0],0,0,grips,false);
    assert.equal(marked.length,3);
    assert.equal(grips.size,held);
    for (const [id,grip] of grips) {
      const p=players[id], [x,y,z]=grip.wrist;
      assert.ok(Math.hypot(x-p.x,y-p.y,z-p.z)<1);
    }
  };
  check(0);
  for (const i of [1,0]) {
    assert.ok(m.duel.take(m,i));
    check(2-i);
  }
  for (const [name,spec] of Object.entries(MOVES)) {
    const p=m.seats[0].player;
    for (let age=0;age<=spec.ticks;age++)
      assert.ok(Object.values(saberPose(p,{name,at:0},age)).every(Number.isFinite));
    assert.deepEqual(saberPose(p,{name,at:0},spec.ticks+1),saberPose(p,null,0));
  }
  m.damage(0,100,1);
  check(0);
});

test('the card and accessible state follow the room clock and the two health values', () => {
  const m=court(), players=m.seats.map(s=>s?.player);
  const card=(tick,seat=0)=>duelObjective(m.duel,[],seat,players,tick);
  assert.ok(m.duel.take(m,0));
  assert.equal(card(0).progress,'1/2');
  assert.ok(m.duel.take(m,1));
  players[2].x=-8;
  assert.equal(card(0,2),null);
  for (let t=0;t<=SCHEME_LEAD;t+=SCHEME_LEAD/3) {
    assert.equal(card(t).count,3-3*t/SCHEME_LEAD);
    const state=duelState(m.duel,t,players,1);
    assert.equal(state.count,card(t).count);
    assert.equal(state.opponent,0);
  }
  players[1].health=32;
  const objective=card(SCHEME_LEAD);
  assert.equal(objective.action,'F to slash');
  assert.equal(duelObjective(m.duel,[],0,players,SCHEME_LEAD,'C').action,'C to slash');
  assert.equal(objective.progress,'100 v 32');
  for (const width of [96,165,216,460]) {
    const display=schemeDisplay({...objective,width,height:72,unit:1});
    assert.ok(display.width<=width);
    if (display.frame) drawSchemeCard((...args)=>assert.ok(args.every(Number.isFinite)),display,0,0);
  }
  m.damage(1,100,0);
  assert.equal(card(m.tick).action,'You won!');
});
