import { BowlPaint } from '../bowl-paint.mjs';
import test from 'node:test';
import {CLEAN_PAD, wavePlatforms, platformPaintPoint} from '../stage-furniture.mjs';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
// Use the round roof with its chalk rack and CLEAN pad. The bare ship
// carries spray cans instead, so a chalk pickup would never complete.
const runner = process.env.NODE_TEST_CONTEXT;
const fullStage = process.env.RAX_FULL_STAGE;
delete process.env.NODE_TEST_CONTEXT;
process.env.RAX_FULL_STAGE = '1';
const { Match } = await import('../match.mjs');
const { chalkFor } = await import('../armory.mjs');
const { STAGE, STAGE_HALF, CFG, PROTOCOL, roofBoxes } = await import('../world.mjs');
const { bowlHeight, bowlChalkPoint } = await import('../skate-bowl.mjs');
const { createRaxServer } = await import('../server.mjs');
if (runner !== undefined) process.env.NODE_TEST_CONTEXT = runner;
if (fullStage === undefined) delete process.env.RAX_FULL_STAGE;
else process.env.RAX_FULL_STAGE = fullStage;

const chalkSticks = chalkFor(STAGE);
const [chalk, coral] = chalkSticks;
const input = (seq, options = {}) => ({ seq, buttons: 0, yaw: 0, pitch: -55, fwd: 0, right: 0, ...options });
const point = (x, z = 0) => ({ x, y: bowlHeight(x, z, STAGE_HALF), z });
const place = (p, x, z) =>
  Object.assign(p, point(x, z), { y: point(x, z).y + CFG.eyeHeight, vx: 0, vy: 0, vz: 0, onGround: true });
function stage() {
  const m = new Match();
  m.half = STAGE_HALF;
  m.bowlPaint = new BowlPaint();
  m.setStageScheme('practice');
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  m.setObjects(chalkSticks);
  m.join();
  m.join();
  m.phase = 'playing';
  return m;
}
test('one aimed hand reserves the stick, drawing never pokes, and dropping breaks the stroke', () => {
  const m = stage();
  for (const s of m.seats.filter(Boolean)) {
    place(s.player, chalk.x, chalk.z - 1);
    m.input(s.player.seat, [input(1, { use: true })]);
  }
  m.step();
  const it = m.items.get(chalk.id);
  assert.equal(it.grab.seat, 0);
  assert.equal(it.grab.ticks, 27);
  assert.equal(m.snapshot().items.find((it) => it.kind === 'chalk').holder, -1);
  for (let i = 0; i < 30; i++) m.step();
  assert.equal(it.holder, 0);
  place(m.seats[1].player, chalk.x, chalk.z + 0.2);
  m.input(0, [input(2, { use: true })]);
  m.step();
  assert.equal(m.seats[1].player.health, 100);
  m.input(0, [input(3, { drop: true, chalk: point(chalk.x, chalk.z) })]);
  m.step();
  assert.equal(it.holder, -1);
  assert.deepEqual(m.chalk[0], []);
});
test('only the holder marks visible local marble, including the curved bank, with a bounded stroke history', () => {
  const m = stage(),
    p = m.seats[0].player;
  place(p, 11.6, 0);
  m.items.get(chalk.id).holder = 0;
  const dest = point(12.6),
    dx = dest.x - p.x,
    dy = dest.y - p.y,
    len = Math.hypot(dx, dy);
  assert.ok(Math.abs(bowlChalkPoint(p, { x: dx / len, y: dy / len, z: 0 }, STAGE_HALF).y - dest.y) < 1e-6);
  assert.equal(m.bowlChalk(m.seats[1].player, dest), null);
  for (const bad of [{ ...dest, y: 5 }, point(4), point(14.3)]) assert.equal(m.bowlChalk(p, bad), null);
  m.setWalls([
    ...roofBoxes(STAGE_HALF, STAGE),
    { type: 'box', xMin: 12, xMax: 12.2, zMin: -0.3, zMax: 0.3, yMin: 0, yMax: 3 },
  ]);
  assert.equal(m.bowlChalk(p, dest), null);
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  for (const c of [
    input(1, { chalk: dest }),
    input(2, { chalk: point(12.8) }),
    input(3),
    input(4, { chalk: dest }),
  ]) {
    m.input(0, [c]);
    m.step();
  }
  assert.deepEqual(
    m.chalk[0].map((s) => s.length),
    [2, 1],
  );
  const first = m.chalk[0][0][0];
  assert.ok(Math.abs(first.y - point(first.x, first.z).y) <= 0.005);
  const stick = m.items.get(chalk.id);
  for (let i = 5; i < 830; i++) {
    if (stick.chalkLeft === 0) {
      assert.equal(stick.holder, -1);
      while (stick.awayUntil) m.step();
      assert.equal(stick.chalkLeft, 1);
      stick.holder = 0;
    }
    m.input(0, [input(i, { chalk: point(12.55 + (i % 2) * 0.15) })]);
    m.step();
  }
  assert.equal(m.chalk[0].flat().length, 800);
  m.setStageScheme('flying-heads');
  assert.deepEqual(m.bowlChalk(p,dest),dest,'marble remains writable beneath the raised platforms');
});
test('RT squeeze changes deposited alpha and survives a tile round trip', () => {
  function coverage(pressure) {
    const m=stage(), p=m.seats[0].player;
    place(p,0,0);
    m.items.get(chalk.id).holder=0;
    m.input(0,[input(1,{chalk:{...point(.4),pressure}})]);
    m.step();
    const peer=new BowlPaint();
    for(const id of m.bowlPaint.tiles.keys()) peer.apply(m.bowlPaint.packet(id));
    return Array.from(peer.tiles.values()).reduce((sum,t)=>sum+t.bytes.reduce((n,v,i)=>n+(i%4===3?v:0),0),0);
  }
  const light=coverage(.15), half=coverage(.5), full=coverage(1);
  assert(0 < light && light < half && half < full);
  assert.equal(coverage(0),0);
  assert.equal(coverage(undefined),full);
});
test('seven physical pigments retain separate wear across scheme changes, old saves and restock', () => {
  const m = stage();
  assert.equal(new Set(chalkSticks.map(o=>o.chalkColor)).size,7);
  for(const a of chalkSticks) for(const b of chalkSticks) {
    if (a!==b) assert(Math.hypot(a.x-b.x,a.z-b.z)>1.12, 'walkover reach circles are separate');
  }
  const pose = {id:chalk.id,x:2,y:.1,z:-3,vx:0,vy:0,vz:0};
  m.resume({chalkSupply:{color:coral.chalkColor,left:.35,wait:0},items:[pose]});
  const scarlet=m.items.get(coral.id), cream=m.items.get(chalk.id);
  assert.equal(scarlet.x,2);
  assert.equal(scarlet.chalkLeft,.35);
  assert.equal(cream.chalkLeft ?? 1,1);
  assert.equal(cream.x,chalk.x);
  cream.chalkLeft=.74;
  const saved=m.flight();
  assert.equal(saved.chalkStock.length,2);
  const fresh=stage();
  fresh.resume(saved);
  assert.equal(fresh.items.get(coral.id).chalkLeft,.35);
  assert.equal(fresh.items.get(chalk.id).chalkLeft,.74);
  m.setStageScheme('flying-heads');
  m.setObjects(chalkSticks);
  for(const it of m.items.values()) {
    assert.equal(it.shelf,m.waveDeckHeight());
    assert.equal(it.chalkColor,chalkSticks.find(c=>c.id===it.id).chalkColor);
  }
  const dry=stage();
  dry.resume({chalkSupply:{color:coral.chalkColor,left:0,wait:2}});
  assert.equal(dry.items.get(coral.id).y,-50);
  dry.step();dry.step();
  assert.equal(dry.items.get(coral.id).chalkLeft,1);
  assert.equal(dry.items.get(chalk.id).awayUntil,0);
});
test('all nine moving stone tops keep their own paint coordinates and block shots', () => {
  const m = stage();
  m.setStageScheme('flying-heads');
  m.platformPaint = new BowlPaint(true);
  const p = m.seats[0].player, stick = m.items.get(chalk.id);
  stick.holder = 0;
  const coords = new Map();
  for (const wave of [1, 3]) {
    const slabs = wavePlatforms(wave);
    m.setWalls(slabs);
    for (const b of slabs) {
      const x = (b.xMin+b.xMax)/2, z = (b.zMin+b.zMax)/2;
      const uv = platformPaintPoint(b,x,z);
      if (wave === 1) coords.set(b.wavePlatform,uv);
      else {
        const old = coords.get(b.wavePlatform);
        assert.ok(Math.hypot(uv.x-old.x,uv.z-old.z)<1e-10);
      }
      const dest = {x,y:b.yMax,z};
      Object.assign(p,dest,{y:b.yMax+CFG.eyeHeight});
      const contact = m.bowlChalk(p,dest);
      assert.equal(contact?.platform,b.wavePlatform);
      m.addChalk(0,contact,stick);
      const shot = m.projectileContact(p,{x:0,y:-1,z:0},3,0,0).surface;
      assert.ok(shot && Math.abs(shot.t-CFG.eyeHeight)<.001);
    }
  }
  assert.equal(new Set([...coords.values()].map(p=>JSON.stringify(p))).size,9);
  assert.ok(m.platformPaint.revision>0);
  assert.equal(m.bowlPaint.revision,0);
  const rev=m.platformPaint.revision;
  m.stain(0,0,1,null,1);
  assert.ok(m.bowlPaint.revision>0);
  assert.equal(m.platformPaint.revision,rev);
  m.stain(0,0,1,null,10);
  assert.ok(m.platformPaint.revision>rev);
});
async function until(why, check) {
  const end = Date.now() + 6500;
  do {
    if (check()) return;
    await delay(10);
  } while (Date.now() < end);
  assert.fail(why);
}
test('live witnesses agree with a late join and restored room after server restart', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-bowl-chalk-'));
  let app;
  const sockets = [];
  async function serve() {
    app = createRaxServer({ stateDir: dir, guests: true, listHandles: async () => [] });
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
  }
  async function connect(watch = false) {
    const ws = new WebSocket(
      `ws://127.0.0.1:${app.server.address().port}/play?room=${STAGE}&protocol=${PROTOCOL}&watch=${Number(watch)}`,
    );
    sockets.push(ws);
    const peer = { ws, seat: undefined, snap: null, strokes: null, paint:new BowlPaint(), stone:new BowlPaint(true), packets:[] };
    ws.on('message', (data) => {
      const m = JSON.parse(data);
      if (m.type === 'welcome') peer.seat = m.seat;
      if (m.type === 'platform-paint') {
        if (m.reset) peer.stone=new BowlPaint(true);
        for (const row of m.tiles) peer.stone.apply(row);
      }
      if (m.type === 'bowl-paint') {
        if (m.reset) peer.paint=new BowlPaint();
        peer.packets.push(m);
        for (const row of m.tiles) peer.paint.apply(row);
      }
      if (m.type === 'snapshot') peer.snap = m;
      if (m.type === 'chalk') {
        if (Number.isInteger(m.seat)) peer.strokes[m.seat] = m.strokes;
        else peer.strokes = m.strokes;
      }
      if (m.type === 'chalk-ops')
        for (const [s,k,x,y,z,color,platform] of m.ops) ((peer.strokes[s] ||= [])[k] ||= []).push({x,y,z,...(Number.isInteger(color) && {color}),...(platform && {platform})});
    });
    await until(
      'welcome, initial chalk and snapshot',
      () => peer.seat !== undefined && peer.snap && peer.strokes,
    );
    return peer;
  }
  try {
    await serve();
    const a = await connect(),
      b = await connect(),
      m = app.rooms.get(STAGE).match;
    await until('stage is playing', () => m.phase === 'playing');
    place(m.seats[a.seat].player, chalk.x, chalk.z);
    await until(
      'walkover owns the chalk',
      () => b.snap.items.find((i) => i.kind === 'chalk')?.holder === a.seat,
    );
    place(m.seats[a.seat].player, 11.65, 0);
    place(m.seats[b.seat].player, 11.65, 0.8);
    const draw = (peer, x, seq, z=0) =>
      peer.ws.send(JSON.stringify({ type: 'input', commands: [input(seq, { chalk: point(x,z) })] }));
    draw(b, 12.4, 1);
    draw(a, 12.4, 1);
    draw(a, 12.6, 2);
    await until(
      'two bank points per peer',
      () => a.strokes[a.seat]?.[0]?.length === 2 && b.strokes[a.seat]?.[0]?.length === 2,
    );
    assert.deepEqual(a.strokes, b.strokes);
    assert.deepEqual(a.strokes[b.seat], []);
    place(m.seats[b.seat].player,coral.x,coral.z);
    await until('two players hold different physical chalk',()=>a.snap.items.find(i=>i.id===coral.id)?.holder===b.seat &&
      b.snap.items.find(i=>i.id===chalk.id)?.holder===a.seat);
    place(m.seats[b.seat].player,-2,-2);
    draw(b,-2,2,-1.7);draw(b,-1.7,3,-1.7);
    await until('both see the second stroke and its fixed color',()=>[a,b].every(peer=>
      peer.strokes[b.seat]?.[0]?.length===2 && peer.strokes[b.seat][0].every(p=>p.color===coral.chalkColor)));
    assert.equal(a.strokes[a.seat][0][0].color,chalk.chalkColor);
    const coralLeft=m.items.get(coral.id).chalkLeft;
    assert(coralLeft<1);
    const late = await connect(true);
    assert.deepEqual(late.strokes, a.strokes);
    assert.equal(late.snap.items.find(i=>i.id===coral.id).holder,b.seat);
    const stock = m.items.get(chalk.id).chalkLeft;
    assert.ok(stock < 1 && stock > .9);
    assert.equal(late.snap.items.find(i => i.kind === 'chalk').chalkLeft, stock);
    const kept = structuredClone(late.strokes);
    const rows = paint => Array.from(paint.tiles.keys()).sort((a,b)=>a-b).map(id=>paint.packet(id));
    await until('the same painted tiles reach both viewers and late joiner',()=>m.bowlPaint.revision>0 &&
      [a,b,late].every(p=>p.paint.revision===m.bowlPaint.revision));
    assert.deepEqual(rows(a.paint),rows(b.paint));
    assert.deepEqual(rows(late.paint),rows(m.bowlPaint));
    const before = new Map(rows(late.paint).map(row=>[row[0],row[1]]));
    const sent = late.packets.length;
    m.stain(-7,-2,.8);
    await until('sparse blood update reaches the late client',()=>late.paint.revision===m.bowlPaint.revision);
    const changed = late.packets.slice(sent).flatMap(p=>p.tiles);
    assert.ok(changed.length && changed.every(row=>row[1]!==before.get(row[0])));
    for (let i=-9;i<=9;i++) for (let j=-6;j<=6;j+=3)
      m.bowlPaint.blood(i+.25,j+.25,.3,1);
    const keptPixels = rows(m.bowlPaint);
    assert.ok(keptPixels.length>32);
    m.platformPaint.chalk(null,{x:-4,z:-4},0xff735d,1,0);
    const stonePixels=rows(m.platformPaint);
    const crowded = await connect(true);
    await until('a fuller roof catches up across multiple bounded tile packets',()=>crowded.paint.tiles.size===keptPixels.length);
    assert.ok(crowded.packets.length>4 && crowded.packets.every(p=>p.tiles.length<=8));
    assert.deepEqual(rows(crowded.paint),keptPixels);
    await until('live observers and late joiner get the independent stone tiles',()=>[a,b,crowded].every(p=>p.stone.tiles.size===stonePixels.length));
    assert.deepEqual(rows(crowded.stone),stonePixels);
    await app.close();
    app = null;
    await serve();
    const back = await connect(true);
    assert.deepEqual(back.strokes, kept);
    await until('paint checkpoint restored after restart',()=>back.paint.tiles.size===keptPixels.length);
    assert.deepEqual(rows(back.paint),keptPixels);
    await until('separate stone checkpoint restored',()=>back.stone.tiles.size===stonePixels.length);
    assert.deepEqual(rows(back.stone),stonePixels);
    assert.equal(back.snap.items.find((i) => i.kind === 'chalk').holder, -1);
    assert.equal(back.snap.items.find(i=>i.id===coral.id).chalkLeft,coralLeft);
    assert.equal(back.snap.items.find(i=>i.id===chalk.id).chalkLeft,stock);
    const jumper=await connect();
    const restored=app.rooms.get(STAGE).match;
    const body=restored.seats[jumper.seat].player;
    place(body,CLEAN_PAD.x,CLEAN_PAD.z);
    Object.assign(body,{y:3.3, vy:-2, onGround:false, sitting:false, skyEntry:false});
    await until('CLEAN resets both clients',()=>!back.paint.tiles.size && !jumper.paint.tiles.size && !restored.bowlPaint.tiles.size);
    assert.deepEqual(rows(back.stone),stonePixels);
    assert(back.packets.at(-1).reset);
    await app.close();
    app=null;
    await serve();
    const clean=await connect(true);
    assert.equal(app.rooms.get(STAGE).match.bowlPaint.tiles.size,0);
    assert.equal(clean.paint.tiles.size,0);

  } finally {
    for (const w of sockets) w.terminate();
    if (app) await app.close();
    await rm(dir, { recursive: true, force: true });
  }
});
