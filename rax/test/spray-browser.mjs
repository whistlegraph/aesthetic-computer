// Real launch, walk-on paint, pointer aim and replication through the room.
import assert from 'node:assert/strict';
import {existsSync} from 'node:fs';
import {once} from 'node:events';
import {mkdtemp,rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE,PROTOCOL} from '../world.mjs';
import {SEA_PERIOD,WASH_AT,tide} from '../bowl-ship.mjs';
import {WebSocket} from 'ws';

const stateDir=await mkdtemp(join(tmpdir(),'rax-spray-'));
process.env.RAX_BOWL_WRIST='attached';
// The client uses the room's welcome and ping timestamps for its mirror.
// Start this standalone test in a full bowl, even between real waves.
const realNow=Date.now;
const offset=(23-tide(realNow()/1000).age)*1000;
Date.now=()=>realNow()+offset;
const app=createRaxServer({stateDir,guests:true,listHandles:async()=>['tester'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
let browser;
try {
  await app.ready;
  assert.ok(!app.store.objects(STAGE).some(o=>o.item==='spraypaint'));
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({
    channel:existsSync('/usr/bin/google-chrome') || existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined,
    args:['--enable-unsafe-webgpu','--use-angle=gl','--ignore-gpu-blocklist']});
  const page=await browser.newPage({viewport:{width:640,height:400}});
  const errors=[];
  page.on('pageerror',e=>{ errors.push(e.message); console.error(e.stack?.slice(0,330)); });
  const free = process.env.RAX_FREE === '1';
  await page.addInitScript(()=>{ window.acTOKEN='tester'; });
  await page.route('https://aesthetic.computer/api/clock',route=>route.abort());
  const legacy=[];
  page.on('websocket',ws=>ws.on('framesent',({payload})=>{
    if(typeof payload==='string' && payload.includes('"type":"paint"')) legacy.push(payload);
  }));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug');
  const wait=fn=>page.waitForFunction(fn,null,{timeout:20000});
  await wait(()=>window.raxDebug?.()?.seat>=0 && window.rax?.state().you.x!=null);
  const seat=await page.evaluate(()=>window.raxDebug().seat);
  const match=app.rooms.get(STAGE).match;
  match.waveDeliveries=true;
  // Cross the next spray wave on the room clock, after the browser has joined.
  const cycle=match.lastWash + (match.lastWash % 2 === 0 ? 1 : 2);
  const crest=Date.UTC(2026,11,13)+(cycle*SEA_PERIOD+WASH_AT)*1000;
  match.now=()=>crest+8500;
  const canId='spray-wave-'+cycle+'-1';
  const stats=()=>page.evaluate(()=>{
    const {wash,spray,pigment,wetPaint,aerosol}=document.querySelector('#game').raxStats;
    return {wash,spray,pigment,wetPaint,aerosol};
  });
  const shot=async name=>{
    if(process.env.RAX_BOWL_CAPTURE) await page.screenshot({path:join(process.env.RAX_BOWL_CAPTURE,name+'.png')});
  };
  if (!free) await page.mouse.click(320,200);
  // X on a bare floor must be inert before picking up the can.
  await wait(()=>window.raxDebug().orbitMix===0);
  await page.evaluate(()=>window.rax.look({yaw:0,pitch:-62}));
  assert.equal(await page.evaluate(()=>window.raxDebug().holding),undefined);
  await page.keyboard.press('KeyX');
  await page.keyboard.down('KeyX');
  await page.waitForTimeout(650);
  await page.keyboard.up('KeyX');
  assert.equal(match.seats[seat].player.kickTick,undefined);
  assert.deepEqual(legacy,[]);
  assert.equal(match.bikes.filter(b=>b.id.startsWith('skateboard')).length,1);
  assert.ok(await page.evaluate(()=>window.raxDebug().wristEquipped));
  assert.equal(app.store.objects(STAGE).filter(o=>o.item==='spraypaint').length,3);
  let can=match.items.get(canId);
  assert.ok(can);
  await page.evaluate(id=>window.rax.look(id),canId);
  await page.waitForTimeout(800);
  console.log('launch',await stats());
  await shot('can');
  assert.ok((await stats()).wash);
  const player=match.seats[seat].player;
  // The wave may already have delivered a different can under this seat.
  can=match.held(seat) ?? can;
  assert.equal(can.kind,'spraypaint');
  if (can.holder!==seat) Object.assign(can,{x:player.x,z:player.z,y:0});
  await page.waitForFunction(id=>window.raxDebug().holding===id,can.id);
  const room=app.rooms.get(STAGE);
  const member=[...room.sessions.values()].find(m=>m.seat===seat);
  member.lastSeatInputAt=Date.now()-181000;
  room.expireIdleSeats(Date.now());
  assert.equal(member.seat,seat,'three idle minutes keep the same player and can');
  if (free) {
    // A second authenticated connection can hold the same body. The
    // browser mirrors it until the player deliberately starts walking.
    const other=new WebSocket('ws://127.0.0.1:'+app.server.address().port+'/play?room='+STAGE+'&protocol='+PROTOCOL,
      {headers:{authorization:'Bearer tester'}});
    try {
      await once(other,'open');
      await wait(()=>document.body.classList.contains('body-mirror'));
      await page.mouse.move(320,220);
      await page.waitForTimeout(250);
      assert.equal(member.seat,-1);
      await page.keyboard.down('KeyW');
      await wait(()=>window.raxDebug().seat>=0);
      await page.keyboard.up('KeyW');
      assert.equal(member.seat,seat);
      assert.equal(match.seats.filter(Boolean).length,1);
      console.log('Mirror handed back one first-person seat on movement.');
    } finally { other.terminate(); }
  }
  await page.waitForFunction(()=>{const age=document.querySelector('#game').raxStats.wash.age;return age>=22 && age<=38},null,{timeout:65000});
  // Hold paint packets back so the first stroke must be local.
  const send=member.ws.send.bind(member.ws), delayed=[];
  let delayPaint=true;
  member.ws.send=(message,...args)=>{
    if (delayPaint && typeof message==='string' && (message.startsWith('{"type":"bowl-paint"') || message.startsWith('{"type":"paint-stroke"')))
      delayed.push([message,...args]);
    else send(message,...args);
  };
  let contacts=0, joined=0;
  const spray=match.bowlPaint.spray.bind(match.bowlPaint);
  match.bowlPaint.spray=(...args)=>{ contacts++; if(args[0]) joined++; return spray(...args); };
  await wait(()=>window.raxDebug().orbitMix===0);
  assert.equal(await page.evaluate(()=>window.raxDebug().locked),!free);
  const checkLocal=async()=>{
    await wait(()=>document.querySelector('#game').raxStats.wetPaint>0 && document.querySelector('#game').raxStats.aerosol>0);
    await shot('mist');
    delayPaint=false;
    for(const args of delayed) send(...args);
  };
  if (free) {
    await page.evaluate(()=>window.rax.look({yaw:0,pitch:0}));
    await page.waitForTimeout(600);
    await page.mouse.move(320,200);
    await page.waitForTimeout(500);
    await shot('aim');
    await page.mouse.down();
    await wait(()=>document.querySelector('#game').raxStats.aerosol>0);
    await page.waitForTimeout(400);
    await shot('air');
    assert.ok(await page.evaluate(()=>document.querySelector('#game').raxStats.reflectedMist>0),
      'the bank mirror receives airborne mist');
    assert.ok(can.sprayTip?.air,'level gaze sprays through the air');
    assert.ok(can.sprayTip.arc?.seconds>0,'the room predicts flight time');
    if (can.sprayTip.arc.paint) {
      for(let i=0;i<50 && !contacts;i++) await page.waitForTimeout(50);
      assert.ok(contacts,'airborne paint reaches the bowl');
    } else assert.equal(contacts,0,'a blocked stream leaves the floor dry');
    await page.mouse.move(430,325,{steps:7});
    await checkLocal();
    await page.waitForTimeout(500);
    console.log('free',await stats(),{contacts,joined});
    await shot('free');
    await page.mouse.up();
    await page.mouse.move(190,310);
    await page.mouse.down();
    const before=contacts;
    await page.mouse.move(420,310,{steps:10});
    await page.waitForTimeout(500);
    assert.ok(contacts>before && can.sprayTip,'floor drag');
    console.log('floor',await stats(),{contacts,joined});
  } else {
    await page.mouse.down();
    await page.evaluate(()=>window.rax.look({yaw:10,pitch:-38}));
    await checkLocal();
    // Set aim after pointer lock, which can warp the initial mouse position.
    await page.evaluate(async()=>{
      for (let i=0; i<=10; ++i) {
        window.rax.look({yaw:10-i*4,pitch:-38-7*Math.sin(i*.6)});
        await new Promise(requestAnimationFrame);
      }
    });
  }
  await page.waitForTimeout(400);
  console.log('spray',await stats(),{contacts,joined});
  await shot('spray');
  assert.ok(joined>0 && match.bowlPaint.tiles.size>0);
  await wait(()=>document.querySelector('#game').raxStats?.pigment>0);
  await page.mouse.up();
  await page.waitForTimeout(600);
  await shot('paint');
  assert.ok(!can.sprayTip);
  if (free) {
    await page.mouse.move(245,308);
    await page.keyboard.down('KeyF');
    await page.keyboard.down('KeyW');
    await page.waitForTimeout(650);
    await shot('walk');
    await page.keyboard.up('KeyW');
    assert.ok(can.sprayTip,'F paints on the move');
    await page.keyboard.up('KeyF');
    await page.waitForTimeout(600);
    assert.ok(!can.sprayTip);
  }
  await page.keyboard.press('KeyX');
  await wait(()=>!window.raxDebug().holding);
  assert.equal(can.holder,-1);
  await wait(()=>{const stats=document.querySelector('#game').raxStats;
    return stats && !stats.aerosol && !stats.wetPaint && stats.pigment>0;});
  assert.deepEqual(errors,[]);
  console.log('Paint reached the room and the rendered tiles, and X dropped the can.');
} finally {
  Date.now=realNow;
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
