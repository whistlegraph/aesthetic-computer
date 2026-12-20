// The Gib Shop approach takes the world's place in the picture and nothing
// else: the meters, the clock, the corner and a line being typed stay, into
// the shop's room.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {setTimeout as delay} from 'node:timers/promises';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {GIB_ROOM} from '../partitions.mjs';
const app=createRaxServer({guests:true,listHandles:async()=>[],prefix:'/rax'});
await app.ready;
app.server.listen(0,'127.0.0.1');
await once(app.server,'listening');
const browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || 'chrome',args:['--enable-unsafe-webgpu','--disable-background-timer-throttling','--enable-unsafe-swiftshader',
  ...(process.platform==='linux'?['--use-angle=gl','--ignore-gpu-blocklist']:[])]});
try {
  const page=await browser.newPage({viewport:{width:960,height:600}});
  const errors=[];
  page.on('pageerror',e=>{if(!errors.length) console.log(e.message); errors.push(e.message)});
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/rax/?debug&gl');
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0);
  await page.locator('#game').click();
  await page.evaluate(()=>window.raxStatsPanel(true));
  const regions=()=>page.evaluate(()=>(document.getElementById('game').raxStats?.hudRegions||[]).map(r=>r.id));
  const kept=['avatar','clock','debug-chart','handle'];
  const has=async (ids,when)=>{
    for(let i=0;i<120;i++) { const now=await regions(); if(ids.every(id=>now.includes(id))) return; await delay(50); }
    assert.fail(when+': '+JSON.stringify(await regions()));
  };
  await has(kept,'before the fall');
  // Every frame from here on: a frame without the meter is a failure.
  await page.evaluate(()=>{
    window.lost=0;
    const tick=()=>{
      if(!(document.getElementById('game').raxStats?.hudRegions||[]).some(r=>r.id==='debug-chart')) window.lost++;
      requestAnimationFrame(tick);
    };
    tick();
  });
  const room=[...app.rooms.values()].find(r=>r.match.seats.some(s=>s?.player));
  room.match.now=()=>Date.UTC(2026,11,13);
  const seat=room.match.seats.find(s=>s?.player);
  const member=[...room.sessions.values()].find(m=>m.seat===seat.player.seat);
  Object.assign(seat.player,{x:0,z:-21,y:8,vx:0,vy:0,vz:0,onGround:false,skyEntry:false,pitch:0});
  for(let i=0;i<200 && !(seat.player.midlife?.elapsed>=0);i++) await delay(50);
  assert.ok(seat.player.midlife,'the approach began');
  await delay(900);
  await has(kept,'in the approach');
  await page.keyboard.press('t');
  await page.keyboard.type('hello there');
  await has([...kept,'cancel-hint'],'typing in the approach');
  seat.player.midlife.phase='hall';
  for(let i=0;i<200 && member.room.key!==GIB_ROOM;i++) await delay(50);
  assert.equal(member.room.key,GIB_ROOM);
  await page.waitForFunction(id=>raxDebug().room===id && raxDebug().alive,GIB_ROOM);
  await delay(400);
  await has([...kept,'cancel-hint'],'in the shop, the line still open');
  assert.equal(await page.evaluate(()=>window.lost),0,'frames drawn without the meter');
  assert.deepEqual(errors,[]);
  console.log('The HUD and the line being typed stayed through the approach and into the Gib Shop.');
} catch(error) {
  console.error(error);
  throw error;
} finally {await browser.close();await app.close();}
