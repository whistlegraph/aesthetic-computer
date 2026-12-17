// Real Rax room, camera, swim and socket ticket. Intercept all checkout I/O.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { randomBytes } from 'node:crypto';
import { existsSync, mkdirSync } from 'node:fs';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { readGibT } from '../gib-t-ticket.mjs';
import { gate } from '../midlife.mjs';

const gibKey = randomBytes(32);
const ff1 = !!process.env.GIB_T_FF1;
const capture = process.env.GIB_T_CAPTURE;
if (capture) mkdirSync(capture,{recursive:true});
const app = createRaxServer({ guests:true, listHandles:async()=>[], prefix:'/rax', gibKey });
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await chromium.launch({
    channel:existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined,
    args:['--enable-unsafe-webgpu','--disable-background-timer-throttling'],
  });
  const page = await browser.newPage({viewport:{width:960,height:600},hasTouch:true});
  page.context().setDefaultTimeout(12000);
  const errors=[], posts=[];
  page.on('pageerror',e=>errors.push(e.message));
  const root='https://aesthetic.computer/api/gib-t';
  let decline=true;
  await page.context().route(root+'/**',async route=>{
    const request=route.request();
    const headers={'Access-Control-Allow-Origin':'*','Access-Control-Allow-Headers':'Authorization, Content-Type'};
    if(request.method()==='GET') return route.fulfill({status:200,body:'Checkout fixture'});
    if(request.method()==='OPTIONS') return route.fulfill({status:204,headers});
    const ticket = request.headers().authorization?.slice(7);
    posts.push({ grant:readGibT(ticket,gibKey), body:request.postDataBuffer(), url:request.url() });
    if(decline) return route.fulfill({status:503,headers,json:{error:'Offline'}});
    await route.fulfill({status:200,headers,json:{url:root+'/pay/'+'f'.repeat(40)+'/L'}});
  });
  await page.addInitScript(()=>{
    window.testPad={connected:true,id:'Xbox Wireless Controller',index:0,mapping:'standard',
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[testPad]});
  });
  const shot=async name=>{ if(capture) await page.screenshot({path:capture+'/'+name+'.png'}); };
  const press=async button=>{
    for(const pressed of [true,false]){
      await page.evaluate(([button,pressed])=>Object.assign(testPad.buttons[button],{pressed,value:+pressed}),[button,pressed]);
      await page.waitForTimeout(160);
    }
  };
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/rax/?debug&'+(ff1?'console=ff1':'gl'));
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0);
  const room = [...app.rooms.values()].find(r=>r.match.seats.some(s=>s?.player));
  room.match.now=()=>Date.UTC(2026,11,13);
  const seat=room.match.seats.find(s=>s?.player);
  const swim=()=>seat.player.midlife;
  const wait=async test=>{
    for(let i=0;i<360 && !test();i++) await delay(50);
    assert.ok(test(),JSON.stringify({state:swim(),errors}));
  };
  const offer=page.locator('#gib-offer'), dialog=page.locator('#gib-shop');
  const buy=dialog.locator('.buy');
  const open=()=>dialog.waitFor({state:'visible',timeout:4500});
  const closed=()=>dialog.waitFor({state:'hidden',timeout:4500});
  await delay(1500);
  if(ff1) assert.equal(await page.locator('#game').getAttribute('data-engine'),'webgpu');
  const life=seat.player.life;
  Object.assign(seat.player,{x:0,z:-21,y:8,vx:0,vy:0,vz:0,onGround:false,skyEntry:false,pitch:0});
  await wait(()=>swim()?.ready);
  assert.ok(await offer.isHidden());
  await page.keyboard.down('w');
  await wait(()=>swim()?.phase==='hall' && swim().z>gate.z+3);
  await page.keyboard.up('w');
  await wait(()=>swim()?.forward===0);
  await offer.waitFor({state:'visible',timeout:3500});
  await delay(300);
  await shot('midlife');
  await page.keyboard.press('f');
  await open();
  assert.ok(await buy.isDisabled());
  await dialog.locator('.proof').click();
  const preview=await dialog.locator('.frame').evaluate(c=>c.toDataURL().split(',')[1]);
  const frozen=PNG.sync.read(Buffer.from(preview,'base64'));
  assert.ok(frozen.data.some((v,i)=>i%4===2 && v>95),'the player camera supplied pixels');
  await page.keyboard.press('Escape');
  await open();
  await page.keyboard.press('w');
  await page.keyboard.press('Escape');
  await closed();
  assert.equal(posts.length,0);
  assert.ok(await page.evaluate(()=>raxDebug().sheetOpen));
  await offer.waitFor({state:'visible'});
  await press(2); // X opens the proof, D-pad right selects L, A submits.
  await open();
  await press(15);
  assert.equal(await dialog.locator('.sizes [aria-pressed=true]').textContent(),'L');
  await shot('shirt');
  await press(0);
  await dialog.locator('.message',{hasText:'unavailable'}).waitFor({timeout:4500});
  assert.equal(posts.length,1);
  assert.equal(posts[0].url,root+'/L');
  assert.ok(posts[0].grant);
  assert.deepEqual(PNG.sync.read(posts[0].body).data,frozen.data,'exact preview uploaded after selection');
  decline=false;
  await press(0);
  await dialog.locator('.qr').waitFor({timeout:4500});
  assert.equal(posts[1].grant,posts[0].grant);
  await shot('handoff');
  const depth=swim().y;
  await press(1);
  await closed();
  assert.equal(swim().y,depth,'B closes the shop without diving');
  await page.setViewportSize({width:390,height:844});
  await offer.tap();
  await open();
  await dialog.getByRole('button',{name:'L',exact:true}).tap();
  await dialog.locator('.pad-guide').waitFor({state:'hidden'});
  await shot('mobile');
  const tab=page.context().waitForEvent('page');
  await buy.tap();
  const checkout=await tab;
  await checkout.waitForURL(root+'/pay/**');
  await checkout.close();
  await page.bringToFront();
  assert.equal(posts.length,3);
  await page.setViewportSize({width:520,height:320});
  assert.ok(await dialog.evaluate(el=>el.scrollWidth<=el.clientWidth+1));
  await dialog.locator('.close').tap();
  await closed();
  await page.keyboard.down('s');
  await wait(()=>seat.player.life===life+1);
  await page.keyboard.up('s');
  await offer.waitFor({state:'hidden'});
  assert.equal(await dialog.locator('.frame').count(),0);
  assert.deepEqual(errors,[]);
  console.log('Gib T: capture, no early upload, size, retry, pad QR, phone checkout, exit and respawn passed.');
} finally { await browser?.close(); await app.close(); }
