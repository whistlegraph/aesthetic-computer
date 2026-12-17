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
import { qrcode, ErrorCorrectLevel } from '../qr.mjs';
import { gate } from '../midlife.mjs';

const gibKey = randomBytes(32);
const ff1 = !!process.env.GIB_T_FF1;
const linux = process.platform==='linux';
const webgl = !ff1 && (!linux || !!process.env.RAX_GPU);
const capture = process.env.GIB_T_CAPTURE;
if (capture) mkdirSync(capture,{recursive:true});
const app = createRaxServer({ guests:true, listHandles:async()=>[], prefix:'/rax', gibKey });
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await chromium.launch({
    channel:existsSync('/Applications/Google Chrome.app') || (webgl && existsSync('/usr/bin/google-chrome')) ? 'chrome' : undefined,
    args:['--enable-unsafe-webgpu','--disable-background-timer-throttling',
      ...(linux && ff1 ? ['--enable-gpu','--use-angle=vulkan','--enable-features=Vulkan','--disable-vulkan-surface'] :
        webgl ? ['--enable-gpu'] : ['--disable-webgl'])],
  });
  const page = await browser.newPage({viewport:{width:960,height:600},hasTouch:true});
  page.context().setDefaultTimeout(20000);
  const errors=[], posts=[];
  page.on('pageerror',e=>errors.push(e.message));
  const root='https://aesthetic.computer/api/gib-t';
  const link = root+'/pay/'+'f'.repeat(40)+'/L';
  let decline=true, popups=0;
  page.on('popup',()=>popups++);
  await page.addInitScript(()=>{
    window.testPad={connected:true,id:'Xbox Wireless Controller',index:0,mapping:'standard',
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    window.pads=[testPad];
    Object.defineProperty(navigator,'getGamepads',{value:()=>pads});
  });
  const shot=async name=>{ if(capture) await page.screenshot({path:capture+'/'+name+'.png'}); };
  const press=async (...buttons)=>{
    for(const pressed of [true,false]){
      await page.evaluate(([buttons,pressed])=>{
        for (const b of buttons) Object.assign(testPad.buttons[b],{pressed,value:+pressed});
      },[buttons,pressed]);
      await page.waitForTimeout(160);
    }
  };
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/rax/?debug&'+(ff1?'console=ff1':'gl'));
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0);
  // Install before the fall, after the initial burst of game imports.
  await page.context().route(root+'/**',async route=>{
    const request=route.request();
    const headers={'Access-Control-Allow-Origin':'*','Access-Control-Allow-Headers':'Authorization, Content-Type'};
    if(request.method()==='GET') return route.fulfill({status:200,body:'Checkout fixture'});
    if(request.method()==='OPTIONS') return route.fulfill({status:204,headers});
    const ticket = request.headers().authorization?.slice(7);
    posts.push({ grant:readGibT(ticket,gibKey), body:request.postDataBuffer(), url:request.url() });
    if(decline) return route.fulfill({status:503,headers,json:{error:'Offline'}});
    await route.fulfill({status:200,headers,json:{url:link}});
  });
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
  const open=()=>dialog.locator('.proof').waitFor({state:'visible',timeout:4500});
  const grid=width=>page.waitForFunction(w=>document.querySelector('#game').raxStats.grid.width===w,width);
  const fits=async()=>{
    const pane=await page.locator('#game').boundingBox();
    assert.deepEqual(await dialog.boundingBox(),pane,'the shop belongs to this camera');
    assert.equal(await dialog.locator('.sizes button:visible').count(),9);
    for (const box of await dialog.locator('button:visible, a:visible').evaluateAll(list=>list.map(b=>b.getBoundingClientRect().toJSON()))) {
      assert.ok(box.left>=pane.x && box.right<=pane.x+pane.width && box.top>=pane.y && box.bottom<=pane.y+pane.height);
    }
  };
  const checkCode=async name=>{
    const code=dialog.locator('.qr');
    await code.waitFor({timeout:5000});
    const box=await code.boundingBox();
    const png=PNG.sync.read(await page.screenshot(capture ? {path:capture+'/'+name+'.png'} : {}));
    const cells=qrcode(link,{errorCorrectLevel:ErrorCorrectLevel.M}).modules;
    const n=cells.length+8, pitch=box.width/n;
    assert.equal(box.width,box.height);
    assert.ok(Number.isInteger(pitch) && pitch>=2);
    // Check the pixels the player can scan, including the clear margin.
    for (let y=0;y<n;y++) for (let x=0;x<n;x++) {
      const row=Math.floor(box.y+(y+.5)*pitch), col=Math.floor(box.x+(x+.5)*pitch);
      const i=4*(row*png.width+col);
      const dark=png.data[i]+png.data[i+1]+png.data[i+2]<3*128;
      assert.equal(dark,!!cells[y-4]?.[x-4],name+' QR module '+x+','+y);
    }
  };
  const closed=()=>dialog.waitFor({state:'hidden',timeout:4500});
  await delay(1500);
  const engine=await page.locator('#game').getAttribute('data-engine');
  if (ff1) assert.equal(engine,'webgpu');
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
  assert.match(await offer.getAttribute('aria-label'),/Buy Gib T.*\$30/);
  assert.equal((await offer.boundingBox()).height,ff1 ? 88 : 44);
  await shot('midlife');
  if (ff1) {
    await page.setViewportSize({width:1920,height:1080});
    await grid(640);
    assert.equal((await offer.boundingBox()).height,132);
    await shot('tv-offer');
  }
  await page.keyboard.press('f');
  await open();
  assert.ok(await buy.isDisabled());
  await fits();
  if (!ff1) {
    const before=await buy.boundingBox();
    await page.keyboard.press('[');
    await grid(320);
    await fits();
    assert.notDeepEqual(await buy.boundingBox(),before);
    await shot('coarse');
    await page.setViewportSize({width:320,height:510});
    await grid(107);
    await fits();
    await page.locator('#gib-ink').waitFor();
    await shot('narrow');
    await page.setViewportSize({width:960,height:600});
    await grid(320);
    await page.keyboard.press(']');
    await grid(480);
  }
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
  await press(2);
  await open();
  await press(0);
  assert.equal(await dialog.locator('.sizes [aria-pressed=true]').textContent(),'M');
  assert.equal(posts.length,0,'first A only selects a size');
  if (!ff1) {
    await press(8,13); // View and D-pad adjust density without closing the picker.
    await grid(320);
    await fits();
    await press(8,12);
    await grid(480);
  }
  await press(1);
  await closed();
  await offer.focus();
  await page.keyboard.press('Enter');
  await open();
  await page.keyboard.press('ArrowLeft');
  assert.equal(await dialog.locator('.sizes [aria-pressed=true]').textContent(),'S');
  await page.keyboard.press('ArrowRight');
  await page.keyboard.press('Tab');
  assert.ok(await buy.evaluate(el=>el===document.activeElement));
  await page.keyboard.press('Escape');
  await closed();
  assert.equal(posts.length,0);
  await press(2); // X opens the proof, D-pad right selects L, A submits.
  await open();
  await press(2);
  assert.equal(await dialog.locator('.proof').getAttribute('aria-pressed'),'true');
  await shot('detail');
  await press(1);
  await open();
  assert.equal(await dialog.locator('.proof').getAttribute('aria-pressed'),'false');
  assert.equal(posts.length,0);
  await press(15);
  assert.equal(await dialog.locator('.sizes [aria-pressed=true]').textContent(),'L');
  await shot('shirt');
  if (ff1) {
    // Join while open. The seat next door must remain playable.
    await page.evaluate(()=>{ pads[1]={...structuredClone(testPad),index:1}; });
    await grid(320);
    const second=page.locator('iframe[data-rax-seat]').first();
    await second.waitFor();
    const peer=await (await second.elementHandle()).contentFrame();
    await peer.waitForFunction(()=>window.rax?.state().you.seated);
    await fits();
    assert.equal((await dialog.boundingBox()).width,960);
    assert.equal(await dialog.evaluate(el=>el.matches(':modal')),false);
    // A on the other pad must never submit the first player's checkout.
    await page.evaluate(()=>{ pads[1].buttons[0]={pressed:true,value:1}; });
    await page.waitForTimeout(200);
    await page.evaluate(()=>{ pads[1].buttons[0]={pressed:false,value:0}; });
    assert.equal(posts.length,0);
    await shot('split');
    await page.evaluate(()=>{ pads[1]=null; });
    await grid(640);
  }
  await press(0);
  await dialog.locator('.message',{hasText:'unavailable'}).waitFor({timeout:4500});
  assert.equal(posts.length,1);
  assert.equal(posts[0].url,root+'/L');
  assert.ok(posts[0].grant);
  assert.deepEqual(PNG.sync.read(posts[0].body).data,frozen.data,'exact preview uploaded after selection');
  decline=false;
  await press(0);
  await checkCode('handoff');
  assert.equal(posts[1].grant,posts[0].grant);
  assert.equal(popups,0,'a controller never opens a new tab');
  assert.ok(await dialog.locator('.pay').isHidden());
  if (ff1 && capture) {
    await page.setViewportSize({width:3840,height:2160});
    await grid(640);
    await page.waitForFunction(()=>document.querySelector('#gib-shop').clientWidth===3840);
    await checkCode('uhd');
  }
  const depth=swim().y;
  await press(1);
  await closed();
  assert.equal(swim().y,depth,'B closes the shop without diving');
  if (ff1) {
    await offer.click();
    await open();
    await buy.click();
    await checkCode('tv-mouse');
    assert.equal(popups,0,'console checkout stays on the TV even for a mouse');
    assert.ok(await dialog.locator('.pay').isHidden());
  } else {
    await page.setViewportSize({width:390,height:844});
    await grid(195);
    await offer.tap();
    await open();
    await dialog.getByRole('button',{name:'L',exact:true}).tap();
    await dialog.locator('.pad-guide').waitFor({state:'hidden'});
    await fits();
    await shot('mobile');
    const tab=page.context().waitForEvent('page');
    await buy.tap();
    const checkout=await tab;
    await checkout.waitForURL(link);
    await checkout.close();
    await page.bringToFront();
    assert.equal(posts.length,3);
    await page.setViewportSize({width:520,height:320});
    await grid(260);
    await fits();
    await dialog.locator('.close').tap();
    await closed();
    await page.evaluate(()=>{ window.open=()=>null; });
    await offer.tap();
    await open();
    await buy.tap();
    await checkCode('blocked');
    assert.equal(await dialog.locator('.pay:visible').getAttribute('href'),link);
  }
  await dialog.locator('.close').tap();
  await closed();
  await page.keyboard.down('s');
  await wait(()=>seat.player.life===life+1);
  await page.keyboard.up('s');
  await offer.waitFor({state:'hidden'});
  assert.equal(await dialog.locator('.frame').count(),0);
  assert.deepEqual(errors,[]);
  console.log('Gib T',engine,ff1?'FF1 and split TV':'keyboard, controller and touch','passed.');
} finally { await browser?.close(); await app.close(); }
