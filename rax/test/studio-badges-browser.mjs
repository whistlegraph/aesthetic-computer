// The host and a second signed-in handle see the live audience in the HUD.
import assert from 'node:assert/strict';
import { generateKeyPairSync, sign } from 'node:crypto';
import { once } from 'node:events';
import { chromium } from 'playwright-core';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';

const { publicKey, privateKey } = generateKeyPairSync('ed25519');
const app = createRaxServer({ cameraKeys:[publicKey], guests:true, listHandles:async()=>[],
  verifyIdentity:async handle=>({handle,sub:'test:'+handle}), resolveHandleColors:async()=>null });
const errors = [];
let browser, station;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const host='127.0.0.1:'+app.server.address().port;
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL,args:['--disable-webgl']});
  const page=await browser.newPage({viewport:{width:1280,height:720}});
  page.on('pageerror',error=>errors.push(error.message));
  await page.addInitScript(()=>{
    Object.defineProperty(navigator,'gpu',{value:undefined});
    window.acTOKEN='jeffrey';
  });
  await page.route('**/*',route=>route.request().url().startsWith('http://'+host+'/') ? route.continue() : route.abort());
  await page.goto('http://'+host+'/~origin?debug',{waitUntil:'domcontentloaded'});
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0);
  await page.locator('#game').evaluate(el=>el.setAttribute('data-inspect-hud',''));
  let studio={tiktok:12,youtube:0,twitch:3,instagram:1};
  async function chat() {
    const room=app.rooms.get('origin');
    const host=[...room.sessions.values()].find(m=>m.handle==='jeffrey' && m.seat>=0);
    assert.ok(host);
    for (const [source,name,text] of [
      ['tiktok','TikTok @luna','Can you do a kickflip?'],
      ['youtube','YouTube @sky','Nice landing!'],
      ['twitch','Twitch @bird','Try the blue ramp 🛹'],
      ['instagram','Instagram @ink','Love the new colors!'],
    ]) {
      room.send(host.ws,{type:'said',source,studio:true,seat:-1,name,text});
    }
    await page.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='chat'));
  }
  station=new WebSocket('ws://'+host+'/tv');
  station.on('message',raw=>{
    const m=JSON.parse(raw);
    if (m.type==='tv-challenge') {
      const proof=sign(null,Buffer.from('rax:tv-control:'+m.nonce),privateKey).toString('base64');
      station.send(JSON.stringify({type:'tv-auth',proof}));
    } else if (m.type==='tv-presence') {
      station.send(JSON.stringify({type:'tv-status',phase:'live',chat:'incoming',studio}));
    }
  });
  for (const [width,height,tiktok] of [[1280,720,12],[390,800,7],[320,568,12345]]) {
    await page.setViewportSize({width,height});
    studio={tiktok,youtube:0,twitch:width<390 ? null : 3,instagram:width<390 ? null : 1};
    await page.waitForFunction(count=>document.querySelector('#rax-broadcast').textContent.includes('TikTok '+count+' viewers')
      && document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id==='studio'),tiktok,{timeout:12000});
    if (width===1280) await chat();
    await page.waitForTimeout(300);
    const label=await page.locator('#rax-broadcast').textContent();
    assert.ok(label.includes('YouTube 0 viewers'));
    assert.ok(label.includes(width<390 ? 'Instagram live, viewer count unavailable' : 'Instagram 1 viewer'));
    assert.ok(label.includes(width<390 ? 'Twitch live, viewer count unavailable' : 'Twitch 3 viewers'));
    const {card,grid,overlaps}=await page.locator('#game').evaluate(el=>{
      const {grid,hudRegions}=el.raxStats;
      const card=hudRegions.find(r=>r.id==='studio');
      const overlaps=hudRegions.filter(r=>r!==card && !r.parent && r.x<card.x+card.w && card.x<r.x+r.w &&
        r.y<card.y+card.h && card.y<r.y+r.h).map(r=>r.id);
      return {card,grid,overlaps};
    });
    assert.ok(card.x>=0 && card.y>=0 && card.x+card.w<=grid.width && card.y+card.h<=grid.height);
    assert.deepEqual(overlaps,[]);
    if (process.env.BADGE_PREVIEW) await page.screenshot({path:process.env.BADGE_PREVIEW+'-'+width+'.png'});
  }
  // A second handle joins after the station has stopped changing counts.
  const guest = await browser.newPage({viewport:{width:390,height:800}});
  guest.on('pageerror',error=>errors.push(error.message));
  await guest.addInitScript(()=>{
    Object.defineProperty(navigator,'gpu',{value:undefined});
    window.acTOKEN='sue';
  });
  await guest.route('**/*',route=>route.request().url().startsWith('http://'+host+'/') ? route.continue() : route.abort());
  await guest.goto('http://'+host+'/~origin?debug',{waitUntil:'domcontentloaded'});
  await guest.waitForFunction(()=>window.raxDebug?.().seat>=0);
  await guest.locator('#game').evaluate(el=>el.setAttribute('data-inspect-hud',''));
  await guest.waitForFunction(()=>document.querySelector('#rax-broadcast').textContent.includes('TikTok 12345 viewers'));
  await guest.waitForFunction(()=>document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id==='studio'));
  studio={tiktok:4,youtube:7,twitch:1,instagram:null};
  await guest.waitForFunction(()=>document.querySelector('#rax-broadcast').textContent.includes('YouTube 7 viewers'));
  if (process.env.BADGE_PREVIEW) await guest.screenshot({path:process.env.BADGE_PREVIEW+'-player.png'});
  // The paired TV uses its own status strip across the top.
  await page.setViewportSize({width:960,height:540});
  await page.goto('http://'+host+'/~origin?console=ff1&debug',{waitUntil:'domcontentloaded'});
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && document.querySelector('#game').raxStats?.tvMode);
  await page.locator('#game').evaluate(el=>el.setAttribute('data-inspect-hud',''));
  await page.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='studio'));
  await chat();
  if (process.env.BADGE_PREVIEW) await page.screenshot({path:process.env.BADGE_PREVIEW+'-tv.png'});
  station.close();
  await guest.waitForFunction(()=>!document.querySelector('#rax-broadcast').textContent &&
    !document.querySelector('#game').raxStats.hudRegions?.some(r=>['studio','tiktok'].includes(r.id)));
  await guest.close();
  await page.waitForFunction(()=>!document.querySelector('#rax-broadcast').textContent &&
    !document.querySelector('#game').raxStats.hudRegions?.some(r=>['studio','tiktok'].includes(r.id)));
  assert.deepEqual(errors,[]);
  console.log('Live audience badges passed for two handles on desktop, phone and FF1.');
} finally {
  station?.terminate();
  await browser?.close();
  await app.close();
  if (errors.length) console.error(errors.slice(0,3));
}
