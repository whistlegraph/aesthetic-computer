// A signed test camera and two local displays. No stream or platform login.
import assert from 'node:assert/strict';
import { generateKeyPairSync, sign } from 'node:crypto';
import { once } from 'node:events';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import QRCode from 'qrcode';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { originQuery } from '../spectator-state.mjs';
import { installOverlay } from '../../toolchain/tv/rax-live/live-overlay.mjs';

const {publicKey,privateKey} = generateKeyPairSync('ed25519');
const app = createRaxServer({guests:false,guestPlay:true,oneRoom:true,cameraKeys:[publicKey],listHandles:async()=>[]});
const capture = process.env.RAX_TITLE_CAPTURE;
const shot = (page,name)=>capture && page.screenshot({path:capture+name+'.png'});
let camera, browser, timer, station;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const host='127.0.0.1:'+app.server.address().port;
  const errors=[];
  const channel=process.env.RAX_CHROME_CHANNEL;
  browser=await chromium.launch({channel,args:['--enable-unsafe-swiftshader',
    ...(channel && process.platform==='linux'?['--enable-gpu','--use-angle=gl']:[])]});
  const page=await browser.newPage({viewport:{width:640,height:360},reducedMotion:'reduce'});
  page.on('pageerror',e=>errors.push(e.message));
  await page.goto('http://'+host+'/?console=ff1&debug&grain=0');
  await page.waitForFunction(()=>window.raxDebug?.().guestCodeReady);
  await page.evaluate(()=>{
    const game=document.querySelector('#game');
    game.setAttribute('data-inspect-hud','');
    window.region=id=>game.raxStats.hudRegions?.find(r=>r.id===id);
  });
  await page.waitForFunction(()=>region('guest-start'));
  const fixed=()=>page.evaluate(()=>['pair','guest-start','steam-link'].map(region));
  const anchors=await fixed();
  assert.equal(await page.evaluate(()=>region('guest-live')),undefined);

  camera=new WebSocket('ws://'+host+'/play?'+originQuery+'&camera=tiktok');
  const welcome=await new Promise(resolve=>camera.on('message',raw=>{
    const packet=JSON.parse(raw);
    if (packet.type==='welcome') resolve(packet);
  }));
  const proof=sign(null,Buffer.from('rax:tiktok:'+welcome.cameraChallenge),privateKey).toString('base64');
  let platforms=['youtube','tiktok','twitch','instagram','unknown'];
  const send=proof=>camera.send(JSON.stringify({type:'tv-eye',pose:[1,3,-2,45,-15],proof,platforms}));
  send(proof);
  timer=setInterval(()=>send(),250);
  await page.waitForFunction(()=>region('guest-live'));
  assert.deepEqual(await fixed(),anchors);
  const label=()=>page.locator('#game').getAttribute('aria-label');
  assert.match(await label(),/@whistlegraph is live on TikTok, Twitch, YouTube, Instagram/);
  await shot(page,'live-title');

  // A confirmation owns the sign-in screen until it clears.
  const room=app.rooms.get(STAGE), screen=[...room.sessions.values()].find(m=>m.ff1);
  const confirm=userCode=>room.send(screen.ws,{type:'pair',code:'example',number:'1234',address:'5678',ttl:60000,userCode});
  confirm('RAX7-WAVE');
  await page.waitForFunction(()=>region('pair-code') && !region('guest-start') && !region('guest-live'));
  assert.doesNotMatch(await label(),/whistlegraph/);
  confirm(null);
  await page.waitForFunction(()=>region('guest-live') && region('guest-start') && !region('pair-code'));

  // The real broadcast sign is installed before client.mjs. Exercise a
  // periodic call over a player, then change the channels during the call.
  const tv=await browser.newPage({viewport:{width:720,height:1280},reducedMotion:'reduce'});
  tv.on('pageerror',e=>errors.push(e.message));
  await tv.addInitScript(()=>{
    window.liveTour=()=>null;
    // Like the broadcast, this page is a spectator, never a second player.
    window.WebSocket=class extends WebSocket {
      constructor(url,...args) {
        const target=new URL(url,location.href);
        if (target.pathname==='/play') target.searchParams.set('watch','1');
        super(target,...args);
      }
    };
  });
  station=new WebSocket('ws://'+host+'/tv');
  const studio={tiktok:12,youtube:0,twitch:5,instagram:3};
  station.on('message',raw=>{
    const m=JSON.parse(raw);
    if (m.type==='tv-challenge') {
      const proof=sign(null,Buffer.from('rax:tv-control:'+m.nonce),privateKey).toString('base64');
      station.send(JSON.stringify({type:'tv-auth',proof}));
    } else if (m.type==='tv-presence') {
      station.send(JSON.stringify({type:'tv-status',phase:'live',chat:'incoming',studio}));
    }
  });
  platforms=['tiktok','twitch'];
  await page.waitForFunction(()=>document.getElementById('game').ariaLabel.includes('Instagram 3 viewers'));
  assert.deepEqual(await fixed(),anchors);
  const qr=QRCode.create('https://rax.ac',{errorCorrectionLevel:'M'}).modules;
  await tv.addInitScript(installOverlay,{size:qr.size,modules:Array.from(qr.data),badge:true,
    call:{every:120000,first:500,show:45000}});
  await tv.goto('http://'+host+'/?debug&grain=0');
  await tv.waitForFunction(()=>window.raxLiveSign?.() && document.getElementById('live-badge')?.style.display==='block');
  const badge=tv.locator('#live-badge');
  const hasRow=()=>{
    const c=document.getElementById('live-badge');
    const data=c.getContext('2d').getImageData(0,c.height-31,c.width,29).data;
    for(let i=0;i<data.length;i+=4) if(data[i]===189 && data[i+1]===23 && data[i+2]===71) return true;
    return false;
  };
  await tv.waitForFunction(hasRow);
  await tv.waitForFunction(()=>{
    const words=[];
    window.raxLiveSign()?.draw(()=>{},word=>words.push(word));
    return words.join('/')==='LIVE/@whistlegraph/12/5/0/3';
  });
  assert.ok(await tv.evaluate(()=>window.raxLiveSign().w <= document.getElementById('live-badge').width));
  const showing=await badge.boundingBox();
  const height=await badge.evaluate(c=>c.height);
  await shot(tv,'live-call');
  if (capture) await badge.screenshot({path:capture+'live-badge.png'});
  await tv.setViewportSize({width:1280,height:720});
  await tv.waitForFunction(()=>document.getElementById('live-badge').style.left==='16px');
  await shot(tv,'live-wide');
  station.close();
  platforms=['twitch'];
  send();
  await page.waitForFunction(()=>document.getElementById('game').ariaLabel.endsWith('live on Twitch.'));
  assert.deepEqual(await fixed(),anchors);
  await shot(page,'live-twitch');
  await tv.setViewportSize({width:720,height:1280});
  await tv.waitForFunction(()=>window.raxLiveSign?.()?.w<100);
  clearInterval(timer);
  await page.waitForFunction(()=>!region('guest-live'));
  assert.doesNotMatch(await label(),/whistlegraph/);
  await tv.waitForFunction(height=>document.getElementById('live-badge').height<height,height);
  const expired=await badge.boundingBox();
  assert.deepEqual([expired.x,expired.y,expired.width],[showing.x,showing.y,showing.width]);
  assert.equal(await tv.evaluate(hasRow),false);
  assert.deepEqual(errors,[]);
  console.log('Guest title and periodic call track only fresh public channels, preserving both QRs.');
} finally {
  clearInterval(timer);
  station?.terminate();
  camera?.terminate();
  await browser?.close();
  await app.close();
}
