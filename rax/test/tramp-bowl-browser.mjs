// Walk from the ordinary Origin spawn, then make the crossing with real controls.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { STAGE, FOCUSED_BOWL } from '../world.mjs';
import { tide } from '../bowl-ship.mjs';
import { TRAMP_BOWL } from '../tramp-bowl.mjs';
import { ALPHABET, alphabetLines } from '../tramp-alphabet.mjs';

const open = process.env.RAX_BOWL_MODE === 'open';
const gpu = process.env.RAX_TEST_GPU==='1', gl = process.env.RAX_TEST_GL==='1';
const phone = !!process.env.RAX_PHONE, pad = !!process.env.RAX_PAD;
const mode = (open?'open':'focused')+'-'+(phone?'touch':pad?'pad':'keys');
const clock = Date.now, shift = Math.round(1000*((open?90:32)-tide(clock()/1000).age));
Date.now = () => clock()+shift;
const app = createRaxServer({guests:false, guestPlay:true, keeper:'host', oneRoom:true, defaultBowlMode:open?'open':FOCUSED_BOWL,
  listHandles:async()=>[], resolveHandleColors:async()=>null});
const errors = [], sent = [];
let browser, page;
const shot = async part => {
  if (page && process.env.ART_CAPTURE) await page.screenshot({path:join(process.env.ART_CAPTURE,
    'tramp-bowl-'+mode+'-'+part+'.png')});
};
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:'+app.server.address().port;
  const channel = process.env.RAX_CHROME_CHANNEL || (gpu || gl ? 'chrome' : undefined);
  const args = gpu ? ['--enable-unsafe-webgpu','--enable-gpu','--ignore-gpu-blocklist',
    '--enable-features=Vulkan','--use-vulkan=native','--use-angle=vulkan'] :
    !gl ? ['--disable-webgl'] : channel && process.platform==='linux'
    ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist']
    : ['--enable-unsafe-swiftshader','--use-angle=swiftshader'];
  browser = await chromium.launch({channel,args:[...args,'--autoplay-policy=no-user-gesture-required']});
  page = await browser.newPage({isMobile:phone,...(phone && phoneInput),
    viewport:phone ? {width:390,height:844} : {width:960,height:560}});
  page.on('pageerror',e=>errors.push(e.message));
  page.on('console',e=>{
    if (e.type()==='error' && !e.text().includes('Failed to load resource')) errors.push(e.text().slice(0,300));
  });
  page.on('websocket',socket=>socket.on('framesent',({payload})=>{
    if (typeof payload==='string' && payload.includes('/tramp')) sent.push(payload);
  }));
  await page.route('**/*',r=>r.request().url().startsWith(base) ? r.continue() : r.abort());
  await page.addInitScript(()=>{
    window.RTCPeerConnection=undefined;
    // Keep the actual buffers used by the speakers. A request on its own
    // only means a letter has been prepared in advance.
    window.heard = [];
    const start = AudioBufferSourceNode.prototype.start;
    AudioBufferSourceNode.prototype.start = function(...args) {
      if (this.buffer?.sampleRate===24000) window.heard.push(this.buffer);
      return start.apply(this,args);
    };
    window.pad={id:'Xbox Wireless Controller',index:0,connected:true,mapping:'standard',axes:[0,0,0,0],
      buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>window.padOn?[window.pad]:[]});
  });
  await page.goto(base+'/~trampbowl?debug&grain=0&lens=0&fovea=0'+(gl?'&gl=1&pixel=2':''));
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player);
  await page.locator('#game').evaluate(game=>game.setAttribute('data-inspect-hud',''));
  const match = app.rooms.get(STAGE).match;
  const id = await page.evaluate(()=>raxDebug().seat), seat = match.seats[id];
  assert.equal(match.focusedBowl,!open);
  assert.equal(await page.locator('#game').getAttribute('data-engine'),gpu?'webgpu':gl?'webgl2':'canvas2d');
  await page.waitForFunction(()=>raxDebug().player.z < -14 && !raxDebug().walkingToPoint);
  await page.waitForFunction(()=>raxDebug().trampBowl?.frames>2);
  if (pad) await page.evaluate(()=>window.padOn=true);
  await delay(400);
  await shot('rail');
  assert.ok(Math.abs(seat.player.x)<1 && seat.player.z > -16);
  assert.match(await page.locator('#game').getAttribute('aria-label'),/Alphabet trampoline/);
  assert.equal(await page.evaluate(()=>raxDebug().trampBowl.code),'tidepool');
  await page.waitForFunction(()=>raxDebug().trampBowl.ink.live && raxDebug().trampBowl.ink.letter==='A');
  assert.equal(await page.evaluate(()=>raxDebug().trampBowl.name),'$tidepool:128');
  const apex=()=>page.waitForFunction(()=>raxDebug().player.z < -18.5,null,{timeout:4000});
  const cdp=await page.context().newCDPSession(page);
  const touch=(type,...touchPoints)=>cdp.send('Input.dispatchTouchEvent',{type,touchPoints});
  if (phone) {
    if (!await page.evaluate(()=>raxDebug().touchPad?.home)) await page.touchscreen.tap(70,220);
    const home=await (await page.waitForFunction(()=>raxDebug().touchPad?.home)).jsonValue();
    const jump=await page.evaluate(()=>raxDebug().touchButtons.find(b=>b.name==='jump'));
    const thumb={x:home.x,y:home.y-home.r,id:1};
    const leap=async()=>{
      await touch('touchStart',{x:home.x,y:home.y,id:1});
      await touch('touchMove',thumb);
      await touch('touchStart',thumb,{x:jump.x+jump.w/2,y:jump.y+jump.h/2,id:2});
    };
    await leap();
    await apex();
    await touch('touchEnd');
    await delay(45);
    await leap();
  } else if (pad) {
    await page.evaluate(()=>{
      window.pad.axes[1]=-1;
      Object.assign(window.pad.buttons[0],{pressed:true,value:1});
    });
    await delay(170);
    await page.evaluate(()=>Object.assign(window.pad.buttons[0],{pressed:false,value:0}));
    await apex();
    await page.evaluate(()=>Object.assign(window.pad.buttons[0],{pressed:true,value:1}));
    await delay(120);
    await page.evaluate(()=>Object.assign(window.pad.buttons[0],{pressed:false,value:0}));
  } else {
    await page.keyboard.down('w');
    await page.keyboard.press('Space');
    await apex();
    await page.keyboard.press('Space');
  }
  await page.waitForFunction(z=>raxDebug().player.z<z,TRAMP_BOWL.z+5.5,{timeout:5000});
  if (phone) await touch('touchEnd');
  else if (pad) await page.evaluate(()=>window.pad.axes[1]=0);
  else await page.keyboard.up('w');
  await page.waitForFunction(()=>raxDebug().trampBowl.active);
  const sequence = process.env.RAX_ALPHABET ? 'ABCDEFGHIJKLMNOPQRSTUVWXYZA' : 'ABCD';
  for (const letter of sequence) {
    await page.waitForFunction(ch=>{
      const game = document.querySelector('#game'), beat=game.raxStats?.trampolineBeat;
      return game.ariaLabel.startsWith(ch+'. ') && beat?.phase==='rise' && beat.progress>.55;
    },letter,{timeout:6500});
    const visible=await page.locator('#game').evaluate(game=>game.raxStats.hudRegions.map(r=>r.id));
    for (const id of ['trampoline-combo','trampoline-left','trampoline-right']) assert.ok(visible.includes(id),letter+' '+id);
    const ink=await page.evaluate(()=>raxDebug().trampBowl.ink);
    assert.equal(ink.letter,letter);
    assert.equal(ink.animal,ALPHABET.find(e=>e.letter===letter).animal);
    await shot(letter);
  }
  const said = await page.evaluate(async n=>{
    const {loadLetter,alphabetLines}=await import('/tramp-alphabet.mjs');
    const clips = new Map([...alphabetLines.keys()].slice(0,3*n).map(key=>[loadLetter(key).buffer,key]));
    return window.heard.map(b=>clips.get(b)).filter(Boolean);
  },sequence.length);
  console.log('heard',said);
  assert.deepEqual(said.filter(k=>k.length===5),[...sequence].map(ch=>'abc-'+ch));
  if (process.env.RAX_ALPHABET) assert.deepEqual(said.slice(0,alphabetLines.size),[...alphabetLines.keys()]);
  assert.ok(said.includes('abc-B-bat') && said.includes('abc-B-bee'));
  assert.ok(seat.player.y>5);
  assert.ok(Math.abs(seat.player.z-TRAMP_BOWL.z)<10);
  assert.equal(match.trampBowl.active,true);
  const mainCode = await page.evaluate(()=>raxDebug().tramp.code);
  await page.keyboard.press('t');
  await page.keyboard.type('/tramp $berz');
  await page.keyboard.press('Enter');
  await page.waitForFunction(()=>raxDebug().trampBowl.code==='berz' && raxDebug().trampBowl.frames>2);
  assert.ok(await page.evaluate(()=>raxDebug().trampBowl.ink.live));
  assert.equal(await page.evaluate(()=>raxDebug().tramp.code),mainCode);
  await page.emulateMedia({reducedMotion:'reduce'});
  await page.waitForFunction(()=>raxDebug().trampBowl.name==='$berz:still:128' && raxDebug().trampBowl.layer>=0);
  await page.keyboard.press('t');
  await page.keyboard.type('/tramp tidepool');
  await page.keyboard.press('Enter');
  await page.waitForFunction(()=>raxDebug().trampBowl.name==='$tidepool:still:128' && raxDebug().trampBowl.layer>=0);
  assert.equal(await page.evaluate(()=>raxDebug().tramp.code),mainCode);
  assert.deepEqual(sent,[]);
  assert.deepEqual(errors,[]);
  console.log(mode,'double jumped into Tidepool, switched just this bed to $berz and restored Tidepool in reduced motion.');
} catch (e) {
  await shot('error');
  console.error(mode,errors,await page?.evaluate(()=>{
    const d=window.raxDebug?.();
    return [d?.player,d?.trampBowl,d?.walkingToPoint,d?.touchPad,d?.touchButtons?.map(b=>b.name)];
  }));
  throw e;
} finally {
  await browser?.close();
  await app.close();
  Date.now = clock;
}
