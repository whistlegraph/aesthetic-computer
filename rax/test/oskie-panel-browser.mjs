// Run directly with the installed Oskiewar product and the bare Origin bowl.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { OSKIE_PANEL } from '../bowl-walk.mjs';
import { faceStone } from './stone-player.mjs';
import { starterEngineGame } from '../../system/public/oskie/format.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-oskie-'));
const app = createRaxServer({stateDir, guests:false, listHandles:async () => ['gardener'],
  verifyIdentity:async token => token === 'garden-test' && {handle:'gardener',sub:'test:gardener'}});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--autoplay-policy=no-user-gesture-required','--enable-unsafe-swiftshader']});
  const page = await browser.newPage({viewport:{width:1080,height:720}});
  // The isolated worker has no GPU. Render fewer world pixels on SwiftShader
  // while keeping the viewport, cartridge pixels and input checks the same.
  const software = process.env.RAX_ASK_SOFTWARE_GL === '1';
  await page.addInitScript(density => {
    if (window !== top || location.protocol !== 'http:') return;
    window.acTOKEN = 'garden-test';
    window.pad = {id:'Xbox Wireless Controller',mapping:'standard',connected:true,index:0,
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
    const post = MessagePort.prototype.postMessage;
    MessagePort.prototype.postMessage = function(data,...rest) {
      if (data?.type==='step') {
        window.gameInput = data.pad;
        window.gameSteps = (window.gameSteps || 0) + 1;
      }
      return post.call(this,data,...rest);
    };
    if (density) sessionStorage.setItem('ac-density',density);
  },process.platform === 'linux' ? software ? '4' : '2' : null);
  const errors = [], files = [];
  page.on('pageerror', e => errors.push(e.message));
  page.on('console', m => { if (m.text().startsWith('Oskie panel:')) errors.push(m.text()); });
  // Outlast the old three-attempt limit. The stone must recover without walking away.
  let attempts = 0;
  await page.route('**/oskie/examples/bell-garden.oskie', route => ++attempts <= 3
    ? route.fulfill({status:503,body:'Unavailable'}) : route.continue());
  page.on('response', r => {
    if (r.url().includes('/oskie/')) files.push([new URL(r.url()).pathname,r.status()]);
  });
  const capture = (name,clip) => process.env.ART_CAPTURE && page.screenshot({path:process.env.ART_CAPTURE+'.'+name+'.png',clip});
  await page.goto(base+'/?debug&gl=1&room='+STAGE);
  await faceStone(app,page,OSKIE_PANEL);
  await page.evaluate(x => {
    raxSfx.wake();
    window.notes = [];
    const voice = raxSfx.voice.bind(raxSfx);
    raxSfx.voice = (hz,seconds,options) => {
      if (options?.place?.x === x) notes.push(hz);
      return voice(hz,seconds,options);
    };
  },OSKIE_PANEL.x);
  await page.waitForFunction(() => raxDebug().focus === 'panel:oskie-panel');
  const iframe = await page.waitForSelector('iframe[title="Bell garden"]',{state:'attached'});
  assert.equal(await iframe.getAttribute('sandbox'),'allow-scripts');
  const game = await iframe.contentFrame();
  await game.waitForFunction(() => document.querySelector('canvas')?.getContext('2d').getImageData(128,180,1,1).data[1]>50,
    null,{polling:100});
  assert.equal(attempts,4);
  for(let i=0;i<3;i++) assert.match(errors.shift(),/^Oskie panel: Error: Game unavailable/);
  assert.ok(files.some(([path,status]) => path.endsWith('/bell-garden.oskie') && status === 200));
  assert.ok(files.some(([path,status]) => path.endsWith('/oskiewar-engine.js') && status === 200));
  assert.ok(!files.some(([path]) => path.includes('fight')));
  await capture('wall',{x:255,y:180,width:570,height:390});
  await page.keyboard.press('f');
  await page.waitForFunction(() => raxDebug().dock?.id === 'panel:oskie-panel' && raxDebug().dock.t === 1);
  await capture('garden');
  const before = await page.evaluate(() => raxDebug().inside.ink);
  await page.keyboard.down('w');
  await page.waitForFunction(() => notes.length, null, {timeout:45000});
  await page.keyboard.up('w');
  await page.waitForFunction(() => !raxDebug().inside.keys.length);
  assert.deepEqual(await page.evaluate(() => notes),[330]);
  assert.notEqual(await page.evaluate(() => raxDebug().inside.ink),before);
  await capture('ring');
  const touch = await page.context().newCDPSession(page);
  // The HUD can shift the docked screen to make room for controls.
  const point = await page.evaluate(() => {
    const canvas = document.querySelector('#game');
    const {screenFrame:f,grid} = canvas.raxStats, rect = canvas.getBoundingClientRect();
    return {x:rect.left+(f.x+f.w*.65)*rect.width/grid.width,
      y:rect.top+(f.y+f.h*.45)*rect.height/grid.height};
  });
  await touch.send('Input.dispatchTouchEvent',{type:'touchStart',touchPoints:[point]});
  await game.waitForFunction(() => window.__oskiewarTouch.pointer.down &&
    window.__oskiewarTouch.pointer.x > 540,null,{polling:50,timeout:4000});
  await touch.send('Input.dispatchTouchEvent',{type:'touchEnd',touchPoints:[]});
  await game.waitForFunction(() => !window.__oskiewarTouch.pointer.down,null,{polling:50,timeout:4000});
  await touch.detach();
  // Simulate a hung sandbox while the player is still inside the stone.
  await game.evaluate(() => { MessagePort.prototype.postMessage = () => {}; });
  await page.waitForFunction(el=>!el.isConnected,iframe,{timeout:15000});
  const replacement = await page.waitForSelector('iframe[title="Bell garden"]',{state:'attached'});
  await (await replacement.contentFrame()).waitForFunction(() =>
    document.querySelector('canvas')?.getContext('2d').getImageData(128,180,1,1).data[1]>50,null,{polling:100});
  assert.match(errors.shift(),/Game frame stopped responding/);
  assert.equal(attempts,5);
  // Unlike a regular stone, B, RB and both sticks belong to the game.
  await page.evaluate(() => {
    pad.axes=[.75,-.42,-.48,.65];
    for (const b of [0,1,5,7,10,14]) pad.buttons[b]={pressed:true,value:1};
  });
  await page.waitForFunction(()=>window.gameInput?.down.includes('B'));
  const mapped=await page.evaluate(()=>gameInput);
  assert.deepEqual(mapped.down,['A','B','RightShoulder','RightTrigger','LeftStick','ArrowLeft']);
  assert.ok(mapped.leftX>0 && mapped.leftY>0 && mapped.rightX<0 && mapped.rightY<0);
  assert.equal(await page.evaluate(()=>raxDebug().dock.t),1);
  await page.evaluate(()=>{
    pad.axes.fill(0);
    pad.buttons[8]={pressed:true,value:1};
  });
  await page.waitForFunction(() => !raxDebug().dock);
  await page.evaluate(()=>pad.buttons.forEach(b=>Object.assign(b,{pressed:false,value:0})));
  await page.waitForTimeout(450);
  assert.equal(await page.evaluate(()=>!!document.fullscreenElement),false);
  assert.ok(await page.evaluate(() => !raxDebug().inside && raxDebug().sheetOpen));
  // A second cartridge checks that rendering and input belong to the runtime.
  await page.route('**/oskie/examples/bell-garden.oskie', route => route.fulfill({json:starterEngineGame()}));
  await page.goto(base+'/~bell-garden?debug&gl=1');
  await page.waitForFunction(() => window.raxDebug?.().dock?.t === 1 && raxDebug().inside?.id === 'oskie-panel');
  assert.equal(await page.evaluate(() => raxDebug().room),STAGE);
  const second = await page.waitForSelector('iframe[title="Monowheel garden"]',{state:'attached'});
  const wheel = await second.contentFrame();
  await wheel.waitForFunction(() => document.querySelector('canvas')?.getContext('2d').getImageData(128,10,1,1).data[2]===49,
    null,{polling:100});
  await capture('wheel');
  await page.keyboard.down('ArrowRight');
  await wheel.waitForFunction(() => window.__oskiewarKeys.has('ArrowRight'),null,{polling:50});
  await page.keyboard.up('ArrowRight');
  // Focused cartridges own the brackets. Escape leaves the stone and
  // pauses its simulation while the surrounding room keeps advancing.
  await page.keyboard.down('[');
  await wheel.waitForFunction(() => window.__oskiewarKeys.has('BracketLeft'),null,{polling:50});
  await page.keyboard.up('[');
  assert.equal(await page.evaluate(() => raxDebug().dock?.id),'panel:oskie-panel');
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => !raxDebug().dock);
  assert.ok(await page.evaluate(() => !raxDebug().inside && raxDebug().sheetOpen));
  const {tick, steps} = await page.evaluate(() => ({tick:raxDebug().tick, steps:window.gameSteps}));
  assert.ok(steps > 0);
  const frozen = await wheel.evaluate(() => document.querySelector('canvas').toDataURL());
  await page.waitForFunction(t => raxDebug().tick > t + 20,tick);
  assert.equal(await page.evaluate(() => window.gameSteps),steps);
  assert.equal(await wheel.evaluate(() => document.querySelector('canvas').toDataURL()),frozen);
  assert.deepEqual(errors,[]);
  console.log('Bell Garden, spatial note, controller input, View and Escape exits, direct entry, second .oskie and pause passed.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
