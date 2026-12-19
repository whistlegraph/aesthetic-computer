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
import { gardenPlayer, probeGarden } from './oskie-probe.mjs';
import { starterEngineGame } from '../../system/public/oskie/format.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-oskie-'));
const app = createRaxServer({stateDir, ...gardenPlayer});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  const software = process.env.RAX_ASK_SOFTWARE_GL === '1';
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--autoplay-policy=no-user-gesture-required','--enable-unsafe-swiftshader',
      ...(!software && process.platform==='linux' && process.env.RAX_CHROME_CHANNEL ? ['--enable-gpu','--use-angle=gl'] : [])]});
  const page = await browser.newPage({viewport:{width:1080,height:720}});
  // Render fewer world pixels on SwiftShader
  // while keeping the viewport, cartridge pixels and input checks the same.
  await page.addInitScript(probeGarden);
  // There may be several opaque cartridges in the room. Match the worker
  // to the iframe we actually docked with, regardless of boot order.
  await page.addInitScript(() => {
    if (window === top || typeof Worker === 'undefined') return;
    window.Worker = class extends Worker {
      constructor(url, options) {
        super(url, options);
        window.gameWorkerURL=String(url);
      }
    };
  });
  const workerFor=async iframe=>{
    const url=await (await iframe.contentFrame()).evaluate(()=>window.gameWorkerURL);
    assert.match(url,/^blob:null\//);
    return page.workers().find(w=>w.url()===url);
  };
  await page.addInitScript(density => {
    if (window !== top || location.protocol !== 'http:') return;
    window.pad = {id:'Xbox Wireless Controller',mapping:'standard',connected:true,index:0,
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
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
  await page.goto(base+'/~bell-garden?debug&gl=1');
  await page.waitForFunction(()=>window.raxDebug?.().dock?.t===1);
  await page.keyboard.press('Escape');
  await page.waitForFunction(()=>!raxDebug().dock);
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
  await page.waitForFunction(() => window.gamePixels?.[(180*256+128)*4+1]>50);
  assert.equal(attempts,4);
  for(let i=0;i<3;i++) assert.match(errors.shift(),/^Oskie panel: Error: Game unavailable/);
  assert.ok(files.some(([path,status]) => path.endsWith('/bell-garden.oskie') && status === 200));
  assert.ok(files.some(([path,status]) => path.endsWith('/oskiewar-engine.js') && status === 200));
  assert.ok(!files.some(([path]) => path.includes('fight')));
  await capture('wall',{x:255,y:180,width:570,height:390});
  await page.keyboard.press('f');
  await page.waitForFunction(() => raxDebug().dock?.id === 'panel:oskie-panel' && raxDebug().dock.t === 1);
  // Read every frame. The sky and score alone can survive a failed copy.
  await page.evaluate(() => { window.grass=[]; });
  await page.waitForFunction(()=>grass.length>=60,null,{timeout:60000});
  assert.ok(await page.evaluate(()=>grass.every(b=>b>0 && b<150)),'3D grass on every frame');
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
  await page.waitForFunction(() => gamePointer.down && gamePointer.x > 540,null,{polling:50,timeout:4000});
  const worker=await workerFor(iframe);
  assert.ok(worker && await worker.evaluate(()=>self.__oskiewarTouch.pointer.down),'worker received touch');
  await touch.send('Input.dispatchTouchEvent',{type:'touchEnd',touchPoints:[]});
  await page.waitForFunction(() => !gamePointer.down,null,{polling:50,timeout:4000});
  await touch.detach();
  // Simulate a hung sandbox while the player is still inside the stone.
  await page.evaluate(() => { window.hangGame=true; });
  await page.waitForFunction(el=>!el.isConnected,iframe,{timeout:15000}).catch(async error=>{
    console.error(errors,await page.evaluate(()=>({hang:window.hangGame,frames:gameFrames,steps:gameSteps,dock:raxDebug().dock?.t,focus:raxDebug().focus,inside:raxDebug().inside?.id,seat:raxDebug().seat})));
    throw error;
  });
  await page.evaluate(() => { window.gamePixels=null; });
  await page.waitForSelector('iframe[title="Bell garden"]',{state:'attached'});
  await page.waitForFunction(() => window.gamePixels?.[(180*256+128)*4+1]>50);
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
  // Drop a local cartridge onto a different title. The custom game keeps
  // all its controls, including the jukebox shortcuts.
  await page.goto(base+'/~floss-boss?debug&gl=1');
  await page.waitForFunction(() => window.raxDebug?.().dock?.t === 1 && raxDebug().inside?.id === 'rail-floss-boss');
  await page.evaluate(game=>{
    const transfer=new DataTransfer();
    transfer.items.add(new File([JSON.stringify(game)],'wheel.oskie'));
    window.dispatchEvent(new DragEvent('drop',{dataTransfer:transfer}));
  },starterEngineGame());
  assert.equal(await page.evaluate(() => raxDebug().room),STAGE);
  const wheel=await page.waitForSelector('iframe[title="Monowheel garden"]',{state:'attached'});
  await page.waitForFunction(() => window.gamePixels?.[(10*256+128)*4+2]===49);
  await capture('wheel');
  await page.keyboard.down('ArrowRight');
  await page.waitForFunction(() => gameKeys.includes('ArrowRight'),null,{polling:50});
  const secondWorker=await workerFor(wheel);
  assert.ok(secondWorker && await secondWorker.evaluate(()=>self.__oskiewarKeys.has('ArrowRight')));
  await page.keyboard.up('ArrowRight');
  // Focused cartridges own the brackets. Escape leaves the stone and
  // pauses its simulation while the surrounding room keeps advancing.
  await page.keyboard.down('[');
  await page.waitForFunction(() => gameKeys.includes('BracketLeft'),null,{polling:50});
  await page.keyboard.up('[');
  assert.equal(await page.evaluate(() => raxDebug().dock?.id),'panel:oskie-panel');
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => !raxDebug().dock);
  assert.ok(await page.evaluate(() => !raxDebug().inside && raxDebug().sheetOpen));
  const {tick, steps} = await page.evaluate(() => ({tick:raxDebug().tick, steps:window.gameSteps}));
  assert.ok(steps > 0);
  const frozen = await page.evaluate(() => gameFrames);
  await page.waitForFunction(t => raxDebug().tick > t + 20,tick);
  assert.equal(await page.evaluate(() => window.gameSteps),steps);
  assert.equal(await page.evaluate(() => gameFrames),frozen);
  // Older cartridges can need the DOM in their boot hook. Recover once in
  // the original opaque frame without losing the file or its controls.
  const dom=starterEngineGame('dom-test','Window game');
  dom.files['game.mjs'].text=`
    export function boot(){ document.body.dataset.booted='yes' }
    export function paint(a){ a.wipe(40,28,199) }
  `;
  await page.route('**/oskie/examples/bell-garden.oskie', route => route.fulfill({json:dom}));
  await page.goto(base+'/~bell-garden?debug&gl=1');
  await page.waitForFunction(()=>window.gamePixels?.[2]===199);
  const windowGame=await page.waitForSelector('iframe[title="Window game"]',{state:'attached'});
  assert.equal(await windowGame.getAttribute('sandbox'),'allow-scripts');
  assert.equal(await (await windowGame.contentFrame()).evaluate(()=>document.body.dataset.booted),'yes');
  // Sustained overdraw promotes a scene to WebGL inside the same worker.
  // Keep counting paints through the switch, including on a device without GL.
  for (const available of [true,false]) {
    const heavy=starterEngineGame('layers','Layers');
    heavy.files['game.mjs'].text=`
      let paints=0, attempts=0, gpu=false;
      const get=OffscreenCanvas.prototype.getContext;
      OffscreenCanvas.prototype.getContext=function(type,...rest){
        if (type!=='webgl2') return get.call(this,type,...rest);
        attempts++;
        const gl=${available} && get.call(this,type,...rest);
        gpu=!!gl;
        return gl;
      };
      export function paint(a){
        a.wipe(++paints%256,attempts,gpu?254:253);
        a.camera({position:[0,0,-1000],target:[0,0,0],perspective:0,width:1080});
        for(let i=0;i<12;i++) {
          a.face(-400,-400,0,400,-400,0,400,400,0,22,61,100);
          a.face(-400,-400,0,400,400,0,-400,400,0,22,61,100);
        }
      }`;
    await page.evaluate(game=>{
      window.gameStartFrames=null;
      const transfer=new DataTransfer();
      transfer.items.add(new File([JSON.stringify(game)],'layers.oskie'));
      window.dispatchEvent(new DragEvent('drop',{dataTransfer:transfer}));
    },heavy);
    await page.waitForFunction(()=>window.gameStartFrames?.length===60,null,{timeout:60000});
    const frames=await page.evaluate(()=>gameStartFrames);
    for (const [i,pixels] of frames.entries()) {
      const requested=i>=3;
      assert.deepEqual(pixels,[i+1,Number(requested),requested && available ? 254 : 253,100],
        'continuous paint count, one device request and all layers on frame '+(i+1));
    }
  }
  assert.deepEqual(errors,[]);
  console.log('Bell Garden, spatial note, controller input, View and Escape exits, direct entry, second .oskie and pause passed.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
