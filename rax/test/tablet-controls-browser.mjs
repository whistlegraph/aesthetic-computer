import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdtemp, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {tabletFace} from '../bowl-tablet.mjs';
import {dockPose} from '../dock.mjs';
import {STAGE} from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-tablet-controls-'));
const app = createRaxServer({stateDir:dir, guests:false, listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({args:['--autoplay-policy=no-user-gesture-required']});
  const page = await browser.newPage({viewport:{width:800,height:480}});
  page.setDefaultTimeout(12000);
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.addInitScript(() => {
    Object.defineProperty(navigator,'webdriver',{value:false});
    localStorage.setItem('ac-density','2.5');
    const pad = window.pad = {id:'8BitDo Ultimate 2 Wireless (Vendor: 2dc8 Product: 6012)',mapping:'',connected:true,index:0,
      axes:Array(8).fill(0), buttons:Array.from({length:24},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
    window.offsets = [];
    const start = AudioBufferSourceNode.prototype.start;
    AudioBufferSourceNode.prototype.start = function(...args) {
      if (this.loop && this.buffer?.duration === 8) offsets.push(args[1]);
      return start.apply(this,args);
    };
  });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&room='+STAGE);
  await page.waitForFunction(()=>window.raxDebug?.().panels.includes('bowl-ada'));
  const width = () => page.locator('#game').evaluate(c=>c.width);
  const initial = await width();
  await page.evaluate(()=>{pad.buttons[10]={value:1,pressed:true};pad.axes[7]=-1;});
  await page.waitForFunction(w=>document.querySelector('#game').width>w,initial);
  await page.evaluate(()=>{pad.axes[7]=1;});
  await page.waitForFunction(w=>document.querySelector('#game').width===w,initial);
  await page.evaluate(()=>{pad.axes[7]=0;pad.buttons[10]={value:0,pressed:false};});
  console.log('Select and D-pad changed the actual drawing buffer in both directions.');
  const at = dockPose(tabletFace,{sx:1,sy:1});
  await page.waitForFunction(at=>{raxLook(at);return raxDebug().focus==='panel:bowl-ada';},at);
  await page.keyboard.press('f');
  await page.waitForFunction(()=>raxDebug().dock?.id==='panel:bowl-ada' && raxDebug().dock.t===1);
  await page.evaluate(()=>raxSfx.wake());
  await page.waitForFunction(()=>offsets.length>0);
  await page.waitForFunction(()=>raxDebug().freeCursor);
  const before = await page.evaluate(()=>offsets.length);
  await page.mouse.move(325,230); await page.mouse.down(); await page.mouse.move(480,230,{steps:8}); await page.mouse.up();
  await page.waitForFunction(n=>offsets.length>=n+3,before);
  const picks = await page.evaluate(n=>offsets.slice(n),before);
  assert.ok(picks.at(-1)>picks[0]+.5);
  await page.mouse.dblclick(120,95);
  await page.waitForFunction(()=>document.pointerLockElement?.id==='game' && !raxDebug().freeCursor);
  assert.deepEqual(errors,[]);
  console.log('Focused the angled tablet with F, dragged across its tape, resumed at the selected offset, and double-clicked into mouse lock.');
} finally {
  await browser?.close();await app.close();await rm(dir,{recursive:true,force:true});
}
