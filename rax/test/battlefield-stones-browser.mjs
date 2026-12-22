// node rax/test/battlefield-stones-browser.mjs
// A signed-in player walks across the court to the actual bank and presses
// the stone. No teleport, simulated travel or forced seat coordinates.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { FOCUSED_BOWL, STAGE } from '../world.mjs';
import { fieldDoors } from '../battlefield-stones.mjs';

const dir=await mkdtemp(join(tmpdir(),'rax-map-doors-')), capture=process.env.ART_CAPTURE;
const gl=!!process.env.RAX_GL, touch=!!process.env.RAX_TOUCH;
const mode=process.env.RAX_BOWL_MODE || FOCUSED_BOWL;
const app=createRaxServer({stateDir:dir,guests:false,defaultBowlMode:mode,
  listHandles:async()=>['rose'],resolveHandleColors:async()=>null,steamListed:async()=>false,
  verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
let browser;
const errors=[];
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  if(capture) await mkdir(capture,{recursive:true});
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL,
    args:gl ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist'] : ['--disable-webgl']});
  const viewport=touch ? {width:414,height:780} : {width:1280,height:720};
  for(const {id,to,zombies,near} of fieldDoors) {
    const page=await browser.newPage({viewport,...(touch && phoneInput)});
    page.setDefaultTimeout(16000);
    page.on('pageerror',e=>errors.push(e.message));
    page.on('console',m=>{if(/stopped drawing|is not defined|TypeError|ReferenceError/.test(m.text())) errors.push(m.text().slice(0,165));});
    await page.addInitScript(()=>{window.acTOKEN='rose'; window.RTCPeerConnection=undefined;});
    await page.route('**/*',r=>r.request().url().startsWith(base+'/') ? r.continue() : r.abort());
    const snap=async name=>{if(capture) await page.screenshot({path:join(capture,id+'-'+name+'.png')});};
    const seated=key=>page.waitForFunction(key=>{
      const s=window.rax?.state();
      return s?.room===key && s.connected && s.you.seated && s.you.signedIn;
    },key);
    try {
      await page.goto(base+'/~'+id+'-door?debug&grain=0'+(gl ? '&gl=1&fovea=0' : ''));
      await seated(STAGE);
      await page.evaluate(()=>document.querySelector('#game').setAttribute('data-inspect-hud',''));
      await page.waitForFunction(id=>document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id===id+'-hint'),id);
      await page.waitForFunction(()=>!window.raxDebug().walkingToPoint);
      const match=app.rooms.get(STAGE).match;
      const seat=await page.evaluate(()=>window.raxDebug().seat);
      assert.ok(near(match.seats[seat].player));
      assert.equal(await page.evaluate(()=>window.raxDebug().bowlMode ?? 'open'),mode);
      await page.waitForTimeout(300);
      await page.waitForFunction(id=>document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id===id+'-hint'),id);
      await snap('door');
      if(touch) await page.touchscreen.tap(viewport.width/2,viewport.height/2);
      else if(zombies) await page.keyboard.press('KeyF');
      else await page.mouse.click(viewport.width/2,viewport.height/2);
      await seated(to);
      await page.waitForFunction(()=>!!window.rax.state().you.holding);
      if(zombies) await page.waitForFunction(()=>window.rax.state().survival?.phase==='fight');
      assert.equal(await page.evaluate(()=>!!window.rax.state().survival),zombies);
      await snap('room');
      console.log(mode,id,'walk and',touch ? 'tap' : zombies ? 'F' : 'click','passed');
    } catch(error) {
      console.error(id,errors,await page.evaluate(()=>{
        const s=window.rax?.state?.(), debug=window.raxDebug?.();
        return [s?.room,s?.you,debug?.bowlMode,s?.nearby.filter(t=>t.id?.endsWith('-stone')).slice(0,3),
          debug?.walkingToPoint,document.querySelector('#game')?.raxStats?.hudRegions?.map(r=>r.id)];
      }));
      await snap('error');
      throw error;
    }
    await page.context().close();
  }
  assert.deepEqual(errors,[]);
} finally {
  await browser?.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
