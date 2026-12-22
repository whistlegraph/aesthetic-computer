// node rax/test/battlefield-stones-browser.mjs
// A signed-in player walks across the court to the actual bank and presses
// the window. Turn around and step home with the same control.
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
const gl=!!process.env.RAX_GL, touch=!!process.env.RAX_TOUCH, pad=!!process.env.RAX_PAD;
const reduced=!!process.env.RAX_REDUCED;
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
    args:gl ? ['--enable-gpu','--use-angle=vulkan','--use-vulkan=native','--enable-features=Vulkan','--ignore-gpu-blocklist'] : ['--disable-webgl']});
  const viewport=touch ? {width:414,height:780} : {width:1280,height:720};
  for(const {id,to,zombies,near} of fieldDoors) {
    const page=await browser.newPage({viewport,...(touch && phoneInput)});
    page.setDefaultTimeout(18000);
    if (reduced) await page.emulateMedia({reducedMotion:'reduce'});
    if (pad) await page.addInitScript(()=>{
      const gamepad={id:'Xbox Controller',connected:true,index:0,mapping:'standard',
        buttons:Array.from({length:17},()=>({pressed:false,value:0})),axes:[0,0,0,0]};
      Object.defineProperty(navigator,'getGamepads',{value:()=>[gamepad]});
    });
    const rt=pressed=>page.evaluate(pressed=>{
      navigator.getGamepads()[0].buttons[7]={pressed,value:Number(pressed)};
    },pressed);
    const use=()=>pad ? rt(true) : touch ? page.touchscreen.tap(viewport.width/2,viewport.height/2) :
      zombies ? page.keyboard.press('KeyF') : page.mouse.click(viewport.width/2,viewport.height/2);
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
      await page.waitForFunction(id=>{
        const w=document.querySelector('#game').raxStats?.roomWindow;
        return w?.id===id && !w.back && w.triangles>100;
      },id);
      assert.ok(!app.rooms.get(to),'an empty window must not create the room');
      await snap('door');
      await use();
      await seated(to);
      await page.waitForFunction(()=>!!window.rax.state().you.holding);
      if(zombies) await page.waitForFunction(()=>window.rax.state().survival?.phase==='fight');
      assert.equal(await page.evaluate(()=>!!window.rax.state().survival),zombies);
      await page.waitForFunction(()=>!document.querySelector('#game').raxStats?.windowStep);
      if (pad) {
        await page.waitForTimeout(250);
        const field=app.rooms.get(to).match;
        assert.ok(!field.events.some(e=>e.type==='shot' || e.type==='launch'),'a held trigger carried into the room');
        await rt(false);
      }
      await snap('room');
      await page.evaluate(()=>window.rax.look({yaw:180,pitch:-6}));
      await page.waitForFunction(id=>{
        const s=document.querySelector('#game').raxStats;
        return s?.roomWindow?.back && s.roomWindow.id===id && s.roomWindow.triangles>100 &&
          s.hudRegions?.some(r=>r.id===id+'-hint');
      },id);
      assert.ok(!await page.evaluate(()=>document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id==='trigger-keys')),
        'the return prompt replaces the fire prompt');
      await snap('back');
      await use();
      await seated(STAGE);
      await page.waitForFunction(()=>!document.querySelector('#game').raxStats?.windowStep);
      const bowl=app.rooms.get(STAGE).match;
      const landed=await page.evaluate(()=>window.raxDebug().seat);
      assert.ok(!bowl.held(landed),'field weapon stays behind');
      if (pad) await rt(false);
      await snap('home');
      console.log(mode,id,'both ways by',pad ? 'RT' : touch ? 'tap' : zombies ? 'F' : 'click','passed');
    } catch(error) {
      console.error(id,errors,await page.evaluate(()=>{
        const s=window.rax?.state?.(), debug=window.raxDebug?.();
        return [s?.room,s?.you,debug?.bowlMode,s?.nearby.filter(t=>t.id?.endsWith('-stone')).slice(0,3),
          debug?.walkingToPoint,document.querySelector('#game')?.raxStats?.roomWindow,document.querySelector('#game')?.raxStats?.hudRegions?.map(r=>r.id)];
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
