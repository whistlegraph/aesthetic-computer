// RAX_CHROME_CHANNEL=chrome node rax/test/rail-entry-browser.mjs
// Exercise the jukebox, then enter each ride by its original address.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdtemp,rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import { phoneInput } from './phone-input.mjs';
import {createRaxServer} from '../server.mjs';
import {gardenPlayer,probeGarden} from './oskie-probe.mjs';
import {STAGE} from '../world.mjs';
import {rides} from '../pieces/rail-rules.mjs';
import {jukebox,nextGame} from '../rail-bank.mjs';
import {gameGlass,faceStone} from './stone-player.mjs';
import {OSKIE_PANEL} from '../bowl-walk.mjs';

const stateDir=await mkdtemp(join(tmpdir(),'rax-rail-entry-'));
const app=createRaxServer({stateDir,...gardenPlayer});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  const channel=process.env.RAX_CHROME_CHANNEL || undefined;
  browser=await chromium.launch({channel,args:['--autoplay-policy=no-user-gesture-required','--enable-unsafe-swiftshader',
    ...(channel && process.platform==='linux'?['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist']:[]),
    '--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  // Opening the link without a handle watches the display, even between rides.
  const guest=await browser.newPage({viewport:{width:390,height:812},...phoneInput,isMobile:true});
  const guestErrors=[];
  guest.on('pageerror',e=>guestErrors.push(e.message));
  await guest.goto(base+'/~jukebox?debug&gl=1');
  const watching=async previous=>guest.waitForFunction(previous=>{
    const d=window.raxDebug?.(),game=window.raxOskie?.();
    return d?.watchOnly && d.guestMode==='jukebox' && !d.dock && !d.inside &&
      game?.slug && !game.sleeping && game.slug!==previous && d.mirroredScreen?.id==='panel:'+game.id;
  },previous,{timeout:16000});
  await watching(null);
  const initial=await guest.evaluate(()=>raxOskie().slug);
  await watching(initial);
  await guest.touchscreen.tap(180,400);
  await guest.waitForFunction(()=>raxDebug().guestMode!=='jukebox' && !raxDebug().mirroredScreen);
  assert.deepEqual(guestErrors,[]);
  await guest.close();
  console.log('Guest watches the jukebox rotate and taps to leave');
  for (const phone of [false,true]) {
    const page=await browser.newPage({viewport:phone?{width:390,height:812}:{width:960,height:640},...(phone && phoneInput),isMobile:phone});
    await page.addInitScript(probeGarden);
    await page.addInitScript(()=>{
      if (window!==top) return;
      window.pad={id:'Xbox Wireless Controller',mapping:'standard',connected:true,index:0,
        axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
      Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
    });
    const errors=[];
    page.on('pageerror',e=>errors.push(e.message));
    page.on('console',m=>{ if(m.text().startsWith('Oskie panel:')) errors.push(m.text()); });
    const check = async slug=>{
      await page.waitForFunction(slug=>window.raxDebug?.().dock?.t===1 && raxOskie().slug===slug &&
        !raxOskie().sleeping && raxDebug().inside?.id===raxOskie().id && document.querySelector('#game')?.raxStats?.screenFrame,
        slug,{timeout:6000});
      const state=await page.evaluate(()=>{
        const {panels,inside}=raxDebug();
        return {games:panels.filter(id=>/^(rail-|drift-carts-|oskie-panel)/.test(id)),keys:inside.keys,
          noPaint:panels.includes('no-paint'),id:raxOskie().id};
      });
      assert.deepEqual(state.games,[state.id]);
      assert.deepEqual(state.keys,[]);
      assert.ok(state.noPaint);
    };
    await page.goto(base+'/~jukebox?debug&gl=1');
    await page.waitForFunction(()=>window.raxDebug?.().dock?.t===1);
    const first=await page.evaluate(()=>raxOskie().slug);
    await check(first);
    if (process.env.ART_CAPTURE) await page.screenshot({path:process.env.ART_CAPTURE+(phone?'.phone':'.desktop')+'.png'});
    for (const side of [1,-1]) {
      const {left,top,dx,dy}=await gameGlass(page);
      const x=left+(128+side*156)*dx,y=top+128*dy;
      if (phone) await page.touchscreen.tap(x,y);
      else await page.mouse.click(x,y);
      await check(side===1 ? nextGame(first,1) : first);
    }
    if (!phone) {
      let slug=first;
      for (let i=0;i<jukebox.length;i++) {
        await page.keyboard.down('w');
        await page.keyboard.press(']');
        await check(slug=nextGame(slug,1));
        await page.keyboard.up('w');
      }
      assert.equal(first,slug);
      await page.keyboard.press('[');
      await check(nextGame(first,-1));
      await page.evaluate(()=>pad.buttons[5]={value:1,pressed:true});
      await check(first);
      await page.evaluate(()=>pad.buttons[5]={value:0,pressed:false});
      // The room clock must never replace a focused cartridge.
      await page.waitForTimeout(12200);
      await check(first);
      await page.keyboard.press('Escape');
      await page.waitForFunction(()=>!raxDebug().dock);
      await faceStone(app,page,OSKIE_PANEL);
      await page.waitForFunction(first=>raxOskie().slug!==first,first,{timeout:25800});
      assert.ok(await page.evaluate(()=>raxOskie().sleeping),'rotation must not wake an idle cabinet');
      await page.waitForFunction(()=>raxDebug().focus==='panel:'+raxOskie().id);
      const idle=await page.evaluate(()=>raxOskie().slug);
      await page.keyboard.press('f');
      await check(idle);
    }
    assert.deepEqual(errors,[]);
    console.log('Jukebox',phone?'touch':'mouse, keyboard, pad, focus and idle');
    for (const [i,{slug,title}] of rides.entries()) {
      await page.goto(base+'/~'+slug+'?debug&gl=1',{waitUntil:'domcontentloaded'});
      await page.waitForFunction(i=>window.raxDebug?.().dock?.t===1 && raxOskie().rails[i].active &&
        raxOskie().rails[i].loaded && window.gameFrames,i);
      assert.equal(await page.evaluate(()=>raxDebug().room),STAGE);
      assert.equal(await page.locator('iframe[title="'+title+'"]').count(),1);
      const {mode,id}=await page.evaluate(i=>raxOskie().rails[i],i);
      const {left,top,dx,dy}=await gameGlass(page);
      const x=left+128*dx,y=top+220*dy;
      assert.equal(id,'rail-'+slug);
      assert.equal(mode,'ready');
      if (phone) await page.touchscreen.tap(x,y);
      else await page.mouse.click(x,y);
      await page.waitForFunction(i=>raxOskie().rails[i].clock>55,i,{timeout:12000});
      assert.equal(await page.evaluate(i=>raxOskie().rails[i].mode,i),'ride');
      if (!phone && i===0) {
        // A second window can take focus without covering the game. Keep
        // the clock running, but release the player's held controls.
        await page.keyboard.down('Space');
        await page.waitForFunction(()=>gameKeys.includes('Space'));
        const before=await page.evaluate(()=>{
          Object.defineProperty(document,'hasFocus',{configurable:true,value:()=>false});
          window.dispatchEvent(new Event('blur'));
          return raxOskie().rails[0].clock;
        });
        await page.waitForFunction(t=>raxOskie().rails[0].clock>t+8 || !raxOskie().rails[0].active,before);
        assert.deepEqual(await page.evaluate(()=>[raxOskie().rails[0].mode,gameKeys]),['ride',[]]);
        await page.evaluate(()=>{delete document.hasFocus;window.dispatchEvent(new Event('focus'));});
        await page.keyboard.up('Space');
        await page.waitForFunction(t=>raxOskie().rails[0].clock>t+15,before);
      }
      const name=(phone?'mobile-':'desktop-')+slug;
      if (process.env.ART_CAPTURE) await page.screenshot({path:process.env.ART_CAPTURE+'.'+name+'.png'});
      await page.keyboard.press('Escape');
      await page.waitForFunction(()=>!raxDebug().dock);
      assert.deepEqual(errors,[]);
      console.log('Passed',name);
    }
    await page.close();
  }
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
