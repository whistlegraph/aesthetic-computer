// RAX_CHROME_CHANNEL=chrome node rax/test/rail-entry-browser.mjs
// Enter each stone by address and fire through the screen's projected bounds.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdtemp,rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {gardenPlayer,probeGarden} from './oskie-probe.mjs';
import {STAGE} from '../world.mjs';
import {rides} from '../pieces/rail-rules.mjs';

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
  for (const phone of [false,true]) {
    const page=await browser.newPage({viewport:phone?{width:390,height:812}:{width:960,height:640},hasTouch:phone,isMobile:phone});
    await page.addInitScript(probeGarden);
    const errors=[];
    page.on('pageerror',e=>errors.push(e.message));
    page.on('console',m=>{ if(m.text().startsWith('Oskie panel:')) errors.push(m.text()); });
    for (const [i,{slug,title}] of rides.entries()) {
      await page.goto(base+'/~'+slug+'?debug&gl=1',{waitUntil:'domcontentloaded'});
      // A neighbouring stone can deliver its first frame during the approach.
      await page.waitForFunction(i=>window.raxDebug?.().dock?.t===1 && raxOskie().rails[i].active &&
        raxOskie().rails[i].loaded && window.gameFrames,i);
      assert.equal(await page.evaluate(()=>raxDebug().room),STAGE);
      assert.equal(await page.locator('iframe[title="'+title+'"]').count(),1);
      const {x,y,mode,id}=await page.evaluate(i=>{
        const canvas=document.querySelector('#game'),{screenFrame:f,grid}=canvas.raxStats;
        const r=canvas.getBoundingClientRect();
        return {...raxOskie().rails[i],x:r.left+(f.x+f.w*.5)*r.width/grid.width,
          y:r.top+(f.y+f.h*.86)*r.height/grid.height};
      },i);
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
