// Verify the real opaque player, decoded MP3, and audio boundaries. This
// stays in the local game and works without WebGL or external services.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {writeFile} from 'node:fs/promises';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {gardenPlayer,probeGarden} from './oskie-probe.mjs';
import {scripts} from '../pieces/rail-radio.mjs';

const app=createRaxServer({...gardenPlayer,resolveHandleColors:async()=>null});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL,
    args:['--disable-webgl','--autoplay-policy=no-user-gesture-required','--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  const page=await browser.newPage({viewport:{width:688,height:520}});
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  page.on('console',m=>{if(m.text().startsWith('Oskie panel:')) errors.push(m.text());});
  await page.addInitScript(probeGarden);
  await page.addInitScript(()=>{
    Object.defineProperty(navigator,'gpu',{value:undefined});
    window.heard=[];
    const proto=AudioBufferSourceNode.prototype, start=proto.start;
    proto.start=function(...args) {
      if (Math.abs(this.buffer?.duration-18.5)<.1) {
        const [when,from,len]=args, pcm=this.buffer.getChannelData(0), rate=this.buffer.sampleRate;
        const peak=pcm.subarray(from*rate,(from+len)*rate).reduce((p,v)=>Math.max(p,Math.abs(v)),0);
        heard.push({from,len,peak,when,node:this});
      }
      return start.apply(this,args);
    };
  });
  for (const [slug,lines] of Object.entries(scripts)) {
    await page.goto(base+'/~'+slug+'?debug',{waitUntil:'domcontentloaded'});
    await page.waitForFunction(()=>window.raxDebug?.().dock?.t===1 && window.gameFrames>0);
    await page.keyboard.down('Space');
    try {
      await page.waitForFunction(()=>heard.length>=2,undefined,{timeout:6000});
    } catch (err) {
      console.log(slug,errors,await page.evaluate(()=>[gameFrames,gameKeys,raxDebug().audible,heard.length]));
      throw err;
    } finally { await page.keyboard.up('Space'); }
    const heard=await page.evaluate(()=>window.heard.map(({from,len,peak})=>({from,len,peak})));
    assert.deepEqual(heard.slice(0,2).map(c=>c.len),[2,.5]);
    assert.equal(heard[0].from,0);
    assert.ok(heard[1].from>=16 && heard[1].from<=18);
    assert.ok(heard.every(c=>c.peak>.04));
    assert.deepEqual(errors,[]);
    if(process.env.ART_CAPTURE) {
      const png=await page.evaluate(()=>{
        const c=document.createElement('canvas'); c.width=c.height=256;
        c.getContext('2d').putImageData(new ImageData(gamePixels,256,256),0,0);
        return c.toDataURL().split(',')[1];
      });
      await writeFile(process.env.ART_CAPTURE+'.'+slug+'.png',Buffer.from(png,'base64'));
    }
    console.log(slug,lines[0],heard.slice(0,2).map(c=>c.peak.toFixed(2)));
    await page.keyboard.press('Escape');
    await page.waitForFunction(()=>!raxDebug().dock);
  }
} finally {
  await browser?.close();
  await app.close();
}
