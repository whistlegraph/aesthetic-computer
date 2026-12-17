// node rax/test/wind-chimes-browser.mjs
// Watch and listen from the bowl walk. The client receives steady test
// weather through its film camera, with the radio left off.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { windChimes } from '../pool-view.mjs';
import { voyage } from '../bowl-ship.mjs';

const dir = await mkdtemp(join(tmpdir(),'rax-chimes-'));
const app = createRaxServer({stateDir:dir, guests:false, listHandles:async()=>[]});
const errors = [];
let browser, page;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const args = process.env.RAX_CHROME_CHANNEL ? ['--use-angle=swiftshader','--enable-unsafe-swiftshader'] : ['--disable-webgl'];
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:[...args,'--autoplay-policy=no-user-gesture-required']});
  page = await browser.newPage({viewport:{width:720,height:480}, reducedMotion:'no-preference'});
  page.on('pageerror',e=>errors.push(e.message));
  await page.route('**/film/stage.mjs*',route=>route.fulfill({
    contentType:'application/javascript', body:`export const stage = ({weather}) => {
      weather({wind:10,gust:14,from:90});
      return {camera(){return window.testEye},frame(){}};
    };`
  }));
  await page.route(/\/prompt:noglaze(\?[^/]*)?$/,route=>route.fulfill({contentType:'text/html',body:'<body>Prompt</body>'}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&film&grain=0&lens=0&room='+STAGE);
  await page.waitForFunction(()=>window.raxDebug?.().tick > 5);
  const t = Date.UTC(2026,11,17)/1000;
  const [b] = windChimes()(t,null,voyage(t));
  await page.evaluate(async point=>{
    window.testEye=point;
    raxLook(point);
    await raxSfx.wake();
    const bell = raxSfx.windBell.bind(raxSfx);
    window.rings = [];
    raxSfx.windBell = (at,step,strength)=>{
      if (raxSfx.ready) rings.push({at,step,strength});
      bell(at,step,strength);
    };
  },{x:b.x+1.45*b.dz-.19*b.dx, y:b.y-.48, z:b.z-1.45*b.dx-.19*b.dz,
     yaw:b.yaw*180/Math.PI, pitch:0});
  await page.waitForFunction(()=>rings.length>0,null,{timeout:20000});
  const hit = await page.evaluate(()=>rings[0]);
  assert.ok(hit.strength > 0 && hit.strength <= 1 && Math.hypot(hit.at.x,hit.at.z)>16);
  console.log('Strike',hit);
  const shot = await page.locator('#game').screenshot({path:process.env.ART_CAPTURE});
  const {data,width,height}=PNG.sync.read(shot);
  let gold=0, paper=0;
  for(let y=height*.2|0;y<height*.8;y++) for(let x=width*.3|0;x<width*.7;x++){
    const i=4*(x+y*width), r=data[i],g=data[i+1],b=data[i+2];
    if(r>140 && r>g*1.1 && g>b*1.35) gold++;
    if(g>130 && b>120 && r<g*.55) paper++;
  }
  console.log({gold,paper});
  assert.ok(gold>150 && paper>100);
  // Render an isolated strike to inspect the actual Web Audio envelopes.
  const audio = await page.evaluate(async()=>{
    const {Sfx} = await import('./sfx.mjs');
    const rate=48000, ctx=new OfflineAudioContext(2,4*rate,rate), sfx=new Sfx();
    sfx.audio=ctx;
    sfx.pulseAir=ctx.destination;
    // An offline graph starts suspended until the sources have been scheduled.
    Object.defineProperty(sfx,'ready',{value:true});
    sfx.windBell({x:2,y:0,z:-1},0,1);
    const out=await ctx.startRendering();
    const stats=[0,1].map(channel=>{
      const a=out.getChannelData(channel);
      function energy(start,end){
        let sum=0;
        for(let i=start*rate;i<end*rate;i++) sum+=a[i]*a[i];
        return Math.sqrt(sum/((end-start)*rate));
      }
      return [energy(.01,.1),energy(.75,1),energy(2,2.5),energy(3.5,4)];
    });
    return stats;
  });
  console.log('Stereo RMS',audio);
  assert.ok(audio[1][0]>audio[0][0]);
  for (const [attack,body,tail,end] of audio)
    assert.ok(.2>attack && attack>.002 && attack>body && body>tail && tail>0 && end===0);
  assert.deepEqual(errors,[]);
} catch (e) {
  console.error(errors,await page?.evaluate(()=>({eye:window.raxDebug?.().origin,ready:window.raxSfx?.ready,count:window.rings?.length})).catch(()=>{}));
  throw e;
} finally {
  await browser?.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
