// RAX_BACKEND=webgpu|webgl2|canvas2d node rax/test/blackout-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const stateDir=await mkdtemp(join(tmpdir(),'rax-blackout-'));
const backend=process.env.RAX_BACKEND || 'webgl2', capture=process.env.ART_CAPTURE;
const app=createRaxServer({stateDir,guests:false,defaultBowlMode:'focused-bowl',
  listHandles:async()=>['ivy'],steamListed:async()=>false,resolveHandleColors:async()=>null,
  verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
const errors=[];
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port+'/';
  if(capture) await mkdir(capture,{recursive:true});
  const gpu=backend==='webgpu', cpu=backend==='canvas2d';
  const args=gpu && process.platform==='linux' ? ['--enable-unsafe-webgpu','--use-angle=vulkan',
    '--use-vulkan=native','--enable-features=Vulkan'] : cpu ? ['--disable-webgl'] : ['--use-angle=gl'];
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL,
    args:['--enable-gpu','--ignore-gpu-blocklist',...args]});
  const page=await browser.newPage({viewport:{width:960,height:540}});
  page.setDefaultTimeout(18000);
  page.on('pageerror',e=>errors.push(e.message));
  page.on('console',m=>{if(/stopped drawing|is not defined|TypeError|ReferenceError|validation error|error while parsing WGSL|INVALID_OPERATION/i.test(m.text()))
    errors.push(m.text().slice(0,200));});
  await page.addInitScript(cpu=>{
    window.acTOKEN='ivy';
    window.RTCPeerConnection=undefined;
    if(cpu) Object.defineProperty(navigator,'gpu',{value:undefined});
  },cpu);
  await page.route('**/*',r=>r.request().url().startsWith(base) ? r.continue() : r.abort());
  await page.goto(base+'~blackout?debug&grain=0&fovea=0'+(backend==='webgl2' ? '&gl=1' : ''));
  await page.waitForFunction(()=>window.rax?.state()?.you.holding);
  assert.equal(await page.evaluate(()=>document.querySelector('#game').raxStats.backend),backend);
  const m=app.rooms.get('blackout').match, gun=m.held(0);
  await page.evaluate(()=>window.rax.look({yaw:0,pitch:-6}));
  const snap=async name=>{
    // In headless Chrome the Vulkan compositor sometimes returns a black
    // screenshot even when the WebGPU canvas has a valid presented frame.
    const bytes=gpu ? Buffer.from(await page.evaluate(()=>new Promise(resolve=>
      requestAnimationFrame(()=>resolve(document.querySelector('#game').toDataURL().split(',')[1])))),'base64')
      : await page.screenshot();
    if(capture) await writeFile(join(capture,backend+'-'+name+'.png'),bytes);
    const {width:w,height:h,data}=PNG.sync.read(bytes);
    let centre=0,count=0;
    for(let y=Math.floor(h*.43);y<h*.57;y++) for(let x=Math.floor(w*.44);x<w*.56;x++) {
      const i=4*(x+y*w);
      centre+=(data[i]+data[i+1]+data[i+2])/3;
      count++;
    }
    return Math.round(centre/count);
  };
  await page.waitForTimeout(520);
  const lit=await snap('lit');
  await page.keyboard.press('KeyL');
  await page.waitForTimeout(310);
  const off=await snap('off');
  assert.ok(lit>off*2 && lit-off>=12,backend+' on '+lit+' off '+off);
  await page.keyboard.press('KeyL');
  await page.waitForTimeout(310);
  assert.ok(await snap('back')>off*2);
  await page.waitForFunction(()=>window.rax.state().survival.phase==='fight');
  const fire=()=>page.keyboard.press('KeyF');
  for(let n=5;n>=0;n--) {
    await fire();
    await page.waitForTimeout(410);
    assert.equal(gun.ammo,n,backend+' rounds');
  }
  assert.ok(gun.reloadUntil);
  await snap('reload');
  await page.waitForTimeout(1100);
  assert.equal(gun.ammo,6);
  await fire();
  await page.waitForTimeout(210);
  await page.keyboard.press('KeyX');
  await page.waitForTimeout(180);
  assert.ok(gun.reloadUntil);
  assert.equal(gun.holder,0);
  await page.waitForTimeout(1380);
  assert.equal(gun.ammo,6);
  assert.deepEqual(errors,[]);
  console.log(backend,{lit,off},'six live shots, automatic and early reload passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
