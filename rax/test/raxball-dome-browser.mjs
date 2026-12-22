// RAX_CHROME_CHANNEL=chrome ART_CAPTURE=/tmp/raxball node rax/test/raxball-dome-browser.mjs
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdir} from 'node:fs/promises';
import {fileURLToPath} from 'node:url';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE,CFG} from '../world.mjs';
import {tide,SEA_PERIOD} from '../bowl-ship.mjs';

// Put the server just before a water wave, regardless of the real tide.
const clock=Date.now, {cycle,age}=tide(clock()/1000);
const offset=Math.round(((process.env.RAX_TEST_CPU ? -14 : -6)-age-cycle%4*SEA_PERIOD)*1000);
Date.now=()=>clock()+offset;
const app=createRaxServer({guests:false,listHandles:async()=>[],resolveHandleColors:async()=>null,
  verifyIdentity:async handle=>({handle,sub:'test:'+handle})});
const errors=[], capture=process.env.ART_CAPTURE;
const cpu=process.env.RAX_TEST_CPU==='1', gpu=process.env.RAX_TEST_GPU==='1';
let browser, page;
async function enter(token) {
  const tab=await browser.newPage({viewport:cpu ? {width:640,height:360}:{width:1184,height:666}});
  // Enable Chrome's chooser interception before the first keyboard gesture.
  tab.on('filechooser',()=>{});
  tab.on('request',r=>{
    if (new URL(r.url()).pathname.endsWith('/raxball.webm')) errors.push('Requested the old reel');
  });
  tab.on('pageerror',e=>{errors.push(e.message); console.log('page error',e.message);});
  tab.on('console',msg=>{if(/shader|validation error|INVALID_OPERATION|WGSL|WebGL.*off/i.test(msg.text())) console.log(msg.text().slice(0,480));});
  await tab.route('**/*',r=>r.request().url().startsWith('http://127.0.0.1:') ? r.continue():r.abort());
  await tab.addInitScript(token=>{window.acTOKEN=token;},token);
  await tab.goto('http://127.0.0.1:'+app.server.address().port+'/~raxball?debug&grain=0&lens=0'+
    (gpu || cpu ? '':'&gl=1&fovea=0'));
  await tab.waitForFunction(()=>window.rax?.state().you.seated);
  await tab.evaluate(async()=>{
    document.querySelector('#game').setAttribute('data-inspect-hud','');
    // Record the geometry submitted to both projectors, before clipping.
    const {Projector}=await import('./project.mjs');
    const {skinOf}=await import('./skin.mjs');
    const {nameOf}=await import('./texture-keys.mjs');
    const draw=Projector.prototype.draw;
    let court;
    window.matchesOnGlass=0;
    Projector.prototype.draw=function(mesh,x,y,z,...pose) {
      if (this.ringed==='ball') {
        if (this===window.raxProjector) court={mesh,x,y,z};
        else if (court?.mesh===mesh && x===court.x && y===court.y && z===court.z) {
          const code=raxDebug().soccer?.painting?.code;
          const name=nameOf(skinOf(mesh)?.[0]);
          if (code && (name==='#'+code+':256' || name==='fn:ball-'+code+':12')) window.matchesOnGlass++;
        }
      }
      return draw.call(this,mesh,x,y,z,...pose);
    };
  });
  return tab;
}
const note = tab=>tab.evaluate(()=>{
  const d=window.raxDebug?.(), view=document.querySelector('#game');
  return {engine:view?.dataset.engine,backend:view?.raxStats?.backend,role:window.rax?.state().raxball,
    pos:d?.player,dome:d?.dome,phase:d?.soccer?.phase,seat:d?.seat};
});
async function snap(tab,name,look) {
  if(look) await tab.evaluate(at=>raxLook(at),look);
  await tab.waitForTimeout(cpu?450:275);
  if(capture) await tab.screenshot({path:capture+'/'+name+'.png'});
  console.log(name,JSON.stringify(await note(tab)));
}
async function select(name) {
  await page.evaluate(name=>rax.say('/dome '+name),name);
  await page.waitForFunction(name=>raxDebug().dome.mode===name,name);
}
async function load(file) {
  await page.keyboard.press('KeyT');
  await page.keyboard.type('/dome load');
  await page.waitForFunction(()=>JSON.parse(sessionStorage.getItem('rax-say-draft'))?.text==='/dome load');
  const [picker]=await Promise.all([page.waitForEvent('filechooser'),page.keyboard.press('Enter')]);
  await picker.setFiles(fileURLToPath(new URL('../'+file,import.meta.url)));
}
try {
  if (capture) await mkdir(capture,{recursive:true});
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const vulkan=gpu && process.platform==='linux';
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL||undefined,headless:!vulkan,
    args:cpu ? ['--disable-webgl'] : ['--enable-gpu','--ignore-gpu-blocklist','--enable-unsafe-webgpu',
      ...(vulkan ? ['--ozone-platform=x11','--enable-features=Vulkan','--use-vulkan=native','--use-angle=vulkan'] :
        process.platform==='linux' ? ['--use-angle=gl']:[]),'--enable-unsafe-swiftshader']});
  page=await enter('rose');
  await page.waitForFunction(()=>document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id==='serve-hint'));
  await page.keyboard.press('KeyF');
  await page.waitForFunction(()=>rax.state().raxball?.playing);
  const {match,bowlBall}=app.rooms.get(STAGE);
  const p=match.seats[0].player;
  Object.assign(p,{life:p.life+1,x:-2,z:-5.6,y:CFG.eyeHeight,vx:0,vy:0,vz:0,yaw:0,pitch:13,onGround:true});
  await page.waitForFunction(()=>raxDebug().dome.playing && raxDebug().dome.time>.12);
  await snap(page,'kickoff',{yaw:0,pitch:-15});
  await page.waitForFunction(()=>raxDebug().soccer?.phase==='play' && window.matchesOnGlass>=2);
  assert.equal((await note(page)).dome.camera,'ball');
  await snap(page,'stadium',{yaw:0,pitch:18});
  if (gpu) assert.equal((await note(page)).backend,'webgpu');
  await snap(page,'side',{yaw:-90,pitch:25});
  const guest=await enter('sun');
  await guest.waitForFunction(()=>rax.state().raxball?.playing===false);
  await guest.waitForFunction(()=>window.matchesOnGlass>=2);
  const watching=await note(guest);
  assert.ok(watching.dome.camera);
  assert.ok(Math.hypot(watching.pos.x,watching.pos.z)>14);
  await snap(guest,'watching');
  await guest.close();
  await page.bringToFront();
  const before=tide(Date.now()/1000);
  if (before.age>100 || before.age<6) {
    const until=(before.age>100 ? SEA_PERIOD-before.age : -before.age)+6;
    await page.waitForTimeout(until*1000);
  }
  await snap(page,'crest',{yaw:0,pitch:22});
  await page.waitForTimeout(1400);
  await snap(page,'runoff',{yaw:0,pitch:24});
  await select('glass');
  await snap(page,'glass');
  assert.equal((await note(page)).dome.camera,undefined);
  await select('sky');
  await snap(page,'sky');
  await select('video');
  await page.waitForFunction(()=>raxDebug().dome.playing);
  await snap(page,'video');
  await select('both');
  await load('meta/favicon.png');
  await page.waitForFunction(()=>raxDebug().dome.sky);
  await load('raxball.webm');
  await page.waitForFunction(()=>raxDebug().dome.playing && raxDebug().dome.video);
  await page.waitForFunction(()=>!raxDebug().dome.camera);
  await snap(page,'local');
  await page.evaluate(()=>rax.say('/dome live'));
  await page.waitForFunction(()=>raxDebug().dome.camera && !raxDebug().dome.video && raxDebug().dome.sky);
  await page.evaluate(()=>rax.say('/dome reset'));
  await page.waitForFunction(()=>!raxDebug().dome.video && !raxDebug().dome.sky);
  await page.emulateMedia({reducedMotion:'reduce'});
  await page.waitForFunction(()=>!raxDebug().dome.playing && raxDebug().dome.camera);
  const held=(await note(page)).dome.frames;
  await page.waitForTimeout(350);
  assert.equal((await note(page)).dome.frames,held);
  await page.emulateMedia({reducedMotion:'no-preference'});
  await page.waitForFunction(()=>raxDebug().dome.playing);
  bowlBall.reset();
  await page.waitForFunction(()=>!raxDebug().dome.active && !raxDebug().dome.playing);
  assert.ok(match.trampoline);
  assert.deepEqual(errors,[]);
} catch(error) {
  if (page) await snap(page,'failed').catch(()=>{});
  throw error;
} finally {
  await browser?.close();
  await app.close();
}
