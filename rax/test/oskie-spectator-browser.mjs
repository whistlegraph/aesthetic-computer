// One body, its account mirror and a portrait guest. The camera can move
// to the stone without either spectator starting a cartridge or touching it.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { guestLenses } from '../flyover.mjs';
import { POOL_PANEL } from '../bowl-walk.mjs';
import { faceStone } from './stone-player.mjs';
import { gardenPlayer, probeGarden } from './oskie-probe.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-eyes-'));
// Exercise the public spectator lens, even when guest play is open by default.
const app = createRaxServer({stateDir,...gardenPlayer,guestPlay:false});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  const channel=process.env.RAX_CHROME_CHANNEL || undefined;
  browser=await chromium.launch({channel,args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required',
    ...(channel && process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [])]});
  const errors=[];
  const open=async (name,auth,viewport)=>{
    const phone=name==='guest';
    const page=await browser.newPage({viewport,isMobile:phone,...(phone && phoneInput)});
    if (!channel) await page.route('**/lens-host-gl.mjs*',r=>r.abort());
    page.on('pageerror',e=>{ errors.push([name,e.message]); console.log(name,e.message.slice(0,160)); });
    if (auth) await page.addInitScript(probeGarden);
    await page.addInitScript(()=>{
      if (window!==top) return;
      sessionStorage.setItem('ac-density','2');
      window.relay={frames:0,bytes:0,steps:0,sent:[],received:[]};
      window.WebSocket=class extends WebSocket {
        constructor(...args) {
          super(...args);
          this.addEventListener('message',({data})=>{
            if (typeof data !== 'string' || !data.includes('oskie-')) return;
            const msg=JSON.parse(data);
            if (msg.type==='oskie-frame') { relay.frames++; relay.bytes+=data.length; }
            else if (msg.type==='oskie-demand') relay.received.push(msg.fps);
          });
        }
        send(data) {
          if (typeof data==='string' && data.includes('oskie-')) {
            const msg=JSON.parse(data);
            if (msg.type==='oskie-frame') relay.steps++;
            if (msg.type==='oskie-watch') relay.sent.push(msg.fps);
          }
          return super.send(data);
        }
      };
    });
    await page.goto(base+(name==='player'?'/~bell-garden':'/')+'?debug&gl=1');
    await page.waitForFunction(()=>window.raxDebug?.().tick && raxDebug().orbitMix===0);
    return page;
  };
  const player=await open('player',true,{width:960,height:540});
  await player.waitForFunction(()=>raxDebug().dock?.t===1 && window.gameFrames>5);
  const mirror=await open('mirror',true,{width:800,height:480});
  const guest=await open('guest',false,{width:390,height:730});
  const room=app.rooms.get(STAGE);
  const state=page=>page.evaluate(()=>{
    const {seat,ghostOf,watchOnly,mirroredScreen,dock,inside,origin,forward,eye,yaw,pitch,guestMode,tick}=raxDebug();
    const {screenFrame,grid}=document.querySelector('#game').raxStats;
    return {seat,ghostOf,watchOnly,mirroredScreen,dock:dock?.to,inside:inside?.id,origin,forward,eye,yaw,pitch,
      guestMode,screenFrame,grid,tick,relay,cart:!!document.querySelector('iframe[title="Bell garden"]')};
  });
  const matching=page=>page.waitForFunction(()=>raxDebug().mirroredScreen?.id==='panel:oskie-panel' &&
    document.querySelector('#game').raxStats?.screenFrame && relay.frames>0,null,{timeout:12000});
  try {
    await Promise.all([matching(mirror),matching(guest)]);
  } catch (err) {
    console.log('State',await state(player),await state(mirror),await state(guest));
    throw err;
  }
  const body=await state(player);
  for (const [name,page] of [['player',player],['mirror',mirror],['guest',guest]]) {
    if (process.env.ART_CAPTURE) await page.screenshot({path:process.env.ART_CAPTURE+'.'+name+'.png'});
    if (page===player) continue;
    const view=await state(page);
    assert.ok(view.watchOnly && view.seat < 0 && !view.cart && !view.dock && !view.inside);
    assert.equal(view.mirroredScreen.seat,body.seat);
    assert.equal(view.relay.steps,0);
    assert.ok(view.relay.sent.includes(60));
    for (const k of ['x','y','z']) {
      assert.ok(Math.abs(view.origin[k]-body.origin[k])<.001, name+' camera '+k);
      assert.ok(Math.abs(view.eye[k]-body.origin[k])<.001, name+' physical eye '+k);
      assert.ok(Math.abs(view.forward[k]-body.forward[k])<.001,name+' heading '+k);
    }
    const {x,y,w,h}=view.screenFrame;
    assert.ok(x>=0 && y>=0 && w>0 && h>0 && x+w<=view.grid.width+1 && y+h<=view.grid.height+1);
  }
  assert.ok(body.relay.received.includes(60));
  const lens=[...guestLenses(room.sessions.values(),s=>room.match.seats[s]?.player,1,16)][0];
  for (const k of ['x','y','z']) assert.ok(Math.abs(lens[k]-body.origin[k])<.001,'gold lens '+k);
  const sample=page=>page.evaluate(()=>({
    ...raxOskie(),frames:relay.frames,bytes:relay.bytes,game:window.gameFrames,
  }));
  const [before,local]=await Promise.all([guest,player].map(sample));
  const start=performance.now();
  await player.keyboard.down('w');
  await player.waitForTimeout(2100);
  await player.keyboard.up('w');
  const [after,played]=await Promise.all([guest,player].map(sample));
  const seconds=(performance.now()-start)/1000;
  const rate=count=>Math.round(count/seconds);
  console.log('Player FPS',{rax:rate(played.draws-local.draws),game:rate(played.game-local.game),wall:rate(played.uploads-local.uploads)});
  console.log('Guest FPS',{rax:rate(after.draws-before.draws),received:rate(after.frames-before.frames),wall:rate(after.uploads-before.uploads)},
    rate((after.bytes-before.bytes)/1024),'KiB/s');
  assert.ok(played.uploads>local.uploads && after.uploads>before.uploads && after.frames>before.frames);
  const hop=async()=>{
    const eye=await guest.evaluate(()=>raxDebug().touchButtons.find(b=>b.name==='hop'));
    assert.ok(eye,'the gold eye stays available while the player is at a screen');
    await guest.touchscreen.tap(eye.x+eye.w/2,eye.y+eye.h/2);
  };
  await hop();
  await guest.waitForFunction(()=>raxDebug().guestMode==='chase' && raxDebug().mirroredScreen);
  await hop();
  await guest.waitForFunction(()=>raxDebug().guestMode==='overview' && !raxDebug().mirroredScreen);
  await guest.keyboard.press('v');
  await matching(guest);
  // The on-air camera has the same subject, and must leave it for standby.
  await guest.evaluate(()=>{
    window.station={host:raxDebug().ghostOf,subject:raxDebug().ghostOf};
    window.liveSubjectSeat=()=>station.subject;
    window.liveStandby=true;
  });
  await guest.waitForFunction(()=>!raxDebug().mirroredScreen);
  await guest.evaluate(()=>window.liveStandby=false);
  await matching(guest);
  const hidden=async value=>player.evaluate(value=>{
    if (value) Object.defineProperty(document,'hidden',{configurable:true,value:true});
    else delete document.hidden;
    document.dispatchEvent(new Event('visibilitychange'));
  },value);
  await hidden(true);
  await Promise.all([mirror,guest].map(page=>page.waitForFunction(()=>!raxDebug().mirroredScreen)));
  assert.equal((await state(player)).relay.sent.at(-1),0);
  await hidden(false);
  await Promise.all([mirror,guest].map(matching));
  await player.keyboard.press('Escape');
  await Promise.all([mirror,guest].map(page=>page.waitForFunction(()=>!raxDebug().mirroredScreen)));
  await player.waitForFunction(()=>!raxDebug().dock);
  await faceStone(app,player,POOL_PANEL);
  await player.waitForFunction(()=>raxDebug().focus==='panel:pool-panel');
  await player.keyboard.press('f');
  await player.waitForFunction(()=>raxDebug().dock?.t===1);
  await player.mouse.wheel(0,120);
  await player.waitForFunction(()=>raxDebug().fov > raxDebug().dock.to.zoom*1.2);
  await Promise.all([mirror,guest].map(page=>page.waitForFunction(()=>{
    const {mirroredScreen,dock}=raxDebug();
    return !dock && mirroredScreen?.id==='panel:pool-panel' && mirroredScreen.zoom>1 && raxDebug().poolSurface==='radio';
  })));
  await player.keyboard.press('Escape');
  await Promise.all([mirror,guest].map(page=>page.waitForFunction(()=>!raxDebug().mirroredScreen)));
  assert.deepEqual(errors,[]);
  console.log('The account mirror, gold eye and live camera followed a public screen and released it.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
