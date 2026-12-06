import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, STAGE_RACK } from '../world.mjs';

const dir=await mkdtemp(join(tmpdir(),'rax-reticle-'));
const app=createRaxServer({stateDir:dir,guests:true,listHandles:async()=>[]});
let browser;
try {
  await app.ready; app.server.listen(0,'127.0.0.1'); await once(app.server,'listening');
  browser=await chromium.launch(existsSync('/Applications/Google Chrome.app')?{channel:'chrome'}:{});
  const page=await browser.newPage({viewport:{width:760,height:480}});
  page.setDefaultTimeout(10000);
  await page.addInitScript(()=>{
    localStorage.setItem('rax-stats','1');
    const pad={id:'Xbox Controller',mapping:'standard',index:0,connected:true,axes:[0,0,0,0],
      buttons:Array.from({length:17},()=>({value:0,pressed:false}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
    window.padLock=async()=>{
      pad.buttons[5]={value:1,pressed:true};
      await new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
      pad.buttons[5]={value:0,pressed:false};
    };
    const send=WebSocket.prototype.send;
    WebSocket.prototype.send=function(message) {
      if (typeof message==='string' && message.startsWith('{')) {
        const packet=JSON.parse(message);
        if(packet.type==='reticle') window.sentStamp=packet.stamp;
      }
      return send.call(this,message);
    };
    window.region=id=>document.querySelector('#game')?.raxStats?.hudRegions?.some(r=>r.id===id);
  });
  const errors=[]; page.on('pageerror',e=>{ errors.push(e.message); console.error(e.message); });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug');
  await page.waitForFunction(()=>window.raxDebug?.().alive);
  const room=app.rooms.get(STAGE), match=room.match, me=match.seats.find(Boolean);
  const id='house-smg-stage', gun=match.items.get(id);
  await page.keyboard.press('ArrowUp');
  await page.evaluate(()=>raxLook({yaw:100,pitch:70}));
  await page.waitForFunction(()=>window.sentStamp==='' && region('reticle')===false);
  const peer=match.join();
  const otherGun=[...match.items.values()].find(i=>i.kind==='shoot' && i.id!==id);
  otherGun.holder=peer;
  await page.waitForTimeout(350);
  assert.equal(await page.evaluate(()=>window.sentStamp), '');
  assert.equal(await page.evaluate(()=>region('reticle')),false);
  Object.assign(me.player,{x:gun.x,y:1.7,z:STAGE_RACK.z-1.8,yaw:0,pitch:-19,vx:0,vy:0,vz:0});
  me.player.life++;
  await page.waitForFunction(z=>Math.abs(raxDebug().player.z-z)<.08,me.player.z);
  await page.evaluate(()=>raxLook({yaw:0,pitch:-19}));
  await page.waitForFunction(id=>raxDebug().focus===id,id);
  await page.evaluate(()=>padLock());
  await page.waitForFunction(()=>raxDebug().lock && raxDebug().lockCursor && region('target-bracket'));
  assert.equal(await page.evaluate(()=>window.sentStamp),'','target cursor stays local to the interaction');
  await page.evaluate(()=>padLock());
  await page.waitForFunction(()=>!raxDebug().lock);
  await page.evaluate(()=>raxLook({yaw:0,pitch:-19}));
  await page.keyboard.press('KeyE');
  await page.waitForFunction(id=>raxDebug().holding===id,id);
  await page.evaluate(()=>raxLook({yaw:100,pitch:70}));
  await page.waitForFunction(()=>region('reticle') && window.sentStamp?.length>0);
  gun.ammo=0;
  await page.waitForTimeout(350);
  assert.ok(await page.evaluate(()=>region('reticle') && window.sentStamp.length>0),'empty gun remains equipped');
  await page.keyboard.down('KeyX'); await page.waitForTimeout(700); await page.keyboard.up('KeyX'); // (X held drops: Q is unbound)
  await page.waitForFunction(()=>!raxDebug().holding && window.sentStamp==='' && !region('reticle'));
  assert.deepEqual(errors,[]);
  console.log('Empty hands and peer-held guns had no weapon reticle. Contextual lock remained usable. Pickup, empty magazine and drop updated the local HUD and shared stamp.');
} finally { await browser?.close(); await app.close(); await rm(dir,{recursive:true,force:true}); }
