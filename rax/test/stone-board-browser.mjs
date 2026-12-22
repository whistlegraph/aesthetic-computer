// Visit each court game by address. Use the same controls as a player,
// including a tap on the stone, without adjusting the position or the aim.
import { chromium } from 'playwright';
import { once } from 'node:events';
import { mkdir } from 'node:fs/promises';
import { join } from 'node:path';
import assert from 'node:assert/strict';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { FUNGUS_ROOM } from '../fungus-room.mjs';
import { tide } from '../bowl-ship.mjs';
import { boardReach } from '../stone-board.mjs';

const {ART_CAPTURE:dir,RAX_CHROME_CHANNEL:channel,RAX_TOUCH:touch}=process.env;
if(dir) await mkdir(dir,{recursive:true});
const now=Date.now, offset=(Number(process.env.RAX_BOARD_TIDE || 68)-tide(now()/1000).age)*1000;
Date.now=()=>now()+offset;
const browser=await chromium.launch({channel,args:['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist']});
const viewport=touch ? {width:410,height:780} : {width:1280,height:720};
const errors=[];
try {
  for(const [address,key] of Object.entries({
    stones:'jungle',obby:'obby','sad-campfire':'campfire','fungushead-door':'drawing',
    flower:'flower',raxball:'soccer','rocket-fight':'rocket',raxette:'saber','flying-heads':'flying-heads',
  })) {
    const app=createRaxServer({defaultBowlMode:'open',guests:false,listHandles:async()=>['rose'],
      resolveHandleColors:async()=>null,steamListed:async()=>false,verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
    await app.ready;
    app.server.listen(0,'127.0.0.1');
    await once(app.server,'listening');
    const base='http://127.0.0.1:'+app.server.address().port+'/';
    const page=await browser.newPage({viewport,hasTouch:!!touch});
    page.setDefaultTimeout(14000);
    const snap=async name=>{if(dir) await page.screenshot({path:join(dir,name+'.png')});};
    page.on('pageerror',e=>errors.push(e.message));
    page.on('console',m=>{if(/stopped drawing|TypeError|ReferenceError/.test(m.text())) errors.push(m.text().slice(0,165));});
    await page.addInitScript(offset=>{
      const clock=Date.now;
      Date.now=()=>clock()+offset;
      window.acTOKEN='rose';
      window.RTCPeerConnection=undefined;
    },offset);
    await page.route('**/*',r=>r.request().url().startsWith(base) ? r.continue() : r.abort());
    try {
      await page.goto(base+'~'+address+'?debug&grain=0&gl=1&fovea=0');
      await page.waitForFunction(key=>window.raxDebug?.().readyStone===key && !raxDebug().walkingToPoint,key);
      await page.waitForTimeout(300);
      const m=app.rooms.get(STAGE).match;
      const seat=await page.evaluate(()=>raxDebug().seat);
      assert.ok(boardReach(m.seats[seat].player));
      await snap(address);
      if (touch) await page.touchscreen.tap(viewport.width/2,viewport.height/2);
      else if (['flower','saber','campfire','drawing'].includes(key)) await page.mouse.click(viewport.width/2,viewport.height/2);
      else await page.keyboard.press('KeyF');
      if (key==='jungle') {
        await page.waitForFunction(()=>/into the Jungle/.test(rax.state().notice));
        await page.waitForTimeout(600);
        assert.ok(m.jungleDoor>m.tick);
        await snap('open');
      } else if (key==='drawing') await page.waitForFunction(to=>rax.state().room===to,FUNGUS_ROOM);
      else {
        const scheme=key==='campfire'?'obby':key;
        await page.waitForFunction(scheme=>raxDebug().bowlScheme===scheme,scheme,{timeout:4000});
        assert.equal(m.bowlScheme,scheme);
        if (scheme==='obby') assert.equal(m.obby.song,key==='campfire'?'fire':'imab');
      }
      console.log(address,key,'passed');
    } catch(error) {
      await snap(address+'-error');
      console.log(address,await page.evaluate(()=>[window.rax?.state().you,window.raxDebug?.().readyStone,window.raxDebug?.().bowlScheme]),errors);
      errors.push(address+' '+error.message);
    } finally {
      await page.context().close();
      await app.close();
    }
  }
} finally {await browser.close();}
assert.deepEqual(errors,[]);
