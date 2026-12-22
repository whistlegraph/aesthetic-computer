// A pen is a direct way to draw on a panel, even on a desktop with no
// touch screen. Bringing it near the surface must not change the HUD.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { kioskPlan } from '../kiosks-plan.mjs';

const app=createRaxServer({oneRoom:false,guests:true,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port+'/';
  const channel=process.env.RAX_CHROME_CHANNEL || undefined;
  browser=await chromium.launch({channel,args:['--enable-unsafe-swiftshader',
    ...(channel && process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [])]});
  const kiosk=kioskPlan('lobby')[0];
  for (const hasTouch of [false,true]) {
    const page=await browser.newPage({hasTouch,viewport:{width:800,height:480},
      userAgent:hasTouch ? 'Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 Chrome/145.0.0.0 Safari/537.36' : undefined});
    page.setDefaultTimeout(15000);
    const events=[],errors=[];
    page.on('pageerror',e=>errors.push(e.message));
    page.on('websocket',ws=>ws.on('framesent',({payload})=>{
      if (typeof payload!=='string') return;
      const e=JSON.parse(payload);
      if (e.type==='panel' && e.id===kiosk.id) events.push(e);
    }));
    await page.route('**/*',r=>r.request().url().startsWith(base) ? r.continue() : r.abort());
    await page.route('**/kidlisp-source?*',r=>r.fulfill({json:{source:'(wipe blue)'}}));
    await page.addInitScript(()=>Object.defineProperty(navigator,'getGamepads',{value:()=>[]}));
    await page.goto(base+'?debug&room=lobby&gl=1');
    await page.waitForFunction(id=>window.raxDebug?.().player && raxDebug().panels.includes(id),kiosk.id);
    const seat=await page.evaluate(()=>{
      const game=document.querySelector('#game');
      game.setAttribute('data-inspect-hud','');
      game.addEventListener('pointermove',e=>{if (e.pointerType==='pen') window.sawPen=true});
      return raxDebug().seat;
    });
    const check=async label=>{
      const state=await page.evaluate(async()=>{
        await new Promise(r=>requestAnimationFrame(()=>requestAnimationFrame(r)));
        const {pointerSource,controlMode,touchButtons,touchPad}=raxDebug();
        const hud=document.querySelector('#game').raxStats.hudRegions;
        return [pointerSource,controlMode,touchButtons,touchPad,hud.filter(r=>r.id.startsWith('touch-'))];
      });
      assert.deepEqual(state,['mouse','keys',[],null,[]],label);
    };
    await check('desktop at rest');
    const cdp=await page.context().newCDPSession(page);
    const pen=(type,x,down=false)=>cdp.send('Input.dispatchMouseEvent',{type,pointerType:'pen',x,y:240,
      button:type==='mouseMoved' ? 'none' : 'left',buttons:down ? 1 : 0,force:down ? .6 : 0});
    await pen('mouseMoved',345);
    await page.waitForFunction(()=>window.sawPen);
    await check('pen hover');
    const body=app.rooms.get('lobby').match.seats[seat].player;
    Object.assign(body,{x:kiosk.x,z:kiosk.z-1.8,y:1.7,yaw:0,pitch:0,life:body.life+1});
    await page.waitForFunction(({x,z})=>Math.hypot(raxDebug().player.x-x,raxDebug().player.z-z+1.8)<.2,kiosk);
    await page.evaluate(()=>raxLook({yaw:0,pitch:0}));
    await page.waitForFunction(id=>raxDebug().focus==='panel:'+id,kiosk.id);
    await pen('mousePressed',390,true);
    await check('pen contact');
    await pen('mouseMoved',408,true);
    await pen('mouseMoved',425,true);
    await check('pen drag');
    await pen('mouseReleased',425);
    await check('pen release');
    assert.equal(events[0]?.name,'touch');
    assert.ok(events.some(e=>e.name==='draw' && e.x!==events[0].x));
    assert.equal(events.at(-1)?.name,'lift');
    if (hasTouch) {
      await page.touchscreen.tap(400,240);
      await check('desktop finger');
    }
    await page.evaluate(()=>document.querySelector('#game').dispatchEvent(
      new PointerEvent('pointermove',{pointerType:'',movementX:4,bubbles:true})));
    await check('unidentified pointer');
    await page.keyboard.press('KeyT');
    await check('desktop chat');
    await page.keyboard.press('Escape');
    await page.keyboard.down('KeyA');
    await page.waitForFunction(x=>Math.abs(raxDebug().player.x-x)>.05,kiosk.x);
    await page.keyboard.up('KeyA');
    await check('keyboard after drawing');
    assert.deepEqual(errors,[]);
    console.log(hasTouch ? 'Touchscreen PC' : 'Desktop','kept keyboard controls through pen hover, drawing and release.');
    await page.close();
  }
} finally {
  await browser?.close();
  await app.close();
}
