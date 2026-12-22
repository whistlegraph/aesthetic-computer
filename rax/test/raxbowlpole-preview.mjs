// A live browser grabs the mast in a flooded Origin. The seat survives a mode switch.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {setTimeout as delay} from 'node:timers/promises';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE,FOCUSED_BOWL} from '../world.mjs';
import {tide,voyage,bowlSurface} from '../bowl-ship.mjs';
import {RAXBOWLPOLE} from '../raxbowlpole.mjs';

const clock=Date.now, start=clock(), shift=Math.round(1000*(32-tide(start/1000).age));
Date.now=()=>clock()+shift;
const app=createRaxServer({guests:true,keeper:'host',defaultBowlMode:FOCUSED_BOWL,listHandles:async()=>[],
  verifyIdentity:async handle=>({handle,sub:'test:'+handle}),resolveHandleColors:async()=>null});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  browser=await chromium.launch({args:['--disable-webgl']});
  const capture=process.env.POLE_CAPTURE, page=await browser.newPage({viewport:{width:capture?900:480,height:capture?640:320}});
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  await page.addInitScript(()=>{window.acTOKEN='rider';window.RTCPeerConnection=undefined;});
  page.setDefaultTimeout(7000);
  await page.route('**/*',r=>r.request().url().startsWith(base) ? r.continue() : r.abort());
  await page.goto(base+'/?debug&grain=0&lens=0');
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player);
  assert.equal(await page.evaluate(()=>raxDebug().bowlMode),FOCUSED_BOWL);
  const m=app.rooms.get(STAGE).match;
  const id=await page.evaluate(()=>raxDebug().seat), seat=m.seats[id];
  const wait=async check=>{
    for (let i=0;i<400;i++) {
      if (check(seat.player)) return;
      await delay(15);
    }
    const {x,y,z,pole,swimming,alive}=seat.player;
    assert.fail(JSON.stringify({check:String(check),x,y,z,pole,swimming,alive,errors}));
  };
  // Move only the starting swimmer into reach. Play the rest through real inputs.
  const grip=async()=>{
    const {wash}=voyage(m.now()/1000,true);
    const y=bowlSurface(wash,0,-.61)+.48;
    Object.assign(seat.player,{x:0,z:-.61,y,skyEntry:false,vx:0,vy:0,vz:0,onGround:false,swimming:true});
    await page.waitForFunction(()=>{const p=raxDebug().player;return Math.hypot(p.x,p.z)<1 && p.y<4.8;});
    await page.keyboard.press('Space');
    await wait(p=>p.pole);
    await page.waitForFunction(hold=>{
      const p=raxDebug().player;
      return Math.abs(Math.hypot(p.x,p.z)-hold)<.005;
    }, RAXBOWLPOLE.hold);
  };
  await grip();
  await page.keyboard.down('w');
  await page.keyboard.down('d');
  await wait(p=>p.pole?.turn>=Math.PI*2 && p.y>7);
  await page.waitForFunction(()=>raxDebug().player.y>7);
  if (capture) await page.screenshot({path:capture+'-spin.png'});
  await page.keyboard.press('Space');
  await wait(p=>p.footTrick==='sideflip');
  await page.keyboard.up('d');
  await page.keyboard.up('w');
  assert.ok(!seat.player.pole);
  await wait(p=>p.swimming && !p.poleCooldown);
  await grip();
  await page.keyboard.down('Control');
  await wait(p=>!p.pole);
  await page.keyboard.up('Control');
  await wait(p=>p.swimming && !p.poleCooldown);
  await grip();
  const response=await fetch(base+'/raxbowl/mode',{
    method:'POST',headers:{authorization:'Bearer host','content-type':'application/json'},
    body:JSON.stringify({mode:'open'}),
  });
  assert.equal(response.status,200);
  await page.waitForFunction(()=>!raxDebug().bowlMode && rax.state().connected && rax.state().you.seated);
  assert.equal(m.seats[id],seat);
  assert.equal(seat.player.pole,undefined);
  assert.deepEqual(errors,[]);
  console.log('Raxbowlpole swim, grab, climb, turn, sideflip, splash, release and reopen passed');
} finally {
  await browser?.close();
  await app.close();
  Date.now=clock;
}
