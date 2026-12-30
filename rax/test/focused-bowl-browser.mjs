// Switch active players in and out of focus without a browser refresh or a socket change.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { CFG, FOCUSED_BOWL, STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(),'focused-bowl-'));
const capture = process.env.ART_CAPTURE;
const app = createRaxServer({enableRC:true, enableSideBowl:true, stateDir:dir, guests:true, keeper:'host', listHandles:async()=>[],
  verifyIdentity:async token=>({handle:token,sub:'test:'+token}), resolveHandleColors:async()=>null});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:'+app.server.address().port;
  const change = async mode => {
    const r = await fetch(base+'/raxbowl/mode',{method:'POST', body:JSON.stringify({mode}),
      headers:{authorization:'Bearer host','content-type':'application/json'}});
    assert.equal(r.status,200);
    assert.equal((await r.json()).mode,mode);
  };
  browser = await chromium.launch({args:['--disable-webgl']});
  const errors = [];
  const enter = async (address,handle) => {
    const page = await browser.newPage({viewport:{width:960,height:540}});
    page.on('pageerror', e => { errors.push(e.message); console.error(e.stack); });
    await page.addInitScript(name => {
      window.acTOKEN = name;
      window.RTCPeerConnection = undefined;
      window.presses = 0;
      const send = WebSocket.prototype.send;
      WebSocket.prototype.send = function(data) {
        if (typeof data === 'string' && data.includes('"type":"saber-open"')) window.presses++;
        send.call(this,data);
      };
    },handle);
    await page.goto(base+address+'?debug&grain=0&lens=0');
    await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player);
    await page.evaluate(() => document.querySelector('#game').setAttribute('data-inspect-hud',''));
    return page;
  };
  const page = await enter('/~raxette','rose');
  const room = app.rooms.get(STAGE), m = room.match;
  m.lastWash = null;
  m.now = () => Date.UTC(2026,11,13,0,1,30);
  const seat = await page.evaluate(() => raxDebug().seat);
  const visit = m.seats[seat];
  const hint = enabled => page.waitForFunction(show => {
    const hud = document.querySelector('#game').raxStats?.hudRegions;
    return hud && hud.some(r=>r.id==='saber-hint') === show;
  }, enabled);
  const snap = async name => {
    await page.waitForTimeout(300);
    if (!capture) return;
    await mkdir(capture,{recursive:true});
    await page.screenshot({path:join(capture,name+'.png')});
  };
  const checkFocus = async client => {
    await client.waitForFunction(mode => {
      const d=raxDebug(), canvas=document.querySelector('#game');
      return d.bowlMode===mode && d.player && !d.player.skyEntry && !d.rc && !d.trampBowl && !canvas.raxStats?.rc;
    },FOCUSED_BOWL);
    assert.equal(await client.evaluate(()=>!!raxDebug().walkingToPoint),false);
    assert.deepEqual(await client.evaluate(()=>rax.state().nearby.filter(item=>/^(trampbowl$|rc-remote-)/.test(item.id))),[]);
    assert.doesNotMatch(await client.locator('#game').getAttribute('aria-label'),/RC car|RC remote|grab mast|Alphabet trampoline/i);
  };
  await hint(true);
  await snap('rack');
  await page.keyboard.press('KeyF');
  await page.waitForFunction(() => raxDebug().bowlScheme==='saber');
  await change(FOCUSED_BOWL);
  await page.waitForFunction(mode => rax.state().bowlMode===mode, FOCUSED_BOWL);
  await hint(false);
  await snap('focused');
  await checkFocus(page);
  assert.equal(m.seats[seat],visit);
  assert.equal(m.bowlScheme,null);
  assert.doesNotMatch(await page.evaluate(() => rax.describe()),/saber rack|Rocket Fight panel|Flower stone|No Paint|Jukebox/i);
  await page.keyboard.press('KeyF');
  await page.waitForTimeout(200);
  assert.equal(await page.evaluate(() => window.presses),1);
  assert.equal(m.bowlScheme,null);
  await page.waitForFunction(()=>!raxDebug().soccer);
  for (const [word,name] of [['nopaint','ice'],['rc','racer'],['trampbowl','jumper']]) {
    const second = await enter('/~'+word,name);
    await checkFocus(second);
    assert.doesNotMatch(await second.evaluate(() => rax.describe()),/saber rack|Rocket Fight panel|Flower stone|No Paint|Jukebox/i);
    await second.close();
  }
  await change('open');
  await hint(true);
  await page.waitForFunction(()=>raxDebug().rc?.cars.length===1 && raxDebug().trampBowl);
  await snap('reopened');
  assert.equal(m.seats[seat],visit);
  await page.keyboard.press('KeyF');
  await page.waitForFunction(() => raxDebug().bowlScheme==='saber');
  assert.equal(await page.evaluate(() => window.presses),2);
  await page.keyboard.press('KeyX');
  await hint(true);
  const paint = await enter('/~nopaint','ice');
  await paint.waitForFunction(() => raxDebug().dock?.id==='panel:no-paint' && raxDebug().dock.t===1);
  const painter = await paint.evaluate(()=>raxDebug().seat);
  const otherVisit = m.seats[painter];
  await change(FOCUSED_BOWL);
  await paint.waitForFunction(mode => rax.state().bowlMode===mode && !raxDebug().dock,FOCUSED_BOWL);
  assert.equal(m.seats[painter],otherVisit);
  assert.doesNotMatch(await paint.evaluate(()=>rax.describe()), /No Paint|Jukebox/i);
  await change('open');
  await paint.waitForFunction(()=>rax.state().nearby.some(s=>s.name.startsWith('No Paint')));
  assert.equal(await paint.evaluate(()=>raxDebug().dock),null);
  const car=m.rc.cars[0];
  Object.assign(visit.player,{x:car.rx,y:CFG.eyeHeight,z:car.rz,vx:0,vy:0,vz:0,swimming:false,onGround:true});
  for (const action of ['take','drive']) assert.ok(m.remoteControl(seat,action,0,m.bowlTurn));
  await page.waitForFunction(()=>raxDebug().rc?.driving && document.querySelector('#game').raxStats?.rc?.chase);
  await change(FOCUSED_BOWL);
  await checkFocus(page);
  assert.equal(m.seats[seat],visit);
  assert.equal(car.owner,-1);
  assert.deepEqual(errors,[]);
  console.log('Live rack, held saber, focused court, cold links, No Paint, RC release and reopen passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
