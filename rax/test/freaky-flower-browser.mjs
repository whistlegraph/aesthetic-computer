// node rax/test/freaky-flower-browser.mjs
// Walk up to the south stone in Origin. One press equips both players.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { FLOWER_COUNT, flowerStats, flowerStage, isFlowerGun } from '../freaky-flower.mjs';
import { STAGE, CFG } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-flowers-'));
const app = createRaxServer({stateDir, guests:true, listHandles:async () => ['petal','leaf'],
  verifyIdentity:async token => ({handle:token,sub:'account:'+token})});
const input = process.env.FLOWER_INPUT || 'keys';
const errors = [], capture = process.env.ART_CAPTURE;
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const url = 'http://127.0.0.1:' + app.server.address().port + '/?debug&grain=0&lens=0' + (process.env.FLOWER_GL ? '&gl=1&fovea=0' : '');
  const args = !process.env.FLOWER_GL ? ['--disable-webgl'] : process.platform === 'linux'
    ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist'] : [];
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,args});
  if (capture) await mkdir(capture, {recursive:true});
  async function enter(name) {
    const touch = input === 'touch';
    const viewport = touch ? {width:390,height:744} : process.env.FLOWER_GL ? {width:480,height:300} : {width:960,height:540};
    const page = await browser.newPage({viewport,...(touch && phoneInput)});
    page.on('pageerror', e => {errors.push(e.message);console.error(e.stack);});
    await page.addInitScript(({token,count}) => {
      window.acTOKEN=token;
      // Hear the real decoded one-second slots, including any double starts.
      window.flowerVoices=[];
      const start=AudioBufferSourceNode.prototype.start;
      AudioBufferSourceNode.prototype.start=function(...args) {
        if (Math.abs(this.buffer?.duration-count)<.05 && args[2]<=.95)
          window.flowerVoices.push(Math.floor(args[1]));
        return start.apply(this,args);
      };
    },{token:name,count:FLOWER_COUNT});
    await page.goto(url);
    await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player?.x != null);
    await page.evaluate(() => document.querySelector('#game').setAttribute('data-inspect-hud',''));
    if (process.env.FLOWER_GL)
      await page.waitForFunction(() => document.querySelector('#game').raxStats?.backend === 'webgl2');
    await page.evaluate(() => {
      let last;
      window.dodges=0;
      setInterval(() => {
        const {dodgeAt,you}=rax.state();
        if (dodgeAt == null || dodgeAt===last) return;
        last=dodgeAt;
        window.dodges++;
        // Keep the two players on opposite sides of the stone.
        const lane=raxDebug().seat===0 ? -1.6 : 1.6;
        rax.move({right:you.x>lane ? 1 : -1, fwd:you.z < -10.5 ? .35 : 0, seconds:.23});
      },75);
    });
    return page;
  }
  const a = await enter('petal'), m = app.rooms.get(STAGE).match;
  m.flowerRandom = () => 0;
  m.lastWash = null;
  m.now = () => Date.UTC(2026,11,13);
  async function approach(page,x) {
    const seat = await page.evaluate(() => raxDebug().seat);
    Object.assign(m.seats[seat].player,{x,y:CFG.eyeHeight,z:-10.05,vx:0,vy:0,vz:0,onGround:true,skyEntry:false});
    await page.waitForFunction(() => Math.abs(raxDebug().player.z+10.05)<.35);
    const facing = await page.evaluate(() => rax.look('flower-stone'));
    assert.ok(facing.ok);
    await page.waitForFunction(() => document.querySelector('#game').raxStats?.hudRegions?.some(r => r.id==='flower-hint'),null,{timeout:10000});
  }
  async function press(page,device) {
    const {width,height} = page.viewportSize();
    if (device === 'touch') await page.touchscreen.tap(width/2,height/2);
    else if (device === 'click') await page.mouse.click(width/2,height/2);
    else if (device === 'use') await page.evaluate(() => rax.use());
    else if (device === 'pad') await page.evaluate(async () => {
      const pad = {id:'Xbox Controller', connected:true, index:0, mapping:'standard',
        buttons:Array.from({length:17},()=>({pressed:false,value:0})), axes:[0,0,0,0]};
      Object.defineProperty(navigator,'getGamepads',{configurable:true,value:()=>[pad]});
      const frames = () => new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
      await frames();
      pad.buttons[7]={pressed:true,value:1};
      await frames();
      pad.buttons[7]={pressed:false,value:0};
    });
    else await page.keyboard.press('KeyF');
    await page.waitForFunction(() => window.rax?.state().you.holding?.startsWith('house-ff80-smg-') &&
      rax.state().nearby.some(p => p.kind==='flower'), null,{timeout:15000});
    await delay(350);
    await page.evaluate(() => new Promise(resolve=>requestAnimationFrame(()=>resolve())));
  }
  const snap = async name => {
    if (capture) await a.screenshot({path:join(capture,'ff-'+name+'.png')});
  };
  const parts = page => page.evaluate(() => rax.state().nearby.filter(p => p.kind === 'flower'));
  const waitFor = (page,id,hp) => page.waitForFunction(({id,hp}) =>
    (rax.state().nearby.find(p => p.id === id)?.hp ?? 0) === hp, {id,hp}, {timeout:10000});
  const fire = async (page,id) => {
    // Queue one discrete trigger pull. Holding F is tested in the solo run.
    const sent = await page.evaluate(id => rax.look(id).ok && rax.use().ok, id);
    assert.ok(sent,id);
  };
  const breakPart = async (page,id) => {
    const part = (await parts(page)).find(p => p.id === id);
    assert.ok(part?.exposed, id);
    // Reacquire the moving ribbon as we strafe. Let the final rounds
    // travel before moving on to the next part.
    for (let n=0;n<part.hp*5;n++) {
      const current=(await parts(page)).find(p=>p.id===id);
      if (!current) return;
      // Leave the cut to the second shooter. Extra face rounds can hit
      // the stem through the hole when the two line up during a turn.
      if (id==='flower:face' && current.hp<=4) {
        await delay(520);
        if (!(await parts(page)).some(p=>p.id===id)) return;
      }
      await page.evaluate(id => { if (rax.look(id).ok) rax.use(); },id);
      await delay(125);
    }
    await waitFor(page,id,0);
  };
  const loans = () => [...m.items.values()].filter(it=>isFlowerGun(it.id));
  const active = async () => (await (await fetch(new URL('/release-window',url))).json()).active;
  assert.ok(!m.flower);
  assert.equal(await active(),false);
  const b = await enter('leaf');
  await approach(a,0);
  Object.assign(m.seats[1].player,{x:1.8,y:CFG.eyeHeight,z:-8,vx:0,vy:0,vz:0,onGround:true,skyEntry:false});
  await b.waitForFunction(()=>Math.abs(raxDebug().player.z+8)<.35);
  const otherYaw = await b.evaluate(()=>rax.state().you.yaw);
  const progress = page => page.evaluate(()=>rax.state().flowerProgress);
  assert.deepEqual(await progress(a),{fought:[],beaten:[]});
  await snap('stone');
  await press(a,input);
  await snap('start');
  assert.deepEqual(await a.evaluate(()=>rax.state().flower),
    {number:1,total:FLOWER_COUNT,title:'First Freak',stage:'petals'});
  const hasScheme = page => page.waitForFunction(() =>
    rax.state().you.holding?.startsWith('house-ff80-smg-') &&
    document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id==='scheme'),null,{timeout:5000});
  await Promise.all([hasScheme(a),hasScheme(b)]);
  assert.deepEqual(loans().map(it=>it.holder).sort(),[0,1]);
  assert.equal(await active(),true);
  assert.equal(await b.evaluate(()=>rax.state().you.yaw),otherYaw);
  await b.evaluate(()=>rax.look('flower:top'));
  const yaw = await a.evaluate(() => rax.state().you.yaw);
  assert.ok(Math.abs((yaw+540)%360-180)<10,'turned into the bowl, yaw '+yaw);
  assert.equal((await parts(a)).filter(p => p.exposed).length, 3);
  await fire(a,'flower:face');
  for (let i=0; i<400 && !m.events.some(e => e.type === 'ricochet'); i++) await delay(20);
  assert.ok(m.events.some(e => e.type === 'ricochet'));
  assert.equal(m.flower.hp[3], flowerStats(m.flower).hp[3]);
  await a.waitForFunction(() => !!raxDebug().flower?.ball,null,{timeout:5000});
  await a.waitForFunction(()=>document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id.startsWith('flower-target')),null,{timeout:4500});
  await snap('fireball');
  await breakPart(a,'flower:right');
  await waitFor(b,'flower:right',0);
  assert.deepEqual((await parts(b)).map(p => p.id).sort(), ['flower:face','flower:left','flower:stem','flower:top']);
  await breakPart(b,'flower:left');
  await waitFor(a,'flower:left',0);
  await breakPart(a,'flower:top');
  await waitFor(b,'flower:top',0);
  assert.equal(flowerStage(m.flower), 'face');
  await snap('face');
  await breakPart(b,'flower:face');
  await waitFor(a,'flower:face',0);
  assert.equal(flowerStage(m.flower), 'stem');
  await snap('stem');
  await breakPart(a,'flower:stem');
  await waitFor(b,'flower:stem',0);
  assert.equal(flowerStage(m.flower), 'down');
  assert.equal(m.seats[0].kills, 1);
  assert.equal(m.seats[1].kills || 0, 0);
  await snap('down');
  assert.equal(await active(),false);
  assert.equal(loans().length,0);
  await Promise.all([a,b].map(page => page.waitForFunction(() =>
    !rax.state().flower && !rax.state().you.holding && rax.state().flowerProgress?.beaten.length===1,
    null,{timeout:10000})));
  for (const page of [a,b]) assert.deepEqual(await progress(page),{fought:[1],beaten:[1]});
  assert.match(await a.evaluate(()=>rax.describe()),/Fought 1 of 128, beat 1/);
  await approach(a,0);
  assert.equal(m.flower,null);
  await press(a,input);
  await Promise.all([a,b].map(page => page.waitForFunction(() =>
    rax.state().flower?.number===2 && rax.state().nearby.some(p=>p.kind==='flower' && p.exposed),
    null,{timeout:10000})));
  assert.deepEqual(m.flower.hp,flowerStats(m.flower).hp);
  for (const page of [a,b]) assert.ok(await page.evaluate(() => window.dodges>0));
  await Promise.all([hasScheme(a),hasScheme(b)]);
  await snap('second');
  await b.evaluate(()=>rax.drop());
  await b.waitForFunction(()=>!rax.state().you.holding,null,{timeout:3000});
  await b.waitForFunction(()=>document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id.startsWith('flower-gun')),null,{timeout:4500});
  assert.equal(await active(),true);
  // A solo player can also finish by tracking only the exposed parts.
  await a.keyboard.press('Tab');
  await a.keyboard.down('KeyF');
  await a.waitForFunction(() => raxDebug().flower?.hp.every(n=>n===0),null,{timeout:25000});
  await a.keyboard.up('KeyF');
  assert.equal(m.seats[0].kills,2);
  // Only a real user gesture unlocks audio. A synthetic pad or rax.use()
  // can still complete the whole encounter on a silent client.
  if (['keys','click','touch'].includes(input))
    assert.deepEqual(await a.evaluate(()=>window.flowerVoices),[0,1]);
  assert.ok(m.seats[0].player.health>0);
  assert.deepEqual(errors, []);
  assert.equal(m.flower.number,2);
  await a.waitForFunction(()=>!rax.state().you.holding,null,{timeout:3000});
  assert.equal(await active(),false);
  // Draw the other end of the range and hear its decoded greeting.
  await a.waitForFunction(()=>!rax.state().flower,null,{timeout:10000});
  m.flowerRandom=()=>.999999;
  await approach(a,0);
  assert.deepEqual(await progress(a),{fought:[1,2],beaten:[1,2]});
  assert.deepEqual(await progress(b),{fought:[1],beaten:[1]});
  await a.waitForTimeout(350);
  await snap('progress');
  await press(a,input);
  await Promise.all([hasScheme(a),hasScheme(b)]);
  for (const page of [a,b]) {
    assert.deepEqual(await page.evaluate(()=>rax.state().flower),
      {number:128,total:128,title:'Squiggle Destroyer Ultimate',stage:'petals'});
  }
  await a.waitForFunction(()=>!!raxDebug().flower?.ball,null,{timeout:5000});
  await snap('last');
  assert.deepEqual(await progress(a),{fought:[1,2,128],beaten:[1,2]});
  assert.deepEqual(await progress(b),{fought:[1],beaten:[1]});
  if (['keys','click','touch'].includes(input))
    assert.deepEqual(await a.evaluate(()=>window.flowerVoices),[0,1,127]);
  // A loan alone leaves the collection untouched. Taking a new gun
  // from the open wall starts this player's own attempt in the same fight.
  await b.evaluate(()=>rax.drop());
  await b.waitForFunction(()=>!rax.state().you.holding,null,{timeout:3000});
  await approach(b,0);
  if (capture) {
    await delay(280);
    await b.screenshot({path:join(capture,'ff-rearm.png')});
  }
  const startedAt = m.flower.startedAt;
  await press(b,input);
  assert.equal(m.flower.startedAt,startedAt,'the open hatch re-arms without starting a new fight');
  assert.deepEqual(loans().map(it=>it.holder).sort(),[0,1]);
  await b.waitForFunction(()=>rax.state().flowerProgress.fought.includes(128),null,{timeout:3000});
  assert.deepEqual(await progress(b),{fought:[1,128],beaten:[1]});
  assert.deepEqual(errors,[]);
  console.log('FF 0–2 and 128 •',input,'• two loans, shared draws, separate collections, dodges, gear returned, solo tracking, final greeting');
} catch (error) {
  const match = app.rooms.get(STAGE)?.match;
  console.error('Recent events', match?.events.slice(-10).map(e=>[e.tick,e.type,e.target]));
  for (const context of browser?.contexts() || []) for (const page of context.pages()) {
    console.error(await page.evaluate(() => {
      const d=window.raxDebug?.();
      return {seat:d?.seat,x:d?.player?.x,z:d?.player?.z,y:d?.player?.y,held:d?.holding,flower:d?.flower,
        hints:document.querySelector('#game')?.raxStats?.hudRegions?.map(r=>r.id)};
    }));
    if (capture) await page.screenshot({path:join(capture,'ff-failed-'+browser.contexts().indexOf(context)+'.png')});
  }
  throw error;
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
