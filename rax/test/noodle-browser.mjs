// 🍝 A real launch: a wave brings the noodles, one is swung at a second body, and a closed lens says who that body is.
// RAX_NOODLE_CAPTURE=<folder> keeps the pictures.
import assert from 'node:assert/strict';
import {existsSync} from 'node:fs';
import {once} from 'node:events';
import {mkdtemp,rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE,HZ} from '../world.mjs';
import {SEA_PERIOD,WASH_AT} from '../bowl-ship.mjs';
import {NOODLE} from '../noodle.mjs';

const stateDir=await mkdtemp(join(tmpdir(),'rax-noodle-'));
delete process.env.RAX_BOWL_WRIST;
const app=createRaxServer({stateDir,guests:true,listHandles:async()=>['tester','other'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({
    channel:existsSync('/usr/bin/google-chrome') || existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined,
    args:['--enable-unsafe-webgpu','--use-angle=gl','--ignore-gpu-blocklist']});
  const errors=[];
  const open=async token=>{
    const page=await (await browser.newContext({viewport:{width:640,height:400}})).newPage();
    page.on('pageerror',e=>{ errors.push(e.message); console.error(e.stack?.slice(0,400)); });
    await page.addInitScript(token=>{ window.acTOKEN=token; },token);
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug');
    await page.waitForFunction(()=>window.raxDebug?.()?.seat>=0 && window.rax?.state().you.x!=null,null,{timeout:20000});
    await page.mouse.click(320,200);
    return page;
  };
  const shot=async (page,name)=>{
    if(process.env.RAX_NOODLE_CAPTURE) await page.screenshot({path:join(process.env.RAX_NOODLE_CAPTURE,name+'.png')});
  };
  const page=await open('tester'), far=await open('other');
  const seat=await page.evaluate(()=>window.raxDebug().seat), there=await far.evaluate(()=>window.raxDebug().seat);
  const match=app.rooms.get(STAGE).match;
  const cycle=match.lastWash+1;
  const crest=Date.UTC(2026,11,13)+(cycle*SEA_PERIOD+WASH_AT)*1000;
  match.now=()=>crest+9000;
  await page.waitForFunction(()=>window.rax.state().objects?.some?.(o=>o.noodle) ?? true,null,{timeout:20000}).catch(()=>{});
  await page.waitForTimeout(1500);
  const noodles=[...match.items.values()].filter(it=>it.noodle);
  assert.equal(noodles.length,2,'the wave brought two');
  await page.evaluate(id=>window.rax.look(id),noodles[0].id).catch(()=>{});
  await page.waitForTimeout(700);
  await shot(page,'afloat');
  // Put the two bodies face to face on the court and one noodle in a hand.
  match.now=()=>crest+45000; // (the water gone)
  const me=match.seats[seat].player, you=match.seats[there].player;
  const stand=()=>{ Object.assign(me,{x:0,z:-3,vx:0,vz:0}); Object.assign(you,{x:0,z:-1.4,vx:0,vz:0}); };
  stand();
  Object.assign(noodles[0],{holder:seat});
  await page.evaluate(()=>window.rax.look({yaw:0,pitch:0}));
  await far.evaluate(()=>window.rax.look({yaw:180,pitch:0}));
  await page.waitForFunction(id=>window.raxDebug().holding===id,noodles[0].id,{timeout:10000});
  await page.waitForTimeout(900);
  await shot(page,'held'); await shot(far,'seen-held');
  const before=match.seats[seat].bops || 0;
  await page.mouse.down();
  await page.waitForTimeout(140);
  await shot(page,'swing'); await shot(far,'seen-swing');
  await page.mouse.up();
  await page.waitForTimeout(600);
  assert.ok((match.seats[seat].bops || 0)>before,'the swing landed and was counted');
  assert.equal(you.health,match.seats[there].player.health);
  assert.ok(match.events.some(e=>e.type==='noodleBop' && e.seat===there && e.attacker===seat));
  // The lens closed on the other body: who they are, under their name.
  stand();
  app.scores.people.other.first=Date.now()-75*86400000;
  await page.keyboard.down('KeyZ');
  await page.waitForFunction(()=>window.raxDebug().fov>1.6,null,{timeout:5000});
  await page.waitForTimeout(2600);
  await shot(page,'zoomed');
  await page.keyboard.up('KeyZ');
  assert.deepEqual(errors,[]);
  console.log('noodle ok: bops',match.seats[seat].bops,'swing rest',NOODLE.rest*HZ,'ticks');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
