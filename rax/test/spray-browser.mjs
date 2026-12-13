// Real launch, walk-on paint, pointer aim and replication through the room.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdtemp,rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE} from '../world.mjs';

const stateDir=await mkdtemp(join(tmpdir(),'rax-spray-'));
delete process.env.RAX_BOWL_WRIST;
const app=createRaxServer({stateDir,guests:true,listHandles:async()=>['tester'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({args:['--enable-unsafe-webgpu']});
  const page=await browser.newPage({viewport:{width:640,height:400}});
  const errors=[];
  page.on('pageerror',e=>{ errors.push(e.message); console.error(e.stack?.slice(0,330)); });
  const free = process.env.RAX_FREE === '1';
  await page.addInitScript(free=>{
    window.acTOKEN='tester';
    if (free) Object.defineProperty(navigator,'webdriver',{get:()=>false});
  },free);
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug');
  const wait=fn=>page.waitForFunction(fn,null,{timeout:20000});
  await wait(()=>window.raxDebug?.()?.seat>=0 && window.rax?.state().you.x!=null);
  const seat=await page.evaluate(()=>window.raxDebug().seat);
  const match=app.rooms.get(STAGE).match;
  const stats=()=>page.evaluate(()=>{
    const {wash,spray,pigment}=document.querySelector('#game').raxStats;
    return {wash,spray,pigment};
  });
  const shot=async name=>{
    if(process.env.RAX_BOWL_CAPTURE) await page.screenshot({path:join(process.env.RAX_BOWL_CAPTURE,name+'.png')});
  };
  if (!free) await page.mouse.click(320,200);
  const can=match.items.get('house-spraypaint');
  assert.ok(can);
  await page.evaluate(()=>window.rax.look('house-spraypaint'));
  await page.waitForTimeout(800);
  console.log('launch',await stats());
  await shot('can');
  assert.ok((await stats()).wash);
  const player=match.seats[seat].player;
  Object.assign(can,{x:player.x,z:player.z,y:0});
  await wait(()=>window.raxDebug().holding==='house-spraypaint');
  await page.waitForFunction(()=>{const age=document.querySelector('#game').raxStats.wash.age;return age>=22 && age<=38},null,{timeout:65000});
  let contacts=0, joined=0;
  const spray=match.bowlPaint.spray.bind(match.bowlPaint);
  match.bowlPaint.spray=(...args)=>{ contacts++; if(args[0]) joined++; return spray(...args); };
  await wait(()=>window.raxDebug().orbitMix===0);
  assert.equal(await page.evaluate(()=>window.raxDebug().freeCursor),free);
  if (free) {
    await page.evaluate(()=>window.rax.look({yaw:0,pitch:0}));
    await page.waitForTimeout(600);
    await page.mouse.move(320,200);
    await page.waitForTimeout(500);
    await shot('aim');
    await page.mouse.down();
    await page.waitForTimeout(550);
    assert.ok(contacts>0,'level gaze hits the marble');
    await page.mouse.move(430,325,{steps:7});
    await page.waitForTimeout(500);
    console.log('free',await stats(),{contacts,joined});
    await shot('free');
    await page.mouse.up();
    await page.mouse.move(190,310);
    await page.mouse.down();
    const before=contacts;
    await page.mouse.move(420,310,{steps:10});
    await page.waitForTimeout(500);
    assert.ok(contacts>before && can.sprayTip,'floor drag');
    console.log('floor',await stats(),{contacts,joined});
  } else {
    await page.mouse.down();
    // Set aim after pointer lock, which can warp the initial mouse position.
    await page.evaluate(async()=>{
      for (let i=0; i<=10; ++i) {
        window.rax.look({yaw:10-i*4,pitch:-38-7*Math.sin(i*.6)});
        await new Promise(requestAnimationFrame);
      }
    });
  }
  await page.waitForTimeout(400);
  console.log('spray',await stats(),{contacts,joined});
  await shot('spray');
  assert.ok(joined>0 && match.bowlPaint.tiles.size>0);
  await wait(()=>document.querySelector('#game').raxStats.pigment>0);
  await page.mouse.up();
  await page.waitForTimeout(600);
  await shot('paint');
  assert.ok(!can.sprayTip);
  if (free) {
    await page.mouse.move(245,308);
    await page.keyboard.down('KeyF');
    await page.keyboard.down('KeyW');
    await page.waitForTimeout(650);
    await shot('walk');
    await page.keyboard.up('KeyW');
    assert.ok(can.sprayTip,'F paints on the move');
    await page.keyboard.up('KeyF');
    await page.waitForTimeout(600);
    assert.ok(!can.sprayTip);
  }
  await page.keyboard.down('KeyX');
  await wait(()=>!window.raxDebug().holding);
  await page.keyboard.up('KeyX');
  assert.equal(can.holder,-1);
  assert.deepEqual(errors,[]);
  console.log('Paint reached the room and the rendered tiles, and X dropped the can.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
