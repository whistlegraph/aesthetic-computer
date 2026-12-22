// RAX_CHROME_CHANNEL=chrome node rax/test/portrait-controls-browser.mjs
// RAX_TOUCH_CAPTURE points to an existing directory for screenshots.
// RAX_TEST_GUEST=1 runs the same controls on a local guest-enabled server.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium, devices } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-portrait-'));
const guest = process.env.RAX_TEST_GUEST === '1';
const app = createRaxServer({ stateDir, oneRoom:true, guests:guest, listHandles:async()=>['tester'],
  verifyIdentity:async token=>({handle:token,sub:'test:'+token}) });
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const channel = process.env.RAX_CHROME_CHANNEL || undefined;
  const gl = channel && process.platform === 'linux';
  const graphics = gl ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist'] : ['--enable-unsafe-swiftshader'];
  browser = await chromium.launch({channel, args:[...graphics,'--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  const page = await browser.newPage({...devices['iPhone 13'], viewport:{width:390,height:844}, deviceScaleFactor:1});
  const errors = [];
  page.on('pageerror',e=>{errors.push(e.message); console.error(e.message);});
  if (!guest) await page.addInitScript(()=>{window.acTOKEN='tester';});
  const shot = async name => {
    if (process.env.RAX_TOUCH_CAPTURE) await page.screenshot({path:join(process.env.RAX_TOUCH_CAPTURE,name+'.png')});
  };
  const cdp = await page.context().newCDPSession(page);
  const touch = (type,...touchPoints) => cdp.send('Input.dispatchTouchEvent',{type,touchPoints});
  const data = () => page.evaluate(()=>{const d=raxDebug();
    return {yaw:d.yaw,pitch:d.pitch,player:d.player,seat:d.seat,third:d.third,buttons:d.touchButtons,
      pad:d.touchPad,walking:d.walkingToPoint,keys:d.heldControls};});
  const center = (b,id) => ({id,x:b.x+b.w/2,y:b.y+b.h/2});
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug'+(gl ? '&gl=1' : ''));
  await page.waitForFunction(()=>window.raxDebug?.().touchPad?.home && raxDebug().player && raxDebug().orbitMix===0);
  // A fresh arrival drops in from the sky. Test jump height from the floor.
  await page.waitForFunction(()=>raxDebug().player.y<1.9);
  await page.waitForTimeout(500);
  const initial = await data();
  assert.equal(initial.third,true);
  assert.ok(initial.pitch>-20 && initial.pitch<=0, 'the view comes up on landing');
  assert.match(await page.locator('#game').getAttribute('aria-label'),/drag the left stick/);
  assert.equal(initial.pad.scheme,'sticks');
  await shot('portrait');
  const {x,y,r} = initial.pad.home;
  const left = {id:1,x,y}, right = {id:2,x:304,y:368};
  const forward = {...left,y:y-r-4};
  const room = app.rooms.get(STAGE);
  const session = [...room.sessions.values()].find(s=>s.seat===initial.seat);
  assert.ok(session);
  assert.equal(!!session.handle,!guest);
  const match = room.match;
  // Simulation replaces the player object at each tick. Always read
  // the current pose when checking movement against the server.
  const body = () => match.seats[initial.seat].player;
  const {x:startX,z:startZ,y:floor} = body();
  const distance = () => Math.hypot(body().x-startX,body().z-startZ);
  await touch('touchStart',right);
  await page.waitForTimeout(440);
  assert.equal((await data()).pad.run,null);
  await touch('touchEnd');
  await page.touchscreen.tap(x,y);
  await page.touchscreen.tap(260,504);
  await page.waitForTimeout(250);
  assert.equal((await data()).walking,false);
  assert.ok(distance()<.1,'no movement from taps or a stationary hold');

  await touch('touchStart',right);
  await touch('touchStart',right,left);
  assert.ok((await data()).pad.stick && (await data()).pad.look);
  await touch('touchMove',{...right,x:207,y:300},forward);
  await page.waitForFunction(before=>Math.abs((raxDebug().yaw-before.yaw+540)%360-180)>25 &&
    raxDebug().pitch>before.pitch+12 &&
    Math.hypot(raxDebug().player.x-before.player.x,raxDebug().player.z-before.player.z)>.25,initial,{timeout:5000});
  await assertEventually(()=>distance()>.25,'server accepted stick movement');
  await shot('running');
  const jump = center(initial.buttons.find(b=>b.name==='jump'),3);
  await touch('touchStart',{...right,x:207,y:300},forward,jump);
  await page.waitForFunction(y=>raxDebug().player.y>y+.2,initial.player.y,{timeout:4000});
  await assertEventually(()=>body().y>floor+.2,'server accepted jump');
  await touch('touchCancel');
  const reset = await data();
  assert.equal(reset.pad.stick,null);
  assert.equal(reset.pad.look,null);
  assert.equal(reset.keys.includes('Space'),false);
  assert.equal(reset.walking,false);

  // Put a real weapon in this player's hand and test the real trigger path.
  const gun = {id:'touch-test',kind:'shoot',holder:initial.seat,x:0,y:1,z:0,ammo:40,auto:true,cool:[]};
  match.items.set(gun.id,gun);
  // Give the local room a second target so the weapon safety releases.
  match.drones.push({id:81,x:9,y:1,dir:1,alive:true});
  await page.waitForFunction(()=>raxDebug().touchButtons.some(b=>b.name==='fire'));
  const armed = await data();
  const fire = center(armed.buttons.find(b=>b.name==='fire'),4);
  assert.deepEqual(armed.buttons.slice(0,2),initial.buttons.slice(0,2));
  await shot('equipped');
  const ammo = gun.ammo;
  // Zoom with the right hand while holding the stick. The third finger
  // must not use the old spare-finger trigger.
  const extra = {id:5,x:210,y:360};
  await touch('touchStart',left);
  await touch('touchStart',left,right);
  await touch('touchStart',left,right,extra);
  assert.ok((await data()).pad.pinch);
  await page.waitForTimeout(220);
  await touch('touchEnd');
  assert.equal(gun.ammo,ammo);
  assert.equal((await data()).pad.stick,null);
  await touch('touchStart',fire);
  await touch('touchMove',{...fire,x:fire.x-90});
  await page.waitForFunction(yaw=>Math.abs((raxDebug().yaw-yaw+540)%360-180)>20,armed.yaw,{timeout:5000});
  await page.waitForTimeout(280);
  await touch('touchEnd');
  assert.ok(gun.ammo<ammo,'the fire button shoots while aiming');
  assert.equal((await data()).keys.includes('KeyF'),false);
  for (const [width,height] of [[320,568],[844,390],[768,1024]]) {
    await page.setViewportSize({width,height});
    await page.waitForFunction(w=>document.querySelector('#game').clientWidth===w,width);
    const {buttons,pad} = await data();
    assert.ok(buttons.length>=3);
    for (const b of buttons) {
      assert.ok(b.x>=pad.home.x+pad.home.r && b.x+b.w<=width && b.y>=0 && b.y+b.h<=height);
    }
    await shot('screen-'+width);
  }
  assert.deepEqual(errors,[]);
  console.log('Portrait touch passed for',guest?'a local guest.':'a handle.','Taps, hold, move, aim, jump, cancel, drag firing and rotation.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}

async function assertEventually(check, message) {
  const by = Date.now()+3000;
  while (Date.now()<by) {
    if (check()) return;
    await new Promise(resolve=>setTimeout(resolve,16));
  }
  assert.fail(message);
}
