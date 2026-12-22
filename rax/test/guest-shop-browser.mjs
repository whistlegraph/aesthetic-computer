// Two real pages, separate identities, one shared shop. No external checkout.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium, devices } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { GIB_ROOM } from '../partitions.mjs';

const stateDir=await mkdtemp(join(tmpdir(),'rax-shared-shop-'));
const capture=process.env.GIB_T_CAPTURE;
let chosen='';
const app=createRaxServer({stateDir,guests:false,guestPlay:true,oneRoom:true,
  listHandles:async()=>['walker'],resolveHandleColors:async()=>null,
  verifyIdentity:async token=>({handle:token==='new-user'?chosen:token,sub:'fixture:'+token})});
const errors=[];
let browser;
try {
  if (capture) await mkdir(capture,{recursive:true});
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--enable-unsafe-swiftshader','--disable-background-timer-throttling',
      ...(process.env.RAX_CHROME_CHANNEL && process.platform==='linux'?['--enable-gpu','--use-angle=gl']:[]),
      '--disable-renderer-backgrounding','--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  const base='http://127.0.0.1:'+app.server.address().port;
  const shot=async(page,name)=>{
    const failure=page.locator('[role=alertdialog]');
    if (await failure.count()) assert.fail(await failure.first().getAttribute('aria-label'));
    if (!capture) return;
    await page.waitForTimeout(450);
    await page.screenshot({path:join(capture,name+'.png')});
  };
  async function visit(mobile,word='',handle='') {
    const page=await browser.newPage(mobile?{...devices['iPhone 13'],deviceScaleFactor:1}:
      {viewport:{width:960,height:600}});
    page.setDefaultTimeout(14000);
    if(handle) await page.addInitScript(name=>{window.acTOKEN=name;},handle);
    await page.route('**/prompt:noglaze*',r=>r.fulfill({contentType:'text/html',body:
      '<script>parent.postMessage({type:"rax:prompt",action:"ready"},location.origin)</script>'+
      '<button onclick="parent.postMessage({type: &quot;rax:prompt&quot;,action: &quot;show&quot;},location.origin)">Return</button>'}));
    page.on('pageerror',e=>{errors.push(e.message);console.error(e.message);});
    page.on('response',r=>{if(r.status()>=500 && r.url().startsWith(base)) errors.push(r.status()+' '+r.url());});
    const res=await page.goto(base+'/'+word+'?debug&gl');
    assert.equal(res.status(),200);
    await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player && !raxDebug().orbitMix);
    return page;
  }
  const wait=async(test,message)=>{
    for(let i=0;i<360 && !test();i++) await delay(25);
    assert.ok(test(),message);
  };
  const phone=await visit(true);
  await phone.waitForFunction(()=>raxDebug().trial && raxDebug().touchPad?.home && raxDebug().player.y<1.9);
  const origin=app.rooms.get(STAGE);
  origin.match.now=()=>Date.UTC(2026,11,13);
  const user=[...origin.sessions.values()].find(m=>m.trial);
  assert.ok(user && user.seat>=0);
  const getSeat=()=>user.room.match.seats[user.seat];
  const handle=phone.locator('#trial-handle');
  await handle.waitFor({state:'visible'});
  await wait(()=>getSeat().player.onGround,'sky entry');
  await shot(phone,'guest');
  const cdp=await phone.context().newCDPSession(phone);
  const touch=(type,...touchPoints)=>cdp.send('Input.dispatchTouchEvent',{type,touchPoints});
  const start=async()=>{
    const {x,y,r}=await phone.evaluate(()=>raxDebug().touchPad.home);
    await touch('touchStart',{x,y,id:1});
    await touch('touchMove',{x,y:y-r-4,id:1});
  };
  const end=()=>touch('touchEnd');
  const z=getSeat().player.z;
  await start();
  await wait(()=>Math.abs(getSeat().player.z-z)>.55,'guest can run');
  await end();
  await wait(()=>getSeat().player.onGround,'standing');
  const hop=await phone.evaluate(()=>raxDebug().touchButtons.find(b=>b.name==='jump'));
  assert.ok(hop);
  await phone.touchscreen.tap(hop.x+hop.w/2,hop.y+hop.h/2);
  await wait(()=>getSeat().player.vy>0,'guest can jump');
  await wait(()=>getSeat().player.onGround,'landed');
  console.log('Guest stick and jump passed');

  const web=await visit(false,'~gib','walker');
  const shop=app.rooms.get(GIB_ROOM);
  assert.ok(shop);
  const other=[...shop.sessions.values()].find(m=>m.handle==='walker');
  assert.ok(other && !other.trial && other.seat>=0);
  const walker=shop.match.seats[other.seat];
  await web.locator('.gib-wall[data-sku=royal]').click();
  await web.locator('#gib-item').waitFor({state:'visible'});
  assert.ok(await web.locator('#gib-item .buy').isHidden());
  assert.ok(await web.locator('#gib-item .proof').isHidden());
  await shot(web,'address-preview');
  await web.keyboard.press('Escape');
  const popStand=page=>page.locator('.gib-wall[data-sku=pop]');
  walker.bops=16;
  await popStand(web).click();
  await web.getByRole('button',{name:/^Get Pop,/}).click();
  await web.getByRole('button',{name:/^Confirm Pop,/}).click();
  await wait(()=>walker.pop,'Pop in the buyer’s mouth');
  await web.locator('#gib-item').waitFor({state:'hidden'});
  assert.equal(walker.bops,8);
  assert.ok(await popStand(web).isHidden());
  await shot(web,'buyer');
  const glasses=page=>page.locator('.gib-wall[data-sku=sunglasses]');
  const tag=web.locator('#gib-item');
  const action=tag.locator('.sunglasses');
  assert.match(await glasses(web).getAttribute('aria-label'),/16 bops/);
  await glasses(web).click();
  assert.equal(await action.innerText(),'Need 8 more bops');
  assert.ok(await action.isDisabled());
  assert.equal(await tag.locator('.buy:visible,.scan:visible,.proof:visible').count(),0);
  walker.bops=16;
  await web.getByRole('button',{name:/^Get rose,/}).waitFor();
  await action.click();
  assert.match(await action.getAttribute('aria-label'),/^Confirm rose, 16 bops/);
  await tag.locator('.blue').click();
  assert.equal(await action.innerText(),'Get blue','switching color cancels confirmation');
  assert.equal(walker.bops,16);
  await action.click();
  await shot(web,'sunglasses');
  await action.click();
  await wait(()=>walker.sunglasses==='blue','the new pair is worn');
  await tag.waitFor({state:'hidden'});
  assert.equal(walker.bops,0);
  assert.ok(walker.pop);
  assert.equal(await glasses(web).getAttribute('aria-label'),'Sunglasses, Owned');
  await glasses(web).click();
  assert.equal(await action.innerText(),'Take off');
  await action.click();
  await wait(()=>walker.sunglasses==='off','take off the glasses');
  await tag.waitFor({state:'hidden'});
  await glasses(web).click();
  await tag.locator('.rose').click();
  assert.equal(await action.innerText(),'Wear rose');
  await action.click();
  await wait(()=>walker.sunglasses==='rose','switch lenses for free');
  await tag.waitFor({state:'hidden'});
  assert.equal(walker.bops,0);
  if(capture) {
    Object.assign(walker.player,{x:.66,z:-1.72,pitch:0,yaw:0});
    await web.evaluate(()=>raxLook({yaw:36,pitch:-7}));
    await shot(web,'table');
    await glasses(web).click();
    await shot(web,'owned');
    await web.keyboard.press('Escape');
  }
  Object.assign(walker.player,{x:.42,z:-1.88,pitch:0,yaw:0});
  await web.evaluate(()=>raxLook({yaw:180,pitch:-8}));
  const arrival=getSeat().player.life;
  Object.assign(getSeat().player,{x:0,z:-21,y:8,vx:0,vy:0,vz:0,onGround:false,skyEntry:false,pitch:0});
  await wait(()=>getSeat().player.seaTicks>0,'sea approach');
  await phone.bringToFront();
  await start();
  await wait(()=>user.room===shop,'through the entrance');
  await end();
  await phone.waitForFunction(id=>raxDebug().room===id && raxDebug().alive,GIB_ROOM);
  assert.equal(getSeat().player.life,arrival);
  assert.notEqual(user.seat,other.seat);
  assert.equal(shop.match.count,2);
  assert.equal(shop.match.bikes.length,0);
  for (const page of [phone,web])
    await page.waitForFunction(seats=>seats.every(i=>raxDebug().bodies.includes(i)),[user.seat,other.seat]);
  assert.doesNotMatch(await handle.getAttribute('aria-label'),/pick up items/);
  await shot(phone,'shared-phone');
  await shot(web,'shared-web');
  if (capture) {
    const {x,z}=walker.player;
    Object.assign(walker.player,{x:getSeat().player.x,z:getSeat().player.z+1.15});
    await shot(phone,'pop-in-mouth');
    Object.assign(walker.player,{x,z});
  }
  await phone.evaluate(()=>raxLook({yaw:25,pitch:-10}));
  await phone.locator('.gib-wall[data-sku=royal]').tap();
  await phone.locator('#gib-item .proof').waitFor({state:'visible'});
  await phone.waitForTimeout(300);
  assert.equal(await phone.evaluate(()=>raxDebug().touchButtons.length),0,'the card has the full lower screen');
  await shot(phone,'private-shirt');
  assert.ok(await web.locator('#gib-item').isHidden());
  assert.ok(!other.gibVisit && user.gibVisit.source===STAGE);
  await phone.locator('#gib-item .close').tap();
  await phone.evaluate(()=>raxLook({yaw:0,pitch:-12}));
  await phone.waitForTimeout(300);
  await phone.waitForFunction(()=>raxDebug().touchPad?.home && raxDebug().touchButtons.some(b=>b.name==='jump'));
  const at=getSeat().player.z;
  const before=await phone.evaluate(()=>raxDebug().corrections);
  await start();
  await wait(()=>getSeat().player.z>at+1,'stick works in store');
  await phone.evaluate(()=>{window.raxCamLog=[];});
  await wait(()=>getSeat().player.z>at+6,'walk past the tables');
  const {log,after}=await phone.evaluate(()=>{
    const log=window.raxCamLog;
    window.raxCamLog=null;
    return {log,after:raxDebug().corrections};
  });
  const dz=log.slice(1).map((f,i)=>f[6]-log[i][6]);
  assert.ok(dz.length>2 && dz.every(d=>Number.isFinite(d) && d>-.03),'camera moves forward without snapping back');
  assert.ok(after.sum-before.sum<.2,'no repeated server corrections during the walk');
  console.log('Aisle walk',dz.length,'frames,',Math.round((after.sum-before.sum)*1000),'mm corrected');
  await wait(()=>user.room.key===STAGE,'back through the bowl');
  await end();
  await wait(()=>getSeat().player.life===arrival+1,'respawn');
  assert.equal(shop.match.count,1);
  assert.equal(user.gibVisit,null);
  await phone.waitForFunction(()=>raxDebug().alive && raxDebug().trial);
  user.room.match.emit('bop',{attacker:user.seat,seat:1,combo:0,points:0,at:{x:0,y:1,z:0}});
  await phone.waitForFunction(()=>document.querySelector('#trial-handle')?.ariaLabel?.includes('to count bops'));
  await shot(phone,'first-bop');
  await phone.route('https://aesthetic.computer/**',r=>r.fulfill({status:200,body:'fixture'}));
  await handle.tap();
  await phone.waitForURL('https://aesthetic.computer/?signup');
  console.log('Two players, separate print rights, touch movement, exit and respawn passed');
  const naming=await visit(false,'~0,-4,0','new-user');
  await naming.waitForFunction(id=>raxDebug().room===id && raxDebug().trial,GIB_ROOM);
  const slot=await naming.evaluate(()=>raxDebug().seat);
  const beforeNaming=shop.match.seats[slot];
  await naming.locator('#trial-handle').waitFor({state:'visible'});
  await naming.locator('.gib-wall[data-sku=pop]').click();
  const joinButton=naming.getByRole('button',{name:'Get a handle to count bops',exact:true});
  await joinButton.waitFor({state:'visible'});
  assert.ok(await joinButton.isEnabled());
  await naming.keyboard.press('Escape');
  await glasses(naming).click();
  await joinButton.waitFor({state:'visible'});
  assert.match(await glasses(naming).getAttribute('aria-label'),/16 bops/);
  await naming.keyboard.press('Escape');
  await naming.locator('#trial-handle').waitFor({state:'visible'});
  await naming.keyboard.press('h');
  const prompt=naming.frameLocator('iframe[name=rax-prompt]');
  await prompt.getByText('Return').waitFor({state:'visible'});
  assert.equal(new URL(await naming.locator('iframe[name=rax-prompt]').getAttribute('src')).pathname,'/prompt:noglaze');
  chosen='skater';
  await prompt.getByText('Return').click();
  await naming.waitForFunction(()=>!raxDebug().trial && raxDebug().sheetOpen);
  assert.equal(await naming.evaluate(()=>raxDebug().seat),slot);
  assert.equal(shop.match.seats[slot],beforeNaming);
  assert.ok(!beforeNaming.trial && [...shop.sessions.values()].some(m=>m.seat===slot && m.handle===chosen));
  await web.close();
  await wait(()=>!shop.sessions.has(other.ws),'buyer has left');
  const returned=await visit(false,'~gib','walker');
  await returned.locator('.gib-wall[data-sku=royal]').waitFor({state:'visible'});
  assert.ok(await popStand(returned).isHidden());
  await returned.getByRole('button',{name:'Sunglasses, Owned'}).click();
  assert.equal(await returned.locator('#gib-item .rose').getAttribute('aria-pressed'),'true');
  assert.equal(await returned.locator('#gib-item .sunglasses').innerText(),'Take off');
  await returned.keyboard.press('Escape');
  assert.ok(await popStand(naming).isVisible(),'the other player can still buy Pop');
  await shot(returned,'returning-buyer');
  console.log('Pop and the selected lens stayed with the returning buyer and remained available to another player');
  assert.deepEqual(errors,[]);
  console.log('Numeric address, handle prompt and verified promotion in place passed');
} catch (error) {
  console.error(error);
  throw error;
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
