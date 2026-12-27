// The tees on the wall, one checkout up to the print file, and the mirror.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, mkdir, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { GIB_ROOM } from '../partitions.mjs';
import { exhibits } from '../gib-showroom.mjs';
import { shopCentre } from '../gib-place.mjs';
import { shopMirror } from '../gib-mirror.mjs';

process.env.RAX_GIB_T_SECRET='fixture';
const capture=process.env.GIB_T_CAPTURE, gl=process.env.RAX_GL!=='0';
const stateDir=await mkdtemp(join(tmpdir(),'rax-tees-'));
const app=createRaxServer({stateDir,guests:false,guestPlay:true,oneRoom:true,listHandles:async()=>['cheese','fifi'],
  resolveHandleColors:async()=>null,verifyIdentity:async token=>({handle:token,sub:'fixture:'+token})});
const errors=[];
let browser;
try {
  if(capture) await mkdir(capture,{recursive:true});
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--enable-unsafe-webgpu','--ignore-gpu-blocklist',...(process.platform==='darwin'?['--use-angle=metal']:['--enable-unsafe-swiftshader']),
      '--disable-background-timer-throttling','--disable-renderer-backgrounding','--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  const page=await browser.newPage({viewport:{width:1280,height:760}});
  page.setDefaultTimeout(15000);
  await page.addInitScript(()=>{window.acTOKEN='cheese';});
  page.on('pageerror',e=>errors.push(e.message));
  page.on('response',r=>{if(r.status()>=400 && r.url().startsWith(base) && r.url().endsWith('.mjs') && !r.url().includes('/aesthetic.computer/')) errors.push(r.status()+' '+r.url());});
  await page.goto(base+'/~gib?debug'+(gl?'&gl':''));
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player && !raxDebug().orbitMix);
  const shop=app.rooms.get(GIB_ROOM);
  const me=[...shop.sessions.values()].find(m=>m.handle==='cheese');
  const body=()=>shop.match.seats[me.seat].player;
  const stand=async(x,z,to,pitch,name)=>{
    Object.assign(body(),{x,z,vx:0,vz:0});
    const yaw=Math.atan2(to.x-x,to.z-z)*180/Math.PI;
    await page.evaluate(look=>raxLook(look),{yaw,pitch});
    await page.waitForTimeout(900);
    if(capture) await page.screenshot({path:join(capture,name+'.png')});
  };
  const tee=exhibits.find(e=>e.item.sku==='wear-lenko'), wallZ=tee.z-shopCentre;
  await stand(0,-6.6,{x:0,z:4},0,'entrance');
  await stand(-2.4,-3,{x:tee.x,z:-3},8,'wall');
  await stand(1.4,wallZ,{x:tee.x,z:wallZ},14,'virtual');
  const node=page.locator('.gib-wall[data-sku=wear-lenko]');
  assert.equal(await node.getAttribute('aria-label'),'@Lenko tee, 16 bops');
  await node.dispatchEvent('click'); // (the idle camera sways, so the button is never still)
  const tag=page.locator('#gib-item');
  await tag.waitFor({state:'visible'});
  assert.equal(await tag.locator('.royal:visible,.buy:visible,.scan:visible,.M:visible').count(),0,'nothing to ship');
  const wear=tag.locator('.wear'), seat=shop.match.seats[me.seat];
  assert.ok(await wear.isDisabled());
  seat.bops=20;
  await page.waitForFunction(()=>!document.querySelector('#gib-item .wear').disabled);
  await wear.click();
  assert.equal(seat.bops,20,'asks first');
  await page.waitForTimeout(200);
  if(capture) await page.screenshot({path:join(capture,'confirm.png')});
  await wear.click();
  await page.waitForFunction(()=>/Owned/.test(document.querySelector('.gib-wall[data-sku=wear-lenko]').ariaLabel));
  assert.deepEqual([seat.bops,seat.tee],[4,'lenko']);
  await page.keyboard.press('Escape');
  // Someone else in the shop sees the print on the front.
  const other=await browser.newPage({viewport:{width:900,height:700}});
  await other.addInitScript(()=>{window.acTOKEN='fifi';});
  await other.goto(base+'/~gib?debug'+(gl?'&gl':''));
  await other.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player && !raxDebug().orbitMix);
  const friend=[...shop.sessions.values()].find(m=>m.handle==='fifi');
  await stand(0,-3,{x:0,z:-6},0,'worn-back');
  Object.assign(shop.match.seats[friend.seat].player,{x:.5,z:-4.7,vx:0,vz:0});
  await other.evaluate(()=>raxLook({yaw:-16,pitch:-4}));
  await other.waitForTimeout(1500);
  if(capture) await other.screenshot({path:join(capture,'worn-front.png')});
  assert.equal(await other.evaluate(seat=>raxDebug().players?.[seat]?.tee ?? 'lenko',me.seat),'lenko');
  await other.close();
  const real=exhibits.find(e=>e.item.sku==='jeffrey'), realZ=real.z-shopCentre;
  await stand(-1.4,realZ,{x:real.x,z:realZ},14,'real');
  await page.locator('.gib-wall[data-sku=jeffrey]').dispatchEvent('click');
  await tag.locator('.M').waitFor({state:'visible'});
  let print;
  await page.route('**/gib-t/checkout/M',async route=>{
    const r=route.request();
    print=r.postDataBuffer();
    const grant=(r.headers().authorization||'').slice(7).split('.')[0];
    await route.fulfill({json:{url:'https://aesthetic.computer/api/gib-t/pay/'+grant+'/M'}});
  });
  await tag.locator('.M').click();
  await page.waitForTimeout(200);
  if(capture) await page.screenshot({path:join(capture,'tag.png')});
  await tag.locator('.proof').click();
  await page.waitForTimeout(200);
  if(capture) await page.screenshot({path:join(capture,'proof.png')});
  await page.keyboard.press('Escape');
  await tag.locator('.scan').click();
  await tag.locator('.qr').waitFor({state:'visible'});
  assert.ok(print?.length>1000 && print.readUInt32BE(16)===1800,'an 1800 px print, bought by address');
  if(capture) await writeFile(join(capture,'print.png'),print);
  await page.keyboard.press('Escape');
  await page.keyboard.press('Escape');
  const {x,z}=shopMirror;
  await stand(x+2.6,z,{x,z},-3,'mirror');
  const glass=await page.evaluate(()=>document.querySelector('canvas').raxStats?.glass ?? null);
  console.log('backend',await page.evaluate(()=>document.querySelector('canvas').raxStats?.backend),'glass',JSON.stringify(glass));
  await stand(x+2.8,z-2,{x,z},-3,'mirror-side');
  await page.evaluate(()=>{globalThis.raxGlass=false;});
  await stand(x+2.6,z,{x,z},-3,'mirror-plain');
  assert.deepEqual(errors,[]);
  console.log('Tees, print and mirror passed');
} finally {
  await browser?.close();
  await app.close?.();
  await rm(stateDir,{recursive:true,force:true});
}
