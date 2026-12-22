// RAX_CHROME_CHANNEL=chrome node rax/test/no-paint-entry-browser.mjs
// Follow the Construct title link, then pair a phone with the watching screen.
// All pages, identities, media and sockets belong to this temporary room.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdtemp,rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import { phoneInput } from './phone-input.mjs';
import {serveFolder} from '../../tests/browser/book-kit.mjs';
import {createRaxServer} from '../server.mjs';
import {STAGE} from '../world.mjs';
import {SEA_PERIOD} from '../bowl-ship.mjs';

const dir=await mkdtemp(join(tmpdir(),'rax-nopaint-entry-'));
const classic=await serveFolder('system/public/nopaint.art');
const fetchBefore=globalThis.fetch;
// The server also tries to read an account balance after pairing.
globalThis.fetch=async()=>new Response(null,{status:503});
const app=createRaxServer({stateDir:dir,guests:false,defaultBowlMode:'open',
  listHandles:async()=>[],resolveHandleColors:async()=>null,
  verifyIdentity:async token=>token==='phone-fixture' ? {handle:'ice',sub:'test:ice'} : null});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  const hardware=process.platform==='linux' && process.env.RAX_CHROME_CHANNEL && !process.env.RAX_ASK_SOFTWARE_GL;
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL||undefined,
    args:['--enable-unsafe-swiftshader',...(hardware ? ['--enable-gpu','--use-angle=gl'] : [])]});
  const context=await browser.newContext({viewport:{width:390,height:744},...phoneInput});
  const errors=[];
  let code, links=0, missing=0;
  context.on('page',page=>{
    page.on('pageerror',e=>errors.push(e.message));
    page.on('websocket',socket=>socket.on('framereceived',({payload})=>{
      if (typeof payload!=='string' || !payload.includes('"type":"pair"')) return;
      code=JSON.parse(payload).code;
    }));
  });
  await context.route('**/*',route=>{
    const url=new URL(route.request().url());
    if (url.href==='https://rax.ac/~nopaint') {
      links++;
      return route.fulfill({status:302,headers:{location:base+'/~nopaint?debug&gl=1'}});
    }
    if (url.origin===base && url.pathname==='/sounds/no-paint/paint.webm') {
      missing++;
      return route.fulfill({status:503,body:'Offline'});
    }
    if (url.origin===base || url.origin===classic.url) return route.continue();
    if (url.origin==='https://aesthetic.computer' && /^\/aesthetic\.computer\/lib\/(nopaint-pieces|painting-state)\.mjs$/.test(url.pathname))
      return route.fulfill({path:'system/public'+url.pathname,contentType:'text/javascript',headers:{'Access-Control-Allow-Origin':'*'}});
    return route.abort();
  });
  const title=await context.newPage();
  await title.goto(classic.url+'/');
  await title.waitForFunction(()=>window.nopaintSteps?.title?.who==='Sign In');
  const [wall]=await Promise.all([title.waitForEvent('popup'),title.locator('#rax-link').tap()]);
  await wall.waitForURL(base+'/**');
  assert.equal(links,1);
  assert.ok(await wall.evaluate(()=>window.opener===null));
  assert.deepEqual(await title.evaluate(()=>[nopaintSteps.title.lights,nopaintSteps.version]),[false,0]);
  await wall.waitForFunction(()=>window.raxDebug?.().guestMode==='nopaint' &&
    raxDebug().mirroredScreen && document.getElementById('game').ariaLabel.startsWith('Watching No Paint'));
  assert.equal(await wall.evaluate(()=>raxDebug().seat),-1);
  assert.ok(code);
  const match=app.rooms.get(STAGE).match;
  match.now=()=>Date.UTC(2026,11,13)+(SEA_PERIOD+95)*1000;
  match.washAshore(0,match.now()/1000);
  const approve=await context.request.post(base+'/pair',{data:{code,accessToken:'phone-fixture'}});
  assert.equal(approve.status(),200);
  await wall.waitForFunction(()=>raxDebug().seat>=0 && raxDebug().dock?.id==='panel:no-paint' &&
    raxDebug().dock.t===1 && raxDebug().noPaint?.settled);
  assert.equal(new URL(wall.url()).pathname,'/~nopaint');
  assert.equal(await wall.evaluate(()=>raxDebug().noPaint.turn),0,'pairing cast a vote');
  // A missing release sample should give one complete synthesized answer.
  const point=await wall.evaluate(()=>{
    const el=document.getElementById('game'),{screenFrame:f,grid:g}=el.raxStats;
    const voice=raxSfx.voice.bind(raxSfx);
    window.answers=0;
    raxSfx.voice=(hz,duration,options)=>{
      if (hz===659.25 && duration===.095 && options.type==='sine') window.answers++;
      return voice(hz,duration,options);
    };
    return [(f.x+.75*f.w)*el.clientWidth/g.width,(f.y+.87*f.h)*el.clientHeight/g.height];
  });
  await wall.touchscreen.tap(...point);
  await wall.waitForFunction(()=>raxDebug().noPaint?.kept===1 && window.answers);
  assert.equal(missing,1);
  assert.equal(await wall.evaluate(()=>window.answers),1);
  assert.deepEqual(errors,[]);
  console.log('Multiplayer opened the wall, a phone joined in place and the first touch played the fallback.');
} finally {
  await browser?.close();
  classic.close();
  await app.close();
  globalThis.fetch=fetchBefore;
  await rm(dir,{recursive:true,force:true});
}
